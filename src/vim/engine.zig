//! The Vim engine: one key at a time, a state machine over Normal,
//! Insert, Replace, Visual (char, line, block) and the command line, with
//! counts, registers, operators, motions, text objects, dot repeat and
//! macros. It follows Vim's normal.c and ops.c closely enough that
//! headless Neovim, fed the same keys, leaves the same text and cursor
//! (test/nvim).
const std = @import("std");
const sys = @import("sys");
const assert = std.debug.assert;
const keys = @import("../keys.zig");
const Key = keys.Key;
const text = @import("../core/text.zig");
const Buffer = @import("../core/buffer.zig").Buffer;
const ed_mod = @import("../editor.zig");
const Editor = ed_mod.Editor;
const motion = @import("motion.zig");
const search = @import("search.zig");
const ex = @import("ex.zig");
const jump = @import("jump.zig");
const fold = @import("../core/fold.zig");
const wrap = @import("../core/wrap.zig");
const org = @import("../syntax/org.zig");

const gpa = std.heap.page_allocator;

pub const Mode = enum { normal, insert, replace, visual, visual_line, visual_block, cmdline };

pub const Op = enum { none, delete, change, yank, shift_right, shift_left, tilde, lower, upper, comment, indent, format };

const Pend = enum { none, reg, find, replace_char, mark_set, mark_jump_exact, mark_jump_line, record, play, g, z, Z, ctrl_w, jump, obj_i, obj_a, bracket_open, bracket_close, insert_reg, insert_literal };

pub const Region = struct {
    kind: enum { char, line, block },
    from: u64,
    to: u64,
    l1: u64,
    l2: u64,
    c1: u64 = 0,
    c2: u64 = 0,
};

/// What Insert mode was entered with, for its count and for '.'.
const InsertKind = enum { insert, append, open_below, open_above, change, block_insert, block_append };

/// An avy jump (s and S, jump.zig) while v.pending is .jump.
pub const Jump = struct {
    phase: enum { char1, char2, label } = .char1,
    back: bool = false,
    c1: u21 = 0,
    cands: std.ArrayList(jump.Cand) = .empty,
    labels: std.ArrayList(jump.Label) = .empty,
    typed: jump.Label = .{},
    /// The command landed by a jump, so '.' does not repeat it (evil's
    /// avy motions are :repeat abort).
    used: bool = false,
};

pub const Vim = struct {
    ed: *Editor,
    mode: Mode = .normal,
    count: u64 = 0,
    opcount: u64 = 0,
    reg: ?u21 = null,
    op: Op = .none,
    op_key: Key = 0,
    pending: Pend = .none,
    pend_key: Key = 0,
    /// A Visual or command-line mode entered from operator-pending ...
    vis_anchor: u64 = 0,
    last_vis: struct { mode: Mode = .visual, anchor: u64 = 0, cursor: u64 = 0, set: bool = false } = .{},
    // Insert.
    ins_start: u64 = 0,
    ins_count: u64 = 1,
    ins_kind: InsertKind = .insert,
    ins_keys: std.ArrayList(Key) = .empty,
    ins_block: struct { l1: u64 = 0, l2: u64 = 0, col: u64 = 0, left: u64 = 0, dollar: bool = false } = .{},
    /// The line whose only text is an automatic indent nobody typed after.
    ai_line: ?u64 = null,
    one_cmd: bool = false,
    replaced: std.ArrayList(u8) = .empty,
    ins_repeating: bool = false,
    last_insert: std.ArrayList(u8) = .empty,
    last_ins_pos: ?u64 = null,
    // Dot repeat.
    cmd_keys: std.ArrayList(Key) = .empty,
    dot_keys: std.ArrayList(Key) = .empty,
    dot_count: u64 = 0,
    dot_reg: ?u21 = null,
    dot_wait_insert: bool = false,
    is_change: bool = false,
    from_dot: bool = false,
    // Macros.
    rec_reg: ?usize = null,
    rec_bytes: std.ArrayList(u8) = .empty,
    last_play: ?u21 = null,
    // f t F T.
    last_find: struct { c: u21 = 0, fwd: bool = true, till: bool = false, set: bool = false } = .{},
    // Command line.
    cmd: std.ArrayList(u8) = .empty,
    cmd_at: usize = 0,
    cmd_kind: u8 = ':',
    cmd_from: Mode = .normal,
    cmd_origin: u64 = 0,
    cmd_hist: std.ArrayList([]u8) = .empty,
    search_hist: std.ArrayList([]u8) = .empty,
    hist_at: usize = 0,
    /// The cursor before the key being handled: parinfer's prevCursor.
    cursor_before: u64 = 0,
    /// Called after every edit of a Lisp buffer (parinfer, lisp.zig).
    after_edit: ?*const fn (*Vim) anyerror!void = null,
    edited: bool = false,
    scratch: std.ArrayList(u8) = .empty,
    /// Set when the last command failed (Vim beeps).
    failed: bool = false,
    /// The search a / or ? motion used, for an operator.
    startofline: bool = true,
    op_g: bool = false,
    /// Re-indents lines (the = operator); lisp.zig sets it for Lisps.
    indent_fn: ?*const fn (*Vim, u64, u64) anyerror!void = null,
    /// The indent of a new line whose text follows byte pos, or null for
    /// autoindent's copy; lisp.zig sets it so o and Enter follow the parens.
    newline_indent_fn: ?*const fn (*Vim, u64) anyerror!?u64 = null,
    textwidth: u64 = 80,
    visual_op: bool = false,
    /// s or S under way: its characters, then its candidates and labels.
    jmp: Jump = .{},
    /// A bracketed paste's text while its p runs: the clipboard's bytes,
    /// already read by the terminal.
    paste_text: ?[]const u8 = null,

    pub fn buf(v: *Vim) *Buffer {
        return v.ed.curBuf();
    }
    fn cur(v: *Vim) u64 {
        return v.ed.win().cursor;
    }
    fn setCur(v: *Vim, p: u64) void {
        v.ed.win().cursor = @min(p, v.buf().len());
    }
    fn ts(v: *Vim) u64 {
        return v.ed.opts.tabstop;
    }
    fn wantFromCursor(v: *Vim) void {
        v.ed.win().curswant = text.column(v.buf(), v.cur(), v.ts());
    }

    /// Normal mode keeps the cursor on a character, not on a line's NUL.
    fn clamp(v: *Vim) void {
        const b = v.buf();
        var p = @min(v.cur(), b.len());
        const line = text.lineOf(b, p);
        const s = text.start(b, line);
        const n = text.nul(b, line);
        if (p > n) p = n;
        if (p < s) p = s;
        if (p == n and n > s) p = text.prevChar(b, n);
        // On a character's start, not inside it.
        while (p > s and b.byteAt(p) & 0xC0 == 0x80) p -= 1;
        v.setCur(p);
    }

    pub fn idle(v: *Vim) bool {
        return (v.mode == .normal or v.mode == .visual or v.mode == .visual_line or v.mode == .visual_block) and v.pending == .none and v.op == .none and v.count == 0 and v.reg == null;
    }

    /// A bracketed paste (Cmd+V, Ghostty's paste_from_clipboard) in
    /// Normal or Visual: the text goes into the unnamed register as the
    /// clipboard would, and p puts it, so Cmd+V and p paste the same.
    /// Elsewhere (a pending operator, a count) it is dropped.
    pub fn pasteNormal(v: *Vim, s: []const u8) !void {
        if (!v.idle() or s.len == 0) return;
        v.paste_text = s;
        defer v.paste_text = null;
        try v.feed('p', true, false);
    }

    pub fn isVisual(v: *const Vim) bool {
        return v.mode == .visual or v.mode == .visual_line or v.mode == .visual_block;
    }

    // Edits: every change goes through these, so parinfer and the dirty
    // flag see it.

    fn ins(v: *Vim, pos: u64, s: []const u8) !void {
        if (s.len == 0) return;
        try v.buf().insert(pos, s);
        v.edited = true;
    }
    fn del(v: *Vim, pos: u64, n: u64) !void {
        if (n == 0) return;
        try v.buf().delete(pos, n);
        v.edited = true;
    }

    fn commitAll(v: *Vim) !void {
        for (&v.ed.bufs) |*s| if (s.buf) |b| try b.commit();
    }

    fn startCommand(v: *Vim) void {
        const b = v.buf();
        const c = v.cur();
        const l = text.lineOf(b, c);
        b.cursor_hint = .{ l, c - text.start(b, l) };
    }

    /// One key. typed: it came from the keyboard, not a macro or '.'.
    pub fn feed(v: *Vim, k: Key, typed: bool, dot: bool) !void {
        if (typed and v.rec_reg != null) {
            // The q that ends a recording is not recorded.
            const stops = v.mode == .normal and v.pending == .none and k == 'q' and v.op == .none;
            if (!stops) try keys.encode(k, &v.rec_bytes, gpa);
        }
        v.from_dot = dot;
        v.failed = false;
        v.cursor_before = v.cur();
        if (v.idle() and !dot) {
            v.cmd_keys.clearRetainingCapacity();
            v.is_change = false;
            v.jmp.used = false;
        }
        if (v.idle()) v.startCommand();
        const r: anyerror!void = switch (v.mode) {
            .insert, .replace => v.insertKey(k),
            .cmdline => v.cmdlineKey(k),
            else => v.normalKey(k),
        };
        // An edit a read-only buffer refused ends the command, as a beep.
        r catch |e| {
            if (e == error.ReadOnly) v.fail();
            return e;
        };
        if (v.edited and v.after_edit != null and ed_mod.isLisp(v.ed.curSlot().lang)) {
            v.edited = false;
            try v.after_edit.?(v);
        }
        v.edited = false;
        if (v.mode == .normal and v.idle()) {
            if (!v.one_cmd) try v.commitAll();
            v.clamp();
            if (v.one_cmd) {
                v.one_cmd = false;
                v.mode = .insert;
            }
        }
    }

    fn record(v: *Vim, k: Key) !void {
        if (!v.from_dot) try v.cmd_keys.append(gpa, k);
    }

    /// The command that just finished changed text: it is what '.' repeats.
    fn changed(v: *Vim) !void {
        if (v.from_dot or v.jmp.used) return;
        if (v.mode == .insert or v.mode == .replace) {
            v.dot_wait_insert = true;
            return;
        }
        try v.saveDot();
    }

    fn saveDot(v: *Vim) !void {
        v.dot_keys.clearRetainingCapacity();
        try v.dot_keys.appendSlice(gpa, v.cmd_keys.items);
        v.dot_wait_insert = false;
    }

    fn total(v: *Vim) u64 {
        const a = if (v.count == 0) 1 else v.count;
        const b = if (v.opcount == 0) 1 else v.opcount;
        return a * b;
    }
    fn hasCount(v: *Vim) bool {
        return v.count != 0 or v.opcount != 0;
    }

    fn reset(v: *Vim) void {
        v.count = 0;
        v.opcount = 0;
        v.reg = null;
        v.op = .none;
        v.pending = .none;
    }

    /// A failed command beeps, ends any pending operator and, as Vim's
    /// beep_flush, drops the keys a macro or '.' still had queued.
    fn fail(v: *Vim) void {
        v.failed = true;
        v.reset();
        v.ed.queue.clearRetainingCapacity();
        v.ed.queue_at = 0;
    }

    // Normal and Visual mode.

    fn normalKey(v: *Vim, k: Key) !void {
        if (v.pending != .none) return v.pendingKey(k);
        const c = keys.cp(k);
        const plain = k & keys.mods == 0;
        if (plain and ((c >= '1' and c <= '9') or (c == '0' and (if (v.op == .none) v.count else v.opcount) > 0))) {
            if (v.op == .none) v.count = v.count * 10 + (c - '0') else v.opcount = v.opcount * 10 + (c - '0');
            if (v.count > 99_999_999) v.count = 99_999_999;
            if (v.opcount > 99_999_999) v.opcount = 99_999_999;
            return;
        }
        if (k == '"' and v.op == .none) {
            v.pending = .reg;
            return;
        }
        try v.record(k);
        if (k == keys.esc or k == keys.ctrlKey('c') or k == keys.ctrlKey('[')) {
            if (v.isVisual()) v.exitVisual();
            v.reset();
            return;
        }
        if (v.op != .none) return v.operatorKey(k);
        if (v.isVisual()) {
            if (try v.visualKey(k)) return;
        }
        try v.command(k);
    }

    fn pendingKey(v: *Vim, k: Key) !void {
        const p = v.pending;
        v.pending = .none;
        const c: u21 = @intCast(@min(keys.cp(k), 0x10FFFF));
        if (p == .jump) return v.jumpKey(k);
        if (k == keys.esc and p != .insert_literal) {
            v.reset();
            if (v.isVisual() and p != .reg) {}
            return;
        }
        switch (p) {
            .reg => {
                if (Editor.regIndex(c) == null) return v.fail();
                v.reg = c;
                return;
            },
            .insert_reg => return v.insertRegister(c),
            .insert_literal => return v.insertText(keyText(k, &v.scratch) orelse return),
            else => {},
        }
        try v.record(k);
        switch (p) {
            .find => {
                const kk = v.pend_key;
                v.last_find = .{ .c = c, .fwd = kk == 'f' or kk == 't', .till = kk == 't' or kk == 'T', .set = true };
                return v.doMotion(k, kk, c);
            },
            .replace_char => return v.replaceChars(k),
            .mark_set => {
                if (c >= 'a' and c <= 'z') {
                    const b = v.buf();
                    b.marks[c - 'a'] = .{ .pos = v.cur(), .set = true };
                } else if (c == '\'' or c == '`') {
                    v.pushJump();
                }
                v.reset();
            },
            .mark_jump_exact, .mark_jump_line => return v.doMotion(k, if (p == .mark_jump_exact) '`' else '\'', c),
            .record => {
                if (v.rec_reg != null) return v.reset();
                const i = Editor.regIndex(c) orelse return v.fail();
                v.rec_reg = i;
                v.rec_bytes.clearRetainingCapacity();
                if (c >= 'A' and c <= 'Z') try v.rec_bytes.appendSlice(gpa, v.ed.reg(i).text);
                v.ed.message("recording @{u}", .{std.ascii.toLower(@intCast(c))});
                v.reset();
            },
            .play => {
                var r = c;
                if (r == '@') r = v.last_play orelse return v.fail();
                const n = v.total();
                v.reset();
                if (r == ':') {
                    const i = Editor.regIndex(':').?;
                    var t: u64 = 0;
                    while (t < n) : (t += 1) try ex.run(v, v.ed.reg(i).text);
                    return;
                }
                const i = Editor.regIndex(r) orelse return v.fail();
                v.last_play = r;
                var ks: std.ArrayList(Key) = .empty;
                defer ks.deinit(gpa);
                const reg_ = v.ed.reg(i);
                var t: u64 = 0;
                while (t < n) : (t += 1) {
                    try keys.decode(reg_.text, &ks, gpa);
                    if (reg_.kind == .line) try ks.append(gpa, keys.enter);
                }
                try v.ed.pushKeys(ks.items, v.from_dot);
            },
            .g => return v.gCommand(k),
            .z => return v.zCommand(k),
            .Z => {
                v.reset();
                if (k == 'Z') {
                    try ex.run(v, "x");
                } else if (k == 'Q') {
                    try ex.run(v, "q!");
                }
            },
            .ctrl_w => return v.windowCommand(k),
            .obj_i, .obj_a => return v.textObject(k, p == .obj_a),
            .bracket_open, .bracket_close => {
                v.reset();
                if (k == 'p' or k == 'P') return; // ]p: not built
            },
            else => v.reset(),
        }
    }

    fn opFor(v: *Vim, k: Key) ?Op {
        _ = v;
        return switch (k) {
            'd' => .delete,
            'c' => .change,
            'y' => .yank,
            '>' => .shift_right,
            '<' => .shift_left,
            '=' => .indent,
            else => null,
        };
    }

    fn command(v: *Vim, k: Key) !void {
        if (v.opFor(k)) |op| {
            if (v.isVisual()) return v.visualOperator(op, k);
            v.op = op;
            v.op_key = k;
            return;
        }
        const n = v.total();
        const b = v.buf();
        switch (k) {
            'i', keys.insert => return v.startInsert(.insert, v.cur(), n),
            'a' => {
                const line = text.lineOf(b, v.cur());
                const p = if (text.empty(b, line)) v.cur() else text.nextChar(b, v.cur());
                return v.startInsert(.append, p, n);
            },
            'I' => return v.startInsert(.insert, text.firstNonBlank(b, text.lineOf(b, v.cur())), n),
            'A' => return v.startInsert(.append, text.nul(b, text.lineOf(b, v.cur())), n),
            'o', 'O' => {
                const above = k == 'O';
                try v.openLine(above);
                return v.startInsertAt(if (above) .open_above else .open_below, n);
            },
            'x', keys.delete => return v.shortcut("dl"),
            'X' => return v.shortcut("dh"),
            'D' => return v.shortcut("d$"),
            'C' => return v.shortcut("c$"),
            's', 'S' => return v.startJump(k == 'S'),
            'Y' => return v.shortcut("y$"),
            'p', 'P' => {
                try v.put(k == 'P', false, n);
                try v.changed();
                return v.reset();
            },
            'J' => {
                try v.join(@max(n, 2), true);
                try v.changed();
                return v.reset();
            },
            'r' => {
                v.pending = .replace_char;
                return;
            },
            'R' => {
                v.ins_count = n;
                v.mode = .replace;
                v.ins_start = v.cur();
                v.replaced.clearRetainingCapacity();
                v.ins_keys.clearRetainingCapacity();
                v.ins_kind = .insert;
                try v.changed();
                v.count = 0;
                v.reg = null;
                return;
            },
            '~' => {
                try v.tildeChars(n);
                try v.changed();
                return v.reset();
            },
            'u' => {
                v.reset();
                var t: u64 = 0;
                while (t < n) : (t += 1) if (!try v.undoRedo(true)) break;
                return;
            },
            '.' => {
                const cnt = if (v.count != 0) v.count else v.dot_count;
                const reg_ = v.reg orelse v.dot_reg;
                v.reset();
                if (v.dot_keys.items.len == 0) return;
                var ks: std.ArrayList(Key) = .empty;
                defer ks.deinit(gpa);
                if (reg_) |r| {
                    try ks.append(gpa, '"');
                    try ks.append(gpa, r);
                }
                if (cnt > 0) {
                    var nb: [24]u8 = undefined;
                    for (std.fmt.bufPrint(&nb, "{d}", .{cnt}) catch "") |d| try ks.append(gpa, d);
                }
                try ks.appendSlice(gpa, v.dot_keys.items);
                return v.ed.pushKeys(ks.items, true);
            },
            'q' => {
                if (v.rec_reg) |i| {
                    try v.ed.setReg(i, .char, v.rec_bytes.items, 0, false);
                    v.rec_reg = null;
                    v.ed.msg_len = 0;
                    return v.reset();
                }
                v.pending = .record;
                return;
            },
            '@' => {
                v.pending = .play;
                return;
            },
            'm' => {
                v.pending = .mark_set;
                return;
            },
            '`' => {
                v.pending = .mark_jump_exact;
                return;
            },
            '\'' => {
                v.pending = .mark_jump_line;
                return;
            },
            'g' => {
                v.pending = .g;
                return;
            },
            'z' => {
                v.pending = .z;
                return;
            },
            'Z' => {
                v.pending = .Z;
                return;
            },
            '[' => {
                v.pending = .bracket_open;
                return;
            },
            ']' => {
                v.pending = .bracket_close;
                return;
            },
            'f', 'F', 't', 'T' => {
                v.pending = .find;
                v.pend_key = k;
                return;
            },
            'v' => return v.enterVisual(.visual),
            'V' => return v.enterVisual(.visual_line),
            ':' => return v.openCmdline(':'),
            '/', '?' => return v.openCmdline(@intCast(k)),
            '&' => {
                v.reset();
                try ex.run(v, "s");
                try v.changed();
                return;
            },
            else => {},
        }
        if (k == keys.ctrlKey('v')) return v.enterVisual(.visual_block);
        if (k == keys.ctrlKey('r')) {
            v.reset();
            var t: u64 = 0;
            while (t < n) : (t += 1) if (!try v.undoRedo(false)) break;
            return;
        }
        if (k == keys.ctrlKey('w')) {
            v.pending = .ctrl_w;
            return;
        }
        if (k == keys.ctrlKey('a') or k == keys.ctrlKey('x')) {
            try v.increment(if (k == keys.ctrlKey('a')) @intCast(n) else -@as(i64, @intCast(n)));
            try v.changed();
            return v.reset();
        }
        if (k == keys.ctrlKey('o') or k == keys.ctrlKey('i') or k == keys.tab) {
            v.reset();
            return v.jumpHistory(if (k == keys.ctrlKey('o')) -@as(i64, @intCast(n)) else @intCast(n));
        }
        if (k == keys.ctrlKey('d') or k == keys.ctrlKey('u') or k == keys.ctrlKey('f') or k == keys.ctrlKey('b') or k == keys.ctrlKey('e') or k == keys.ctrlKey('y') or k == keys.page_down or k == keys.page_up) {
            v.scroll(k, n, v.hasCount());
            return v.reset();
        }
        if (k == keys.ctrlKey('g')) {
            v.reset();
            const s = v.ed.curSlot();
            v.ed.message("\"{s}\" {d} lines", .{ s.name[0..s.name_len], text.lines(b) });
            return;
        }
        // A motion.
        return v.doMotion(k, k, 0);
    }

    // s and S: Doom's evil-avy-goto-char-2-below and -above (jump.zig).
    // Two characters, then a label; landing is an inclusive motion, so it
    // moves the cursor, extends a selection or ends an operator's range.
    // A count is ignored, as evil's avy motions ignore theirs.

    fn startJump(v: *Vim, back: bool) !void {
        v.jmp.phase = .char1;
        v.jmp.back = back;
        v.jmp.typed = .{};
        v.pending = .jump;
        v.ed.message("char 1: ", .{});
    }

    /// What the current window shows, as draw.zig lays it out.
    fn jumpView(v: *Vim) jump.View {
        const w = v.ed.win();
        const skip = if (w.skip_line == w.top) w.top_skip else 0;
        return .{ .top = w.top, .rows = v.ed.textRows(w), .left = w.left, .cols = w.w -| v.ed.gutter(v.ed.curSlot()), .tabstop = v.ts(), .hidden = v.ed.hidden(w.buf), .wrap = v.ed.wraps(v.ed.curSlot()), .skip = skip };
    }

    fn jumpKey(v: *Vim, k: Key) !void {
        const j = &v.jmp;
        // avy-escape-chars: ESC and C-g end the jump (and any operator);
        // a selection stays.
        if (k == keys.esc or k == keys.ctrlKey('g')) {
            v.ed.msg_len = 0;
            return v.reset();
        }
        const c: ?u21 = if (k == keys.enter) '\n' else if (k == keys.tab) '\t' else if (keys.isChar(k)) @intCast(keys.cp(k)) else null;
        switch (j.phase) {
            .char1, .char2 => {
                // read-char refuses a key that is no character.
                const ch = c orelse {
                    v.ed.msg_len = 0;
                    return v.fail();
                };
                if (j.phase == .char1) {
                    j.c1 = ch;
                    j.phase = .char2;
                    v.pending = .jump;
                    v.ed.message("char 2: ", .{});
                    return;
                }
                try jump.candidates(v.buf(), v.jumpView(), v.cur(), j.c1, ch, j.back, &j.cands, &v.scratch, gpa);
                v.ed.msg_len = 0;
                switch (j.cands.items.len) {
                    0 => {
                        v.ed.message("zero candidates", .{});
                        return v.reset();
                    },
                    // avy-single-candidate-jump.
                    1 => return v.land(j.cands.items[0].pos),
                    else => {},
                }
                try j.labels.resize(gpa, j.cands.items.len);
                jump.labels(j.labels.items);
                j.typed = .{};
                j.phase = .label;
                v.pending = .jump;
                v.ed.message("jump: ", .{});
            },
            .label => {
                v.pending = .jump;
                switch (jump.step(j.labels.items, &j.typed, c orelse 0)) {
                    .narrowed => {},
                    .land => |i| return v.land(j.cands.items[i].pos),
                    .miss => {
                        var nb: [32]u8 = undefined;
                        // Prefixed with jump: so the prompt stays while labels show.
                        v.ed.message("jump: No such candidate: {s}, hit `C-g' to quit.", .{keys.name(k, &nb)});
                    },
                }
            },
        }
    }

    fn land(v: *Vim, pos: u64) !void {
        v.ed.msg_len = 0;
        v.pending = .none;
        v.jmp.used = true;
        return v.moveTo(.{ .pos = pos, .kind = .inclusive, .jump = true });
    }

    fn shortcut(v: *Vim, s: []const u8) !void {
        // Run as the operator and motion it stands for, with the count.
        v.op = v.opFor(s[0]).?;
        v.op_key = s[0];
        return v.operatorKey(s[1]);
    }

    fn gCommand(v: *Vim, k: Key) !void {
        const n = v.total();
        switch (k) {
            '~', 'u', 'U', 'c', 'q', 'w' => {
                const op: Op = switch (k) {
                    '~' => .tilde,
                    'u' => .lower,
                    'U' => .upper,
                    'c' => .comment,
                    else => .format,
                };
                if (v.op != .none) {
                    // g~g~, gugu, gUgU, gcgc: the line.
                    if (v.op == op) return v.lineOperator();
                    return v.fail();
                }
                if (v.isVisual()) return v.visualOperator(op, k);
                v.op = op;
                // gUU, guu, g~~, gcc, gqq: the second key repeats the op.
                v.op_key = k;
                v.op_g = true;
                return;
            },
            'J' => {
                try v.join(@max(n, 2), false);
                try v.changed();
                return v.reset();
            },
            'p', 'P' => {
                try v.put(k == 'P', true, n);
                try v.changed();
                return v.reset();
            },
            'i' => {
                const p = if (v.last_ins_pos) |x| @min(x, v.buf().len()) else v.cur();
                return v.startInsert(.insert, p, n);
            },
            'I' => return v.startInsert(.insert, text.start(v.buf(), text.lineOf(v.buf(), v.cur())), n),
            'v' => {
                v.reset();
                if (!v.last_vis.set) return;
                v.mode = v.last_vis.mode;
                v.vis_anchor = @min(v.last_vis.anchor, v.buf().len());
                v.setCur(v.last_vis.cursor);
                return;
            },
            'd', 'D', 'r', 'R' => {
                // Language-server lookups: config runs them.
                v.reset();
                const name: []const u8 = switch (k) {
                    'd' => "lsp-definition",
                    'D' => "lsp-declaration",
                    'r' => "lsp-references",
                    else => "lsp-rename",
                };
                try v.request(name);
                return;
            },
            '?' => return v.fail(),
            else => return v.doMotion(k, 'g', 0),
        }
    }

    pub fn request(v: *Vim, name: []const u8) !void {
        v.ed.request.clearRetainingCapacity();
        try v.ed.request.appendSlice(gpa, name);
        v.ed.has_request = true;
    }

    fn zCommand(v: *Vim, k: Key) !void {
        const w = v.ed.win();
        const line = text.lineOf(v.buf(), v.cur());
        const h: u64 = v.ed.textRows(w);
        switch (k) {
            'z', '.' => w.top = line -| (h / 2),
            't', keys.enter => w.top = line,
            'b', '-' => w.top = (line + 1) -| h,
            else => {},
        }
        w.top_skip = 0;
        if (k == keys.enter or k == '.' or k == '-') v.setCur(text.firstNonBlank(v.buf(), line));
        v.reset();
    }

    fn windowCommand(v: *Vim, k: Key) !void {
        v.reset();
        const c = keys.cp(k);
        const dir: ?Editor.Dir = switch (c) {
            'h' => .left,
            'j' => .down,
            'k' => .up,
            'l' => .right,
            else => null,
        };
        if (dir) |d| {
            if (v.ed.neighbour(d)) |w| v.ed.cur = w;
            return;
        }
        switch (c) {
            's', 'S' => try ex.run(v, "split"),
            'v' => try ex.run(v, "vsplit"),
            'c' => try ex.run(v, "close"),
            'q' => try ex.run(v, "q"),
            'o' => try ex.run(v, "only"),
            'w', 'W' => {
                var i: usize = v.ed.cur;
                var t: usize = 0;
                while (t < ed_mod.wins_max) : (t += 1) {
                    i = if (c == 'w') (i + 1) % ed_mod.wins_max else (i + ed_mod.wins_max - 1) % ed_mod.wins_max;
                    if (v.ed.wins[i].used) break;
                }
                v.ed.cur = @intCast(i);
            },
            else => {},
        }
    }

    // Motions.

    pub const Mot = struct { pos: u64, kind: motion.Kind, want: ?u64 = null, keep_want: bool = false, jump: bool = false, special: bool = false };

    /// The motion for key k (prefix: 'g', 'f' and its kind, or marks),
    /// with the count; null when it fails.
    fn motionFor(v: *Vim, k: Key, prefix: Key, c: u21) !?Mot {
        const b = v.buf();
        const p = v.cur();
        const n = v.total();
        const line = text.lineOf(b, p);
        const last = text.lastLine(b);
        const op_pending = v.op != .none;
        const w = v.ed.win();
        if (prefix == 'f' or prefix == 'F' or prefix == 't' or prefix == 'T') {
            const r = motion.findChar(b, p, c, prefix == 'f' or prefix == 't', prefix == 't' or prefix == 'T', n, false) orelse return null;
            return .{ .pos = r, .kind = if (prefix == 'f' or prefix == 't') .inclusive else .exclusive };
        }
        if (prefix == '`' or prefix == '\'') {
            const pos = v.markPos(c) orelse return null;
            if (prefix == '`') return .{ .pos = pos, .kind = .exclusive, .jump = true };
            return .{ .pos = text.firstNonBlank(b, text.lineOf(b, pos)), .kind = .linewise, .jump = true };
        }
        if (prefix == 'g') {
            switch (k) {
                'g' => {
                    const l = if (v.hasCount()) @min(n - 1, last) else 0;
                    return v.lineJump(l);
                },
                'e', 'E' => {
                    var q = p;
                    if (!motion.bckendWord(b, &q, n, k == 'E', false)) return null;
                    return .{ .pos = q, .kind = .inclusive };
                },
                '_' => {
                    const l = @min(line + n - 1, last);
                    var q = text.nul(b, l);
                    const s = text.start(b, l);
                    while (q > s) {
                        const pq = text.prevChar(b, q);
                        if (!text.isBlank(b.byteAt(pq))) {
                            q = pq;
                            break;
                        }
                        q = pq;
                    }
                    return .{ .pos = q, .kind = .inclusive };
                },
                '0', keys.home => return .{ .pos = text.start(b, line), .kind = .exclusive },
                'm' => return .{ .pos = text.atColumn(b, line, w.w / 2, v.ts(), false), .kind = .exclusive },
                'j', keys.down => return v.vertical(@intCast(n), true),
                'k', keys.up => return v.vertical(-@as(i64, @intCast(n)), true),
                'o' => return .{ .pos = @min(n - 1, b.len()), .kind = .exclusive, .jump = true },
                else => return null,
            }
        }
        switch (k) {
            'h', keys.left, keys.backspace, keys.ctrlKey('h') => {
                const s = text.start(b, line);
                if (k == keys.backspace or k == keys.ctrlKey('h')) {
                    // 'whichwrap' b: backspace goes to the previous line.
                    var q = p;
                    var t: u64 = 0;
                    while (t < n) : (t += 1) {
                        if (text.dec(b, &q) == -1) break;
                        if (b.byteAt(q) == '\n' and q > text.start(b, text.lineOf(b, q))) q = text.prevChar(b, q);
                    }
                    if (q == p) return if (op_pending) .{ .pos = p, .kind = .exclusive } else null;
                    return .{ .pos = q, .kind = .exclusive };
                }
                // With an operator, h that cannot move still runs it on
                // nothing (Vim beeps but keeps the operator: c enters
                // Insert mode).
                if (p <= s) return if (op_pending) .{ .pos = p, .kind = .exclusive } else null;
                var q = p;
                var t: u64 = 0;
                while (t < n and q > s) : (t += 1) q = text.prevChar(b, q);
                return .{ .pos = q, .kind = .exclusive };
            },
            'l', keys.right, ' ' => {
                const nul = text.nul(b, line);
                if (k == ' ') {
                    var q = p;
                    var t: u64 = 0;
                    while (t < n) : (t += 1) {
                        const r = text.inc(b, &q);
                        if (r == -1) break;
                        if (r == 2 and !op_pending) {
                            // Onto the next line, as 'whichwrap' s.
                            if (text.inc(b, &q) == -1) {
                                q = text.prevChar(b, q);
                                break;
                            }
                        }
                    }
                    if (q == p) return null;
                    return .{ .pos = q, .kind = .exclusive };
                }
                const limit = if (op_pending or v.isVisual()) nul else text.lastChar(b, line);
                if (p >= limit) {
                    if (op_pending) return .{ .pos = if (p < nul) nul else p, .kind = .exclusive };
                    return null;
                }
                var q = p;
                var t: u64 = 0;
                while (t < n and q < limit) : (t += 1) q = text.nextChar(b, q);
                return .{ .pos = q, .kind = .exclusive };
            },
            '0', keys.home => return .{ .pos = text.start(b, line), .kind = .exclusive },
            '^' => return .{ .pos = text.firstNonBlank(b, line), .kind = .exclusive },
            '$', keys.end => {
                const l = @min(line + n - 1, last);
                if (line + n - 1 > last) return null;
                const q = if (v.isVisual()) text.nul(b, l) else text.lastChar(b, l);
                return .{ .pos = if (op_pending) text.lastChar(b, l) else q, .kind = .inclusive, .want = std.math.maxInt(u64) };
            },
            '|' => return .{ .pos = text.atColumn(b, line, n - 1, v.ts(), false), .kind = .exclusive, .want = n - 1 },
            // With wrap on, bare j and k move by visual rows; an operator
            // keeps Vim's linewise j (dj deletes two lines).
            'j', keys.down, keys.ctrlKey('n'), keys.ctrlKey('j') => return v.vertical(@intCast(n), !op_pending),
            'k', keys.up, keys.ctrlKey('p') => return v.vertical(-@as(i64, @intCast(n)), !op_pending),
            '+', keys.enter, keys.ctrlKey('m') => {
                if (line + n > last) return null;
                return .{ .pos = text.firstNonBlank(b, line + n), .kind = .linewise };
            },
            '-' => {
                if (line < n) return null;
                return .{ .pos = text.firstNonBlank(b, line - n), .kind = .linewise };
            },
            '_' => {
                if (line + n - 1 > last) return null;
                return .{ .pos = text.firstNonBlank(b, line + n - 1), .kind = .linewise };
            },
            'G' => return v.lineJump(if (v.hasCount()) @min(n - 1, last) else last),
            'w', 'W' => {
                var q = p;
                const big = k == 'W';
                // cw on a word is ce (Vim's special case).
                if (v.op == .change and text.class(b, p, big) != 0) {
                    if (!motion.endWord(b, &q, n, big, true, false)) return null;
                    return .{ .pos = q, .kind = .inclusive };
                }
                if (!motion.fwdWord(b, &q, n, big, op_pending)) {
                    if (q == p) return null;
                }
                if (op_pending) {
                    // Do not end on a NUL past the line's text.
                    const ql = text.lineOf(b, q);
                    if (q == text.nul(b, ql) and q > text.start(b, ql) and q > p and ql == text.lineOf(b, p)) {
                        return .{ .pos = text.prevChar(b, q), .kind = .inclusive };
                    }
                }
                return .{ .pos = q, .kind = .exclusive };
            },
            'b', 'B' => {
                var q = p;
                if (!motion.bckWord(b, &q, n, k == 'B', false)) return null;
                return .{ .pos = q, .kind = .exclusive };
            },
            'e', 'E' => {
                var q = p;
                if (!motion.endWord(b, &q, n, k == 'E', false, false)) return null;
                return .{ .pos = q, .kind = .inclusive };
            },
            '}', '{' => {
                var q = p;
                var incl = false;
                if (!motion.findPar(b, &q, k == '}', n, &incl)) return null;
                return .{ .pos = q, .kind = if (incl) .inclusive else .exclusive, .jump = true, .special = true };
            },
            ')', '(' => return .{ .pos = motion.sentence(b, p, k == ')', n), .kind = .exclusive, .jump = true, .special = true },
            '%' => {
                if (v.hasCount()) {
                    if (n > 100) return null;
                    const l = (n * text.lines(b) + 99) / 100;
                    return v.lineJump(@max(l, 1) - 1);
                }
                const q = motion.matchPair(b, p) orelse {
                    // Neovim clears the operator but keeps a macro going.
                    v.reset();
                    return error.QuietFail;
                };
                return .{ .pos = q, .kind = .inclusive, .jump = true, .special = true };
            },
            ';', ',' => {
                if (!v.last_find.set) return null;
                const lf = v.last_find;
                const fwd = if (k == ';') lf.fwd else !lf.fwd;
                const q = motion.findChar(b, p, lf.c, fwd, lf.till, n, true) orelse return null;
                return .{ .pos = q, .kind = if (fwd) .inclusive else .exclusive };
            },
            'H', 'L', 'M' => {
                const top = w.top;
                const h: u64 = v.ed.textRows(w);
                const bottom = @min(top + h -| 1, last);
                const l = switch (k) {
                    'H' => @min(top + n - 1, bottom),
                    'L' => bottom -| (n - 1),
                    else => top + (bottom - top) / 2,
                };
                return .{ .pos = text.firstNonBlank(b, @max(l, top)), .kind = .linewise, .jump = true };
            },
            'n', 'N' => {
                if (v.ed.search_len == 0) return null;
                const back = v.ed.search_back != (k == 'N');
                const m = try v.searchFrom(v.ed.search[0..v.ed.search_len], p, back, n) orelse return null;
                v.ed.hl_off = false;
                return .{ .pos = m, .kind = .exclusive, .jump = true, .special = true };
            },
            '*', '#' => {
                // The keyword under or after the cursor on its line, else
                // the non-blank run there (without word edges), as Vim.
                const nul_ = text.nul(b, line);
                var q = p;
                while (q < nul_ and text.class(b, q, false) != 2) q = text.nextChar(b, q);
                var is_kw = true;
                if (q >= nul_) {
                    is_kw = false;
                    q = p;
                    while (q < nul_ and text.class(b, q, false) == 0) q = text.nextChar(b, q);
                    if (q >= nul_) return null;
                }
                const wd = motion.word(b, q, 1, false, false) orelse return null;
                var pat: std.ArrayList(u8) = .empty;
                defer pat.deinit(gpa);
                if (is_kw) try pat.appendSlice(gpa, "\\<");
                const s = try text.dupe(gpa, b, wd.from, wd.to);
                defer gpa.free(s);
                for (s) |ch| {
                    if (std.mem.indexOfScalar(u8, "\\/.*$^~[]", ch) != null) try pat.append(gpa, '\\');
                    try pat.append(gpa, ch);
                }
                if (is_kw) try pat.appendSlice(gpa, "\\>");
                v.setSearch(pat.items, k == '#');
                // * ignores 'smartcase'.
                const m = try v.searchFromOpts(pat.items, if (k == '*') wd.from else wd.from, k == '#', n, false) orelse return null;
                v.ed.hl_off = false;
                return .{ .pos = m, .kind = .exclusive, .jump = true, .special = true };
            },
            else => return null,
        }
    }

    fn lineJump(v: *Vim, l: u64) Mot {
        const b = v.buf();
        if (v.startofline) return .{ .pos = text.firstNonBlank(b, l), .kind = .linewise, .jump = true };
        return .{ .pos = text.atColumn(b, l, v.ed.win().curswant, v.ts(), false), .kind = .linewise, .jump = true, .keep_want = true };
    }

    fn vertical(v: *Vim, delta: i64, screen: bool) ?Mot {
        if (screen and v.ed.wraps(v.ed.curSlot())) return v.verticalRows(delta);
        const b = v.buf();
        const line = text.lineOf(b, v.cur());
        const last = text.lastLine(b);
        // A closed fold counts as one line, as in Vim.
        const hid = v.ed.hidden(v.ed.win().buf);
        var l: u64 = undefined;
        if (delta > 0) {
            if (line >= last) return null;
            l = if (hid.len == 0) @min(last, line + @as(u64, @intCast(delta))) else fold.forward(hid, line, @intCast(delta), last);
            if (l == line) return null;
        } else {
            const d: u64 = @intCast(-delta);
            if (line == 0) return null;
            l = if (hid.len == 0) line -| d else fold.back(hid, line, d);
        }
        const past = v.isVisual() and v.ed.win().curswant == std.math.maxInt(u64);
        return .{ .pos = text.atColumn(b, l, v.ed.win().curswant, v.ts(), past), .kind = .linewise, .keep_want = true };
    }

    /// j and k on visual rows when wrap is on (evil-respect-visual-line-mode
    /// in a common Doom config): the column on the row is kept across
    /// a run of them, as curswant is across lines.
    fn verticalRows(v: *Vim, delta: i64) ?Mot {
        const b = v.buf();
        const w = v.ed.win();
        var r = wrap.Rows.init(gpa, b, w.w -| v.ed.gutter(v.ed.curSlot()), v.ts());
        defer r.deinit();
        r.hidden = v.ed.hidden(w.buf);
        // Rows as drawn: Org links concealed off the cursor's line.
        if (v.ed.curSlot().lang == .org) {
            r.conceal = org.concealLinks;
            r.reveal = text.lineOf(b, v.cur());
        }
        const p = v.cur();
        r.at(p) catch return null;
        const want = if (w.curswant == std.math.maxInt(u64)) w.curswant else if (w.vwant_at == p) w.vwant else r.colOf(p);
        var moved: u64 = 0;
        const n: u64 = @abs(delta);
        while (moved < n) : (moved += 1) {
            const ok = (if (delta > 0) r.next() else r.prev()) catch false;
            if (!ok) break;
        }
        if (moved == 0) return null;
        const q = r.atCol(want, v.isVisual() and want == std.math.maxInt(u64));
        w.vwant = want;
        w.vwant_at = q;
        return .{ .pos = q, .kind = .exclusive, .keep_want = true };
    }

    fn markPos(v: *Vim, c: u21) ?u64 {
        const b = v.buf();
        if (c >= 'a' and c <= 'z') {
            const m = b.marks[c - 'a'];
            if (!m.set) return null;
            return @min(m.pos, b.len());
        }
        if (c == '\'' or c == '`') {
            const w = v.ed.win();
            if (w.jump_n == 0) return null;
            const j = w.jumps[w.jump_n - 1];
            if (j.buf.int() != w.buf.int()) return null;
            return @min(j.pos, b.len());
        }
        if (c == '<' or c == '>') {
            if (!v.last_vis.set) return null;
            const a = @min(v.last_vis.anchor, v.last_vis.cursor);
            const z = @max(v.last_vis.anchor, v.last_vis.cursor);
            return @min(if (c == '<') a else z, b.len());
        }
        if (c == '.' or c == '^') return if (v.last_ins_pos) |x| @min(x, b.len()) else null;
        return null;
    }

    pub fn pushJump(v: *Vim) void {
        const w = v.ed.win();
        if (w.jump_n == w.jumps.len) {
            std.mem.copyForwards(ed_mod.Jump, w.jumps[0 .. w.jumps.len - 1], w.jumps[1..]);
            w.jump_n -= 1;
        }
        w.jumps[w.jump_n] = .{ .buf = w.buf, .pos = v.cur() };
        w.jump_n += 1;
        w.jump_at = w.jump_n;
    }

    fn jumpHistory(v: *Vim, delta: i64) !void {
        const w = v.ed.win();
        if (w.jump_n == 0) return;
        if (w.jump_at == w.jump_n and delta < 0) {
            v.pushJump();
            w.jump_at = w.jump_n - 1;
        }
        const at = @as(i64, w.jump_at) + delta;
        if (at < 0 or at >= w.jump_n) return;
        w.jump_at = @intCast(at);
        const j = w.jumps[w.jump_at];
        if (v.ed.buffer(j.buf) == null) return;
        if (j.buf.int() != w.buf.int()) v.ed.show(j.buf);
        v.setCur(j.pos);
    }

    fn doMotion(v: *Vim, k: Key, prefix: Key, c: u21) !void {
        const got = v.motionFor(k, prefix, c) catch |e| switch (e) {
            error.QuietFail => return,
            else => return e,
        };
        const m = got orelse {
            if (v.op == .none) v.fail() else v.fail();
            return;
        };
        return v.moveTo(m);
    }

    /// A motion's end: the operator's range, else the cursor's new place.
    fn moveTo(v: *Vim, m: Mot) !void {
        if (v.op != .none) return v.applyOperator(m);
        if (m.jump) v.pushJump();
        v.setCur(m.pos);
        const w = v.ed.win();
        if (m.want) |want| w.curswant = want else if (!m.keep_want) v.wantFromCursor();
        if (!v.isVisual()) v.clamp();
        v.count = 0;
        v.reg = null;
    }

    // Operators.

    fn operatorKey(v: *Vim, k: Key) !void {
        if (k == v.op_key) return v.lineOperator();
        switch (k) {
            'i' => {
                v.pending = .obj_i;
                return;
            },
            'a' => {
                v.pending = .obj_a;
                return;
            },
            'g' => {
                v.pending = .g;
                return;
            },
            'f', 'F', 't', 'T' => {
                v.pending = .find;
                v.pend_key = k;
                return;
            },
            '`' => {
                v.pending = .mark_jump_exact;
                return;
            },
            '\'' => {
                v.pending = .mark_jump_line;
                return;
            },
            '/', '?' => return v.openCmdline(@intCast(k)),
            's', 'S' => return v.startJump(k == 'S'),
            'v', 'V' => return v.fail(),
            else => return v.doMotion(k, k, 0),
        }
    }

    /// dd, cc, yy, >>, g~~ and the like: count lines from the cursor.
    fn lineOperator(v: *Vim) !void {
        const b = v.buf();
        const n = v.total();
        line_op_count = n;
        const line = text.lineOf(b, v.cur());
        const last = text.lastLine(b);
        if (line + n - 1 > last) {
            // Vim fails dd with a count past the end, except for the
            // last line itself.
            if (line + n - 1 > last and n > 1 and line + n - 2 >= last + 0 and false) return v.fail();
        }
        const l2 = @min(line + n - 1, last);
        if (line + n - 1 > last and v.op != .yank and n > 1 and line == last) {}
        return v.runOperator(.{ .kind = .line, .from = text.start(b, line), .to = text.nul(b, l2), .l1 = line, .l2 = l2 }, v.cur(), false);
    }

    fn applyOperator(v: *Vim, m: Mot) !void {
        const b = v.buf();
        const p = v.cur();
        var a = @min(p, m.pos);
        var z = @max(p, m.pos);
        const la = text.lineOf(b, a);
        var lz = text.lineOf(b, z);
        if (m.kind == .linewise) {
            return v.runOperator(.{ .kind = .line, .from = text.start(b, la), .to = text.nul(b, lz), .l1 = la, .l2 = lz }, a, m.special);
        }
        var inclusive = m.kind == .inclusive;
        // :h exclusive: an exclusive motion ending in column 0 of a later
        // line ends at the end of the line before, inclusive, or becomes
        // linewise when it started in the indent.
        if (!inclusive and lz > la and z == text.start(b, lz)) {
            lz -= 1;
            const in_indent = a <= text.firstNonBlank(b, la);
            if (in_indent) {
                return v.runOperator(.{ .kind = .line, .from = text.start(b, la), .to = text.nul(b, lz), .l1 = la, .l2 = lz }, a, m.special);
            }
            z = text.nul(b, lz);
            if (z > text.start(b, lz)) {
                z = text.prevChar(b, z);
                inclusive = true;
            }
        }
        var to = z;
        if (inclusive and z < b.len() and b.byteAt(z) != '\n') to = text.nextChar(b, z);
        if (inclusive and z < b.len() and b.byteAt(z) == '\n' and false) to = z + 1;
        if (to < a) a = to;
        // A charwise delete over several lines whose ends are blank
        // becomes linewise (ops.c, op_delete).
        if (v.op == .delete and lz > la) {
            var q = to;
            const n2 = text.nul(b, lz);
            while (q < n2 and text.isBlank(b.byteAt(q))) q += 1;
            if (q >= n2 and a <= text.firstNonBlank(b, la)) {
                return v.runOperator(.{ .kind = .line, .from = text.start(b, la), .to = text.nul(b, lz), .l1 = la, .l2 = lz }, a, true);
            }
        }
        return v.runOperator(.{ .kind = .char, .from = a, .to = to, .l1 = la, .l2 = lz }, a, m.special or lz > la);
    }

    fn textObject(v: *Vim, k: Key, around: bool) !void {
        const b = v.buf();
        const p = v.cur();
        const n = v.total();
        const obj: ?motion.Obj = switch (k) {
            'w' => motion.word(b, p, n, around, false),
            'W' => motion.word(b, p, n, around, true),
            '(', ')', 'b' => motion.block(b, p, '(', ')', n, around),
            '{', '}', 'B' => motion.block(b, p, '{', '}', n, around),
            '[', ']' => motion.block(b, p, '[', ']', n, around),
            '<', '>' => motion.block(b, p, '<', '>', n, around),
            '"', '\'', '`' => motion.quote(b, p, @intCast(k), around),
            'p' => motion.paragraph(b, p, n, around),
            else => null,
        };
        const o = obj orelse return v.fail();
        if (v.isVisual()) {
            v.reset();
            if (o.linewise and k == 'p') {
                if (v.mode != .visual_line) v.mode = .visual_line;
                v.vis_anchor = text.start(b, o.from);
                v.setCur(text.start(b, o.to));
                return;
            }
            v.vis_anchor = o.from;
            v.setCur(if (o.to > o.from) text.prevChar(b, o.to) else o.from);
            return;
        }
        if (o.linewise) {
            if (k == 'p') return v.runOperator(.{ .kind = .line, .from = text.start(b, o.from), .to = text.nul(b, o.to), .l1 = o.from, .l2 = o.to }, text.start(b, o.from), false);
            const l1 = text.lineOf(b, o.from);
            const l2 = text.lineOf(b, o.to) - 1;
            if (l2 < l1) return v.fail();
            return v.runOperator(.{ .kind = .line, .from = text.start(b, l1), .to = text.nul(b, l2), .l1 = l1, .l2 = l2 }, o.from, false);
        }
        if (o.to <= o.from and v.op != .change) return v.fail();
        return v.runOperator(.{ .kind = .char, .from = o.from, .to = o.to, .l1 = text.lineOf(b, o.from), .l2 = text.lineOf(b, o.to) }, o.from, false);
    }

    fn regText(v: *Vim, r: Region, out: *std.ArrayList(u8)) !void {
        const b = v.buf();
        out.clearRetainingCapacity();
        switch (r.kind) {
            .char => {
                try out.resize(gpa, @intCast(r.to - r.from));
                _ = b.read(r.from, out.items);
            },
            .line => {
                const s = text.start(b, r.l1);
                const e = text.nul(b, r.l2);
                try out.resize(gpa, @intCast(e - s));
                _ = b.read(s, out.items);
                try out.append(gpa, '\n');
            },
            .block => {
                var l = r.l1;
                while (l <= r.l2) : (l += 1) {
                    const a = text.atColumn(b, l, r.c1, v.ts(), true);
                    const z = if (r.c2 == std.math.maxInt(u64)) text.nul(b, l) else blockEnd(b, l, r.c2, v.ts());
                    if (z > a) {
                        const s = try text.dupe(gpa, b, a, z);
                        defer gpa.free(s);
                        try out.appendSlice(gpa, s);
                    }
                    if (l < r.l2) try out.append(gpa, '\n');
                }
            },
        }
    }

    /// Stores text an operator took: the named register, else "0 for a
    /// yank, "1 (shifting the others) for a delete of lines or over a
    /// special motion, "- for a small delete. The unnamed register
    /// always holds the last.
    fn store(v: *Vim, kind: ed_mod.RegKind, s: []const u8, width: u64, is_delete: bool, special: bool) !void {
        const r = v.reg orelse '"';
        if (r == '_') return;
        const ed = v.ed;
        if (r != '"') {
            const i = Editor.regIndex(r) orelse return;
            try ed.setReg(i, kind, s, width, r >= 'A' and r <= 'Z');
            const ri = ed.reg(i);
            try ed.setReg(0, ri.kind, ri.text, ri.width, false);
            if (r == '+' or r == '*') clipboardCopy(kind, s);
            return;
        }
        try ed.setReg(0, kind, s, width, false);
        if (!is_delete) {
            try ed.setReg(1, kind, s, width, false);
        } else if (kind == .line or special or std.mem.indexOfScalar(u8, s, '\n') != null) {
            // Shift "1.."8 to "2.."9.
            const last = &ed.regs[10];
            if (last.text.len > 0) gpa.free(last.text);
            var i: usize = 10;
            while (i > 2) : (i -= 1) ed.regs[i] = ed.regs[i - 1];
            ed.regs[2] = .{};
            try ed.setReg(2, kind, s, width, false);
        } else {
            try ed.setReg(Editor.regIndex('-').?, kind, s, width, false);
        }
        if (ed.opts.clipboard) clipboardCopy(kind, s);
    }

    /// Deletes the region's text; for lines, keeps Vim's line model (the
    /// last line's newline stays the text's final newline).
    fn deleteRegion(v: *Vim, r: Region) !void {
        const b = v.buf();
        switch (r.kind) {
            .char => try v.del(r.from, r.to - r.from),
            .line => {
                const last = text.lastLine(b);
                if (r.l2 < last) {
                    const s = text.start(b, r.l1);
                    try v.del(s, text.start(b, r.l2 + 1) - s);
                } else if (r.l1 > 0) {
                    const s = text.nul(b, r.l1 - 1);
                    try v.del(s, text.nul(b, r.l2) - s);
                } else {
                    // Every line: the buffer becomes one empty line.
                    try v.del(0, b.len());
                }
            },
            .block => {
                var l = r.l2 + 1;
                while (l > r.l1) {
                    l -= 1;
                    const a = text.atColumn(b, l, r.c1, v.ts(), true);
                    const z = if (r.c2 == std.math.maxInt(u64)) text.nul(b, l) else blockEnd(b, l, r.c2, v.ts());
                    if (z > a) try v.del(a, z - a);
                }
            },
        }
    }

    fn runOperator(v: *Vim, r: Region, start_pos: u64, special: bool) !void {
        try v.runOperatorInner(r, start_pos, special);
        if (v.mode == .normal) v.wantFromCursor();
    }

    fn runOperatorInner(v: *Vim, r: Region, start_pos: u64, special: bool) !void {
        const b = v.buf();
        const op = v.op;
        v.dot_count = if (v.hasCount()) v.total() else 0;
        v.dot_reg = v.reg;
        var t: std.ArrayList(u8) = .empty;
        defer t.deinit(gpa);
        switch (op) {
            .yank => {
                try v.regText(r, &t);
                try v.store(kindOf(r), t.items, r.c2 -| r.c1, false, special);
                if (r.kind == .block) {
                    v.setCur(text.atColumn(b, r.l1, r.c1, v.ts(), false));
                } else {
                    v.setCur(if (r.kind == .line) start_pos else r.from);
                }
                v.reset();
                return;
            },
            .delete => {
                try v.regText(r, &t);
                try v.store(kindOf(r), t.items, r.c2 -| r.c1, true, special);
                try v.deleteRegion(r);
                if (r.kind == .line) {
                    const l = @min(r.l1, text.lastLine(b));
                    v.setCur(text.firstNonBlank(b, l));
                } else if (r.kind == .block) {
                    v.setCur(text.atColumn(b, r.l1, r.c1, v.ts(), false));
                } else {
                    v.setCur(r.from);
                }
                v.reset();
                try v.changed();
                return;
            },
            .change => {
                try v.regText(r, &t);
                try v.store(kindOf(r), t.items, r.c2 -| r.c1, true, special);
                const n = v.total();
                _ = n;
                v.reset();
                switch (r.kind) {
                    .line => {
                        // Keep the first line's indent (autoindent).
                        const ind_len = text.indentLen(b, r.l1);
                        const ind = try text.dupe(gpa, b, text.start(b, r.l1), text.start(b, r.l1) + ind_len);
                        defer gpa.free(ind);
                        const s = text.start(b, r.l1);
                        try v.del(s, text.nul(b, r.l2) - s);
                        if (v.ed.opts.autoindent) try v.ins(s, ind);
                        v.setCur(s + (if (v.ed.opts.autoindent) ind.len else 0));
                        try v.beginInsert(.change, 1);
                        if (ind.len > 0) v.ai_line = text.lineOf(b, s);
                    },
                    .char => {
                        try v.del(r.from, r.to - r.from);
                        v.setCur(r.from);
                        try v.beginInsert(.change, 1);
                    },
                    .block => {
                        try v.deleteRegion(r);
                        v.setCur(text.atColumn(b, r.l1, r.c1, v.ts(), true));
                        v.ins_block = .{ .l1 = r.l1, .l2 = r.l2, .col = r.c1, .left = r.c1 };
                        try v.beginInsert(.block_insert, 1);
                    },
                }
                try v.changed();
                return;
            },
            .shift_right, .shift_left => {
                const n = if (v.isVisualOp()) v.total() else 1;
                try v.shiftLines(r.l1, r.l2, op == .shift_right, n);
                v.setCur(text.firstNonBlank(b, r.l1));
                v.reset();
                try v.changed();
                return;
            },
            .tilde, .lower, .upper => {
                const keep = v.cur();
                try v.caseRegion(r, op);
                // Where Neovim leaves the cursor: Visual lines at the first
                // column; g~~ with no count no further right than the first
                // non-blank, with a count where it was; other line motions
                // at the motion's start.
                if (r.kind == .line) {
                    if (v.visual_op) {
                        v.setCur(text.start(b, r.l1));
                    } else if (line_op_count == 1) {
                        v.setCur(@min(keep, text.firstNonBlank(b, r.l1)));
                    } else if (line_op_count > 1) {
                        v.setCur(keep);
                    } else v.setCur(start_pos);
                } else v.setCur(r.from);
                line_op_count = 0;
                v.reset();
                try v.changed();
                return;
            },
            .comment => {
                try v.commentLines(r.l1, r.l2);
                v.setCur(text.firstNonBlank(b, r.l1));
                v.reset();
                try v.changed();
                return;
            },
            .indent => {
                if (v.indent_fn) |f| try f(v, r.l1, r.l2);
                v.setCur(text.firstNonBlank(b, r.l1));
                v.reset();
                try v.changed();
                return;
            },
            .format => {
                try v.formatLines(r.l1, r.l2);
                v.reset();
                try v.changed();
                return;
            },
            .none => unreachable,
        }
    }

    fn isVisualOp(v: *Vim) bool {
        return v.visual_op;
    }

    fn kindOf(r: Region) ed_mod.RegKind {
        return switch (r.kind) {
            .char => .char,
            .line => .line,
            .block => .block,
        };
    }

    fn shiftLines(v: *Vim, l1: u64, l2: u64, right: bool, times: u64) !void {
        const b = v.buf();
        const sw = v.ed.opts.shiftwidth;
        var l = l1;
        while (l <= l2) : (l += 1) {
            if (text.empty(b, l)) continue;
            const cur_w = text.indentWidth(b, l, v.ts());
            const new_w = if (right) (cur_w / sw + times) * sw else if (cur_w == 0) 0 else ((cur_w + sw - 1) / sw -| times) * sw;
            try v.setIndent(l, new_w);
        }
    }

    pub fn setIndent(v: *Vim, l: u64, width: u64) !void {
        const b = v.buf();
        const s = text.start(b, l);
        const old = text.indentLen(b, l);
        var ind: std.ArrayList(u8) = .empty;
        defer ind.deinit(gpa);
        if (v.ed.opts.expandtab) {
            try ind.appendNTimes(gpa, ' ', @intCast(width));
        } else {
            try ind.appendNTimes(gpa, '\t', @intCast(width / v.ts()));
            try ind.appendNTimes(gpa, ' ', @intCast(width % v.ts()));
        }
        const cur_ind = try text.dupe(gpa, b, s, s + old);
        defer gpa.free(cur_ind);
        if (std.mem.eql(u8, cur_ind, ind.items)) return;
        try v.del(s, old);
        try v.ins(s, ind.items);
    }

    fn caseRegion(v: *Vim, r: Region, op: Op) !void {
        const b = v.buf();
        var t: std.ArrayList(u8) = .empty;
        defer t.deinit(gpa);
        const a = if (r.kind == .line) text.start(b, r.l1) else r.from;
        const z = if (r.kind == .line) text.nul(b, r.l2) else r.to;
        if (r.kind == .block) {
            var l = r.l1;
            while (l <= r.l2) : (l += 1) {
                const x = text.atColumn(b, l, r.c1, v.ts(), true);
                const y = if (r.c2 == std.math.maxInt(u64)) text.nul(b, l) else blockEnd(b, l, r.c2, v.ts());
                if (y > x) try v.caseSpan(x, y, op);
            }
            return;
        }
        try v.caseSpan(a, z, op);
    }

    fn caseSpan(v: *Vim, a: u64, z: u64, op: Op) !void {
        const b = v.buf();
        const s = try text.dupe(gpa, b, a, z);
        defer gpa.free(s);
        var out: std.ArrayList(u8) = .empty;
        defer out.deinit(gpa);
        var i: usize = 0;
        while (i < s.len) {
            const d = text.decodeAt(s, i);
            const cs = s[i .. i + d.len];
            i += d.len;
            if (d.len == 1 and cs[0] >= 0x80) {
                try out.appendSlice(gpa, cs);
                continue;
            }
            const cp = d.cp;
            const m = switch (op) {
                .lower => caseMap(cp, false),
                .upper => caseMap(cp, true),
                else => if (caseMap(cp, true) != cp) caseMap(cp, true) else caseMap(cp, false),
            };
            var eb: [4]u8 = undefined;
            const n = std.unicode.utf8Encode(m, &eb) catch 0;
            try out.appendSlice(gpa, eb[0..n]);
        }
        if (std.mem.eql(u8, s, out.items)) return;
        try v.del(a, z - a);
        try v.ins(a, out.items);
    }

    fn tildeChars(v: *Vim, n: u64) !void {
        const b = v.buf();
        const line = text.lineOf(b, v.cur());
        if (text.empty(b, line)) return v.fail();
        var z = v.cur();
        const nul = text.nul(b, line);
        var t: u64 = 0;
        while (t < n and z < nul) : (t += 1) z = text.nextChar(b, z);
        const a = v.cur();
        try v.caseSpan(a, z, .tilde);
        v.setCur(if (z >= text.nul(b, line)) text.lastChar(b, line) else z);
        v.wantFromCursor();
    }

    fn commentLines(v: *Vim, l1: u64, l2: u64) !void {
        const b = v.buf();
        const cs = commentString(v.ed.curSlot().lang);
        var all = true;
        var min_ind: u64 = std.math.maxInt(u64);
        var l = l1;
        while (l <= l2) : (l += 1) {
            if (text.empty(b, l) or text.firstNonBlank(b, l) == text.nul(b, l)) continue;
            min_ind = @min(min_ind, text.indentLen(b, l));
            const p = text.firstNonBlank(b, l);
            var buf2: [8]u8 = undefined;
            const got = b.read(p, buf2[0..@min(cs.len - 1, buf2.len)]);
            if (!std.mem.eql(u8, got, cs[0 .. cs.len - 1])) all = false;
        }
        if (min_ind == std.math.maxInt(u64)) return;
        l = l1;
        while (l <= l2) : (l += 1) {
            if (text.firstNonBlank(b, l) == text.nul(b, l)) continue;
            if (all) {
                const p = text.firstNonBlank(b, l);
                var n: u64 = cs.len - 1;
                if (p + n < text.nul(b, l) and b.byteAt(p + n) == ' ') n += 1;
                try v.del(p, n);
            } else {
                try v.ins(text.start(b, l) + min_ind, cs);
            }
        }
    }

    fn formatLines(v: *Vim, l1: u64, l2: u64) !void {
        // gq: join the lines and wrap at 'textwidth', keeping the first
        // line's indent.
        const b = v.buf();
        const s = text.start(b, l1);
        const e = text.nul(b, l2);
        const old = try text.dupe(gpa, b, s, e);
        defer gpa.free(old);
        const ind = text.indentLen(b, l1);
        var out: std.ArrayList(u8) = .empty;
        defer out.deinit(gpa);
        var col: u64 = 0;
        var it = std.mem.tokenizeAny(u8, old, " \t\n");
        while (it.next()) |word_| {
            if (col > 0 and col + 1 + word_.len > v.textwidth) {
                try out.append(gpa, '\n');
                col = 0;
            }
            if (col == 0) {
                try out.appendSlice(gpa, old[0..ind]);
                col = ind;
            } else {
                try out.append(gpa, ' ');
                col += 1;
            }
            try out.appendSlice(gpa, word_);
            col += word_.len;
        }
        try v.del(s, e - s);
        try v.ins(s, out.items);
        v.setCur(text.firstNonBlank(b, text.lineOf(b, s + out.items.len)));
    }

    // Put, join, replace, increment.

    /// Puts a register: the clipboard first when it is the register's
    /// source ("+ and "*, or the unnamed one with 'clipboard').
    fn put(v: *Vim, before: bool, gp: bool, count: u64) !void {
        const ri = Editor.regIndex(v.reg orelse '"') orelse return v.fail();
        v.syncClipboard(ri);
        return v.putReg(ri, before, gp, count);
    }

    /// Brings the clipboard into register i when it is i's source. A
    /// bracketed paste's bytes (paste_text) stand in for wl-paste.
    pub fn syncClipboard(v: *Vim, i: usize) void {
        const plus = Editor.regIndex('+').?;
        const star = Editor.regIndex('*').?;
        if (v.paste_text) |s| return adoptClipboard(v.ed, i, s);
        if (!(i == plus or i == star or (i == 0 and v.ed.opts.clipboard))) return;
        clipboardPaste(v.ed, i);
    }

    fn putReg(v: *Vim, ri: usize, before: bool, gp: bool, count: u64) !void {
        const b = v.buf();
        const r = v.ed.reg(ri);
        if (r.text.len == 0) return v.fail();
        const reg_text = try gpa.dupe(u8, r.text);
        defer gpa.free(reg_text);
        const kind = r.kind;
        const p = v.cur();
        const line = text.lineOf(b, p);
        switch (kind) {
            .char => {
                // At the line's end (a visual p that took its last word), after
                // is where the cursor is, not past the newline.
                const at = if (before or text.empty(b, line) or p >= text.nul(b, line)) p else text.nextChar(b, p);
                var all: std.ArrayList(u8) = .empty;
                defer all.deinit(gpa);
                var t: u64 = 0;
                while (t < count) : (t += 1) try all.appendSlice(gpa, reg_text);
                try v.ins(at, all.items);
                const end = at + all.items.len;
                if (gp) {
                    v.setCur(end);
                } else if (std.mem.indexOfScalar(u8, reg_text, '\n') != null) {
                    v.setCur(at);
                } else {
                    v.setCur(text.prevChar(b, end));
                }
            },
            .line => {
                var all: std.ArrayList(u8) = .empty;
                defer all.deinit(gpa);
                var t: u64 = 0;
                while (t < count) : (t += 1) {
                    try all.appendSlice(gpa, reg_text);
                    if (reg_text[reg_text.len - 1] != '\n') try all.append(gpa, '\n');
                }
                var first_line: u64 = undefined;
                if (before) {
                    try v.ins(text.start(b, line), all.items);
                    first_line = line;
                } else if (line < text.lastLine(b)) {
                    try v.ins(text.start(b, line + 1), all.items);
                    first_line = line + 1;
                } else {
                    const len = b.len();
                    if (len > 0 and b.byteAt(len - 1) == '\n') {
                        try v.ins(len, all.items);
                    } else {
                        try v.ins(len, "\n");
                        try v.ins(len + 1, all.items[0 .. all.items.len - 1]);
                    }
                    first_line = line + 1;
                }
                const nlines = std.mem.count(u8, all.items, "\n");
                if (gp) {
                    v.setCur(text.start(b, @min(first_line + nlines, text.lastLine(b))));
                } else {
                    v.setCur(text.firstNonBlank(b, first_line));
                }
            },
            .block => {
                var it = std.mem.splitScalar(u8, reg_text, '\n');
                var col = text.column(b, p, v.ts());
                if (!before and !text.empty(b, line)) col += text.cells(text.charAt(b, p).cp, col, v.ts());
                var l = line;
                while (it.next()) |piece_| {
                    if (l > text.lastLine(b)) try v.ins(b.len(), "\n");
                    var pad = text.atColumn(b, l, col, v.ts(), true);
                    const have = text.column(b, pad, v.ts());
                    if (have < col) {
                        var sp: std.ArrayList(u8) = .empty;
                        defer sp.deinit(gpa);
                        try sp.appendNTimes(gpa, ' ', @intCast(col - have));
                        try v.ins(pad, sp.items);
                        pad += col - have;
                    }
                    var t: u64 = 0;
                    while (t < count) : (t += 1) try v.ins(pad, piece_);
                    l += 1;
                }
                v.setCur(text.atColumn(b, line, col, v.ts(), false));
            },
        }
        v.wantFromCursor();
    }

    fn join(v: *Vim, n: u64, spaces: bool) !void {
        const b = v.buf();
        const line = text.lineOf(b, v.cur());
        if (line + 1 > text.lastLine(b)) return v.fail();
        const count = @min(n - 1, text.lastLine(b) - line);
        var t: u64 = 0;
        var at: u64 = v.cur();
        while (t < count) : (t += 1) {
            const nul = text.nul(b, line);
            const next_start = nul + 1;
            var q = next_start;
            if (spaces) {
                while (q < b.len() and text.isBlank(b.byteAt(q))) q += 1;
            }
            try v.del(nul, q - nul);
            at = nul;
            if (spaces) {
                const s = text.start(b, line);
                const next_c = b.byteAt(nul);
                const next_empty = nul >= b.len() or next_c == '\n';
                const prev_blank = nul > s and text.isBlank(b.byteAt(nul - 1));
                if (!next_empty and next_c != ')' and nul > s and !prev_blank) {
                    try v.ins(nul, " ");
                } else if (nul > s and !next_empty and !prev_blank and next_c == ')') {} else if (nul > s) {
                    at = nul -| 1;
                    if (next_empty) at = text.prevChar(b, nul);
                    if (prev_blank and !next_empty) at = nul;
                }
            }
        }
        v.setCur(at);
        v.wantFromCursor();
    }

    fn replaceChars(v: *Vim, k: Key) !void {
        if (v.isVisual()) return v.replaceSelection(k);
        const b = v.buf();
        const n = v.total();
        const p = v.cur();
        const line = text.lineOf(b, p);
        const nul = text.nul(b, line);
        var z = p;
        var t: u64 = 0;
        while (t < n) : (t += 1) {
            if (z >= nul) return v.fail();
            z = text.nextChar(b, z);
        }
        v.dot_count = if (v.hasCount()) n else 0;
        v.reset();
        if (k == keys.enter) {
            try v.del(p, z - p);
            try v.ins(p, "\n");
            v.setCur(p + 1);
            try v.changed();
            return;
        }
        var tb: [4]u8 = undefined;
        const ch = keyChar(k, &tb) orelse return;
        var out: std.ArrayList(u8) = .empty;
        defer out.deinit(gpa);
        t = 0;
        while (t < n) : (t += 1) try out.appendSlice(gpa, ch);
        try v.del(p, z - p);
        try v.ins(p, out.items);
        v.setCur(p + out.items.len - ch.len);
        try v.changed();
    }

    /// r in Visual mode: every character of the selection becomes k.
    fn replaceSelection(v: *Vim, k: Key) !void {
        const b = v.buf();
        var r = v.selection();
        v.exitVisual();
        v.reset();
        var tb: [4]u8 = undefined;
        const ch = keyChar(k, &tb) orelse return;
        var l = r.l2 + 1;
        while (l > r.l1) {
            l -= 1;
            var a: u64 = undefined;
            var z: u64 = undefined;
            switch (r.kind) {
                .line => {
                    a = text.start(b, l);
                    z = text.nul(b, l);
                },
                .block => {
                    a = text.atColumn(b, l, r.c1, v.ts(), true);
                    z = if (r.c2 == std.math.maxInt(u64)) text.nul(b, l) else blockEnd(b, l, r.c2, v.ts());
                },
                .char => {
                    a = if (l == r.l1) r.from else text.start(b, l);
                    z = if (l == r.l2) @min(r.to, text.nul(b, l)) else text.nul(b, l);
                },
            }
            if (z <= a) continue;
            const n = countChars(b, a, z);
            var out: std.ArrayList(u8) = .empty;
            defer out.deinit(gpa);
            var t: u64 = 0;
            while (t < n) : (t += 1) try out.appendSlice(gpa, ch);
            try v.del(a, z - a);
            try v.ins(a, out.items);
        }
        r = r;
        v.setCur(switch (r.kind) {
            .block => text.atColumn(b, r.l1, r.c1, v.ts(), false),
            .line => text.start(b, r.l1),
            .char => r.from,
        });
        try v.changed();
    }

    fn increment(v: *Vim, delta: i64) !void {
        const b = v.buf();
        const line = text.lineOf(b, v.cur());
        const s = text.start(b, line);
        const nul = text.nul(b, line);
        var p = v.cur();
        // Back to the start of a number under the cursor.
        while (p > s and std.ascii.isDigit(b.byteAt(p - 1)) and std.ascii.isDigit(b.byteAt(p))) p -= 1;
        while (p < nul and !std.ascii.isDigit(b.byteAt(p))) p += 1;
        if (p >= nul) return v.fail();
        var e = p;
        while (e < nul and std.ascii.isDigit(b.byteAt(e))) e += 1;
        const neg = p > s and b.byteAt(p - 1) == '-';
        const start_ = if (neg) p - 1 else p;
        const digits = try text.dupe(gpa, b, p, e);
        defer gpa.free(digits);
        var val = std.fmt.parseInt(i64, digits, 10) catch return v.fail();
        if (neg) val = -val;
        val +%= delta;
        var nb: [24]u8 = undefined;
        const s2 = std.fmt.bufPrint(&nb, "{d}", .{val}) catch return;
        try v.del(start_, e - start_);
        try v.ins(start_, s2);
        v.setCur(start_ + s2.len - 1);
    }

    fn undoRedo(v: *Vim, undo: bool) !bool {
        const b = v.buf();
        const step = (if (undo) try b.undo() else try b.redo()) orelse {
            v.ed.message("{s}", .{if (undo) "Already at oldest change" else "Already at newest change"});
            return false;
        };
        var line = text.lineOf(b, @min(step.at, b.len()));
        if (step.line + 1 == line and line > 0) line -= 1;
        if (step.line == line) {
            v.setCur(text.start(b, line) + @min(step.col, text.lineLen(b, line)));
        } else {
            v.setCur(text.firstNonBlank(b, line));
        }
        v.clamp();
        v.wantFromCursor();
        return true;
    }

    fn scroll(v: *Vim, k: Key, n: u64, has_count: bool) void {
        const w = v.ed.win();
        const b = v.buf();
        const h: u64 = v.ed.textRows(w);
        const last = text.lastLine(b);
        var line = text.lineOf(b, v.cur());
        const half = if (has_count) n else @max(h / 2, 1);
        if (k == keys.ctrlKey('d')) {
            if (line >= last) return v.fail();
            w.top = @min(w.top + half, last);
            line = @min(line + half, last);
        } else if (k == keys.ctrlKey('u')) {
            if (line == 0) return v.fail();
            w.top -|= half;
            line -|= half;
        } else if (k == keys.ctrlKey('f') or k == keys.page_down) {
            w.top = @min(w.top + n * (h -| 2), last);
            line = @max(line, w.top);
        } else if (k == keys.ctrlKey('b') or k == keys.page_up) {
            w.top -|= n * (h -| 2);
            line = @min(line, w.top + h -| 1);
        } else if (k == keys.ctrlKey('e')) {
            w.top = @min(w.top + n, last);
            line = @max(line, w.top);
        } else if (k == keys.ctrlKey('y')) {
            w.top -|= n;
            line = @min(line, w.top + h -| 1);
        }
        w.top_skip = 0;
        v.setCur(text.firstNonBlank(b, line));
    }

    // Visual mode.

    fn enterVisual(v: *Vim, m: Mode) !void {
        const n = v.count;
        v.reset();
        if (v.mode == m) return v.exitVisual();
        if (!v.isVisual()) v.vis_anchor = v.cur();
        v.mode = m;
        if (n > 1 and m == .visual) {
            var t: u64 = 1;
            const b = v.buf();
            const nul = text.nul(b, text.lineOf(b, v.cur()));
            var q = v.cur();
            while (t < n and text.nextChar(b, q) < nul) : (t += 1) q = text.nextChar(b, q);
            v.setCur(q);
        }
    }

    pub fn exitVisual(v: *Vim) void {
        v.last_vis = .{ .mode = v.mode, .anchor = v.vis_anchor, .cursor = v.cur(), .set = true };
        v.mode = .normal;
        v.clamp();
    }

    /// The selection as a region.
    pub fn selection(v: *Vim) Region {
        const b = v.buf();
        const a = @min(v.vis_anchor, v.cur());
        const z = @max(v.vis_anchor, v.cur());
        const la = text.lineOf(b, a);
        const lz = text.lineOf(b, z);
        switch (v.mode) {
            .visual_line => return .{ .kind = .line, .from = text.start(b, la), .to = text.nul(b, lz), .l1 = la, .l2 = lz },
            .visual_block => {
                const ca = text.column(b, v.vis_anchor, v.ts());
                const cb = text.column(b, v.cur(), v.ts());
                const l1 = @min(text.lineOf(b, v.vis_anchor), text.lineOf(b, v.cur()));
                const l2 = @max(text.lineOf(b, v.vis_anchor), text.lineOf(b, v.cur()));
                const hi = @max(ca, cb);
                const hi_pos = if (cb >= ca) v.cur() else v.vis_anchor;
                const w_hi = if (hi_pos < b.len() and b.byteAt(hi_pos) != '\n') text.cells(text.charAt(b, hi_pos).cp, hi, v.ts()) else 1;
                const c2 = if (v.ed.win().curswant == std.math.maxInt(u64)) std.math.maxInt(u64) else hi + w_hi;
                return .{ .kind = .block, .from = a, .to = z, .l1 = l1, .l2 = l2, .c1 = @min(ca, cb), .c2 = c2 };
            },
            else => {
                var to = z;
                if (z < b.len()) to = if (b.byteAt(z) == '\n') z + 1 else text.nextChar(b, z);
                return .{ .kind = .char, .from = a, .to = to, .l1 = la, .l2 = lz };
            },
        }
    }

    /// Keys only Visual mode has; true when handled.
    fn visualKey(v: *Vim, k: Key) !bool {
        const b = v.buf();
        switch (k) {
            'o' => {
                const a = v.vis_anchor;
                v.vis_anchor = v.cur();
                v.setCur(a);
                v.wantFromCursor();
                v.reset();
                return true;
            },
            'O' => {
                if (v.mode == .visual_block) {
                    const ca = text.column(b, v.vis_anchor, v.ts());
                    const cc = text.column(b, v.cur(), v.ts());
                    v.vis_anchor = text.atColumn(b, text.lineOf(b, v.vis_anchor), cc, v.ts(), false);
                    v.setCur(text.atColumn(b, text.lineOf(b, v.cur()), ca, v.ts(), false));
                } else {
                    const a = v.vis_anchor;
                    v.vis_anchor = v.cur();
                    v.setCur(a);
                }
                v.reset();
                return true;
            },
            'i', 'a' => {
                v.pending = if (k == 'i') .obj_i else .obj_a;
                return true;
            },
            'x', keys.delete => {
                try v.visualOperator(.delete, k);
                return true;
            },
            'X', 'D' => {
                if (v.mode == .visual_block and k == 'D') {
                    v.ed.win().curswant = std.math.maxInt(u64);
                } else if (v.mode != .visual_block) v.mode = .visual_line;
                try v.visualOperator(.delete, k);
                return true;
            },
            'Y' => {
                if (v.mode != .visual_block) v.mode = .visual_line;
                try v.visualOperator(.yank, k);
                return true;
            },
            'C', 'R' => {
                if (v.mode == .visual_block and k == 'C') {
                    v.ed.win().curswant = std.math.maxInt(u64);
                } else v.mode = .visual_line;
                try v.visualOperator(.change, k);
                return true;
            },
            '~', 'u', 'U' => {
                try v.visualOperator(switch (k) {
                    '~' => .tilde,
                    'u' => .lower,
                    else => .upper,
                }, k);
                return true;
            },
            'J' => {
                const r = v.selection();
                v.exitVisual();
                v.setCur(text.start(b, r.l1));
                try v.join(@max(r.l2 - r.l1 + 1, 2), true);
                try v.changed();
                v.reset();
                return true;
            },
            'r' => {
                v.pending = .replace_char;
                v.pend_key = 'v';
                return true;
            },
            'p', 'P' => {
                const r = v.selection();
                const ri = Editor.regIndex(v.reg orelse '"') orelse return true;
                v.syncClipboard(ri);
                const saved = v.ed.reg(ri).*;
                const copy = try gpa.dupe(u8, saved.text);
                defer gpa.free(copy);
                v.exitVisual();
                var t: std.ArrayList(u8) = .empty;
                defer t.deinit(gpa);
                try v.regText(r, &t);
                const keep_reg = v.reg;
                v.reg = null;
                if (k == 'p') try v.store(kindOf(r), t.items, 0, true, false);
                try v.deleteRegion(r);
                const tmp = Editor.regIndex('.').? + 1;
                try v.ed.setReg(tmp, saved.kind, copy, saved.width, false);
                v.reg = @intCast(0);
                v.setCur(if (r.kind == .line) text.start(b, @min(r.l1, text.lastLine(b))) else r.from);
                _ = keep_reg;
                // Put the saved text where the selection was.
                const ri2 = tmp;
                const save0 = v.ed.regs[0];
                v.ed.regs[0] = v.ed.regs[ri2];
                v.reg = null;
                const before = !(r.kind == .char and r.from >= text.nul(b, text.lineOf(b, r.from)) and r.from > text.start(b, text.lineOf(b, r.from)));
                if (r.kind == .line and saved.kind == .line and r.l1 > text.lastLine(b)) {
                    try v.putReg(0, false, false, 1);
                } else if (r.kind == .line and saved.kind == .line and r.l2 >= text.lastLine(b) + 1) {
                    try v.putReg(0, false, false, 1);
                } else if (r.kind == .char and saved.kind == .line) {
                    // Lines into a charwise selection: split the line.
                    try v.ins(v.cur(), "\n");
                    v.setCur(v.cur() + 1);
                    try v.putReg(0, true, false, 1);
                } else {
                    try v.putReg(0, before, false, 1);
                }
                v.ed.regs[ri2] = .{};
                v.ed.regs[0] = save0;
                try v.changed();
                v.reset();
                return true;
            },
            'I', 'A' => {
                const r = v.selection();
                v.exitVisual();
                v.reset();
                if (r.kind == .block) {
                    const col = if (k == 'I') r.c1 else r.c2;
                    const dollar = r.c2 == std.math.maxInt(u64);
                    v.ins_block = .{ .l1 = r.l1, .l2 = r.l2, .col = col, .left = r.c1, .dollar = dollar and k == 'A' };
                    var p = if (dollar and k == 'A') text.nul(b, r.l1) else text.atColumn(b, r.l1, col, v.ts(), true);
                    // A appends past a short line's end: pad it to the block.
                    const have = text.column(b, p, v.ts());
                    if (k == 'A' and !dollar and have < col) {
                        var sp: std.ArrayList(u8) = .empty;
                        defer sp.deinit(gpa);
                        try sp.appendNTimes(gpa, ' ', @intCast(col - have));
                        try v.ins(p, sp.items);
                        p += sp.items.len;
                    }
                    v.setCur(p);
                    try v.beginInsert(if (k == 'I') .block_insert else .block_append, 1);
                    try v.changed();
                    return true;
                }
                const p = if (k == 'I') (if (r.kind == .line) text.firstNonBlank(b, r.l1) else r.from) else (if (r.kind == .line) text.nul(b, r.l2) else r.to);
                v.setCur(p);
                try v.beginInsert(.insert, 1);
                try v.changed();
                return true;
            },
            ':' => {
                v.exitVisual();
                v.reset();
                try v.openCmdline(':');
                try v.cmd.appendSlice(gpa, "'<,'>");
                v.cmd_at = v.cmd.items.len;
                return true;
            },
            else => return false,
        }
    }

    fn visualOperator(v: *Vim, op: Op, k: Key) !void {
        _ = k;
        var r = v.selection();
        const mode = v.mode;
        const n = v.total();
        v.exitVisual();
        v.op = op;
        v.count = n;
        v.visual_op = true;
        defer v.visual_op = false;
        // '.' after a Visual operator repeats it over as many lines and
        // characters, from the cursor (a simplification of Vim's).
        if (!v.from_dot and op != .yank) {
            v.cmd_keys.clearRetainingCapacity();
            const lines_n = r.l2 - r.l1;
            switch (mode) {
                .visual_line => {
                    try v.cmd_keys.append(gpa, 'V');
                    if (lines_n > 0) try v.appendCountKey(lines_n, 'j');
                },
                else => {
                    try v.cmd_keys.append(gpa, if (mode == .visual_block) keys.ctrlKey('v') else 'v');
                    if (lines_n > 0) try v.appendCountKey(lines_n, 'j');
                    const chars = text.column(v.buf(), @min(v.last_vis.cursor, v.last_vis.anchor), v.ts());
                    _ = chars;
                    if (lines_n == 0 and r.kind == .char) {
                        const width_ = countChars(v.buf(), r.from, r.to);
                        if (width_ > 1) try v.appendCountKey(width_ - 1, 'l');
                    }
                },
            }
            try v.cmd_keys.appendSlice(gpa, opKeys(op));
        }
        if (r.kind == .char and r.to <= r.from) r.to = r.from;
        const start_pos = r.from;
        v.count = 0;
        v.opcount = 0;
        v.count = n;
        return v.runOperatorVisual(r, start_pos, op);
    }

    fn runOperatorVisual(v: *Vim, r: Region, start_pos: u64, op: Op) !void {
        v.op = op;
        const keep = v.count;
        v.count = if (op == .shift_left or op == .shift_right) keep else 0;
        try v.runOperator(r, start_pos, r.l2 > r.l1);
    }

    fn appendCountKey(v: *Vim, n: u64, k: Key) !void {
        var nb: [24]u8 = undefined;
        for (std.fmt.bufPrint(&nb, "{d}", .{n}) catch "") |d| try v.cmd_keys.append(gpa, d);
        try v.cmd_keys.append(gpa, k);
    }

    fn opKeys(op: Op) []const Key {
        return switch (op) {
            .delete => &.{'d'},
            .change => &.{'c'},
            .yank => &.{'y'},
            .shift_right => &.{'>'},
            .shift_left => &.{'<'},
            .tilde => &.{'~'},
            .lower => &.{'u'},
            .upper => &.{'U'},
            .comment => &.{ 'g', 'c' },
            .indent => &.{'='},
            .format => &.{ 'g', 'q' },
            .none => &.{},
        };
    }

    // Insert and Replace mode.

    fn startInsert(v: *Vim, kind: InsertKind, at: u64, n: u64) !void {
        v.setCur(at);
        v.dot_count = if (v.hasCount()) n else 0;
        v.reset();
        try v.beginInsert(kind, n);
        try v.changed();
    }

    fn startInsertAt(v: *Vim, kind: InsertKind, n: u64) !void {
        v.dot_count = if (v.hasCount()) n else 0;
        v.reset();
        try v.beginInsert(kind, n);
        try v.changed();
    }

    fn beginInsert(v: *Vim, kind: InsertKind, n: u64) !void {
        v.mode = .insert;
        v.ins_kind = kind;
        v.ins_count = n;
        v.ins_start = v.cur();
        v.ins_keys.clearRetainingCapacity();
        if (kind != .open_below and kind != .open_above and kind != .change) v.ai_line = null;
    }

    /// The indent for a new line after byte pos: a Lisp's from its parens
    /// (newline_indent_fn), else autoindent's copy of LINE's up to col max.
    fn newIndent(v: *Vim, line: u64, pos: u64, max: u64) ![]u8 {
        const b = v.buf();
        if (!v.ed.opts.autoindent) return gpa.alloc(u8, 0);
        if (v.newline_indent_fn) |f| if (ed_mod.isLisp(v.ed.curSlot().lang)) if (try f(v, pos)) |n| {
            const s = try gpa.alloc(u8, n);
            @memset(s, ' ');
            return s;
        };
        return text.dupe(gpa, b, text.start(b, line), text.start(b, line) + @min(text.indentLen(b, line), max));
    }

    /// o and O: a new line below or above with the current line's indent.
    fn openLine(v: *Vim, above: bool) !void {
        const b = v.buf();
        const line = text.lineOf(b, v.cur());
        const ind = try v.newIndent(line, if (above) (if (line == 0) 0 else text.start(b, line) - 1) else text.nul(b, line), std.math.maxInt(u64));
        defer gpa.free(ind);
        if (above) {
            const s = text.start(b, line);
            try v.ins(s, "\n");
            try v.ins(s, ind);
            v.setCur(s + ind.len);
        } else {
            const n = text.nul(b, line);
            try v.ins(n, "\n");
            try v.ins(n + 1, ind);
            v.setCur(n + 1 + ind.len);
        }
        v.ai_line = if (ind.len > 0) text.lineOf(b, v.cur()) else null;
    }

    fn insertText(v: *Vim, s: []const u8) !void {
        const b = v.buf();
        if (v.mode == .replace) {
            const p = v.cur();
            const nul = text.nul(b, text.lineOf(b, p));
            if (p < nul) {
                const z = text.nextChar(b, p);
                const old = try text.dupe(gpa, b, p, z);
                defer gpa.free(old);
                try v.replaced.appendSlice(gpa, old);
                try v.replaced.append(gpa, @intCast(old.len));
                try v.del(p, z - p);
            } else {
                try v.replaced.append(gpa, 0);
            }
        }
        try v.ins(v.cur(), s);
        v.setCur(v.cur() + s.len);
        v.ai_line = null;
    }

    fn insertKey(v: *Vim, k: Key) !void {
        if (!v.ins_repeating) try v.record(k);
        if (!v.ins_repeating and k != keys.esc and k != keys.ctrlKey('c') and k != keys.ctrlKey('[')) try v.ins_keys.append(gpa, k);
        if (v.pending == .insert_reg or v.pending == .insert_literal) return v.pendingKey(k);
        const b = v.buf();
        if (k == keys.esc or k == keys.ctrlKey('c') or k == keys.ctrlKey('[')) return v.leaveInsert();
        if (k == keys.enter or k == keys.ctrlKey('m') or k == keys.ctrlKey('j')) {
            const p = v.cur();
            const line = text.lineOf(b, p);
            if (v.mode == .replace) try v.replaced.append(gpa, 0);
            const ind = try v.newIndent(line, p, p - text.start(b, line));
            defer gpa.free(ind);
            // An indent nobody typed after is removed on leaving the line.
            if (v.ai_line) |al| if (al == line and text.firstNonBlank(b, line) == text.nul(b, line)) {
                const s = text.start(b, line);
                const n = text.nul(b, line) - s;
                try v.del(s, n);
                v.setCur(s);
            };
            // Trailing blanks before the cursor stay; blanks after it go
            // with the new line's autoindent.
            var q = v.cur();
            const nul = text.nul(b, line);
            var rm: u64 = 0;
            if (v.ed.opts.autoindent) {
                while (q + rm < nul and text.isBlank(b.byteAt(q + rm))) rm += 1;
            }
            if (rm > 0) try v.del(q, rm);
            try v.ins(q, "\n");
            q += 1;
            try v.ins(q, ind);
            v.setCur(q + ind.len);
            v.ai_line = if (ind.len > 0) text.lineOf(b, v.cur()) else null;
            return;
        }
        if (k == keys.backspace or k == keys.ctrlKey('h')) {
            const p = v.cur();
            if (p == 0) return;
            if (v.mode == .replace) {
                if (p <= v.ins_start) {
                    v.setCur(text.prevChar(b, p));
                    return;
                }
                const pp = text.prevChar(b, p);
                try v.del(pp, p - pp);
                if (v.replaced.items.len > 0) {
                    const n = v.replaced.pop().?;
                    if (n > 0) {
                        const at = v.replaced.items.len - n;
                        try v.ins(pp, v.replaced.items[at..]);
                        v.replaced.shrinkRetainingCapacity(at);
                    }
                }
                v.setCur(pp);
                return;
            }
            const pp = if (b.byteAt(p - 1) == '\n') p - 1 else text.prevChar(b, p);
            try v.del(pp, p - pp);
            v.setCur(pp);
            if (v.ins_start > pp) v.ins_start = pp;
            return;
        }
        if (k == keys.delete) {
            const p = v.cur();
            if (p >= b.len()) return;
            const z = if (b.byteAt(p) == '\n') p + 1 else text.nextChar(b, p);
            try v.del(p, z - p);
            return;
        }
        if (k == keys.ctrlKey('w')) {
            const p = v.cur();
            const s = text.start(b, text.lineOf(b, p));
            if (p == s) return v.insertKey(keys.backspace);
            var q = p;
            while (q > s and text.isBlank(b.byteAt(q - 1))) q -= 1;
            if (q > s) {
                const c0 = text.class(b, text.prevChar(b, q), false);
                while (q > s and text.class(b, text.prevChar(b, q), false) == c0) q = text.prevChar(b, q);
            }
            try v.del(q, p - q);
            v.setCur(q);
            if (v.ins_start > q) v.ins_start = q;
            return;
        }
        if (k == keys.ctrlKey('u')) {
            const p = v.cur();
            const line = text.lineOf(b, p);
            const s = text.start(b, line);
            var from = if (v.ins_start > s and v.ins_start < p) v.ins_start else s;
            if (from == s) {
                const fnb = text.firstNonBlank(b, line);
                if (fnb < p) from = fnb;
            }
            try v.del(from, p - from);
            v.setCur(from);
            if (v.ins_start > from) v.ins_start = from;
            return;
        }
        if (k == keys.ctrlKey('t') or k == keys.ctrlKey('d')) {
            const line = text.lineOf(b, v.cur());
            const before = text.column(b, v.cur(), v.ts());
            const iw = text.indentWidth(b, line, v.ts());
            const sw = v.ed.opts.shiftwidth;
            const nw = if (k == keys.ctrlKey('t')) (iw / sw + 1) * sw else ((iw + sw - 1) / sw -| 1) * sw;
            try v.setIndent(line, nw);
            const after_col = if (before >= iw) before + nw - iw else nw;
            v.setCur(text.atColumn(b, line, @max(after_col, 0), v.ts(), true));
            return;
        }
        if (k == keys.ctrlKey('r')) {
            v.pending = .insert_reg;
            return;
        }
        if (k == keys.ctrlKey('v') or k == keys.ctrlKey('q')) {
            v.pending = .insert_literal;
            return;
        }
        if (k == keys.ctrlKey('o')) {
            v.one_cmd = true;
            v.mode = .normal;
            return;
        }
        if (k == keys.tab) {
            if (v.ed.opts.expandtab) {
                const col = text.column(b, v.cur(), v.ts());
                const sw: u64 = v.ed.opts.shiftwidth;
                const n = sw - col % sw;
                var sp: [64]u8 = undefined;
                @memset(sp[0..n], ' ');
                return v.insertText(sp[0..n]);
            }
            return v.insertText("\t");
        }
        if (k == keys.left or k == keys.right or k == keys.up or k == keys.down or k == keys.home or k == keys.end) {
            const p = v.cur();
            const line = text.lineOf(b, p);
            switch (k) {
                keys.left => if (p > text.start(b, line)) v.setCur(text.prevChar(b, p)),
                keys.right => if (p < text.nul(b, line)) v.setCur(text.nextChar(b, p)),
                keys.home => v.setCur(text.start(b, line)),
                keys.end => v.setCur(text.nul(b, line)),
                keys.up => if (line > 0) v.setCur(text.atColumn(b, line - 1, text.column(b, p, v.ts()), v.ts(), true)),
                else => if (line < text.lastLine(b)) v.setCur(text.atColumn(b, line + 1, text.column(b, p, v.ts()), v.ts(), true)),
            }
            v.ins_start = v.cur();
            v.ins_keys.clearRetainingCapacity();
            return;
        }
        var tb: [4]u8 = undefined;
        if (keyChar(k, &tb)) |s| return v.insertText(s);
    }

    fn insertRegister(v: *Vim, c: u21) !void {
        const i = Editor.regIndex(c) orelse return;
        v.syncClipboard(i);
        const r = v.ed.reg(i);
        const t = try gpa.dupe(u8, r.text);
        defer gpa.free(t);
        try v.insertText(t);
    }

    fn leaveInsert(v: *Vim) !void {
        const b = v.buf();
        // A count repeats what was typed.
        if (v.ins_count > 1 and !v.ins_repeating) {
            v.ins_repeating = true;
            defer v.ins_repeating = false;
            var t: u64 = 1;
            const ks = try gpa.dupe(Key, v.ins_keys.items);
            defer gpa.free(ks);
            while (t < v.ins_count) : (t += 1) {
                // Each repeat opens its line below the last, as Vim's.
                if (v.ins_kind == .open_below or v.ins_kind == .open_above) try v.openLine(false);
                for (ks) |k| try v.insertKey(k);
            }
        }
        if (v.ins_kind == .block_insert or v.ins_kind == .block_append) try v.finishBlockInsert();
        if (v.ai_line) |al| {
            const line = text.lineOf(b, v.cur());
            if (al == line and text.firstNonBlank(b, line) == text.nul(b, line)) {
                const s = text.start(b, line);
                try v.del(s, text.nul(b, line) - s);
                v.setCur(s);
            }
            v.ai_line = null;
        }
        // The '.' register: what was typed, as text.
        v.last_insert.clearRetainingCapacity();
        for (v.ins_keys.items) |k| {
            var tb: [4]u8 = undefined;
            if (keyChar(k, &tb)) |s| try v.last_insert.appendSlice(gpa, s) else if (k == keys.enter) try v.last_insert.append(gpa, '\n');
        }
        try v.ed.setReg(Editor.regIndex('.').?, .char, v.last_insert.items, 0, false);
        v.last_ins_pos = v.cur();
        v.mode = .normal;
        const line = text.lineOf(b, v.cur());
        if (v.cur() > text.start(b, line)) v.setCur(text.prevChar(b, v.cur()));
        v.wantFromCursor();
        if (v.dot_wait_insert and !v.from_dot) try v.saveDot();
        v.dot_wait_insert = false;
        v.one_cmd = false;
    }

    fn finishBlockInsert(v: *Vim) !void {
        const b = v.buf();
        const blk = v.ins_block;
        const line = text.lineOf(b, v.cur());
        if (line != blk.l1) return;
        const start_p = if (blk.dollar) text.nul(b, blk.l1) - (v.cur() - v.ins_start) else v.ins_start;
        _ = start_p;
        if (v.cur() < v.ins_start) return;
        const typed = try text.dupe(gpa, b, v.ins_start, v.cur());
        defer gpa.free(typed);
        if (typed.len == 0 or std.mem.indexOfScalar(u8, typed, '\n') != null) return;
        const keep = v.cur();
        var l = blk.l1 + 1;
        while (l <= blk.l2 and l <= text.lastLine(b)) : (l += 1) {
            if (blk.dollar) {
                try v.ins(text.nul(b, l), typed);
                continue;
            }
            const p = text.atColumn(b, l, blk.col, v.ts(), true);
            const have = text.column(b, p, v.ts());
            if (have < blk.col) {
                if (v.ins_kind == .block_insert) continue;
                var sp: std.ArrayList(u8) = .empty;
                defer sp.deinit(gpa);
                try sp.appendNTimes(gpa, ' ', @intCast(blk.col - have));
                try v.ins(p, sp.items);
                try v.ins(p + sp.items.len, typed);
                continue;
            }
            try v.ins(p, typed);
        }
        _ = keep;
        // The cursor goes to the block's top left, as Vim's (leaveInsert
        // then moves back one).
        v.setCur(text.nextChar(b, text.atColumn(b, blk.l1, blk.left, v.ts(), true)));
    }

    // The command line.

    fn openCmdline(v: *Vim, kind: u8) !void {
        v.cmd_from = if (v.isVisual()) .visual else .normal;
        if (kind == ':' and v.op == .none) {
            v.cmd_keys.clearRetainingCapacity();
        }
        v.cmd_kind = kind;
        v.cmd.clearRetainingCapacity();
        v.cmd_at = 0;
        v.cmd_origin = v.cur();
        v.mode = .cmdline;
        v.hist_at = if (kind == ':') v.cmd_hist.items.len else v.search_hist.items.len;
        if (kind == ':' and v.count > 0) {
            var nb: [32]u8 = undefined;
            const s = if (v.count == 1) "." else std.fmt.bufPrint(&nb, ".,.+{d}", .{v.count - 1}) catch ".";
            try v.cmd.appendSlice(gpa, s);
            v.cmd_at = v.cmd.items.len;
            v.count = 0;
        }
    }

    pub fn cmdlineKey(v: *Vim, k: Key) !void {
        if (k == keys.esc or k == keys.ctrlKey('c') or k == keys.ctrlKey('[')) {
            v.mode = .normal;
            v.setCur(v.cmd_origin);
            v.reset();
            return;
        }
        if (k == keys.enter or k == keys.ctrlKey('m') or k == keys.ctrlKey('j')) return v.cmdlineEnter();
        if (k == keys.backspace or k == keys.ctrlKey('h')) {
            if (v.cmd.items.len == 0) {
                v.mode = .normal;
                v.reset();
                return;
            }
            if (v.cmd_at > 0) {
                var p = v.cmd_at - 1;
                while (p > 0 and v.cmd.items[p] & 0xC0 == 0x80) p -= 1;
                v.cmd.replaceRangeAssumeCapacity(p, v.cmd_at - p, &.{});
                v.cmd_at = p;
            }
            return v.incsearch();
        }
        if (k == keys.ctrlKey('w')) {
            var p = v.cmd_at;
            while (p > 0 and v.cmd.items[p - 1] == ' ') p -= 1;
            while (p > 0 and v.cmd.items[p - 1] != ' ' and v.cmd.items[p - 1] != '/') p -= 1;
            v.cmd.replaceRangeAssumeCapacity(p, v.cmd_at - p, &.{});
            v.cmd_at = p;
            return v.incsearch();
        }
        if (k == keys.ctrlKey('u')) {
            v.cmd.replaceRangeAssumeCapacity(0, v.cmd_at, &.{});
            v.cmd_at = 0;
            return v.incsearch();
        }
        if (k == keys.left) {
            if (v.cmd_at > 0) v.cmd_at -= 1;
            return;
        }
        if (k == keys.right) {
            if (v.cmd_at < v.cmd.items.len) v.cmd_at += 1;
            return;
        }
        if (k == keys.home or k == keys.ctrlKey('b')) {
            v.cmd_at = 0;
            return;
        }
        if (k == keys.end or k == keys.ctrlKey('e')) {
            v.cmd_at = v.cmd.items.len;
            return;
        }
        if (k == keys.up or k == keys.down or k == keys.ctrlKey('p') or k == keys.ctrlKey('n')) {
            const h = if (v.cmd_kind == ':') &v.cmd_hist else &v.search_hist;
            if (h.items.len == 0) return;
            if (k == keys.up or k == keys.ctrlKey('p')) {
                if (v.hist_at > 0) v.hist_at -= 1;
            } else if (v.hist_at < h.items.len) v.hist_at += 1;
            v.cmd.clearRetainingCapacity();
            if (v.hist_at < h.items.len) try v.cmd.appendSlice(gpa, h.items[v.hist_at]);
            v.cmd_at = v.cmd.items.len;
            return;
        }
        if (k == keys.tab and v.cmd_kind == ':') return ex.complete(v);
        if (k == keys.ctrlKey('r')) {
            v.pending = .insert_reg;
            return;
        }
        if (v.pending == .insert_reg) {
            v.pending = .none;
            const i = Editor.regIndex(@intCast(@min(keys.cp(k), 0x10FFFF))) orelse return;
            const t = v.ed.reg(i).text;
            const one = if (std.mem.indexOfScalar(u8, t, '\n')) |nl| t[0..nl] else t;
            try v.cmd.insertSlice(gpa, v.cmd_at, one);
            v.cmd_at += one.len;
            return;
        }
        var tb: [4]u8 = undefined;
        if (keyChar(k, &tb)) |s| {
            try v.cmd.insertSlice(gpa, v.cmd_at, s);
            v.cmd_at += s.len;
            return v.incsearch();
        }
    }

    fn incsearch(v: *Vim) !void {
        if (v.cmd_kind == ':' or !v.ed.opts.incsearch) return;
        if (v.cmd.items.len == 0) {
            v.setCur(v.cmd_origin);
            return;
        }
        const m = v.searchFrom(v.cmd.items, v.cmd_origin, v.cmd_kind == '?', 1) catch null;
        v.setCur(m orelse v.cmd_origin);
    }

    fn addHistory(h: *std.ArrayList([]u8), s: []const u8) !void {
        if (s.len == 0) return;
        if (h.items.len > 0 and std.mem.eql(u8, h.items[h.items.len - 1], s)) return;
        if (h.items.len >= 200) gpa.free(h.orderedRemove(0));
        try h.append(gpa, try gpa.dupe(u8, s));
    }

    fn cmdlineEnter(v: *Vim) !void {
        const line = try gpa.dupe(u8, v.cmd.items);
        defer gpa.free(line);
        v.mode = .normal;
        v.setCur(v.cmd_origin);
        if (v.cmd_kind == ':') {
            try addHistory(&v.cmd_hist, line);
            const op = v.op;
            v.reset();
            _ = op;
            try v.ed.setReg(Editor.regIndex(':').?, .char, line, 0, false);
            try ex.run(v, line);
            return;
        }
        // A search: a motion, for an operator when one is pending.
        try addHistory(&v.search_hist, line);
        var pat = line;
        if (pat.len == 0) {
            if (v.ed.search_len == 0) return v.fail();
            pat = v.ed.search[0..v.ed.search_len];
        } else {
            // A trailing /e or /+n offset is not supported: cut it.
            if (std.mem.lastIndexOfScalar(u8, pat, v.cmd_kind)) |i| {
                if (i > 0 and pat[i - 1] != '\\') pat = pat[0..i];
            }
        }
        const back = v.cmd_kind == '?';
        v.setSearch(pat, back);
        v.ed.hl_off = false;
        const n = v.total();
        const m = (try v.searchFrom(pat, v.cur(), back, n)) orelse {
            v.ed.errorMsg("E486: Pattern not found: {s}", .{pat});
            return v.fail();
        };
        if (v.op != .none) {
            try v.record(keys.enter);
            return v.applyOperator(.{ .pos = m, .kind = .exclusive, .special = true });
        }
        if (v.cmd_from == .visual) {
            v.mode = v.last_vis.mode;
            v.vis_anchor = v.last_vis.anchor;
        }
        v.pushJump();
        v.setCur(m);
        v.wantFromCursor();
        v.count = 0;
    }

    pub fn setSearch(v: *Vim, pat: []const u8, back: bool) void {
        const n = @min(pat.len, v.ed.search.len);
        @memcpy(v.ed.search[0..n], pat[0..n]);
        v.ed.search_len = n;
        v.ed.search_back = back;
        v.ed.setReg(Editor.regIndex('/').?, .char, pat, 0, false) catch {};
    }

    pub fn searchFrom(v: *Vim, pat: []const u8, from: u64, back: bool, count: u64) !?u64 {
        return v.searchFromOpts(pat, from, back, count, v.ed.opts.smartcase);
    }

    fn searchFromOpts(v: *Vim, pat: []const u8, from: u64, back: bool, count: u64, smart: bool) !?u64 {
        var re = search.compile(pat, v.ed.opts.ignorecase, smart) catch {
            v.ed.errorMsg("E486: Bad pattern: {s}", .{pat});
            return null;
        };
        defer re.deinit();
        var p = from;
        var t: u64 = 0;
        var wrapped = false;
        while (t < count) : (t += 1) {
            const m = (try search.next(v.buf(), &re, p, back, v.ed.opts.wrapscan, &v.scratch)) orelse return null;
            if ((!back and m.from <= p) or (back and m.from >= p)) wrapped = true;
            p = m.from;
        }
        if (wrapped) v.ed.message("search hit {s}, continuing at {s}", .{ if (back) "TOP" else "BOTTOM", if (back) "BOTTOM" else "TOP" });
        return p;
    }
};

/// The count of the line operator (g~~) now running, 0 for others.
var line_op_count: u64 = 0;

fn countChars(b: *const Buffer, from: u64, to: u64) u64 {
    var n: u64 = 0;
    var p = from;
    while (p < to) : (n += 1) p = if (b.byteAt(p) == '\n') p + 1 else text.nextChar(b, p);
    return n;
}

/// The end (exclusive) of a block's columns on line: the first position
/// at or past display column c2.
fn blockEnd(b: *const Buffer, line: u64, c2: u64, tabstop: u64) u64 {
    const s = text.start(b, line);
    const n = text.nul(b, line);
    var p = s;
    var col: u64 = 0;
    while (p < n and col < c2) {
        const ch = text.charAt(b, p);
        col += text.cells(ch.cp, col, tabstop);
        p += ch.len;
    }
    return p;
}

pub fn commentString(l: ed_mod.Lang) []const u8 {
    return switch (l) {
        .clojure, .scheme, .elisp => ";; ",
        .zig, .go, .js, .c, .quint, .css, .rust => "// ",
        .python, .sh, .nix, .toml, .yaml, .text, .markdown, .json => "# ",
        .html => "<!-- ",
        .org => "# ",
    };
}

fn caseMap(cp: u21, upper: bool) u21 {
    if (cp < 128) {
        const c: u8 = @intCast(cp);
        return if (upper) std.ascii.toUpper(c) else std.ascii.toLower(c);
    }
    // Latin-1 and Latin Extended-A, Greek and Cyrillic basics.
    if (upper) {
        if ((cp >= 0xE0 and cp <= 0xFE and cp != 0xF7)) return cp - 32;
        if (cp >= 0x3B1 and cp <= 0x3C9 and cp != 0x3C2) return cp - 32;
        if (cp >= 0x430 and cp <= 0x44F) return cp - 32;
        if (cp >= 0x100 and cp <= 0x17F and cp % 2 == 1) return cp - 1;
    } else {
        if ((cp >= 0xC0 and cp <= 0xDE and cp != 0xD7)) return cp + 32;
        if (cp >= 0x391 and cp <= 0x3A9) return cp + 32;
        if (cp >= 0x410 and cp <= 0x42F) return cp + 32;
        if (cp >= 0x100 and cp <= 0x17F and cp % 2 == 0) return cp + 1;
    }
    return cp;
}

/// The UTF-8 of a key that types text, or null.
pub fn keyChar(k: Key, out: *[4]u8) ?[]const u8 {
    if (!keys.isChar(k)) return null;
    const n = std.unicode.utf8Encode(@intCast(keys.cp(k)), out) catch return null;
    return out[0..n];
}

fn keyText(k: Key, scratch: *std.ArrayList(u8)) ?[]const u8 {
    scratch.clearRetainingCapacity();
    if (k == keys.tab) return "\t";
    if (k == keys.enter) return "\n";
    const c = keys.cp(k);
    if (k & keys.mods == keys.ctrl and c >= 'a' and c <= 'z') {
        scratch.append(gpa, @intCast(c - 'a' + 1)) catch return null;
        return scratch.items;
    }
    var buf: [4]u8 = undefined;
    const s = keyChar(k, &buf) orelse return null;
    scratch.appendSlice(gpa, s) catch return null;
    return scratch.items;
}

/// Sends text to the Wayland clipboard (wl-copy), the one copy that
/// leaves the process. Best effort. Lines end in a newline there, as
/// Vim's do, so another program or Tern reads them back as lines.
pub fn clipboardCopy(kind: ed_mod.RegKind, s: []const u8) void {
    if (sys.getenv("WAYLAND_DISPLAY") == null) return;
    const io = sys.threadedIo();
    var child = std.process.spawn(io, .{ .argv = &.{"wl-copy"}, .stdin = .pipe, .stdout = .ignore, .stderr = .ignore }) catch return;
    child.stdin.?.writeStreamingAll(io, s) catch {};
    if (kind == .line and (s.len == 0 or s[s.len - 1] != '\n')) child.stdin.?.writeStreamingAll(io, "\n") catch {};
    child.stdin.?.close(io);
    child.stdin = null;
    _ = child.wait(io) catch {};
}

/// Reads the Wayland clipboard into register i.
pub fn clipboardPaste(ed: *Editor, i: usize) void {
    if (sys.getenv("WAYLAND_DISPLAY") == null) return;
    const r = std.process.run(gpa, sys.threadedIo(), .{ .argv = &.{ "wl-paste", "--no-newline" } }) catch return;
    defer gpa.free(r.stdout);
    defer gpa.free(r.stderr);
    if (!r.term.success()) return;
    adoptClipboard(ed, i, r.stdout);
}

/// Clipboard bytes into register i, where the kind is decided: the
/// register's own text come back keeps its kind (a yy pastes as lines);
/// other text is lines when it ends in a newline, else characters, as
/// Neovim's clipboard provider decides.
pub fn adoptClipboard(ed: *Editor, i: usize, s: []const u8) void {
    if (s.len == 0) return;
    const r = ed.reg(i);
    if (std.mem.eql(u8, r.text, s)) return;
    if (r.kind == .line and s.len == r.text.len + 1 and s[r.text.len] == '\n' and std.mem.startsWith(u8, s, r.text)) return;
    const kind: ed_mod.RegKind = if (s[s.len - 1] == '\n') .line else .char;
    ed.setReg(i, kind, s, 0, false) catch {};
}
