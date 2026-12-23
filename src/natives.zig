//! tern.core: the natives Clojure config and modules call. They take and
//! return numbers, strings, keywords, vectors and nil; a buffer or window
//! crosses as an integer handle, never a pointer. The editor is one static value, so the collector, which scans the
//! binary's writable segments, needs no roots declared for it.
const std = @import("std");
const sys = @import("sys");
const snabb = @import("snabb");
const api = snabb.api;
const Value = api.value.Value;
const E = api.err.Error;
const keys = @import("keys.zig");
const text = @import("core/text.zig");
const ed_mod = @import("editor.zig");
const Editor = ed_mod.Editor;
const engine = @import("vim/engine.zig");
const ex = @import("vim/ex.zig");
const lisp = @import("lisp/lisp.zig");
const term = @import("ui/term.zig");
const draw = @import("ui/draw.zig");
const sgtg2_backend = @import("ui/sgtg2.zig");
const pair = @import("ui/pair.zig");
const org = @import("syntax/org.zig");
const doc = @import("ui/doc.zig");

const gpa = std.heap.page_allocator;

pub var ed: Editor = .{};
pub var vim: engine.Vim = .{ .ed = &ed };
pub var in_terminal = false;

fn fail(comptime fmt: []const u8, args: anytype) E {
    return api.err.throwf(.IllegalArgumentException, fmt, args);
}

fn int(v: Value, name: []const u8) E!i64 {
    if (!v.isFix()) return fail("tern.core/{s}: expected an integer", .{name});
    return v.fix();
}

fn uint(v: Value, name: []const u8) E!u64 {
    const i = try int(v, name);
    if (i < 0) return fail("tern.core/{s}: expected a non-negative integer", .{name});
    return @intCast(i);
}

fn bytes(v: Value, name: []const u8) E![]u8 {
    if (!v.is(.string)) return fail("tern.core/{s}: expected a string", .{name});
    return v.as(api.value.Str).bytes();
}

fn strV(s: []const u8) E!Value {
    return api.str.fromBytes(s);
}

fn fixV(i: u64) Value {
    return Value.makeFix(@intCast(i));
}

fn arity(args: []Value, n: usize, name: []const u8) E!void {
    if (args.len != n) return api.err.throwf(.ArityException, "Wrong number of args ({d}) passed to: tern.core/{s}", .{ args.len, name });
}

fn engineError(e: anyerror) void {
    if (e == error.ReadOnly) return ed.errorMsg("E21: Cannot make changes, the buffer is read-only", .{});
    ed.errorMsg("error: {s}", .{@errorName(e)});
}

/// Runs what a macro or . queued, after a typed key.
fn drain() void {
    var guard: usize = 0;
    while (ed.nextQueued()) |q| : (guard += 1) {
        if (guard > 10_000_000 or ed.quit) break;
        vim.feed(q.key, false, q.dot) catch |e| return engineError(e);
    }
}

fn pasteText(s: []const u8) void {
    if (vim.mode == .insert or vim.mode == .replace) {
        const w = ed.win();
        ed.curBuf().insert(w.cursor, s) catch |e| return engineError(e);
        w.cursor += s.len;
        return;
    }
    if (vim.mode == .cmdline) {
        vim.cmd.insertSlice(gpa, vim.cmd_at, s) catch return;
        vim.cmd_at += s.len;
        return;
    }
    // Normal and Visual: as p, with the pasted text as the clipboard.
    vim.pasteNormal(s) catch |e| return engineError(e);
    drain();
}

// Keys and the loop.

/// What the loop parks on while it waits for a key: wake! unparks it.
var loop_wait: u8 = 0;
/// How often read-key looks at the SGTG v2 InputRing while it waits.
const ring_poll_ms: i64 = 16;

/// The next key from the SGTG v2 InputRings; nil when the pointer only
/// selected text there, so the loop draws it; null when they are empty.
/// The copy key is Kaj's to notice and ours to answer: the text is here.
fn ringKey() ?Value {
    if (sgtg2_backend.global.nextKey()) |k| return fixV(term.fromSurface(k));
    if (sgtg2_backend.pair.nextKey()) |k| return fixV(term.fromSurfaceOf(1, k));
    var drew = false;
    for ([_]*sgtg2_backend.Backend{ &sgtg2_backend.global, &sgtg2_backend.pair }) |b| {
        const did = b.takePointer() orelse continue;
        drew = true;
        if (did == .copy) if (b.selectedText(&copy_buf)) |s| engine.clipboardCopy(.char, s);
    }
    return if (drew) .nil else null;
}
var copy_buf: [65536]u8 = undefined;

/// (read-key ms): the next key, or nil after ms (negative: wait) or a
/// wake!. Waits by parking this fiber on stdin, so other fibers (LSP,
/// processes) run.
fn readKey(args: []Value) E!Value {
    try arity(args, 1, "read-key");
    const ms = try int(args[0], "read-key");
    if (term.resized.swap(false, .acq_rel)) return fixV(keys.resize);
    if (!term.pending()) {
        if (ringKey()) |k| return k;
        // An SGTG v2 surface's InputRing (scroll; keys too on a standalone
        // segel surface, under Kaj the PTY carries them: T602) has no
        // descriptor to wait on: wait on stdin (the pane's PTY) in slices of
        // ring_poll_ms and look at the ring between.
        const native = sgtg2_backend.global.active or sgtg2_backend.pair.active;
        const until: i64 = if (ms < 0) -1 else sys.milliTimestamp() + ms;
        while (true) {
            const left: i64 = if (until < 0) -1 else @max(until - sys.milliTimestamp(), 0);
            const slice: i64 = if (!native) ms else if (left < 0) ring_poll_ms else @min(left, ring_poll_ms);
            const w = try api.fiber.park(@intFromPtr(&loop_wait), std.posix.STDIN_FILENO, std.posix.POLL.IN, slice);
            if (term.resized.swap(false, .acq_rel)) return fixV(keys.resize);
            if (native and w == .timeout) {
                if (ringKey()) |k| return k;
                if (left >= 0 and left <= ring_poll_ms) return .nil;
                continue;
            }
            // A pair's keys come in on its fiber (pair-input!), which reads them
            // and wakes this. Woken, stdin may have nothing: reading it would
            // block on a pipe, so only stdin's readiness reads it.
            if (w == .unparked) {
                if (!term.pending()) return .nil;
            } else if (!term.fillFrom(0) and !term.pending()) return .nil;
            break;
        }
    }
    const k = term.next();
    draw.syncFocus(&ed, &vim);
    if (k == keys.none) return .nil;
    // Typing lets a selection go, as in a terminal.
    sgtg2_backend.global.sel = .{};
    sgtg2_backend.pair.sel = .{};
    return fixV(k);
}

/// (feed k): one key to the Vim engine, then whatever it queued.
fn feed(args: []Value) E!Value {
    try arity(args, 1, "feed");
    const k: keys.Key = @intCast(try uint(args[0], "feed"));
    if (k == keys.paste) {
        pasteText(term.paste.items);
        return .nil;
    }
    if (k == keys.resize) {
        draw.invalidate();
        return .nil;
    }
    vim.feed(k, true, false) catch |e| engineError(e);
    drain();
    return .nil;
}

/// (feed-keys "ihello<Esc>"): keys in Vim notation, as typed.
fn feedKeys(args: []Value) E!Value {
    try arity(args, 1, "feed-keys");
    var ks: std.ArrayList(keys.Key) = .empty;
    defer ks.deinit(gpa);
    keys.parseVim(try bytes(args[0], "feed-keys"), &ks, gpa) catch return .nil;
    for (ks.items) |k| {
        vim.feed(k, true, false) catch |e| engineError(e);
        drain();
    }
    return .nil;
}

fn redraw(args: []Value) E!Value {
    try arity(args, 0, "redraw");
    // A cursor moved into a fold opens it, drawn or not (org-reveal).
    const w = ed.win();
    const b = ed.curBuf();
    ed.foldReveal(w.buf, text.lineOf(b, @min(w.cursor, b.len())));
    if (in_terminal) draw.frame(&ed, &vim);
    return .nil;
}

/// (bytes-written): bytes Tern has written to the terminal, for the
/// gates that hold a key's frame to a budget (test/bench.clj).
fn bytesWritten(args: []Value) E!Value {
    try arity(args, 0, "bytes-written");
    return fixV(term.written);
}

fn invalidate(args: []Value) E!Value {
    try arity(args, 0, "invalidate");
    draw.invalidate();
    return .nil;
}

fn mode(args: []Value) E!Value {
    try arity(args, 0, "mode");
    return api.ns.kw(@tagName(vim.mode));
}

/// (state): what the engine waits for, for keymaps: :idle when a key
/// starts a new command, :pending inside one (an operator, a count, a
/// register), so config keymaps apply only at :idle.
fn state(args: []Value) E!Value {
    try arity(args, 0, "state");
    return api.ns.kw(if (vim.idle()) "idle" else "pending");
}

fn keyName(args: []Value) E!Value {
    try arity(args, 1, "key-name");
    var buf: [32]u8 = undefined;
    return strV(keys.name(@intCast(try uint(args[0], "key-name")), &buf));
}

fn parseKey(args: []Value) E!Value {
    try arity(args, 1, "parse-key");
    const k = keys.parse(try bytes(args[0], "parse-key")) orelse return .nil;
    return fixV(k);
}

fn message(args: []Value) E!Value {
    try arity(args, 1, "message");
    ed.message("{s}", .{try bytes(args[0], "message")});
    return .nil;
}

fn errorMessage(args: []Value) E!Value {
    try arity(args, 1, "error-message");
    ed.errorMsg("{s}", .{try bytes(args[0], "error-message")});
    return .nil;
}

/// [gen text error? sticky?]: the message the command line holds, "" when none.
fn messageState(args: []Value) E!Value {
    try arity(args, 0, "message-state");
    return api.coll.vectorFrom(&.{ fixV(ed.msg_gen), try strV(ed.msg[0..ed.msg_len]), Value.bool_(ed.msg_error), Value.bool_(ed.msg_sticky) });
}

/// Clears the message numbered GEN, unless a newer one replaced it.
fn clearMessage(args: []Value) E!Value {
    try arity(args, 1, "clear-message!");
    if (ed.msg_gen != try uint(args[0], "clear-message!")) return Value.bool_(false);
    ed.msg_len = 0;
    ed.msg_error = false;
    ed.msg_sticky = false;
    return Value.bool_(true);
}

fn takeRequest(args: []Value) E!Value {
    try arity(args, 0, "take-request");
    if (!ed.has_request) return .nil;
    ed.has_request = false;
    return strV(ed.request.items);
}

fn exCmd(args: []Value) E!Value {
    try arity(args, 1, "ex");
    ex.run(&vim, try bytes(args[0], "ex")) catch |e| engineError(e);
    drain();
    return .nil;
}

fn quitP(args: []Value) E!Value {
    try arity(args, 0, "quit?");
    return Value.bool_(ed.quit);
}

fn lispCmd(args: []Value) E!Value {
    try arity(args, 1, "sexp");
    const c = lisp.byName(try bytes(args[0], "sexp")) orelse return fail("no structural command {s}", .{args[0].as(api.value.Str).bytes()});
    lisp.run(&vim, c) catch |e| engineError(e);
    if (vim.mode == .normal) vim.buf().commit() catch {};
    return .nil;
}

fn sexpCommands(args: []Value) E!Value {
    try arity(args, 0, "sexp-commands");
    var vs: [lisp.commands.len * 2]Value = undefined;
    for (lisp.commands, 0..) |c, i| {
        vs[i * 2] = try strV(c.name);
        vs[i * 2 + 1] = try strV(c.doc);
    }
    return api.coll.vectorFrom(&vs);
}

// The buffer.

fn cursor(args: []Value) E!Value {
    try arity(args, 0, "cursor");
    return fixV(ed.win().cursor);
}

fn setCursor(args: []Value) E!Value {
    try arity(args, 1, "set-cursor!");
    const b = ed.curBuf();
    ed.win().cursor = @min(try uint(args[0], "set-cursor!"), b.len());
    return .nil;
}

fn lineCol(args: []Value) E!Value {
    try arity(args, 0, "line-col");
    const b = ed.curBuf();
    const c = @min(ed.win().cursor, b.len());
    const l = text.lineOf(b, c);
    return api.coll.vectorFrom(&.{ fixV(l), fixV(c - text.start(b, l)) });
}

fn posOf(args: []Value) E!Value {
    try arity(args, 2, "pos");
    const b = ed.curBuf();
    const l = @min(try uint(args[0], "pos"), text.lastLine(b));
    return fixV(@min(text.start(b, l) + try uint(args[1], "pos"), text.nul(b, l)));
}

fn textRange(args: []Value) E!Value {
    try arity(args, 2, "text");
    const b = ed.curBuf();
    const to = @min(try uint(args[1], "text"), b.len());
    const from = @min(try uint(args[0], "text"), to);
    if (to - from > 64 << 20) return fail("text: over 64 MB", .{});
    const s = text.dupe(gpa, b, from, to) catch return api.err.outOfMemory();
    defer gpa.free(s);
    return strV(s);
}

/// (edits): the current buffer's edit counter; changes when its text does.
fn editCount(args: []Value) E!Value {
    try arity(args, 0, "edits");
    return fixV(ed.curBuf().edits);
}

fn bufLen(args: []Value) E!Value {
    try arity(args, 0, "buf-len");
    return fixV(ed.curBuf().len());
}

/// (take-change!): the current buffer's lines changed since the last call,
/// for a language server's incremental sync: [from to count], where the
/// lines from from were replaced by the lines now there up to to, and
/// count is the line count now (to = count: the change reaches the end);
/// nil when nothing changed.
fn takeChange(args: []Value) E!Value {
    try arity(args, 0, "take-change!");
    const b = ed.curBuf();
    const c = b.takeChange() orelse return .nil;
    // Line to starts after the newline that ends the change's last line;
    // that newline is unchanged, so it starts a line in the old text too.
    const from = text.lineOf(b, c[0]);
    const to = text.lineOf(b, c[1]) + 1;
    return api.coll.vectorFrom(&.{ fixV(from), fixV(to), fixV(text.lines(b)) });
}

fn lineCount(args: []Value) E!Value {
    try arity(args, 0, "line-count");
    return fixV(text.lines(ed.curBuf()));
}

fn lineText(args: []Value) E!Value {
    try arity(args, 1, "line-text");
    const b = ed.curBuf();
    const l = try uint(args[0], "line-text");
    if (l > text.lastLine(b)) return .nil;
    const s = text.dupe(gpa, b, text.start(b, l), text.nul(b, l)) catch return api.err.outOfMemory();
    defer gpa.free(s);
    return strV(s);
}

fn insertText(args: []Value) E!Value {
    try arity(args, 2, "insert!");
    const b = ed.curBuf();
    if (b.readonly) return .nil;
    const pos = @min(try uint(args[0], "insert!"), b.len());
    b.insert(pos, try bytes(args[1], "insert!")) catch |e| engineError(e);
    return .nil;
}

fn deleteText(args: []Value) E!Value {
    try arity(args, 2, "delete!");
    const b = ed.curBuf();
    if (b.readonly) return .nil;
    const pos = @min(try uint(args[0], "delete!"), b.len());
    const n = @min(try uint(args[1], "delete!"), b.len() - pos);
    b.delete(pos, n) catch |e| engineError(e);
    return .nil;
}

fn commit(args: []Value) E!Value {
    try arity(args, 0, "commit!");
    ed.curBuf().commit() catch |e| engineError(e);
    return .nil;
}

/// The line numbers a buffer shows, as current-buffer's :line-numbers.
fn lineNumbers(n: ed_mod.Numbers) []const u8 {
    return if (n.relative) "relative" else if (n.number) "absolute" else "off";
}

fn bufInfo(h: ed_mod.Handle) E!Value {
    const s = ed.slot(h) orelse return .nil;
    const b = s.buf orelse return .nil;
    return api.coll.mapFromKvs(&.{
        try api.ns.kw("handle"),       fixV(h.int()),
        try api.ns.kw("name"),         try strV(ed.bufName(h)),
        try api.ns.kw("path"),         if (b.path) |p| try strV(p) else .nil,
        try api.ns.kw("lang"),         try api.ns.kw(@tagName(s.lang)),
        try api.ns.kw("dirty"),        Value.bool_(b.dirty()),
        try api.ns.kw("scratch"),      Value.bool_(s.scratch),
        try api.ns.kw("line-numbers"), try api.ns.kw(lineNumbers(ed.numbers(s))),
        try api.ns.kw("wrap"),         Value.bool_(ed.wraps(s)),
    }, false);
}

fn currentBuffer(args: []Value) E!Value {
    try arity(args, 0, "current-buffer");
    return bufInfo(ed.win().buf);
}

fn buffers(args: []Value) E!Value {
    try arity(args, 0, "buffers");
    var hs: [ed_mod.bufs_max]ed_mod.Handle = undefined;
    const list = ed.bufferList(&hs);
    var vs: [ed_mod.bufs_max]Value = undefined;
    for (list, 0..) |h, i| vs[i] = try bufInfo(h);
    return api.coll.vectorFrom(vs[0..list.len]);
}

fn handleArg(v: Value, name: []const u8) E!ed_mod.Handle {
    const h = ed_mod.Handle.of(@intCast(try uint(v, name)));
    if (ed.slot(h) == null) return fail("tern.core/{s}: no such buffer", .{name});
    return h;
}

fn showBuffer(args: []Value) E!Value {
    try arity(args, 1, "show-buffer!");
    ed.show(try handleArg(args[0], "show-buffer!"));
    return .nil;
}

fn openFile(args: []Value) E!Value {
    try arity(args, 1, "open!");
    const h = ed.visit(try bytes(args[0], "open!")) catch |e| {
        ed.errorMsg("can't open: {s}", .{@errorName(e)});
        return .nil;
    };
    ed.show(h);
    return fixV(h.int());
}

/// (scratch! name contents): a buffer with no file, shown; or, when one
/// with that name exists, its text replaced. Its handle.
fn scratchBuf(args: []Value) E!Value {
    try arity(args, 2, "scratch!");
    const name = try bytes(args[0], "scratch!");
    const contents = try bytes(args[1], "scratch!");
    var hs: [ed_mod.bufs_max]ed_mod.Handle = undefined;
    for (ed.bufferList(&hs)) |h| {
        if (std.mem.eql(u8, ed.bufName(h), name)) {
            const b = ed.buffer(h).?;
            b.readonly = false;
            b.delete(0, b.len()) catch {};
            b.insert(0, contents) catch {};
            b.commit() catch {};
            b.markClean();
            ed.show(h);
            ed.win().cursor = @min(ed.win().cursor, b.len());
            return fixV(h.int());
        }
    }
    const h = ed.scratch(name, contents) catch return api.err.outOfMemory();
    ed.show(h);
    ed.win().cursor = 0;
    return fixV(h.int());
}

fn setReadonly(args: []Value) E!Value {
    try arity(args, 1, "readonly!");
    ed.curBuf().readonly = args[0].truthy();
    return .nil;
}

fn killBuffer(args: []Value) E!Value {
    try arity(args, 1, "kill-buffer!");
    ed.closeBuffer(try handleArg(args[0], "kill-buffer!")) catch |e| engineError(e);
    return .nil;
}

/// (wake!): the loop, waiting for a key, runs now, so work another fiber
/// posted (tern.api/post!) does not wait for a key or the wait's end.
fn wake(args: []Value) E!Value {
    try arity(args, 0, "wake!");
    _ = api.fiber.unpark(@intFromPtr(&loop_wait));
    return .nil;
}

fn window(args: []Value) E!Value {
    try arity(args, 0, "window");
    return fixV(ed.cur);
}

// A pair (ui/pair.zig): a second terminal shows the bottom of the screen.

/// (pair-listen! path): a socket at path that `tern --attach path` hands its
/// terminal to; its descriptor.
fn pairListen(args: []Value) E!Value {
    try arity(args, 1, "pair-listen!");
    const fd = pair.listen(try bytes(args[0], "pair-listen!")) catch |e| return fail("pair-listen!: {s}", .{@errorName(e)});
    return fixV(@intCast(fd));
}

/// (pair-accept! fd): waits (parked, so the editor runs) for one `tern
/// --attach` on listening socket fd, makes its terminal the screen's
/// bottom, and returns the connection's descriptor. A second attach
/// replaces the first.
fn pairAccept(args: []Value) E!Value {
    try arity(args, 1, "pair-accept!");
    const l: std.posix.fd_t = @intCast(try int(args[0], "pair-accept!"));
    _ = try api.fiber.park(0, l, std.posix.POLL.IN, -1);
    const c = pair.accept(l) catch |e| return fail("pair-accept!: {s}", .{@errorName(e)});
    if (in_terminal) {
        if (c.native_fd) |nfd| {
            if (sgtg2_backend.global.isActive()) {
                sgtg2_backend.pair.deinit();
                if (!sgtg2_backend.pair.attachSocket(nfd, true)) _ = std.os.linux.close(nfd);
            } else {
                _ = std.os.linux.close(nfd);
            }
        }
        term.attach(c.in, c.out) catch |e| {
            sgtg2_backend.pair.deinit();
            _ = std.os.linux.close(c.conn);
            return fail("pair-accept!: {s}", .{@errorName(e)});
        };
    } else if (c.native_fd) |nfd| {
        _ = std.os.linux.close(nfd);
    }
    draw.invalidate();
    _ = api.fiber.unpark(@intFromPtr(&loop_wait));
    return fixV(@intCast(c.conn));
}

/// (pair-input!): waits (parked) for keys from the pair's terminal, reads
/// them and wakes the loop; false once no pair is attached.
fn pairInput(args: []Value) E!Value {
    try arity(args, 0, "pair-input!");
    const fd = term.fd_in[1];
    if (fd < 0) return Value.bool_(false);
    const w = try api.fiber.park(0, fd, std.posix.POLL.IN, 1000);
    if (term.fd_in[1] != fd) return Value.bool_(false);
    if (w == .timeout) return Value.bool_(true);
    if (term.fillFrom(1)) {
        _ = api.fiber.unpark(@intFromPtr(&loop_wait));
        return Value.bool_(true);
    }
    // Ready with nothing to read: the pane hung up.
    return Value.bool_(false);
}

/// (pair-conn! fd): waits (parked) on the attach's connection fd: true on a
/// resize (the loop wakes to draw again), false once it closed.
fn pairConn(args: []Value) E!Value {
    try arity(args, 1, "pair-conn!");
    const c: std.posix.fd_t = @intCast(try int(args[0], "pair-conn!"));
    _ = try api.fiber.park(0, c, std.posix.POLL.IN, -1);
    const live = pair.alive(c);
    _ = api.fiber.unpark(@intFromPtr(&loop_wait));
    return Value.bool_(live);
}

/// (pair-detach! fd): the pair's terminal goes back as it was, and its
/// connection fd (nil: none) closes, which ends its `tern --attach`.
fn pairDetach(args: []Value) E!Value {
    try arity(args, 1, "pair-detach!");
    sgtg2_backend.pair.deinit();
    term.detach();
    if (args[0].isFix()) _ = std.os.linux.close(@intCast(args[0].fix()));
    draw.invalidate();
    return .nil;
}

/// (pair-close! fd): closes a pair's listening socket fd.
fn pairClose(args: []Value) E!Value {
    try arity(args, 1, "pair-close!");
    _ = std.os.linux.close(@intCast(try int(args[0], "pair-close!")));
    return .nil;
}

/// (pair): nil without a pair, else {:rows the pair's terminal's rows
/// :split the screen row it starts at :screen 0 or 1, the terminal the
/// current window is on :key-from 0 or 1, the terminal of the last key}.
fn pairInfo(args: []Value) E!Value {
    try arity(args, 0, "pair");
    const sz = term.sizeOf(1) orelse return .nil;
    const w = &ed.wins[ed.cur];
    const screen: u64 = if (ed.pair_split > 0 and w.y >= ed.pair_split) 1 else 0;
    return api.coll.mapFromKvs(&.{
        try api.ns.kw("rows"),     fixV(sz.rows),
        try api.ns.kw("split"),    fixV(ed.pair_split),
        try api.ns.kw("screen"),   fixV(screen),
        try api.ns.kw("key-from"), fixV(term.src),
    }, false);
}

fn cwd(args: []Value) E!Value {
    try arity(args, 0, "cwd");
    return strV(ed.cwd[0..ed.cwd_len]);
}

// Views.

/// (popup! title lines selected at-cursor?): which-key, the minibuffer,
/// completion. lines is a vector of strings, or of [text color bold?] for
/// a line in a colour (a face name or an RGB integer); nil title hides it.
fn popup(args: []Value) E!Value {
    try arity(args, 4, "popup!");
    const p = &ed.popup;
    for (p.lines.items) |l| gpa.free(l);
    p.lines.clearRetainingCapacity();
    p.paints.clearRetainingCapacity();
    gpa.free(p.title);
    p.title = &.{};
    if (args[0] == .nil) {
        p.visible = false;
        return .nil;
    }
    p.title = gpa.dupe(u8, try bytes(args[0], "popup!")) catch return api.err.outOfMemory();
    const lines = args[1];
    if (!lines.is(.vector)) return fail("popup!: lines must be a vector", .{});
    const n = api.coll.vecCount(lines);
    var i: u32 = 0;
    while (i < n and i < 2000) : (i += 1) {
        const l = api.coll.vecNth(lines, i);
        const colored = l.is(.vector) and api.coll.vecCount(l) >= 2;
        const t = if (colored) api.coll.vecNth(l, 0) else l;
        const s = if (t.is(.string)) t.as(api.value.Str).bytes() else "";
        p.lines.append(gpa, gpa.dupe(u8, s) catch return api.err.outOfMemory()) catch return api.err.outOfMemory();
        p.paints.append(gpa, if (colored) linePaint(l, s.len) else null) catch return api.err.outOfMemory();
    }
    p.selected = if (args[2].isFix()) @intCast(args[2].fix()) else -1;
    p.at_cursor = args[3].truthy();
    // Keep the selection in view.
    const room: u32 = p.room(ed.rows);
    if (p.selected >= 0) {
        const s: u32 = @intCast(p.selected);
        if (s < p.top) p.top = s;
        if (s >= p.top + room) p.top = s + 1 - room;
    } else p.top = 0;
    p.visible = true;
    return .nil;
}

/// A popup line's colour from [text color bold?], or null when color is
/// neither an RGB integer nor a face's name.
fn linePaint(l: Value, len: usize) ?ed_mod.Paint {
    const color = api.coll.vecNth(l, 1);
    var p: ed_mod.Paint = .{ .col = 0, .end = @intCast(@min(len, std.math.maxInt(u32))), .bold = api.coll.vecCount(l) >= 3 and api.coll.vecNth(l, 2).truthy() };
    if (color.isFix()) {
        p.rgb = @intCast(@max(color.fix(), 0) & 0xffffff);
    } else if (color.is(.string)) {
        p.face = @backingInt(draw.faceByName(color.as(api.value.Str).bytes()) orelse return null);
    } else return null;
    return p;
}

fn statusExtra(args: []Value) E!Value {
    try arity(args, 1, "status!");
    const s = try bytes(args[0], "status!");
    const n = @min(s.len, ed.status_extra.len);
    @memcpy(ed.status_extra[0..n], s[0..n]);
    ed.status_extra_len = n;
    return .nil;
}

fn setFace(args: []Value) E!Value {
    try arity(args, 2, "set-face!");
    const f = draw.faceByName(try bytes(args[0], "set-face!")) orelse return fail("no face {s}", .{args[0].as(api.value.Str).bytes()});
    draw.faces[@backingInt(f)] = @intCast(try uint(args[1], "set-face!") & 0xffffff);
    draw.invalidate();
    return .nil;
}

fn termSize(args: []Value) E!Value {
    try arity(args, 0, "size");
    return api.coll.vectorFrom(&.{ fixV(ed.rows), fixV(ed.cols) });
}

/// (set-diags! handle [[line col end-line end-col severity msg] ...])
fn setDiags(args: []Value) E!Value {
    try arity(args, 2, "set-diags!");
    const s = ed.slot(try handleArg(args[0], "set-diags!")).?;
    for (s.diags.items) |d| gpa.free(d.msg);
    s.diags.clearRetainingCapacity();
    const n = api.coll.vecCount(args[1]);
    var i: u32 = 0;
    while (i < n and i < 10_000) : (i += 1) {
        const d = api.coll.vecNth(args[1], i);
        if (!d.is(.vector) or api.coll.vecCount(d) < 6) continue;
        const f = struct {
            fn get(x: Value) u32 {
                return if (x.isFix() and x.fix() >= 0) @intCast(@min(x.fix(), std.math.maxInt(u32))) else 0;
            }
        }.get;
        const msg = api.coll.vecNth(d, 5);
        s.diags.append(gpa, .{
            .line = f(api.coll.vecNth(d, 0)),
            .col = f(api.coll.vecNth(d, 1)),
            .end_line = f(api.coll.vecNth(d, 2)),
            .end_col = f(api.coll.vecNth(d, 3)),
            .severity = @intCast(@min(f(api.coll.vecNth(d, 4)), 4)),
            .msg = gpa.dupe(u8, if (msg.is(.string)) msg.as(api.value.Str).bytes() else "") catch return api.err.outOfMemory(),
        }) catch return api.err.outOfMemory();
    }
    return .nil;
}

/// (set-gutter! handle [[line kind] ...]), kind \+ \~ or \-.
fn setGutter(args: []Value) E!Value {
    try arity(args, 2, "set-gutter!");
    const s = ed.slot(try handleArg(args[0], "set-gutter!")).?;
    s.gutter.clearRetainingCapacity();
    const n = api.coll.vecCount(args[1]);
    var i: u32 = 0;
    while (i < n and i < 100_000) : (i += 1) {
        const g = api.coll.vecNth(args[1], i);
        if (!g.is(.vector) or api.coll.vecCount(g) < 2) continue;
        const l = api.coll.vecNth(g, 0);
        const k = api.coll.vecNth(g, 1);
        if (!l.isFix() or !k.isChar()) continue;
        s.gutter.append(gpa, .{ .line = @intCast(@max(l.fix(), 0)), .kind = @intCast(k.char() & 0x7f) }) catch return api.err.outOfMemory();
    }
    return .nil;
}

/// (append! handle text): text added at the end of any buffer, read-only
/// or not, without an undo step: how a transcript or log grows. A
/// window on that buffer whose cursor was on its last line follows the
/// end, as a terminal does; one scrolled back stays put. The new length.
fn appendText(args: []Value) E!Value {
    try arity(args, 2, "append!");
    const h = try handleArg(args[0], "append!");
    const b = ed.buffer(h).?;
    const s = try bytes(args[1], "append!");
    const ro = b.readonly;
    b.readonly = false;
    defer b.readonly = ro;
    const last = text.lastLine(b);
    var follow: [ed_mod.wins_max]bool = undefined;
    for (&ed.wins, 0..) |*w, i| follow[i] = w.used and w.buf.int() == h.int() and text.lineOf(b, @min(w.cursor, b.len())) >= last;
    b.insert(b.len(), s) catch |e| engineError(e);
    b.markClean();
    for (&ed.wins, 0..) |*w, i| if (follow[i]) {
        w.cursor = text.start(b, text.lastLine(b));
    };
    return fixV(b.len());
}

/// (set-text! handle text): buffer handle's whole text replaced, read-only
/// or not, without showing it: how a view redraws in a window that is not
/// the current one. Cursors in windows on it stay where they were,
/// clamped to the new end.
fn setText(args: []Value) E!Value {
    try arity(args, 2, "set-text!");
    const h = try handleArg(args[0], "set-text!");
    const b = ed.buffer(h).?;
    const s = try bytes(args[1], "set-text!");
    const ro = b.readonly;
    b.readonly = false;
    defer b.readonly = ro;
    b.delete(0, b.len()) catch |e| engineError(e);
    b.insert(0, s) catch |e| engineError(e);
    b.markClean();
    // No undo step: a view redrawn every few seconds would grow its
    // version list forever.
    for (&ed.wins) |*w| if (w.used and w.buf.int() == h.int()) {
        w.cursor = @min(w.cursor, b.len());
    };
    return .nil;
}

/// (set-images! handle [[line id row] ...]): which lines draw a row of a
/// Kitty image; their U+10EEEE cells become the picture.
fn setImages(args: []Value) E!Value {
    try arity(args, 2, "set-images!");
    const s = ed.slot(try handleArg(args[0], "set-images!")).?;
    s.images.clearRetainingCapacity();
    const n = api.coll.vecCount(args[1]);
    var i: u32 = 0;
    while (i < n and i < 100_000) : (i += 1) {
        const g = api.coll.vecNth(args[1], i);
        if (!g.is(.vector) or api.coll.vecCount(g) < 3) continue;
        const l = api.coll.vecNth(g, 0);
        const id = api.coll.vecNth(g, 1);
        const r = api.coll.vecNth(g, 2);
        if (!l.isFix() or !id.isFix() or !r.isFix()) continue;
        s.images.append(gpa, .{ .line = @intCast(@max(l.fix(), 0)), .id = @intCast(@max(id.fix(), 0) & 0xffffff), .row = @intCast(@min(@max(r.fix(), 0), 127)) }) catch return api.err.outOfMemory();
    }
    draw.invalidate();
    return .nil;
}

/// (set-paints! handle [[text col end color bold? line] ...]): each line whose
/// whole text is text shows bytes [col, end) in color, a face name or an
/// RGB integer, bold when bold? is true. With line (0-based), only that
/// line does, while its text is still text. Replaces the buffer's paints.
fn setPaints(args: []Value) E!Value {
    try arity(args, 2, "set-paints!");
    const s = ed.slot(try handleArg(args[0], "set-paints!")).?;
    const p = &s.paints;
    p.clear();
    const n = @min(api.coll.vecCount(args[1]), 100_000);
    // Every key's bytes first, so the map's keys are slices of a buffer
    // that no longer grows.
    var total: usize = 0;
    var i: u32 = 0;
    while (i < n) : (i += 1) {
        const g = api.coll.vecNth(args[1], i);
        if (g.is(.vector) and api.coll.vecCount(g) >= 4 and api.coll.vecNth(g, 0).is(.string))
            total += api.coll.vecNth(g, 0).as(api.value.Str).bytes().len;
    }
    p.text.ensureTotalCapacity(gpa, total) catch return api.err.outOfMemory();
    i = 0;
    while (i < n) : (i += 1) {
        const g = api.coll.vecNth(args[1], i);
        if (!g.is(.vector) or api.coll.vecCount(g) < 4) continue;
        const t = api.coll.vecNth(g, 0);
        const c0 = api.coll.vecNth(g, 1);
        const c1 = api.coll.vecNth(g, 2);
        const color = api.coll.vecNth(g, 3);
        if (!t.is(.string) or !c0.isFix() or !c1.isFix()) continue;
        var paint: ed_mod.Paint = .{
            .col = @intCast(@min(@max(c0.fix(), 0), std.math.maxInt(u32))),
            .end = @intCast(@min(@max(c1.fix(), 0), std.math.maxInt(u32))),
            .bold = api.coll.vecCount(g) >= 5 and api.coll.vecNth(g, 4).truthy(),
        };
        if (color.isFix()) {
            paint.rgb = @intCast(@max(color.fix(), 0) & 0xffffff);
        } else if (color.is(.string)) {
            const f = draw.faceByName(color.as(api.value.Str).bytes()) orelse continue;
            paint.face = @backingInt(f);
        } else continue;
        const start = p.text.items.len;
        p.text.appendSliceAssumeCapacity(t.as(api.value.Str).bytes());
        const key = p.text.items[start..];
        const line = if (api.coll.vecCount(g) >= 6) api.coll.vecNth(g, 5) else Value.nil;
        if (line.isFix() and line.fix() >= 0) {
            p.lines.put(gpa, @intCast(line.fix()), .{ .key = key, .paint = paint }) catch return api.err.outOfMemory();
        } else p.map.put(gpa, key, paint) catch return api.err.outOfMemory();
    }
    draw.invalidate();
    return .nil;
}

/// (term-write! s): bytes straight to the terminal with the next frame,
/// such as a Kitty graphics command. Only escape sequences belong here.
fn termWrite(args: []Value) E!Value {
    try arity(args, 1, "term-write!");
    term.write(try bytes(args[0], "term-write!"));
    return .nil;
}

/// (sgtg2-active?): true when Tern is publishing directly over SGTG v2 SHM.
fn sgtg2Active(args: []Value) E!Value {
    try arity(args, 0, "sgtg2-active?");
    return Value.bool_(sgtg2_backend.global.isActive());
}

/// (sgtg2-prose! on?): enable proportional Org heading/prose spans on SGTG v2.
fn sgtg2Prose(args: []Value) E!Value {
    try arity(args, 1, "sgtg2-prose!");
    sgtg2_backend.global.prose_mode = args[0].truthy();
    draw.invalidate();
    return .nil;
}

/// (set-doc! handle [[kind line lines depth tone flags indent s0 s1 s2 s3] ...]):
/// what the buffer's lines are, as doc.zig's blocks (kind and tone their
/// names as strings), for SGTG v2 to lay out in place of its cells. Inline
/// style runs in s3 are parsed once here into Doc.runs (doc.Doc.add). Set
/// after the text: an edit since makes the doc stale until it is set again.
/// An empty vector or nil takes the doc away.
fn setDoc(args: []Value) E!Value {
    try arity(args, 2, "set-doc!");
    const s = ed.slot(try handleArg(args[0], "set-doc!")).?;
    const d = &s.doc;
    d.clear();
    if (args[1] == .nil) return .nil;
    const n = @min(api.coll.vecCount(args[1]), doc.max_blocks);
    var i: u32 = 0;
    while (i < n) : (i += 1) {
        const g = api.coll.vecNth(args[1], i);
        if (!g.is(.vector) or api.coll.vecCount(g) < 7) continue;
        const kind_v = api.coll.vecNth(g, 0);
        if (!kind_v.is(.string)) continue;
        const kind = std.meta.stringToEnum(doc.Kind, kind_v.as(api.value.Str).bytes()) orelse continue;
        const tone_v = api.coll.vecNth(g, 4);
        const fix = struct {
            fn of(v: Value, max: u64) u64 {
                return if (v.isFix()) @min(@as(u64, @intCast(@max(v.fix(), 0))), max) else 0;
            }
        }.of;
        const blk: doc.Block = .{
            .kind = kind,
            .tone = if (tone_v.is(.string)) doc.toneOf(tone_v.as(api.value.Str).bytes()) else .none,
            .line = @intCast(fix(api.coll.vecNth(g, 1), std.math.maxInt(u32))),
            .lines = @intCast(fix(api.coll.vecNth(g, 2), std.math.maxInt(u32))),
            .depth = @intCast(fix(api.coll.vecNth(g, 3), 255)),
            .flags = @intCast(fix(api.coll.vecNth(g, 5), 255)),
            .indent = @intCast(fix(api.coll.vecNth(g, 6), 255)),
        };
        var strs: [4][]const u8 = .{ "", "", "", "" };
        const ns = @min(api.coll.vecCount(g) -| 7, 4);
        for (0..ns) |j| {
            const sv = api.coll.vecNth(g, @intCast(7 + j));
            if (sv.is(.string)) strs[j] = sv.as(api.value.Str).bytes();
        }
        d.add(gpa, blk, &strs) catch return api.err.outOfMemory();
    }
    d.finish();
    d.edits = if (s.buf) |b| b.edits else std.math.maxInt(u64);
    return .nil;
}

/// (sgtg2-attach-image! id w h rgba-bytes): upload decoded RGBA image via sealed memfd.
fn sgtg2AttachImage(args: []Value) E!Value {
    try arity(args, 4, "sgtg2-attach-image!");
    const id = std.math.cast(u32, try uint(args[0], "sgtg2-attach-image!")) orelse return fail("tern.core/sgtg2-attach-image!: id out of range", .{});
    const w = std.math.cast(u32, try uint(args[1], "sgtg2-attach-image!")) orelse return fail("tern.core/sgtg2-attach-image!: width out of range", .{});
    const h = std.math.cast(u32, try uint(args[2], "sgtg2-attach-image!")) orelse return fail("tern.core/sgtg2-attach-image!: height out of range", .{});
    const rgba = try bytes(args[3], "sgtg2-attach-image!");
    return Value.bool_(sgtg2_backend.global.attachImageRgba(id, w, h, rgba));
}

/// (windows): each window as {:index :buffer :cursor :x :w :h :y :top :line
/// :last}, in slot order: :top its first line shown, :line the cursor's,
/// :last its buffer's last line (0-based), so a test can tell whether it
/// shows the end.
fn windowList(args: []Value) E!Value {
    try arity(args, 0, "windows");
    var vs: [ed_mod.wins_max]Value = undefined;
    var n: usize = 0;
    for (&ed.wins, 0..) |*w, i| if (w.used) {
        vs[n] = try api.coll.mapFromKvs(&.{
            try api.ns.kw("index"),  fixV(i),
            try api.ns.kw("buffer"), fixV(w.buf.int()),
            try api.ns.kw("cursor"), fixV(w.cursor),
            try api.ns.kw("x"),      fixV(w.x),
            try api.ns.kw("w"),      fixV(w.w),
            try api.ns.kw("h"),      fixV(w.h),
            try api.ns.kw("y"),      fixV(w.y),
            try api.ns.kw("top"),    fixV(w.top),
            try api.ns.kw("line"),   if (ed.buffer(w.buf)) |b| fixV(text.lineOf(b, @min(w.cursor, b.len()))) else .nil,
            try api.ns.kw("last"),   if (ed.buffer(w.buf)) |b| fixV(text.lastLine(b)) else .nil,
        }, false);
        n += 1;
    };
    return api.coll.vectorFrom(vs[0..n]);
}

/// (split-below! rows): the current window split with a new one under
/// it, rows high (mode line included) as the screen resizes; the new one is
/// current and shows the same buffer. A chat's input box.
fn splitBelow(args: []Value) E!Value {
    try arity(args, 1, "split-below!");
    const rows = try uint(args[0], "split-below!");
    ed.splitBelow(@intCast(@min(rows, 1000))) catch return fail("split-below!: too many windows", .{});
    return .nil;
}

/// (split-above! rows): the current window split with a new one over
/// it, rows high (mode line included) as the screen resizes; the new one is
/// current and shows the same buffer. varv's thread list.
fn splitAbove(args: []Value) E!Value {
    try arity(args, 1, "split-above!");
    const rows = try uint(args[0], "split-above!");
    ed.splitAbove(@intCast(@min(rows, 1000))) catch return fail("split-above!: too many windows", .{});
    return .nil;
}

/// (split-left-edge! cols): the whole screen split with a new window at
/// its left edge, cols wide as the screen resizes, beside every window
/// there was; the new one is current and shows the same buffer. A file
/// tree's sidebar.
fn splitLeftEdge(args: []Value) E!Value {
    try arity(args, 1, "split-left-edge!");
    const cols = try uint(args[0], "split-left-edge!");
    ed.splitLeftEdge(@intCast(@min(cols, 1000))) catch return fail("split-left-edge!: too many windows", .{});
    return .nil;
}

/// (reset-undo! handle): buffer handle's undo history dropped; its text
/// now is the only version and counts as saved. A view drawn afresh from
/// the disk (a file tree) cannot be undone into an older drawing.
fn resetUndo(args: []Value) E!Value {
    try arity(args, 1, "reset-undo!");
    const b = ed.buffer(try handleArg(args[0], "reset-undo!")).?;
    b.forgetHistory() catch return api.err.outOfMemory();
    return .nil;
}

/// (scroll-window! i pages): window i paged down (pages > 0) or up, as
/// C-f and C-b page it, whatever the mode and without making it current:
/// two lines stay in view and the cursor moves only as far as it must to
/// stay on screen. Paging down stops with the buffer's last line on the
/// bottom row and the cursor on it, so a view that follows its end (a varv
/// transcript) follows again. The new top line.
fn scrollWindow(args: []Value) E!Value {
    try arity(args, 2, "scroll-window!");
    const i = try uint(args[0], "scroll-window!");
    const pages = try int(args[1], "scroll-window!");
    if (i >= ed_mod.wins_max or !ed.wins[@intCast(i)].used) return fail("scroll-window!: no window {d}", .{i});
    const w = &ed.wins[@intCast(i)];
    const b = ed.buffer(w.buf) orelse return fail("scroll-window!: window {d} has no buffer", .{i});
    const rows: u64 = ed.textRows(w);
    const page: u64 = @max(rows -| 2, 1);
    const last = text.lastLine(b);
    const max_top = (last + 1) -| @max(rows, 1);
    const line = text.lineOf(b, @min(w.cursor, b.len()));
    var to = line;
    const n: u64 = @min(@abs(pages), 1000);
    if (pages > 0) {
        if (w.top + n * page >= max_top) {
            w.top = max_top;
            to = last;
        } else {
            w.top += n * page;
            to = @max(line, w.top);
        }
    } else if (pages < 0) {
        w.top = @min(w.top, max_top) -| n * page;
        to = @min(line, w.top + rows -| 1);
    }
    w.top_skip = 0;
    if (to != line) w.cursor = text.firstNonBlank(b, to);
    return fixV(w.top);
}

/// (select-window! i): window i becomes the current one.
fn selectWindow(args: []Value) E!Value {
    try arity(args, 1, "select-window!");
    const i = try uint(args[0], "select-window!");
    if (i >= ed_mod.wins_max or !ed.wins[@intCast(i)].used) return fail("select-window!: no window {d}", .{i});
    ed.cur = @intCast(i);
    return .nil;
}

/// (set-lang! "org"): the current buffer's language, by name.
fn setLang(args: []Value) E!Value {
    try arity(args, 1, "set-lang!");
    const name = try bytes(args[0], "set-lang!");
    inline for (@typeInfo(ed_mod.Lang).@"enum".field_names, @typeInfo(ed_mod.Lang).@"enum".field_values) |f_name, f_value| {
        if (std.mem.eql(u8, f_name, name)) {
            const s = ed.curSlot();
            s.lang = @fromBackingInt(@intCast(f_value));
            s.sniff = false;
            s.lex_valid = 0;
            s.lex_edits = std.math.maxInt(u64);
            return .nil;
        }
    }
    return fail("set-lang!: no language {s}", .{name});
}

fn diagsAt(args: []Value) E!Value {
    try arity(args, 0, "diags-here");
    const s = ed.curSlot();
    const b = ed.curBuf();
    const l = text.lineOf(b, @min(ed.win().cursor, b.len()));
    var vs: [32]Value = undefined;
    var n: usize = 0;
    for (s.diags.items) |d| if (d.line == l and n < vs.len) {
        vs[n] = try strV(d.msg);
        n += 1;
    };
    return api.coll.vectorFrom(vs[0..n]);
}

/// (deadline! ms): the running code is stopped ms from now (0: no limit).
fn deadline(args: []Value) E!Value {
    try arity(args, 1, "deadline!");
    const ms = try int(args[0], "deadline!");
    api.fiber.deadline_ms = if (ms <= 0) 0 else sys.milliTimestamp() + ms;
    return .nil;
}

const AsyncWriter = struct {
    const Job = struct { path: []u8, data: ?[]u8 };

    var mu: sys.Mutex = .{};
    var cond: sys.Condition = .{};
    var done_cond: sys.Condition = .{};
    var queue: std.ArrayList(Job) = .empty;
    var started = false;
    var busy = false;

    fn enqueue(path: []const u8, data: ?[]const u8) !void {
        const path_copy = try gpa.dupe(u8, path);
        errdefer gpa.free(path_copy);
        const data_copy: ?[]u8 = if (data) |d| try gpa.dupe(u8, d) else null;
        errdefer if (data_copy) |d| gpa.free(d);

        mu.lock();
        defer mu.unlock();
        // Coalesce latest-wins per path so rapid typing while disk is busy
        // never queues redundant writes.
        for (queue.items) |*j| {
            if (std.mem.eql(u8, j.path, path_copy)) {
                if (j.data) |old| gpa.free(old);
                j.data = data_copy;
                gpa.free(path_copy);
                cond.signal();
                return;
            }
        }
        try queue.append(gpa, .{ .path = path_copy, .data = data_copy });
        if (!started) {
            const th = try std.Thread.spawn(.{}, workerLoop, .{});
            th.detach();
            started = true;
        }
        cond.signal();
    }

    fn flush(timeout_ms: u64) bool {
        mu.lock();
        defer mu.unlock();
        if (!started) return true;
        const deadline_ns = sys.monotonicNs() + timeout_ms * std.time.ns_per_ms;
        while (queue.items.len > 0 or busy) {
            const now = sys.monotonicNs();
            if (now >= deadline_ns) return false;
            done_cond.timedWait(&mu, deadline_ns - now) catch return (queue.items.len == 0 and !busy);
        }
        return true;
    }

    fn writeAtomic(path: []const u8, data: []const u8) void {
        if (std.fs.path.dirname(path)) |dir| {
            std.Io.Dir.cwd().createDirPath(sys.io(), dir) catch {};
        }
        var path_buf: [std.fs.max_path_bytes]u8 = undefined;
        var tmp_buf: [std.fs.max_path_bytes]u8 = undefined;
        if (path.len + 5 > path_buf.len) return;
        @memcpy(path_buf[0..path.len], path);
        path_buf[path.len] = 0;
        @memcpy(tmp_buf[0..path.len], path);
        @memcpy(tmp_buf[path.len .. path.len + 4], ".tmp");
        tmp_buf[path.len + 4] = 0;
        const path_z: [*:0]const u8 = @ptrCast(&path_buf);
        const tmp_z: [*:0]const u8 = @ptrCast(&tmp_buf);

        const open_rc = std.os.linux.open(tmp_z, .{ .ACCMODE = .WRONLY, .CREAT = true, .TRUNC = true, .CLOEXEC = true }, 0o600);
        if (std.os.linux.errno(open_rc) != .SUCCESS) return;
        const fd: i32 = @intCast(open_rc);
        const is_reg = if (sys.fstat(fd)) |st| (st.mode & std.os.linux.S.IFMT) == std.os.linux.S.IFREG else |_| false;
        var off: usize = 0;
        var ok = true;
        while (off < data.len) {
            const rc = std.os.linux.write(fd, data[off..].ptr, data.len - off);
            const e = std.os.linux.errno(rc);
            if (e == .INTR) continue;
            if (e != .SUCCESS or rc == 0) {
                ok = false;
                break;
            }
            off += rc;
        }
        _ = std.os.linux.close(fd);
        if (ok and is_reg) {
            _ = std.os.linux.rename(tmp_z, path_z);
        }
    }

    fn unlinkPath(path: []const u8) void {
        var path_buf: [std.fs.max_path_bytes]u8 = undefined;
        if (path.len + 1 > path_buf.len) return;
        @memcpy(path_buf[0..path.len], path);
        path_buf[path.len] = 0;
        _ = std.os.linux.unlink(@ptrCast(&path_buf));
    }

    fn workerLoop() void {
        while (true) {
            mu.lock();
            while (queue.items.len == 0) {
                busy = false;
                done_cond.broadcast();
                cond.wait(&mu);
            }
            const job = queue.orderedRemove(0);
            busy = true;
            mu.unlock();

            if (job.data) |data| {
                writeAtomic(job.path, data);
                gpa.free(data);
            } else {
                unlinkPath(job.path);
            }
            gpa.free(job.path);
        }
    }
};

/// (write-file-async! path text): atomically write text to path (or delete
/// path when text is nil) on a dedicated background OS thread so typing never
/// stalls on disk I/O. Repeated calls for the same path coalesce latest-wins.
fn writeFileAsync(args: []Value) E!Value {
    try arity(args, 2, "write-file-async!");
    const path = try bytes(args[0], "write-file-async!");
    const data: ?[]const u8 = if (args[1] == .nil) null else try bytes(args[1], "write-file-async!");
    AsyncWriter.enqueue(path, data) catch return api.err.outOfMemory();
    return .nil;
}

/// (flush-writes! timeout-ms): wait up to timeout-ms for queued async disk
/// writes to finish; returns true when drained, false on timeout.
fn flushWrites(args: []Value) E!Value {
    try arity(args, 1, "flush-writes!");
    const ms = try uint(args[0], "flush-writes!");
    return Value.bool_(AsyncWriter.flush(ms));
}

fn leaveTerminal(args: []Value) E!Value {
    try arity(args, 0, "leave-terminal!");
    _ = AsyncWriter.flush(1000);
    if (in_terminal) term.leave();
    in_terminal = false;
    // Every clean exit comes here: give kaj panes back their terminals.
    sgtg2_backend.pair.deinit();
    sgtg2_backend.global.deinit();
    return .nil;
}

fn enterTerminal(args: []Value) E!Value {
    try arity(args, 0, "enter-terminal!");
    if (!in_terminal) term.enter() catch return fail("not a terminal", .{});
    in_terminal = true;
    draw.invalidate();
    return .nil;
}

/// (exec! path argv): this process becomes the program at path, run with
/// argv (a vector of strings, argv[0] first) and this environment: Tern's
/// restart in place (SPC q r), same pid and terminal. The terminal is left
/// first, and every descriptor past stdio closes on exec, so sockets and
/// language servers' pipes do not leak into the new Tern. Returns only when
/// exec fails, with the terminal entered again.
fn execBang(args: []Value) E!Value {
    try arity(args, 2, "exec!");
    const path = try bytes(args[0], "exec!");
    const v = args[1];
    if (!v.is(.vector)) return fail("exec!: argv must be a vector", .{});
    const n = api.coll.vecCount(v);
    if (n == 0 or n > 256) return fail("exec!: argv has {d} strings", .{n});
    var arena = std.heap.ArenaAllocator.init(gpa);
    defer arena.deinit();
    const a = arena.allocator();
    const argv = a.allocSentinel(?[*:0]const u8, n, null) catch return api.err.outOfMemory();
    for (0..n) |i| {
        const s = api.coll.vecNth(v, @intCast(i));
        if (!s.is(.string)) return fail("exec!: argv must hold strings", .{});
        argv[i] = (a.dupeSentinel(u8, s.as(api.value.Str).bytes(), 0) catch return api.err.outOfMemory()).ptr;
    }
    const path_z = a.dupeSentinel(u8, path, 0) catch return api.err.outOfMemory();
    sys.accessZ(path_z, std.posix.X_OK) catch return fail("exec!: {s} is not executable", .{path});
    _ = AsyncWriter.flush(1000);
    const was = in_terminal;
    if (in_terminal) term.leave();
    in_terminal = false;
    // The new Tern cannot bind KAJ_NATIVE_FD again (closed on exec): detach
    // so its panes draw the terminals they will write to.
    sgtg2_backend.pair.deinit();
    sgtg2_backend.global.deinit();
    // CLOSE_RANGE_CLOEXEC (4): mark, not close, so a failed exec loses nothing.
    _ = std.os.linux.syscall3(.close_range, 3, std.math.maxInt(u32), 4);
    const err = sys.execveZ(path_z, argv, sys.environZ());
    if (was) {
        term.enter() catch {};
        in_terminal = true;
        draw.invalidate();
    }
    return fail("exec!: {s}: {s}", .{ path, @errorName(err) });
}

fn register(args: []Value) E!Value {
    try arity(args, 1, "register");
    const c = try bytes(args[0], "register");
    if (c.len == 0) return .nil;
    const i = Editor.regIndex(c[0]) orelse return .nil;
    vim.syncClipboard(i);
    return strV(ed.reg(i).text);
}

/// (paste-text): the last bracketed paste's text, for a reader that got
/// the <paste> key (a popup's line).
fn pasteTextV(args: []Value) E!Value {
    try arity(args, 0, "paste-text");
    return strV(term.paste.items);
}

/// (paste! s): s becomes the last bracketed paste's text, so a <paste>
/// key fed after it pastes s, as Cmd+V would (tests, scripts).
fn setPaste(args: []Value) E!Value {
    try arity(args, 1, "paste!");
    const s = try bytes(args[0], "paste!");
    term.paste.clearRetainingCapacity();
    term.paste.appendSlice(gpa, s) catch return api.err.outOfMemory();
    return .nil;
}

fn setRegister(args: []Value) E!Value {
    try arity(args, 2, "set-register!");
    const c = try bytes(args[0], "set-register!");
    if (c.len == 0) return .nil;
    const i = Editor.regIndex(c[0]) orelse return .nil;
    const s = try bytes(args[1], "set-register!");
    ed.setReg(i, if (std.mem.endsWith(u8, s, "\n")) .line else .char, s, 0, false) catch return api.err.outOfMemory();
    return .nil;
}

fn option(args: []Value) E!Value {
    try arity(args, 1, "option");
    const name = try bytes(args[0], "option");
    inline for (@typeInfo(ed_mod.Options).@"struct".field_names, @typeInfo(ed_mod.Options).@"struct".field_types) |f_name, f_type| {
        if (std.mem.eql(u8, f_name, name)) {
            const x = @field(ed.opts, f_name);
            return if (f_type == bool) Value.bool_(x) else fixV(x);
        }
    }
    return .nil;
}

fn lsp(args: []Value) E!Value {
    // (utf16-col line byte-col): a byte column as UTF-16 units, for LSP.
    try arity(args, 2, "utf16-col");
    const b = ed.curBuf();
    const l = @min(try uint(args[0], "utf16-col"), text.lastLine(b));
    const s = text.start(b, l);
    const end = @min(s + try uint(args[1], "utf16-col"), text.nul(b, l));
    var units: u64 = 0;
    var p = s;
    while (p < end) {
        const c = text.charAt(b, p);
        units += if (c.cp >= 0x10000) 2 else 1;
        p += c.len;
    }
    return fixV(units);
}

fn byteCol(args: []Value) E!Value {
    // (byte-col line utf16-col): the inverse of utf16-col.
    try arity(args, 2, "byte-col");
    const b = ed.curBuf();
    const l = @min(try uint(args[0], "byte-col"), text.lastLine(b));
    const want = try uint(args[1], "byte-col");
    const s = text.start(b, l);
    const n = text.nul(b, l);
    var units: u64 = 0;
    var p = s;
    while (p < n and units < want) {
        const c = text.charAt(b, p);
        units += if (c.cp >= 0x10000) 2 else 1;
        p += c.len;
    }
    return fixV(p - s);
}

// Org: the parser, its edits and folds, for tern.mod.org.

/// (org-line s): s parsed, {:kind :heading :level 2 :todo "TODO" ...},
/// every part a string that print joins back into s.
fn orgLine(args: []Value) E!Value {
    try arity(args, 1, "org-line");
    const l = org.parse(try bytes(args[0], "org-line"));
    var kvs: [26]Value = undefined;
    kvs[0] = try api.ns.kw("kind");
    kvs[1] = try api.ns.kw(@tagName(l.kind));
    kvs[2] = try api.ns.kw("level");
    kvs[3] = fixV(l.level);
    var n: usize = 4;
    inline for (.{ "lead", "mark", "sep1", "todo", "sep2", "prio", "sep3", "body", "gap", "tags", "trail" }) |f| {
        kvs[n] = try api.ns.kw(f);
        kvs[n + 1] = try strV(@field(l, f));
        n += 2;
    }
    return api.coll.mapFromKvs(kvs[0..n], false);
}

/// (org-edit s op arg): s with one part changed and the rest kept, byte
/// for byte: op "level" (a number), "todo" (a keyword or checkbox, ""
/// for none), "tags" (":a:b:"), "lead" (an item's indent).
fn orgEdit(args: []Value) E!Value {
    try arity(args, 3, "org-edit");
    const s = try bytes(args[0], "org-edit");
    const op = try bytes(args[1], "org-edit");
    const l = org.parse(s);
    const r = if (std.mem.eql(u8, op, "level"))
        org.setLevel(l, @intCast(@min(try uint(args[2], "org-edit"), 1000)))
    else if (std.mem.eql(u8, op, "todo"))
        org.setTodo(l, try bytes(args[2], "org-edit"))
    else if (std.mem.eql(u8, op, "tags"))
        org.setTags(l, try bytes(args[2], "org-edit"))
    else if (std.mem.eql(u8, op, "lead"))
        org.setLead(l, try bytes(args[2], "org-edit"))
    else
        return fail("org-edit: no edit {s}", .{op});
    const out = org.printAlloc(gpa, r) catch return api.err.outOfMemory();
    defer gpa.free(out);
    return strV(out);
}

/// (org-next-todo kw back?): the keyword after kw in its sequence ("" for
/// none), or before it.
fn orgNextTodo(args: []Value) E!Value {
    try arity(args, 2, "org-next-todo");
    return strV(org.nextTodo(try bytes(args[0], "org-next-todo"), args[1].truthy()));
}

/// (org-align-table [row ...]): the rows as org-table-align leaves them.
fn orgAlignTable(args: []Value) E!Value {
    try arity(args, 1, "org-align-table");
    const n = api.coll.vecCount(args[0]);
    if (n > 100_000) return fail("org-align-table: too many rows", .{});
    const rows = gpa.alloc([]const u8, n) catch return api.err.outOfMemory();
    defer gpa.free(rows);
    for (rows, 0..) |*r, i| r.* = try bytes(api.coll.vecNth(args[0], @intCast(i)), "org-align-table");
    const out = org.alignTable(gpa, rows) catch return api.err.outOfMemory();
    defer {
        for (out) |o| gpa.free(o);
        gpa.free(out);
    }
    const vs = gpa.alloc(Value, n) catch return api.err.outOfMemory();
    defer gpa.free(vs);
    for (out, 0..) |o, i| vs[i] = try strV(o);
    return api.coll.vectorFrom(vs);
}

/// (org-headings): the current buffer's headings, [[line level] ...].
fn orgHeadings(args: []Value) E!Value {
    try arity(args, 0, "org-headings");
    var hs: std.ArrayList([2]u64) = .empty;
    defer hs.deinit(gpa);
    org.headings(ed.curBuf(), &hs, gpa) catch return api.err.outOfMemory();
    const vs = gpa.alloc(Value, hs.items.len) catch return api.err.outOfMemory();
    defer gpa.free(vs);
    for (hs.items, 0..) |h, i| vs[i] = try api.coll.vectorFrom(&.{ fixV(h[0]), fixV(h[1]) });
    return api.coll.vectorFrom(vs);
}

fn foldKind(v: Value, name: []const u8) E!org.FoldKind {
    const k = try bytes(v, name);
    return std.meta.stringToEnum(org.FoldKind, k) orelse fail("{s}: kind is subtree, body or block, not {s}", .{ name, k });
}

/// (fold! line kind): closes a fold of kind ("subtree", "body",
/// "block") at line in the current buffer; false when it would hide nothing.
fn foldBang(args: []Value) E!Value {
    try arity(args, 2, "fold!");
    const ok = ed.foldClose(ed.win().buf, try uint(args[0], "fold!"), try foldKind(args[1], "fold!")) catch return api.err.outOfMemory();
    return Value.bool_(ok);
}

/// (unfold! line): opens the folds on line; whether there were any.
fn unfoldBang(args: []Value) E!Value {
    try arity(args, 1, "unfold!");
    return Value.bool_(ed.foldOpen(ed.win().buf, try uint(args[0], "unfold!")));
}

fn unfoldAll(args: []Value) E!Value {
    try arity(args, 0, "unfold-all!");
    ed.foldClear(ed.win().buf);
    return .nil;
}

/// (folds): the current buffer's closed folds, [[line kind] ...].
fn foldList(args: []Value) E!Value {
    try arity(args, 0, "folds");
    const b = ed.curBuf();
    const vs = gpa.alloc(Value, b.folds.items.len) catch return api.err.outOfMemory();
    defer gpa.free(vs);
    for (b.folds.items, 0..) |f, i| {
        const kind: org.FoldKind = @fromBackingInt(@intCast(f.kind));
        vs[i] = try api.coll.vectorFrom(&.{ fixV(text.lineOf(b, @min(f.pos, b.len()))), try strV(@tagName(kind)) });
    }
    return api.coll.vectorFrom(vs);
}

/// (fold-range line kind): [first last], the lines a fold of kind at line
/// would hide, or nil.
fn foldRange(args: []Value) E!Value {
    try arity(args, 2, "fold-range");
    const r = org.foldRange(ed.curBuf(), try uint(args[0], "fold-range"), try foldKind(args[1], "fold-range")) orelse return .nil;
    return api.coll.vectorFrom(&.{ fixV(r.a), fixV(r.z) });
}

const Entry = struct { name: []const u8, f: *const api.value.NativeFn };
const entries = [_]Entry{
    .{ .name = "read-key", .f = readKey },
    .{ .name = "org-line", .f = orgLine },
    .{ .name = "org-edit", .f = orgEdit },
    .{ .name = "org-next-todo", .f = orgNextTodo },
    .{ .name = "org-align-table", .f = orgAlignTable },
    .{ .name = "org-headings", .f = orgHeadings },
    .{ .name = "fold!", .f = foldBang },
    .{ .name = "unfold!", .f = unfoldBang },
    .{ .name = "unfold-all!", .f = unfoldAll },
    .{ .name = "folds", .f = foldList },
    .{ .name = "fold-range", .f = foldRange },
    .{ .name = "feed", .f = feed },
    .{ .name = "feed-keys", .f = feedKeys },
    .{ .name = "redraw", .f = redraw },
    .{ .name = "invalidate", .f = invalidate },
    .{ .name = "bytes-written", .f = bytesWritten },
    .{ .name = "mode", .f = mode },
    .{ .name = "state", .f = state },
    .{ .name = "key-name", .f = keyName },
    .{ .name = "parse-key", .f = parseKey },
    .{ .name = "message", .f = message },
    .{ .name = "error-message", .f = errorMessage },
    .{ .name = "message-state", .f = messageState },
    .{ .name = "clear-message!", .f = clearMessage },
    .{ .name = "take-request", .f = takeRequest },
    .{ .name = "ex", .f = exCmd },
    .{ .name = "quit?", .f = quitP },
    .{ .name = "sexp", .f = lispCmd },
    .{ .name = "sexp-commands", .f = sexpCommands },
    .{ .name = "cursor", .f = cursor },
    .{ .name = "set-cursor!", .f = setCursor },
    .{ .name = "line-col", .f = lineCol },
    .{ .name = "pos", .f = posOf },
    .{ .name = "text", .f = textRange },
    .{ .name = "buf-len", .f = bufLen },
    .{ .name = "edits", .f = editCount },
    .{ .name = "line-count", .f = lineCount },
    .{ .name = "take-change!", .f = takeChange },
    .{ .name = "line-text", .f = lineText },
    .{ .name = "insert!", .f = insertText },
    .{ .name = "delete!", .f = deleteText },
    .{ .name = "commit!", .f = commit },
    .{ .name = "current-buffer", .f = currentBuffer },
    .{ .name = "buffers", .f = buffers },
    .{ .name = "show-buffer!", .f = showBuffer },
    .{ .name = "open!", .f = openFile },
    .{ .name = "scratch!", .f = scratchBuf },
    .{ .name = "readonly!", .f = setReadonly },
    .{ .name = "kill-buffer!", .f = killBuffer },
    .{ .name = "cwd", .f = cwd },
    .{ .name = "window", .f = window },
    .{ .name = "popup!", .f = popup },
    .{ .name = "status!", .f = statusExtra },
    .{ .name = "set-face!", .f = setFace },
    .{ .name = "size", .f = termSize },
    .{ .name = "set-diags!", .f = setDiags },
    .{ .name = "set-gutter!", .f = setGutter },
    .{ .name = "append!", .f = appendText },
    .{ .name = "set-text!", .f = setText },
    .{ .name = "set-images!", .f = setImages },
    .{ .name = "set-paints!", .f = setPaints },
    .{ .name = "term-write!", .f = termWrite },
    .{ .name = "sgtg2-active?", .f = sgtg2Active },
    .{ .name = "sgtg2-prose!", .f = sgtg2Prose },
    .{ .name = "set-doc!", .f = setDoc },
    .{ .name = "sgtg2-attach-image!", .f = sgtg2AttachImage },
    .{ .name = "set-lang!", .f = setLang },
    .{ .name = "windows", .f = windowList },
    .{ .name = "wake!", .f = wake },
    .{ .name = "pair-listen!", .f = pairListen },
    .{ .name = "pair-accept!", .f = pairAccept },
    .{ .name = "pair-input!", .f = pairInput },
    .{ .name = "pair-conn!", .f = pairConn },
    .{ .name = "pair-detach!", .f = pairDetach },
    .{ .name = "pair-close!", .f = pairClose },
    .{ .name = "pair", .f = pairInfo },
    .{ .name = "select-window-raw!", .f = selectWindow },
    .{ .name = "select-window!", .f = selectWindow },
    .{ .name = "scroll-window!", .f = scrollWindow },
    .{ .name = "split-below!", .f = splitBelow },
    .{ .name = "split-above!", .f = splitAbove },
    .{ .name = "split-left-edge!", .f = splitLeftEdge },
    .{ .name = "reset-undo!", .f = resetUndo },
    .{ .name = "diags-here", .f = diagsAt },
    .{ .name = "deadline!", .f = deadline },
    .{ .name = "leave-terminal!", .f = leaveTerminal },
    .{ .name = "enter-terminal!", .f = enterTerminal },
    .{ .name = "write-file-async!", .f = writeFileAsync },
    .{ .name = "flush-writes!", .f = flushWrites },
    .{ .name = "exec!", .f = execBang },
    .{ .name = "register", .f = register },
    .{ .name = "set-register!", .f = setRegister },
    .{ .name = "paste-text", .f = pasteTextV },
    .{ .name = "paste!", .f = setPaste },
    .{ .name = "option", .f = option },
    .{ .name = "utf16-col", .f = lsp },
    .{ .name = "byte-col", .f = byteCol },
};

pub fn define() !void {
    const n = try api.ns.findOrCreateNs(try api.ns.intern(null, "tern.core"));
    for (entries) |e| {
        _ = try api.ns.defNative(n, e.name, try api.builtins.makeNative(e.name, e.f));
    }
}
