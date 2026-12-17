//! A buffer: a file's text as a piece tree, its undo tree of versions,
//! and its marks.
//!
//! Edits between two commits make one undo step, as an insert-mode visit
//! or one Vim command does. A version is a root; undo moves to the parent
//! and redo to the child visited last, so no branch is ever lost.
const std = @import("std");
const sys = @import("sys");
const assert = std.debug.assert;
const piece = @import("piece.zig");
const Node = piece.Node;

pub const marks_max = 64;
pub const versions_max = 100_000;
pub const file_bytes_max: u64 = std.math.maxInt(u32);
/// Files this big or bigger are mapped instead of read.
pub const mmap_min_bytes: u64 = 4 << 20;
const none = std.math.maxInt(u32);

pub const Version = struct {
    root: *Node,
    parent: u32,
    /// The child redo goes to: the one made or visited last.
    redo: u32 = none,
    /// Where the change began, which undo and redo put the cursor near.
    at: u64,
    /// The cursor's line and byte column when the change began: undo and
    /// redo return there when it is on the first changed line, as Vim.
    cursor_line: u64 = 0,
    cursor_col: u64 = 0,
    seq: u32,
    time_ms: i64,
};

pub const Mark = struct { pos: u64 = 0, set: bool = false };

/// A fold: the start of the line it hangs on, moved by edits like a mark,
/// and its kind (org.FoldKind); the lines it hides come from the text.
pub const Fold = struct { pos: u64, kind: u8 };

pub const Buffer = struct {
    pool: *piece.Pool,
    store: piece.Store,
    root: *Node,
    versions: std.ArrayList(Version) = .empty,
    head: u32 = 0,
    /// The smallest position an uncommitted edit touched.
    pending_at: ?u64 = null,
    /// The cursor (line, column) the editor says a change starts from;
    /// kept for the version when the first edit of a step comes.
    cursor_hint: [2]u64 = .{ 0, 0 },
    pending_cursor: [2]u64 = .{ 0, 0 },
    saved_root: *Node,
    path: ?[]u8 = null,
    marks: [marks_max]Mark = @splat(.{}),
    /// Counts every edit, so views and lexers know what changed.
    edits: u64 = 0,
    /// The lowest line changed since the lexer last caught up.
    dirty_line: u64 = 0,
    /// What changed since a language server last took it (takeChange):
    /// bytes before change_lo and the last change_tail bytes are as it
    /// was sent. A new buffer has all of it changed.
    change_lo: u64 = 0,
    change_tail: u64 = 0,
    mtime_ns: i128 = 0,
    readonly: bool = false,
    /// Line anchors for :g, moved by edits like marks; a deleted line's
    /// anchor becomes gone.
    anchors: std.ArrayList(u64) = .empty,
    /// Closed folds. A fold whose line is deleted goes with it.
    folds: std.ArrayList(Fold) = .empty,
    /// Counts changes to folds, so views know to work out the lines again.
    fold_gen: u64 = 0,
    pub const gone = std.math.maxInt(u64);

    const gpa = std.heap.page_allocator;

    pub fn tree(b: *const Buffer) piece.Tree {
        return .{ .pool = b.pool, .store = @constCast(&b.store) };
    }

    pub fn initBytes(pool: *piece.Pool, bytes: []u8, owned: bool) !*Buffer {
        const b = try gpa.create(Buffer);
        b.* = .{ .pool = pool, .store = try piece.Store.init(bytes, owned), .root = undefined, .saved_root = undefined };
        b.root = try b.tree().fromOriginal();
        b.saved_root = pool.retain(b.root);
        try b.versions.append(gpa, .{ .root = pool.retain(b.root), .parent = none, .at = 0, .seq = 0, .time_ms = sys.milliTimestamp() });
        return b;
    }

    /// Reads the file once into a block the buffer owns (not a mapping:
    /// a truncated mapped file would kill the editor). A
    /// missing file is an empty buffer that will create it on save.
    pub fn open(pool: *piece.Pool, path: []const u8) !*Buffer {
        var mtime: i128 = 0;
        const bytes: []u8 = blk: {
            const f = std.Io.Dir.cwd().openFile(sys.io(), path, .{}) catch |e| switch (e) {
                error.FileNotFound => break :blk &.{},
                else => return e,
            };
            defer f.close(sys.io());
            const st = try f.stat(sys.io());
            if (st.size > file_bytes_max) return error.FileTooBig;
            mtime = st.mtime.toNanoseconds();
            // A big file is mapped, not copied: its pages come from the
            // page cache as the piece tree's original block (zero copy).
            // Small files are read, so a file truncated in place under us
            // cannot fault.
            if (st.size >= mmap_min_bytes) {
                const m = try std.posix.mmap(null, st.size, .{ .READ = true }, .{ .TYPE = .PRIVATE }, f.handle, 0);
                break :blk @constCast(m[0..st.size]);
            }
            const buf = try gpa.alloc(u8, st.size);
            const n = try f.readPositionalAll(sys.io(), buf, 0);
            break :blk buf[0..n];
        };
        const b = try initBytes(pool, bytes, bytes.len > 0);
        b.path = try gpa.dupe(u8, path);
        b.mtime_ns = mtime;
        return b;
    }

    pub fn deinit(b: *Buffer) void {
        for (b.versions.items) |v| b.pool.release(v.root);
        b.versions.deinit(gpa);
        b.anchors.deinit(gpa);
        b.folds.deinit(gpa);
        b.pool.release(b.root);
        b.pool.release(b.saved_root);
        b.store.deinit();
        if (b.path) |p| gpa.free(p);
        gpa.destroy(b);
    }

    pub fn len(b: *const Buffer) u64 {
        return b.root.total().bytes;
    }
    pub fn lines(b: *const Buffer) u64 {
        return b.root.total().nl + 1;
    }
    pub fn lineStart(b: *const Buffer, k: u64) u64 {
        return b.tree().lineStart(b.root, k);
    }
    /// The position of line k's newline, or the end of the text.
    pub fn lineEnd(b: *const Buffer, k: u64) u64 {
        if (k + 1 >= b.lines()) return b.len();
        return b.lineStart(k + 1) - 1;
    }
    pub fn lineOf(b: *const Buffer, pos: u64) u64 {
        return b.tree().lineOf(b.root, pos);
    }
    pub fn byteAt(b: *const Buffer, pos: u64) u8 {
        if (pos >= b.len()) return 0;
        const p = b.tree().pieceAt(b.root, pos).?;
        return p.slice[@intCast(pos - p.start)];
    }
    pub fn read(b: *const Buffer, from: u64, out: []u8) []u8 {
        const n = b.tree().read(b.root, from, out);
        return out[0..n];
    }
    pub fn dirty(b: *const Buffer) bool {
        return b.root != b.saved_root;
    }

    /// The text as it is now counts as saved: a view the editor redraws is
    /// never dirty. The saved root is held, as on a save.
    pub fn markClean(b: *Buffer) void {
        b.pool.release(b.saved_root);
        b.saved_root = b.pool.retain(b.root);
    }

    fn touch(b: *Buffer, pos: u64) void {
        if (b.pending_at == null) b.pending_cursor = b.cursor_hint;
        b.pending_at = if (b.pending_at) |p| @min(p, pos) else pos;
        b.edits += 1;
        b.dirty_line = @min(b.dirty_line, b.lineOf(@min(pos, b.len())));
    }

    /// A read-only buffer refuses edits, undo and redo (Vim's E21); the
    /// views that write one (append!, set-text!) lift it for their write.
    pub fn insert(b: *Buffer, pos: u64, text: []const u8) !void {
        if (text.len == 0) return;
        if (b.readonly) return error.ReadOnly;
        assert(pos <= b.len());
        // An insert that starts with a newline changes the lines after it.
        b.touch(if (text[0] == '\n') pos + 1 else pos);
        const r = try b.tree().insert(b.root, pos, text);
        b.pool.release(b.root);
        b.root = r;
        b.change_lo = @min(b.change_lo, pos);
        b.change_tail = @min(b.change_tail, b.len() - (pos + text.len));
        // A mark at pos moves when the text inserted there ends a line:
        // the mark's line moved down.
        const nl_end = text[text.len - 1] == '\n';
        for (&b.marks) |*m| {
            if (m.set and (m.pos > pos or (m.pos == pos and nl_end))) m.pos += text.len;
        }
        for (b.folds.items) |*f| {
            if (f.pos > pos or (f.pos == pos and nl_end)) f.pos += text.len;
        }
        for (b.anchors.items) |*a| {
            if (a.* != gone and (a.* > pos or (a.* == pos and nl_end))) a.* += text.len;
        }
    }

    pub fn delete(b: *Buffer, pos: u64, n: u64) !void {
        if (n == 0) return;
        if (b.readonly) return error.ReadOnly;
        assert(pos + n <= b.len());
        // Deleting line l's newline joins the next line to it: the state at
        // the next line's start changes too, so the dirty line is l.
        b.touch(pos);
        const r = try b.tree().delete(b.root, pos, n);
        b.pool.release(b.root);
        b.root = r;
        b.change_lo = @min(b.change_lo, pos);
        b.change_tail = @min(b.change_tail, b.len() - pos);
        for (&b.marks) |*m| {
            if (!m.set or m.pos <= pos) continue;
            m.pos = if (m.pos < pos + n) pos else m.pos - n;
        }
        for (b.anchors.items) |*a| {
            if (a.* == gone or a.* < pos) continue;
            a.* = if (a.* < pos + n) gone else a.* - n;
        }
        var kept: usize = 0;
        for (b.folds.items) |f| {
            if (f.pos >= pos and f.pos < pos + n) continue;
            b.folds.items[kept] = .{ .pos = if (f.pos >= pos + n) f.pos - n else f.pos, .kind = f.kind };
            kept += 1;
        }
        if (kept != b.folds.items.len) b.fold_gen += 1;
        b.folds.shrinkRetainingCapacity(kept);
    }

    /// Ends an undo step: the edits since the last commit become one
    /// version. Nothing happens when nothing changed.
    pub fn commit(b: *Buffer) !void {
        const at = b.pending_at orelse return;
        b.pending_at = null;
        if (b.root == b.versions.items[b.head].root) return;
        if (b.versions.items.len >= versions_max) return error.HistoryFull;
        const idx: u32 = @intCast(b.versions.items.len);
        try b.versions.append(gpa, .{ .root = b.pool.retain(b.root), .parent = b.head, .at = at, .cursor_line = b.pending_cursor[0], .cursor_col = b.pending_cursor[1], .seq = idx, .time_ms = sys.milliTimestamp() });
        b.versions.items[b.head].redo = idx;
        b.head = idx;
    }

    fn moveTo(b: *Buffer, idx: u32) void {
        const r = b.pool.retain(b.versions.items[idx].root);
        b.pool.release(b.root);
        b.root = r;
        b.head = idx;
        b.edits += 1;
        b.dirty_line = 0;
        b.change_lo = 0;
        b.change_tail = 0;
    }

    /// The changed bytes since the last call, [lo, len - tail), or null;
    /// then nothing counts as changed.
    pub fn takeChange(b: *Buffer) ?[2]u64 {
        if (b.change_lo == std.math.maxInt(u64)) return null;
        const lo = @min(b.change_lo, b.len());
        const hi = b.len() - @min(b.change_tail, b.len() - lo);
        b.change_lo = std.math.maxInt(u64);
        b.change_tail = std.math.maxInt(u64);
        return .{ lo, hi };
    }

    /// Drops every version but the text now, which becomes the only one and
    /// counts as saved: a view drawn afresh from the disk cannot be undone
    /// into an older drawing.
    pub fn forgetHistory(b: *Buffer) !void {
        b.pending_at = null;
        for (b.versions.items) |v| b.pool.release(v.root);
        b.versions.clearRetainingCapacity();
        try b.versions.append(gpa, .{ .root = b.pool.retain(b.root), .parent = none, .at = 0, .seq = 0, .time_ms = sys.milliTimestamp() });
        b.head = 0;
        b.markClean();
    }

    pub const Step = struct { at: u64, line: u64, col: u64 };

    /// Back one version; where the undone change began and the cursor it
    /// started from, or null at the oldest version.
    pub fn undo(b: *Buffer) !?Step {
        if (b.readonly) return error.ReadOnly;
        try b.commit();
        const v = b.versions.items[b.head];
        if (v.parent == none) return null;
        b.versions.items[v.parent].redo = b.head;
        b.moveTo(v.parent);
        return .{ .at = v.at, .line = v.cursor_line, .col = v.cursor_col };
    }

    pub fn redo(b: *Buffer) !?Step {
        if (b.readonly) return error.ReadOnly;
        try b.commit();
        const next = b.versions.items[b.head].redo;
        if (next == none) return null;
        b.moveTo(next);
        const v = b.versions.items[next];
        return .{ .at = v.at, .line = v.cursor_line, .col = v.cursor_col };
    }

    /// Writes the pieces where they lie with writev into a temporary file
    /// beside the target, syncs it and renames it over (precious save).
    pub fn save(b: *Buffer, path_opt: ?[]const u8) !void {
        const path = path_opt orelse b.path orelse return error.NoFileName;
        var tmp_buf: [std.fs.max_path_bytes]u8 = undefined;
        const tmp = try std.fmt.bufPrint(&tmp_buf, "{s}.tern-save~", .{path});
        const perm: std.Io.File.Permissions = blk: {
            const st = std.Io.Dir.cwd().statFile(sys.io(), path, .{}) catch break :blk .fromMode(0o644);
            break :blk .fromMode(st.permissions.toMode() & 0o7777);
        };
        {
            const f = try std.Io.Dir.cwd().createFile(sys.io(), tmp, .{ .permissions = perm });
            defer f.close(sys.io());
            const W = struct {
                f: std.Io.File,
                iov: [64]std.posix.iovec_const = undefined,
                n: usize = 0,
                fn flush(w: *@This()) !void {
                    if (w.n == 0) return;
                    try sys.writevAll(w.f.handle, w.iov[0..w.n]);
                    w.n = 0;
                }
                fn add(w: *@This(), s: []const u8) !void {
                    w.iov[w.n] = .{ .base = s.ptr, .len = s.len };
                    w.n += 1;
                    if (w.n == w.iov.len) try w.flush();
                }
            };
            var w = W{ .f = f };
            try b.tree().each(b.root, &w, W.add);
            // 'fixeol', as Vim: a text that does not end its last line
            // gets a newline on disk.
            const n = b.len();
            if (n > 0 and b.byteAt(n - 1) != '\n') try w.add("\n");
            try w.flush();
            try f.sync(sys.io());
        }
        try std.Io.Dir.rename(.cwd(), tmp, .cwd(), path, sys.io());
        if (path_opt) |p| {
            if (b.path) |old| gpa.free(old);
            b.path = try gpa.dupe(u8, p);
        }
        // The saved root is held, so its address cannot be reused by a
        // later root and compare equal by accident.
        b.pool.release(b.saved_root);
        b.saved_root = b.pool.retain(b.root);
        const st = std.Io.Dir.cwd().statFile(sys.io(), path, .{}) catch return;
        b.mtime_ns = st.mtime.toNanoseconds();
    }

    /// The whole text, for tests and the language-server edge only.
    pub fn contents(b: *const Buffer, out: *std.ArrayList(u8), a: std.mem.Allocator) !void {
        out.clearRetainingCapacity();
        try out.resize(a, @intCast(b.len()));
        _ = b.tree().read(b.root, 0, out.items);
    }
};

const testing = std.testing;
const test_seed = @import("test_seed.zig");

test "property: stateful buffer undo/redo tree, markClean, takeChange, and mark/fold relocation" {
    const a = testing.allocator;
    const seed = test_seed.get(303);
    errdefer test_seed.report(seed);
    var prng = std.Random.DefaultPrng.init(seed);
    const r = prng.random();
    const snippets = [_][]const u8{ "a", "bc", "\n", "x\n", "\n\n", "\xc3\xa9", "\xf0\x9f\x98\x80", "hello world" };
    const trials = test_seed.scale(80);

    const ModelVer = struct {
        text: []u8,
        parent: u32,
        redo: u32,
    };

    for (0..trials) |_| {
        var pool = piece.Pool{};
        var init_bytes = "init\nline two\n".*;
        const b = try Buffer.initBytes(&pool, &init_bytes, false);
        defer b.deinit();

        var cur: std.ArrayList(u8) = .empty;
        defer cur.deinit(a);
        try cur.appendSlice(a, &init_bytes);

        var server: std.ArrayList(u8) = .empty;
        defer server.deinit(a);
        // Sync initial state via takeChange
        const init_chg = b.takeChange().?;
        try testing.expectEqual(@as(u64, 0), init_chg[0]);
        try testing.expectEqual(@as(u64, init_bytes.len), init_chg[1]);
        try server.appendSlice(a, cur.items);
        try testing.expectEqual(@as(?[2]u64, null), b.takeChange());

        var mvers: std.ArrayList(ModelVer) = .empty;
        defer {
            for (mvers.items) |v| a.free(v.text);
            mvers.deinit(a);
        }
        try mvers.append(a, .{ .text = try a.dupe(u8, cur.items), .parent = none, .redo = none });
        var mhead: u32 = 0;
        var mpending = false;

        // Seed marks & folds
        var mmarks: [4]Mark = @splat(.{});
        for (0..4) |mi| {
            const mp = r.uintAtMost(u64, cur.items.len);
            b.marks[mi] = .{ .pos = mp, .set = true };
            mmarks[mi] = .{ .pos = mp, .set = true };
        }
        var mfolds: std.ArrayList(Fold) = .empty;
        defer mfolds.deinit(a);
        for (0..3) |fi| {
            const fp = r.uintAtMost(u64, cur.items.len);
            try b.folds.append(Buffer.gpa, .{ .pos = fp, .kind = @intCast(fi % 3) });
            try mfolds.append(a, .{ .pos = fp, .kind = @intCast(fi % 3) });
        }

        var got: std.ArrayList(u8) = .empty;
        defer got.deinit(a);

        for (0..80) |_| {
            const op = r.uintLessThan(u8, 8);
            switch (op) {
                0, 1 => { // insert
                    const pos = r.uintAtMost(u64, cur.items.len);
                    const snip = snippets[r.uintLessThan(usize, snippets.len)];
                    try b.insert(pos, snip);
                    try cur.insertSlice(a, @intCast(pos), snip);
                    mpending = true;
                    const nl_end = snip[snip.len - 1] == '\n';
                    for (&mmarks) |*m| if (m.set and (m.pos > pos or (m.pos == pos and nl_end))) {
                        m.pos += snip.len;
                    };
                    for (mfolds.items) |*f| if (f.pos > pos or (f.pos == pos and nl_end)) {
                        f.pos += snip.len;
                    };
                },
                2 => { // delete
                    if (cur.items.len == 0) continue;
                    const pos = r.uintLessThan(u64, cur.items.len);
                    const n = 1 + r.uintLessThan(u64, @min(cur.items.len - pos, 8));
                    try b.delete(pos, n);
                    cur.replaceRangeAssumeCapacity(@intCast(pos), @intCast(n), &.{});
                    mpending = true;
                    for (&mmarks) |*m| {
                        if (!m.set or m.pos <= pos) continue;
                        m.pos = if (m.pos < pos + n) pos else m.pos - n;
                    }
                    var kept: usize = 0;
                    for (mfolds.items) |f| {
                        if (f.pos >= pos and f.pos < pos + n) continue;
                        mfolds.items[kept] = .{ .pos = if (f.pos >= pos + n) f.pos - n else f.pos, .kind = f.kind };
                        kept += 1;
                    }
                    mfolds.shrinkRetainingCapacity(kept);
                },
                3 => { // commit
                    try b.commit();
                    if (mpending) {
                        mpending = false;
                        // Buffer commits iff root != versions[head].root; edits always allocate a new root.
                        const idx: u32 = @intCast(mvers.items.len);
                        try mvers.append(a, .{ .text = try a.dupe(u8, cur.items), .parent = mhead, .redo = none });
                        mvers.items[mhead].redo = idx;
                        mhead = idx;
                    }
                },
                4 => { // undo
                    if (mpending) {
                        mpending = false;
                        const idx: u32 = @intCast(mvers.items.len);
                        try mvers.append(a, .{ .text = try a.dupe(u8, cur.items), .parent = mhead, .redo = none });
                        mvers.items[mhead].redo = idx;
                        mhead = idx;
                    }
                    const step = try b.undo();
                    const p = mvers.items[mhead].parent;
                    if (p == none) {
                        try testing.expect(step == null);
                    } else {
                        try testing.expect(step != null);
                        mvers.items[p].redo = mhead;
                        mhead = p;
                        cur.clearRetainingCapacity();
                        try cur.appendSlice(a, mvers.items[mhead].text);
                    }
                },
                5 => { // redo
                    if (mpending) {
                        mpending = false;
                        const idx: u32 = @intCast(mvers.items.len);
                        try mvers.append(a, .{ .text = try a.dupe(u8, cur.items), .parent = mhead, .redo = none });
                        mvers.items[mhead].redo = idx;
                        mhead = idx;
                    }
                    const step = try b.redo();
                    const nxt = mvers.items[mhead].redo;
                    if (nxt == none) {
                        try testing.expect(step == null);
                    } else {
                        try testing.expect(step != null);
                        mhead = nxt;
                        cur.clearRetainingCapacity();
                        try cur.appendSlice(a, mvers.items[mhead].text);
                    }
                },
                6 => { // markClean
                    b.markClean();
                    try testing.expect(!b.dirty());
                },
                else => { // takeChange: verify unchanged prefix & suffix vs server snapshot
                    if (b.takeChange()) |chg| {
                        const lo = chg[0];
                        const hi = chg[1];
                        try testing.expect(lo <= hi and hi <= cur.items.len);
                        try testing.expect(lo <= server.items.len);
                        try testing.expectEqualStrings(server.items[0..@intCast(lo)], cur.items[0..@intCast(lo)]);
                        const tail = cur.items.len - @as(usize, @intCast(hi));
                        try testing.expect(tail <= server.items.len);
                        try testing.expectEqualStrings(server.items[server.items.len - tail ..], cur.items[@intCast(hi)..]);
                        server.clearRetainingCapacity();
                        try server.appendSlice(a, cur.items);
                    } else {
                        try testing.expectEqualStrings(server.items, cur.items);
                    }
                },
            }

            // Check text & model equality
            try b.contents(&got, a);
            try testing.expectEqualStrings(cur.items, got.items);

            // Check marks & folds match model
            for (0..4) |mi| try testing.expectEqual(mmarks[mi], b.marks[mi]);
            try testing.expectEqual(mfolds.items.len, b.folds.items.len);
            for (mfolds.items, b.folds.items) |mf, bf| try testing.expectEqual(mf, bf);

            // Check undo.qnt invariants directly on b.versions
            try testing.expect(b.head < b.versions.items.len);
            try testing.expectEqual(mhead, b.head);
            try testing.expectEqual(mvers.items.len, b.versions.items.len);
            try testing.expectEqual(none, b.versions.items[0].parent);
            for (b.versions.items, 0..) |v, vi| {
                if (vi > 0) try testing.expect(v.parent < vi);
                if (v.redo != none) {
                    try testing.expect(v.redo < b.versions.items.len);
                    try testing.expectEqual(@as(u32, @intCast(vi)), b.versions.items[v.redo].parent);
                }
            }
            if (b.pending_at == null) {
                try testing.expect(b.root == b.versions.items[b.head].root);
            }
            try testing.expectEqual(b.root != b.saved_root, b.dirty());
        }
    }
}

test "undo tree keeps every branch" {
    var pool = piece.Pool{};
    var orig = "abc\n".*;
    const b = try Buffer.initBytes(&pool, &orig, false);
    defer b.deinit();
    var out: std.ArrayList(u8) = .empty;
    defer out.deinit(testing.allocator);
    try b.insert(3, "d");
    try b.insert(4, "e");
    try b.commit();
    try b.contents(&out, testing.allocator);
    try testing.expectEqualStrings("abcde\n", out.items);
    try testing.expect(b.dirty());
    try testing.expectEqual(@as(u64, 3), (try b.undo()).?.at);
    try b.contents(&out, testing.allocator);
    try testing.expectEqualStrings("abc\n", out.items);
    try testing.expect(!b.dirty());
    try b.delete(0, 1);
    try b.commit();
    try testing.expectEqual(@as(u64, 0), (try b.undo()).?.at);
    // Redo goes to the branch visited last.
    _ = try b.redo();
    try b.contents(&out, testing.allocator);
    try testing.expectEqualStrings("bc\n", out.items);
    try testing.expect((try b.redo()) == null);
}

test "marks move with edits" {
    var pool = piece.Pool{};
    var orig = "0123456789".*;
    const b = try Buffer.initBytes(&pool, &orig, false);
    defer b.deinit();
    b.marks[0] = .{ .pos = 5, .set = true };
    b.marks[1] = .{ .pos = 8, .set = true };
    try b.insert(2, "xx");
    try testing.expectEqual(@as(u64, 7), b.marks[0].pos);
    try b.delete(6, 3);
    try testing.expectEqual(@as(u64, 6), b.marks[0].pos);
    try testing.expectEqual(@as(u64, 7), b.marks[1].pos);
}

test "save writes the pieces and renames" {
    var pool = piece.Pool{};
    var dir = testing.tmpDir(.{});
    defer dir.cleanup();
    var path_buf: [std.fs.max_path_bytes]u8 = undefined;
    const dpath = path_buf[0..try dir.dir.realPath(sys.io(), &path_buf)];
    var fbuf: [std.fs.max_path_bytes]u8 = undefined;
    const fpath = try std.fmt.bufPrint(&fbuf, "{s}/f.txt", .{dpath});
    try dir.dir.writeFile(sys.io(), .{ .sub_path = "f.txt", .data = "one\ntwo\n" });
    const b = try Buffer.open(&pool, fpath);
    defer b.deinit();
    try b.insert(4, "1.5\n");
    try b.save(null);
    const got = try dir.dir.readFileAlloc(sys.io(), "f.txt", testing.allocator, .limited(100));
    defer testing.allocator.free(got);
    try testing.expectEqualStrings("one\n1.5\ntwo\n", got);
    try testing.expect(!b.dirty());
}
