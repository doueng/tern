//! Native SGTG v2 GPU surface backend for Tern.
//!
//! Activates when `KAJ_NATIVE_FD` is passed by `kaj` or when explicitly opted in
//! with `TERN_SGTG2=1` + `SGTG2_SOCKET` (unless `TERN_VT=1`), replacing ANSI SGR
//! serialization, DECSTBM scroll bands, DEC 2026 sync markers, and Kitty U+10EEEE
//! image placeholders with direct triple-buffered sealed-memfd publishing.
//! Never auto-attaches solely from inherited `SGTG2_SOCKET` (which `segel` exports
//! to all session children), so Ghostty/PTY launches like `varv-popup` (`Cmd+I`)
//! and `Cmd+,` always render to their terminal PTY.
const std = @import("std");
const test_seed = @import("../core/test_seed.zig");
const linux = std.os.linux;
const sys = @import("sys");
const proto = @import("sgtg2");
const draw = @import("draw.zig");
const doc_sgtg2 = @import("doc_sgtg2.zig");
const doc = @import("doc.zig");
const select = @import("select.zig");
const keys = @import("../keys.zig");

pub const Backend = struct {
    active: bool = false,
    probed: bool = false,
    ctrl_fd: i32 = -1,
    slab_fd: i32 = -1,
    wake_fd: i32 = -1,
    input_fd: i32 = -1,
    slab: ?*proto.Sgtg2Slab = null,
    input_ring: ?*proto.InputRing = null,
    writer: proto.SlabWriter = undefined,
    surface_id: u64 = 0,
    sid_hi: u64 = 0x5445524E_00000000,
    cell_w: u16 = 12,
    cell_h: u16 = 24,
    base_font_px: u16 = 20,
    asc: u16 = 19,
    scroll_y_px: f32 = 0,
    prose_mode: bool = false,
    req_seq: u64 = 1,
    /// Whole lines of InputRing scroll not yet handed out as keys (nextKey).
    scroll_lines: i32 = 0,
    /// Glass (Tern's :glass): frames are not opaque, and a clear cell shows
    /// the host's translucent background, as a terminal pane under Kaj does.
    glass: bool = false,
    /// Whether key events in the InputRing are keys to take (T602). Under Kaj
    /// they are not: segel copies every key it sends Kaj into the pane's ring,
    /// and Kaj writes the same key to the PTY, the one key channel it promises
    /// (kaj T544/T550), so taking both typed each key twice. A standalone
    /// segel surface has no terminal in front of it and takes them.
    ring_keys: bool = true,
    /// frameSig of the last frame published: Tern draws every loop turn
    /// (100 ms while timers run), and publishing an unchanged frame woke the
    /// host to repaint it, ~12 frames/s on an idle inbox. Null: none yet.
    last_sig: ?u64 = null,
    /// Text selected with the pointer, over the last frame published.
    sel: select.Selection = .{},
    /// Rows and columns of that frame: a selection does not outlive them.
    shape: [2]u16 = .{ 0, 0 },
    /// Whether that frame shows a selection.
    painted_sel: bool = false,
    /// The pointer or the copy key did something (takePointer).
    pointer: ?Pointer = null,
    /// Peer pane in a pair (global <-> pair): starting a selection here clears
    /// the peer's selection so two simultaneous highlights cannot exist.
    peer: ?*Backend = null,

    pub const Pointer = enum { selected, copy };

    pub fn probe(self: *Backend) bool {
        if (self.probed) return self.active;
        self.probed = true;
        if (sys.getenv("TERN_VT")) |v| {
            if (std.mem.eql(u8, v, "1")) return false;
        }
        // 1. Prefer KAJ_NATIVE_FD (inherited socketpair from kaj daemon)
        if (sys.getenv("KAJ_NATIVE_FD")) |fd_str| {
            const fd = std.fmt.parseInt(i32, fd_str, 10) catch return false;
            return self.attachSocket(fd, true);
        }
        // 2. Standalone SGTG2_SOCKET only when explicitly opted in (TERN_SGTG2=1):
        // segel exports SGTG2_SOCKET to all session children, so PTY hosts like
        // Ghostty (`varv-popup` Cmd+I, `Cmd+,`) must not hijack output to an
        // unbound wl_surface_id=0 SGTG2 surface.
        if (sys.getenv("TERN_SGTG2")) |opt_in| {
            if (std.mem.eql(u8, opt_in, "1")) {
                if (sys.getenv("SGTG2_SOCKET")) |sock_path| {
                    const sfd_rc = linux.socket(linux.AF.UNIX, linux.SOCK.STREAM | linux.SOCK.CLOEXEC, 0);
                    if (@as(isize, @bitCast(sfd_rc)) < 0) return false;
                    const sfd: i32 = @intCast(sfd_rc);
                    var addr: linux.sockaddr.un = .{ .family = linux.AF.UNIX, .path = @splat(0) };
                    if (sock_path.len >= addr.path.len) {
                        _ = linux.close(sfd);
                        return false;
                    }
                    @memcpy(addr.path[0..sock_path.len], sock_path);
                    if (@as(isize, @bitCast(linux.connect(sfd, @ptrCast(&addr), @sizeOf(linux.sockaddr.un)))) < 0) {
                        _ = linux.close(sfd);
                        return false;
                    }
                    if (!self.attachSocket(sfd, false)) {
                        _ = linux.close(sfd);
                        return false;
                    }
                    return true;
                }
            }
        }
        return false;
    }

    pub fn attachSocket(self: *Backend, ctrl_fd: i32, via_kaj: bool) bool {
        const slab_fd = proto.createSealedMemfd("tern-sgtg2", @sizeOf(proto.Sgtg2Slab)) catch return false;
        const wake_fd = proto.createWakeEventfd() catch {
            _ = linux.close(slab_fd);
            return false;
        };
        const input_fd = proto.createSealedMemfd("tern-sgtg2-in", @sizeOf(proto.InputRing)) catch {
            _ = linux.close(slab_fd);
            _ = linux.close(wake_fd);
            return false;
        };
        const slab = proto.mmapSlabReadWrite(slab_fd) catch {
            _ = linux.close(slab_fd);
            _ = linux.close(wake_fd);
            _ = linux.close(input_fd);
            return false;
        };
        const ring = proto.mmapInputRing(input_fd, true) catch {
            proto.munmapSlab(slab);
            _ = linux.close(slab_fd);
            _ = linux.close(wake_fd);
            _ = linux.close(input_fd);
            return false;
        };
        ring.* = .{};

        const pid: u64 = @intCast(@max(linux.getpid(), 1));
        const sid: u64 = self.sid_hi | pid;
        self.writer = proto.SlabWriter.init(slab, sid);
        const init_metrics = self.currentMetrics();
        slab.hdr.base_font_px = init_metrics.base_font_px;
        slab.hdr.cell_w = init_metrics.cell_w;
        slab.hdr.cell_h = init_metrics.cell_h;
        slab.hdr.asc = init_metrics.asc;
        slab.hdr.ul_pos = init_metrics.ul_pos;
        slab.hdr.ul_th = init_metrics.ul_th;
        slab.hdr.st_pos = init_metrics.st_pos;
        slab.hdr.st_th = init_metrics.st_th;
        self.writer.setMetrics(init_metrics);

        var payload: proto.AttachSurfacePayload = .{ .surface_id = sid, .wl_surface_id = 0, .flags = 1 };
        const tag = std.fmt.bufPrint(&payload.tag, "sgtg2-tern-{d}", .{pid}) catch "";
        _ = tag;
        const op: proto.KajOp = if (via_kaj) .native_bind else .attach_surface;
        proto.sendMsgWithFds(ctrl_fd, .{ .opcode = @intFromEnum(op), .req_id = self.req_seq }, std.mem.asBytes(&payload), &.{ slab_fd, wake_fd, input_fd }) catch {
            proto.munmapInputRing(ring);
            proto.munmapSlab(slab);
            _ = linux.close(slab_fd);
            _ = linux.close(wake_fd);
            _ = linux.close(input_fd);
            return false;
        };
        self.req_seq += 1;

        self.ctrl_fd = ctrl_fd;
        self.slab_fd = slab_fd;
        self.wake_fd = wake_fd;
        self.input_fd = input_fd;
        self.slab = slab;
        self.input_ring = ring;
        self.surface_id = sid;
        self.ring_keys = !via_kaj;
        self.last_sig = null;
        self.active = true;
        return true;
    }

    /// Tells the host the surface is gone, then closes everything. Under kaj
    /// the parent shell still holds KAJ_NATIVE_FD, so closing our copy is no
    /// EOF: without detach_surface the pane stays native_sgtg2 rather than
    /// going back to pty_vt. Standalone, segel drops the surface on the same
    /// message (kaj rewrites surface_id to its pane, segel takes ours as is).
    /// probed stays set, so nothing drawn afterwards attaches again.
    pub fn deinit(self: *Backend) void {
        if (self.active and self.ctrl_fd >= 0) {
            const payload: proto.DetachSurfacePayload = .{ .surface_id = self.surface_id };
            proto.sendMsgWithFds(self.ctrl_fd, .{ .opcode = @intFromEnum(proto.KajOp.detach_surface), .req_id = self.req_seq }, std.mem.asBytes(&payload), &.{}) catch {};
        }
        if (self.input_ring) |r| proto.munmapInputRing(r);
        if (self.slab) |s| {
            if (screen_slab == s) {
                screen_slab = null;
                screen_gen = 0;
            }
            proto.munmapSlab(s);
        }
        if (self.slab_fd >= 0) _ = linux.close(self.slab_fd);
        if (self.wake_fd >= 0) _ = linux.close(self.wake_fd);
        if (self.input_fd >= 0) _ = linux.close(self.input_fd);
        if (self.ctrl_fd >= 0) _ = linux.close(self.ctrl_fd);
        const hi = self.sid_hi;
        const p = self.peer;
        self.* = .{ .probed = true, .sid_hi = hi, .peer = p };
    }

    fn currentMetrics(self: *const Backend) proto.FrameMetrics {
        return .{
            .base_font_px = self.base_font_px,
            .cell_w = self.cell_w,
            .cell_h = self.cell_h,
            .asc = self.asc,
            .ul_pos = @min(self.asc + @max(self.base_font_px / 10, 2), self.cell_h -| 1),
            .ul_th = @max(self.base_font_px / 14, 2),
            .st_pos = self.cell_h / 2,
            .st_th = @max(self.base_font_px / 14, 2),
        };
    }

    /// Match the host Kaj pane's physical cell size from TIOCGWINSZ so native
    /// text matches adjacent VT panes (skal, jjui) pixel-for-pixel.
    /// Published inside the seqlock window via FrameMeta (never mutating slab.hdr).
    pub fn syncMetrics(self: *Backend, cw: u16, ch: u16) void {
        if (cw < 6 or ch < 10) return;
        if (self.cell_w == cw and self.cell_h == ch) return;
        self.cell_w = cw;
        self.cell_h = ch;
        self.base_font_px = @intCast(@max((@as(u32, ch) * 74 + 50) / 100, 10));
        self.asc = @intCast(@min(@max((@as(u32, ch) * 79 + 50) / 100, 8), ch -| 2));
        if (self.slab != null) {
            self.writer.setMetrics(self.currentMetrics());
        }
    }

    pub fn isActive(self: *Backend) bool {
        if (!self.probed) _ = self.probe();
        return self.active;
    }

    /// Accumulate fractional touchpad pixel scroll delta and return whole-line delta.
    pub fn applyScrollDelta(self: *Backend, dy_px: f32) i32 {
        if (!std.math.isFinite(self.scroll_y_px)) self.scroll_y_px = 0.0;
        if (!std.math.isFinite(dy_px)) return 0;
        const ch_u: u16 = @max(self.cell_h, 1);
        const ch: f64 = @floatFromInt(ch_u);
        const total: f64 = @as(f64, self.scroll_y_px) + @as(f64, dy_px);
        if (!std.math.isFinite(total)) return 0;
        const q: f64 = @floor(total / ch);
        const min_i32: f64 = @floatFromInt(std.math.minInt(i32));
        const max_i32: f64 = @floatFromInt(std.math.maxInt(i32));
        if (q > max_i32) {
            self.scroll_y_px = 0.0;
            return std.math.maxInt(i32);
        }
        if (q < min_i32) {
            self.scroll_y_px = 0.0;
            return std.math.minInt(i32);
        }
        var lines: i32 = @intFromFloat(q);
        var rem: f32 = @floatCast(total - q * ch);
        const ch_f32: f32 = @floatFromInt(ch_u);
        if (rem >= ch_f32) {
            rem = 0.0;
            if (lines < std.math.maxInt(i32)) lines += 1;
        } else if (rem < 0.0) {
            rem = 0.0;
        }
        self.scroll_y_px = rem;
        return lines;
    }

    /// Upload an RGBA8888 image via sealed memfd + OP_ATTACH_IMAGE (retiring Kitty U+10EEEE).
    pub fn attachImageRgba(self: *Backend, image_id: u32, w: u32, h: u32, rgba: []const u8) bool {
        if (!self.active or self.ctrl_fd < 0 or w == 0 or h == 0) return false;
        const stride = std.math.mul(u32, w, 4) catch return false;
        const expected = std.math.mul(usize, @as(usize, stride), @as(usize, h)) catch return false;
        if (rgba.len < expected) return false;
        const fd = proto.createSealedMemfd("tern-img", expected) catch return false;
        defer _ = linux.close(fd);
        const rc = linux.mmap(null, expected, .{ .READ = true, .WRITE = true }, .{ .TYPE = .SHARED }, fd, 0);
        if (@as(isize, @bitCast(rc)) < 0) return false;
        const ptr: [*]u8 = @ptrFromInt(rc);
        @memcpy(ptr[0..expected], rgba[0..expected]);
        _ = linux.munmap(ptr, expected);

        const payload = proto.AttachImagePayload{
            .surface_id = self.surface_id,
            .image_id = image_id,
            .width = w,
            .height = h,
            .stride = stride,
            .fmt = @intFromEnum(proto.ImagePixelFmt.rgba8888),
            .kind = @intFromEnum(proto.ImageFdKind.memfd),
        };
        proto.sendMsgWithFds(self.ctrl_fd, .{ .opcode = @intFromEnum(proto.KajOp.attach_image), .req_id = self.req_seq }, std.mem.asBytes(&payload), &.{fd}) catch return false;
        self.req_seq += 1;
        return true;
    }

    pub fn pollInput(self: *Backend) ?proto.InputEvent {
        const ring = self.input_ring orelse return null;
        return ring.pop();
    }

    /// The next Tern key from the InputRing, or null when it is empty: a key
    /// press or repeat as keyOf reads it (unless ring_keys is off: under Kaj
    /// keys come through the PTY), a scroll as one C-e (down) or C-y (up) per
    /// whole line. Releases, focus and resize are drained and give no key; nor
    /// do the pointer's selecting and the copy key, which takePointer tells of.
    pub fn nextKey(self: *Backend) ?keys.Key {
        while (true) {
            if (self.scroll_lines != 0) self.sel = .{};
            if (self.scroll_lines > 0) {
                self.scroll_lines -= 1;
                return keys.ctrlKey('e');
            }
            if (self.scroll_lines < 0) {
                self.scroll_lines += 1;
                return keys.ctrlKey('y');
            }
            const ev = self.pollInput() orelse return null;
            switch (ev.kind) {
                @intFromEnum(proto.InputKind.key) => if (ev.keysym == keysym_copy) {
                    if (ev.state != 0) self.pointer = .copy;
                } else if (self.ring_keys) {
                    if (keyOf(ev)) |k| return k;
                },
                @intFromEnum(proto.InputKind.pointer_scroll) => {
                    // A flung touchpad must not queue minutes of scrolling.
                    self.scroll_lines = std.math.clamp(self.applyScrollDelta(ev.dy_px), -scroll_lines_max, scroll_lines_max);
                },
                @intFromEnum(proto.InputKind.pointer_button) => self.point(ev, if (ev.state == 0) .release else .press),
                @intFromEnum(proto.InputKind.pointer_motion) => self.point(ev, .drag),
                else => {},
            }
        }
    }

    /// A step of the selecting Kaj forwards: the left button (its click count
    /// in keycode), and motion while it is held, in the surface's pixels.
    fn point(self: *Backend, ev: proto.InputEvent, step: enum { press, drag, release }) void {
        if (step == .release) self.sel.held = false;
        if (step == .release or (step == .drag and !self.sel.held)) return;
        const t = self.shown() orelse return;
        const p = t.at(ev.x_px, ev.y_px);
        if (step == .press) {
            self.sel.press(t, p, ev.keycode);
            if (self.peer) |other| other.sel = .{};
        } else {
            self.sel.drag(t, p);
        }
        if (self.pointer == null) self.pointer = .selected;
    }

    /// The last frame published, by cell; null before the first. Cached per
    /// (slab, pub_gen) so pointer_motion only rebuilds Screen when the frame
    /// actually changed.
    fn shown(self: *Backend) ?*const select.Screen {
        const s = self.slab orelse return null;
        const gen = s.hdr.pub_gen;
        if (gen == 0) return null;
        if (screen_slab != s or screen_gen != gen) {
            screen.read(&s.slots[s.hdr.published_slot]);
            screen_slab = s;
            screen_gen = gen;
            screen_reads += 1;
        }
        return if (screen.rows == 0 or screen.cols == 0) null else &screen;
    }

    /// Whether the pointer selected something, so a frame is due, or the copy
    /// key came, since the last call.
    pub fn takePointer(self: *Backend) ?Pointer {
        defer self.pointer = null;
        return self.pointer;
    }

    /// The selected text into OUT, or null when nothing is selected.
    pub fn selectedText(self: *Backend, out: []u8) ?[]const u8 {
        const r = self.sel.range() orelse return null;
        const t = self.shown() orelse return null;
        const s = t.text(r, out);
        return if (s.len == 0) null else s;
    }

    /// Translate rows [row_offset .. row_offset + rows) of Tern's 128-bit Cell
    /// grid directly into an SGTG v2 FrameSlot (zero ANSI escapes).
    pub fn publishGridSlice(
        self: *Backend,
        grid: *const [draw.rows_max][draw.cols_max]draw.Cell,
        prev: *[draw.rows_max][draw.cols_max]draw.Cell,
        prev_valid: *bool,
        row_offset: u16,
        rows: u16,
        cols: u16,
        cy: u16,
        cx: u16,
        cursor_style: u8,
        cursor_vis: bool,
        views: []const doc_sgtg2.View,
    ) void {
        if (!self.active or self.slab == null) return;
        if (!std.meta.eql(self.shape, .{ rows, cols })) self.sel = .{};
        self.shape = .{ rows, cols };
        const sig = self.frameSig(grid, row_offset, rows, cols, cy, cx, cursor_style, cursor_vis, views);
        // Invalidated (prev_valid false) still publishes: the host is owed a full frame.
        if (prev_valid.* and self.last_sig == sig) return;
        self.last_sig = sig;
        const slot = self.writer.beginFrame();
        // Prose headings come from cells, so not where a doc draws.
        translateGridSliceToSlot(slot, grid, prev, prev_valid, row_offset, rows, cols, cy, cx, cursor_style, cursor_vis, self.cell_w, self.cell_h, self.base_font_px, self.asc, self.scroll_y_px, self.prose_mode and views.len == 0, self.glass);
        if (views.len > 0) doc_sgtg2.paint(slot, views, self.cell_w, self.cell_h, self.base_font_px, self.asc, self.glass);
        if (self.sel.range()) |r| select.paint(slot, r);
        // Rows a selection left or took have cells the grid did not change.
        if (self.sel.on or self.painted_sel) slot.meta.markAllRowsDirty();
        self.painted_sel = self.sel.on;
        _ = self.writer.commitFrame();
        if (self.wake_fd >= 0) proto.signalWake(self.wake_fd);
    }

    /// Everything a published frame is made of: the slice's cells and the
    /// state the translators read besides them.
    fn frameSig(
        self: *const Backend,
        grid: *const [draw.rows_max][draw.cols_max]draw.Cell,
        row_offset: u16,
        rows: u16,
        cols: u16,
        cy: u16,
        cx: u16,
        cursor_style: u8,
        cursor_vis: bool,
        views: []const doc_sgtg2.View,
    ) u64 {
        var h = std.hash.Wyhash.init(0);
        const r0 = @min(@as(usize, row_offset), draw.rows_max);
        const r1 = @min(r0 + rows, draw.rows_max);
        const c1 = @min(@as(usize, cols), draw.cols_max);
        for (grid[r0..r1]) |*row| h.update(std.mem.sliceAsBytes(row[0..c1]));
        const scalars = .{ row_offset, rows, cols, cy, cx, cursor_style, cursor_vis, self.cell_w, self.cell_h, self.base_font_px, self.asc, @as(u32, @bitCast(self.scroll_y_px)), self.prose_mode, self.glass };
        inline for (scalars) |v| h.update(std.mem.asBytes(&v));
        if (self.sel.range()) |r| h.update(std.mem.asBytes(&r));
        doc_sgtg2.hashViews(&h, views);
        return h.final();
    }

    pub fn publishGrid(
        self: *Backend,
        grid: *const [draw.rows_max][draw.cols_max]draw.Cell,
        prev: *[draw.rows_max][draw.cols_max]draw.Cell,
        prev_valid: *bool,
        rows: u16,
        cols: u16,
        cy: u16,
        cx: u16,
        cursor_style: u8,
        cursor_vis: bool,
    ) void {
        self.publishGridSlice(grid, prev, prev_valid, 0, rows, cols, cy, cx, cursor_style, cursor_vis, &.{});
    }
};

pub var global: Backend = .{ .peer = &pair };
pub var pair: Backend = .{ .probed = true, .sid_hi = 0x54455250_00000000, .peer = &global };

const scroll_lines_max: i32 = 200;

/// XF86Copy: the key Kaj sends for its copy shortcut, whichever keys that is.
const keysym_copy: u32 = 0x1008FF57;

var screen: select.Screen = .{};
var screen_slab: ?*const proto.Sgtg2Slab = null;
var screen_gen: u64 = 0;
pub var screen_reads: u64 = 0;

/// A key InputEvent as the Tern key a terminal would have sent for it:
/// text from utf8 (else the keysym, which the host has already shifted),
/// Ctrl+letter as C-<lower>, Alt as M-. Null for releases and keysyms with
/// no key (modifiers alone). Mods: bit0 shift, bit1 ctrl, bit2 alt.
pub fn keyOf(ev: proto.InputEvent) ?keys.Key {
    if (ev.kind != @intFromEnum(proto.InputKind.key) or ev.state == 0) return null;
    var m: keys.Key = 0;
    if (ev.mods & 2 != 0) m |= keys.ctrl;
    if (ev.mods & 4 != 0) m |= keys.alt;
    const sym = ev.keysym;
    const special: ?keys.Key = switch (sym) {
        0xff1b => keys.esc,
        0xff0d, 0xff8d => keys.enter,
        0xff09 => keys.tab,
        0xfe20 => keys.tab | keys.shift,
        0xff08 => keys.backspace,
        0xffff => keys.delete,
        0xff51 => keys.left,
        0xff52 => keys.up,
        0xff53 => keys.right,
        0xff54 => keys.down,
        0xff50 => keys.home,
        0xff57 => keys.end,
        0xff55 => keys.page_up,
        0xff56 => keys.page_down,
        0xff63 => keys.insert,
        0xffbe...0xffc9 => keys.f1 + (sym - 0xffbe),
        else => null,
    };
    if (special) |k| return k | m | (if (ev.mods & 1 != 0) keys.shift else 0);
    const cp: u32 = blk: {
        if (ev.utf8_len > 0) {
            const s = ev.utf8[0..@min(ev.utf8_len, ev.utf8.len)];
            const n = std.unicode.utf8ByteSequenceLength(s[0]) catch return null;
            if (n > s.len) return null;
            break :blk std.unicode.utf8Decode(s[0..n]) catch return null;
        }
        break :blk switch (sym) {
            0x20...0x7e, 0xa0...0xff => sym,
            0x0100_0020...0x0110_ffff => sym - 0x0100_0000,
            else => return null,
        };
    };
    if (cp < 0x20 or cp == 0x7f) return null;
    if (m & keys.ctrl != 0 and cp < 0x80) {
        // A terminal sends Ctrl+A and Ctrl+a as the same byte: C-a.
        const lower: u8 = std.ascii.toLower(@intCast(cp));
        return keys.ctrlKey(lower) | (m & keys.alt);
    }
    return cp | m;
}

/// The background a glass frame shows under clear cells: Kaj's own pane
/// background, Catppuccin Mocha #1e1e2e at 55% (kaj vt_pane.mocha_bg_rgba),
/// so a native Tern pane is as translucent as the terminal panes beside it.
pub const glass_bg_rgba: u32 = 0x8C2E1E1E;

pub fn rgbToRgba(rgb: draw.Rgb, alpha: u8) u32 {
    const r: u32 = (rgb >> 16) & 0xFF;
    const g: u32 = (rgb >> 8) & 0xFF;
    const b: u32 = rgb & 0xFF;
    return r | (g << 8) | (b << 16) | (@as(u32, alpha) << 24);
}

/// Pure translation from Tern's packed 128-bit Cell grid into an SGTG v2 FrameSlot:
/// - Translates changed rows directly with per-row dirty bitmask
/// - Converts Kitty image placeholder spans (cell.img_row > 0) into ImagePlacement rects
/// - Optionally promotes Org headings (`* ...`) into proportional prose TextSpans
pub fn translateGridToSlot(
    slot: *proto.FrameSlot,
    grid: *const [draw.rows_max][draw.cols_max]draw.Cell,
    prev: *[draw.rows_max][draw.cols_max]draw.Cell,
    prev_valid: *bool,
    rows_in: u16,
    cols_in: u16,
    cy: u16,
    cx: u16,
    cursor_style: u8,
    cursor_vis: bool,
    cell_w: u16,
    cell_h: u16,
    scroll_y_px: f32,
    prose_mode: bool,
    glass: bool,
) void {
    const base_px: u16 = @intCast(@max((@as(u32, cell_h) * 80 + 50) / 100, 10));
    const asc_px: u16 = @intCast(@min(@max((@as(u32, cell_h) * 79 + 50) / 100, 8), cell_h -| 1));
    translateGridSliceToSlot(slot, grid, prev, prev_valid, 0, rows_in, cols_in, cy, cx, cursor_style, cursor_vis, cell_w, cell_h, base_px, asc_px, scroll_y_px, prose_mode, glass);
}

pub fn translateGridSliceToSlot(
    slot: *proto.FrameSlot,
    grid: *const [draw.rows_max][draw.cols_max]draw.Cell,
    prev: *[draw.rows_max][draw.cols_max]draw.Cell,
    prev_valid: *bool,
    row_offset: u16,
    rows_in: u16,
    cols_in: u16,
    cy: u16,
    cx: u16,
    cursor_style: u8,
    cursor_vis: bool,
    cell_w: u16,
    cell_h: u16,
    base_font_px: u16,
    asc: u16,
    scroll_y_px: f32,
    prose_mode: bool,
    glass: bool,
) void {
    _ = base_font_px;
    _ = asc;
    const cw_f: f32 = @floatFromInt(@max(cell_w, 1));
    const ch_f: f32 = @floatFromInt(@max(cell_h, 1));
    const avail_r: u16 = if (row_offset >= draw.rows_max) 0 else draw.rows_max - row_offset;
    const max_r: u16 = @min(rows_in, @min(@as(u16, @intCast(proto.MAX_ROWS)), avail_r));
    const max_c: u16 = if (max_r == 0) 0 else @min(cols_in, @min(@as(u16, @intCast(proto.MAX_CELLS / max_r)), @as(u16, draw.cols_max)));
    const total_cells: u32 = @as(u32, max_r) * @as(u32, max_c);

    slot.meta.flags = proto.FLAG_READY | proto.FLAG_FOCUSED | (if (glass) 0 else proto.FLAG_OPAQUE) |
        (if (cursor_vis) proto.FLAG_CURSOR_VIS else 0) |
        (if (!prev_valid.*) proto.FLAG_FULL_DAMAGE else 0);
    slot.meta.cols = max_c;
    slot.meta.rows = max_r;
    slot.meta.cell_count = total_cells;
    slot.meta.cursor_x_px = @as(f32, @floatFromInt(cx)) * cw_f;
    slot.meta.cursor_y_px = @as(f32, @floatFromInt(cy)) * ch_f;
    slot.meta.cursor_w_px = cw_f;
    slot.meta.cursor_h_px = ch_f;
    slot.meta.cursor_style = cursor_style;
    slot.meta.scroll_y_px = scroll_y_px;
    slot.meta.bg_rgba = if (glass) glass_bg_rgba else rgbToRgba(0x282c34, 255);
    slot.meta.fg_rgba = rgbToRgba(0xbbc2cf, 255);
    slot.meta.cursor_rgba = rgbToRgba(0x51afef, 255);
    slot.meta.cursor_text_rgba = rgbToRgba(0x282c34, 255);

    var span_n: u32 = 0;
    var utf8_n: u32 = 0;
    var img_n: u32 = 0;

    for (0..max_r) |r| {
        const gr = @as(usize, row_offset) + r;
        const changed = !prev_valid.* or !std.mem.eql(u8, std.mem.sliceAsBytes(grid[gr][0..max_c]), std.mem.sliceAsBytes(prev[gr][0..max_c]));
        if (changed) slot.meta.markRowDirty(r);

        // Detect Org heading rows for proportional prose rendering when prose_mode is enabled
        var emitted_prose = false;
        if (prose_mode and max_c > 2 and grid[gr][0].cp == '*' and (grid[gr][1].cp == ' ' or grid[gr][1].cp == '*')) {
            if (span_n < proto.MAX_SPANS) {
                const start_off = utf8_n;
                var end_c: usize = max_c;
                while (end_c > 0 and grid[gr][end_c - 1].cp == ' ') end_c -= 1;
                for (0..end_c) |c| {
                    var ub: [4]u8 = undefined;
                    const n = std.unicode.utf8Encode(grid[gr][c].cp, &ub) catch continue;
                    if (utf8_n + n > proto.MAX_UTF8_BYTES) break;
                    @memcpy(slot.utf8_arena[utf8_n .. utf8_n + n], ub[0..n]);
                    utf8_n += n;
                }
                if (utf8_n > start_off) {
                    slot.spans[span_n] = .{
                        .x_px = 0,
                        .y_px = @as(f32, @floatFromInt(r)) * ch_f + ch_f * 0.8,
                        .utf8_off = start_off,
                        .utf8_len = @intCast(utf8_n - start_off),
                        .font_px = if (grid[gr][1].cp == ' ') 26 else 22,
                        .face_id = @intFromEnum(proto.FontFaceId.prose_bold),
                        .flags = proto.SPAN_APPLY_SCROLL,
                        .fg_rgba = rgbToRgba(grid[gr][0].fg, 255),
                    };
                    span_n += 1;
                    emitted_prose = true;
                }
            }
        }

        const base = r * max_c;
        var c: usize = 0;
        while (c < max_c) : (c += 1) {
            const cell = grid[gr][c];
            if (emitted_prose) {
                slot.cells[base + c] = .{ .cp = ' ', .fg_rgba = slot.meta.fg_rgba, .bg_rgba = slot.meta.bg_rgba, .attrs = 0 };
                continue;
            }
            // Convert Kitty U+10EEEE image placeholder runs into direct GPU ImagePlacement
            if (cell.img_row == 1 and cell.img_col == 0 and cell.cp == draw.img_placeholder and img_n < proto.MAX_IMAGES) {
                var run_cols: usize = 1;
                while (c + run_cols < max_c and grid[gr][c + run_cols].cp == draw.img_placeholder and grid[gr][c + run_cols].img_row == 1) : (run_cols += 1) {}
                var run_rows: usize = 1;
                while (r + run_rows < max_r and grid[gr + run_rows][c].cp == draw.img_placeholder and grid[gr + run_rows][c].img_row == run_rows + 1) : (run_rows += 1) {}
                slot.images[img_n] = .{
                    .image_id = cell.fg, // Kitty encodes 24-bit image id in fg color
                    .layer = 1,
                    .flags = proto.IMG_APPLY_SCROLL | proto.IMG_ROUNDED_CLIP,
                    .dst_x = @as(f32, @floatFromInt(c)) * cw_f,
                    .dst_y = @as(f32, @floatFromInt(r)) * ch_f,
                    .dst_w = @as(f32, @floatFromInt(run_cols)) * cw_f,
                    .dst_h = @as(f32, @floatFromInt(run_rows)) * ch_f,
                    .radius_px = 8.0,
                };
                img_n += 1;
            }
            var attrs: u32 = 0;
            if (cell.bold) attrs |= proto.ATTR_BOLD;
            if (cell.italic) attrs |= proto.ATTR_ITALIC;
            if (cell.strike) attrs |= proto.ATTR_STRIKETHROUGH;
            if (cell.under) attrs |= (@as(u32, 3) << proto.ATTR_UNDERLINE_SHIFT);
            if (cell.cont) attrs |= proto.ATTR_SPACER;
            if (!cell.clear) attrs |= proto.ATTR_BG_CUSTOM;
            slot.cells[base + c] = .{
                .cp = if (cell.cp == draw.img_placeholder) ' ' else cell.cp,
                .fg_rgba = rgbToRgba(cell.fg, 255),
                .bg_rgba = if (cell.clear) 0 else rgbToRgba(cell.bg, 255),
                .attrs = attrs,
            };
        }
        if (changed) @memcpy(prev[gr][0..max_c], grid[gr][0..max_c]);
    }
    slot.meta.span_count = span_n;
    slot.meta.utf8_len = utf8_n;
    slot.meta.image_count = img_n;
    slot.meta.rect_count = 0;
    prev_valid.* = true;
}

test "tern SGTG v2 translates packed 128-bit cells, prose headings, image placeholders, and smooth scroll" {
    var b: Backend = .{ .cell_w = 12, .cell_h = 24 };
    try std.testing.expectEqual(@as(i32, 0), b.applyScrollDelta(10.0));
    try std.testing.expectEqual(@as(f32, 10.0), b.scroll_y_px);
    try std.testing.expectEqual(@as(i32, 1), b.applyScrollDelta(18.0));
    try std.testing.expectEqual(@as(f32, 4.0), b.scroll_y_px);

    const grid = try std.heap.page_allocator.create([draw.rows_max][draw.cols_max]draw.Cell);
    defer std.heap.page_allocator.destroy(grid);
    const prev = try std.heap.page_allocator.create([draw.rows_max][draw.cols_max]draw.Cell);
    defer std.heap.page_allocator.destroy(prev);
    const slot = try std.heap.page_allocator.create(proto.FrameSlot);
    defer std.heap.page_allocator.destroy(slot);
    for (0..4) |r| {
        @memset(grid[r][0..16], .{});
        @memset(prev[r][0..16], .{});
    }
    slot.meta = .{};

    // Row 0: Org heading -> proportional prose span
    const heading = "* Inbox";
    for (heading, 0..) |ch, i| grid[0][i] = .{ .cp = ch, .fg = 0x51afef, .bold = true };
    // Row 1: regular code cell
    grid[1][0] = .{ .cp = 'x', .fg = 0x98be65, .italic = true };
    // Row 2-3: 2x2 image placeholder with id 0x123456
    for (0..2) |dr| {
        for (0..2) |dc| {
            grid[2 + dr][dc] = .{ .cp = draw.img_placeholder, .fg = 0x123456, .img_row = @intCast(dr + 1), .img_col = @intCast(dc) };
        }
    }

    var pv = false;
    translateGridToSlot(slot, grid, prev, &pv, 4, 16, 1, 0, proto.CURSOR_BAR, true, 12, 24, 4.0, true, false);
    try std.testing.expect(pv);
    try std.testing.expectEqual(@as(u32, 1), slot.meta.span_count);
    try std.testing.expectEqual(@as(u8, @intFromEnum(proto.FontFaceId.prose_bold)), slot.spans[0].face_id);
    try std.testing.expectEqual(@as(u32, 1), slot.meta.image_count);
    try std.testing.expectEqual(@as(u32, 0x123456), slot.images[0].image_id);
    try std.testing.expectEqual(@as(f32, 24.0), slot.images[0].dst_w);
    try std.testing.expectEqual(@as(f32, 48.0), slot.images[0].dst_h);
    try std.testing.expectEqual(@as(u32, 'x'), slot.cells[16].cp);
    try std.testing.expect((slot.cells[16].attrs & proto.ATTR_ITALIC) != 0);
}

test "property: applyScrollDelta terminates with bounded finite scroll_y_px on finite, huge, Inf, and NaN deltas" {
    const seed = test_seed.get(701);
    errdefer test_seed.report(seed);
    var prng = std.Random.DefaultPrng.init(seed);
    const r = prng.random();
    const cell_heights = [_]u16{ 0, 1, 12, 24, 48 };
    const hostile = [_]f32{
        0.0,
        -0.0,
        1e-20,
        -1e-20,
        1e30,
        -1e30,
        std.math.floatMax(f32),
        -std.math.floatMax(f32),
        std.math.inf(f32),
        -std.math.inf(f32),
        std.math.nan(f32),
    };
    const trials = test_seed.scale(200);
    for (0..trials) |_| {
        const ch = cell_heights[r.uintLessThan(usize, cell_heights.len)];
        const ch_f: f32 = @floatFromInt(@max(ch, 1));
        var b: Backend = .{ .cell_h = ch };
        // 1. Exact conservation on integer pixel deltas.
        var total_px: i64 = 0;
        var total_lines: i64 = 0;
        for (0..40) |_| {
            const d: i32 = r.intRangeAtMost(i32, -200, 200);
            total_px += d;
            total_lines += b.applyScrollDelta(@floatFromInt(d));
            try std.testing.expect(std.math.isFinite(b.scroll_y_px));
            try std.testing.expect(b.scroll_y_px >= 0.0 and b.scroll_y_px < ch_f);
        }
        const eff_ch: i64 = @max(ch, 1);
        const reconstructed: i64 = total_lines * eff_ch + @as(i64, @intFromFloat(@round(b.scroll_y_px)));
        try std.testing.expectEqual(total_px, reconstructed);

        // 2. Hostile / non-finite / huge deltas always terminate and keep scroll_y_px finite & in [0, ch).
        for (hostile) |d| {
            _ = b.applyScrollDelta(d);
            try std.testing.expect(std.math.isFinite(b.scroll_y_px));
            try std.testing.expect(b.scroll_y_px >= 0.0 and b.scroll_y_px < ch_f);
        }
        // Corrupted initial scroll_y_px self-heals.
        b.scroll_y_px = std.math.nan(f32);
        _ = b.applyScrollDelta(5.0);
        try std.testing.expect(std.math.isFinite(b.scroll_y_px));
        try std.testing.expect(b.scroll_y_px >= 0.0 and b.scroll_y_px < ch_f);
    }

    // attachImageRgba overflow guard (stride = w * 4 must not overflow u32)
    var img_b: Backend = .{ .active = true, .ctrl_fd = 0 };
    try std.testing.expect(!img_b.attachImageRgba(1, 0x4000_0001, 1, &.{ 1, 2, 3, 4 }));
    try std.testing.expect(!img_b.attachImageRgba(1, 0, 10, &.{}));
}

test "property: translateGridToSlot respects draw.rows_max/cols_max and proto slot bounds" {
    const seed = test_seed.get(702);
    errdefer test_seed.report(seed);
    var prng = std.Random.DefaultPrng.init(seed);
    const r = prng.random();

    const grid = try std.heap.page_allocator.create([draw.rows_max][draw.cols_max]draw.Cell);
    defer std.heap.page_allocator.destroy(grid);
    const prev = try std.heap.page_allocator.create([draw.rows_max][draw.cols_max]draw.Cell);
    defer std.heap.page_allocator.destroy(prev);
    const slot = try std.heap.page_allocator.create(proto.FrameSlot);
    defer std.heap.page_allocator.destroy(slot);
    @memset(std.mem.sliceAsBytes(grid), 0);
    @memset(std.mem.sliceAsBytes(prev), 0);
    // Seed a few Org headings and image placeholders in row 0..3.
    const h = "* Heading";
    for (h, 0..) |ch, i| grid[0][i] = .{ .cp = ch, .fg = 0x51afef };
    grid[1][0] = .{ .cp = draw.img_placeholder, .fg = 42, .img_row = 1, .img_col = 0 };

    const row_cases = [_]u16{ 0, 1, 4, 24, draw.rows_max, draw.rows_max + 50, 600 };
    const col_cases = [_]u16{ 0, 1, 3, 80, draw.cols_max, draw.cols_max + 200, 1000 };
    for (row_cases) |ri| {
        for (col_cases) |ci| {
            var pv = r.boolean();
            slot.meta = .{};
            translateGridToSlot(slot, grid, prev, &pv, ri, ci, 0, 0, proto.CURSOR_BLOCK, r.boolean(), 12, 24, 0.0, r.boolean(), r.boolean());
            try std.testing.expect(pv);
            try std.testing.expect(slot.meta.rows <= draw.rows_max);
            try std.testing.expect(slot.meta.rows <= proto.MAX_ROWS);
            try std.testing.expect(slot.meta.cols <= draw.cols_max);
            try std.testing.expect(slot.meta.cell_count <= proto.MAX_CELLS);
            try std.testing.expectEqual(@as(u32, slot.meta.rows) * @as(u32, slot.meta.cols), slot.meta.cell_count);
            try std.testing.expect(slot.meta.span_count <= proto.MAX_SPANS);
            try std.testing.expect(slot.meta.utf8_len <= proto.MAX_UTF8_BYTES);
            try std.testing.expect(slot.meta.image_count <= proto.MAX_IMAGES);
        }
    }
}

test "a glass frame is translucent: no FLAG_OPAQUE, Kaj's glass under clear cells; noglass is opaque (T582)" {
    const grid = try std.heap.page_allocator.create([draw.rows_max][draw.cols_max]draw.Cell);
    defer std.heap.page_allocator.destroy(grid);
    const prev = try std.heap.page_allocator.create([draw.rows_max][draw.cols_max]draw.Cell);
    defer std.heap.page_allocator.destroy(prev);
    const slot = try std.heap.page_allocator.create(proto.FrameSlot);
    defer std.heap.page_allocator.destroy(slot);
    for (0..2) |r| @memset(grid[r][0..8], .{ .clear = true });
    for ([_]bool{ true, false }) |glass| {
        var pv = false;
        slot.meta = .{};
        translateGridToSlot(slot, grid, prev, &pv, 2, 8, 0, 0, proto.CURSOR_BAR, true, 12, 24, 0.0, false, glass);
        const opaque_flag = slot.meta.flags & proto.FLAG_OPAQUE != 0;
        const alpha: u32 = slot.meta.bg_rgba >> 24;
        try std.testing.expectEqual(!glass, opaque_flag);
        if (glass) {
            try std.testing.expectEqual(glass_bg_rgba, slot.meta.bg_rgba);
            try std.testing.expect(alpha < 255);
        } else try std.testing.expectEqual(@as(u32, 255), alpha);
        // A clear cell carries no colour of its own: the frame's background shows.
        try std.testing.expectEqual(@as(u32, 0), slot.cells[0].bg_rgba);
        try std.testing.expectEqual(@as(u32, 0), slot.cells[0].attrs & proto.ATTR_BG_CUSTOM);
    }
}

/// Drain B's keys into OUT; how many.
fn drainKeys(b: *Backend, out: []keys.Key) usize {
    var n: usize = 0;
    while (b.nextKey()) |k| : (n += 1) out[n] = k;
    return n;
}

test "property: under Kaj the InputRing gives no keys, only scroll, so a typed key lands once (T602)" {
    // segel copies each key it sends Kaj into the pane's ring while Kaj writes
    // it to the PTY. Oracle (metamorphic): a Kaj-bound backend's keys from a
    // stream are a standalone backend's keys from the same stream with its key
    // events removed; standalone, key events still give keys.
    const seed = test_seed.get(703);
    errdefer test_seed.report(seed);
    var prng = std.Random.DefaultPrng.init(seed);
    const r = prng.random();
    const key = @intFromEnum(proto.InputKind.key);
    const syms = [_]u32{ 'a', 'x', 'i', ':', '!', ' ', 0xe9, 0xff1b, 0xff0d, 0xff08, 0xff09, 0xff52, 0xffbe, 0xffe1, 0xffe3, 0x20ac, 0 };
    const kinds = [_]u8{ key, @intFromEnum(proto.InputKind.pointer_scroll), @intFromEnum(proto.InputKind.pointer_motion), @intFromEnum(proto.InputKind.pointer_button) };
    var ends: [3][2]i32 = undefined;
    var bs: [3]Backend = .{ .{}, .{}, .{} };
    // 0: under Kaj, 1: standalone, 2: standalone fed the stream without keys.
    for (&bs, &ends, [_]bool{ true, false, false }) |*b, *sv, via_kaj| {
        try std.testing.expectEqual(@as(usize, 0), linux.socketpair(linux.AF.UNIX, linux.SOCK.STREAM | linux.SOCK.CLOEXEC, 0, sv));
        try std.testing.expect(b.attachSocket(sv[0], via_kaj));
        b.cell_h = 20;
    }
    defer for (&bs, &ends) |*b, sv| {
        b.deinit();
        _ = linux.close(sv[1]);
    };
    var got: [3][4096]keys.Key = undefined;
    var typed: usize = 0;
    var took: usize = 0;
    var scrolled: usize = 0;
    for (0..test_seed.scale(300)) |_| {
        // Swarm: each case draws which kinds it sends and how many events.
        var active: [kinds.len]bool = undefined;
        for (&active) |*a| a.* = r.boolean();
        active[r.uintLessThan(usize, kinds.len)] = true;
        const len = switch (r.uintLessThan(u8, 3)) {
            0 => r.uintAtMost(usize, 3),
            1 => r.intRangeAtMost(usize, 4, 40),
            else => r.intRangeAtMost(usize, 41, 400),
        };
        for (0..len) |_| {
            var kind = kinds[r.uintLessThan(usize, kinds.len)];
            while (!active[std.mem.indexOfScalar(u8, &kinds, kind).?]) kind = kinds[r.uintLessThan(usize, kinds.len)];
            var ev: proto.InputEvent = .{ .kind = kind, .state = r.uintAtMost(u8, 2), .mods = r.int(u8) & 0x0f };
            if (kind == key) ev.keysym = syms[r.uintLessThan(usize, syms.len)];
            if (kind == kinds[1]) ev.dy_px = @floatFromInt(r.intRangeAtMost(i32, -120, 120));
            for (&bs, 0..) |*b, i| {
                if (i == 2 and kind == key) continue;
                try std.testing.expect(b.input_ring.?.push(ev));
            }
            if (kind == key and keyOf(ev) != null) typed += 1;
        }
        var n: [3]usize = undefined;
        for (&bs, &got, &n) |*b, *g, *c| c.* = drainKeys(b, g);
        try std.testing.expectEqualSlices(keys.Key, got[2][0..n[2]], got[0][0..n[0]]);
        try std.testing.expect(n[1] >= n[0]);
        if (n[1] > n[2]) took += 1;
        if (n[0] > 0) scrolled += 1;
    }
    // Reach: cases typed keys the standalone backend took, and scrolled under Kaj.
    try std.testing.expect(typed > 0);
    try std.testing.expect(took > 0);
    try std.testing.expect(scrolled > 0);
}

test "property: a redraw wakes the host exactly when the frame it publishes changed" {
    // Tern redraws every loop turn; an unchanged frame must not wake the host
    // (segel repainted on each wake). Oracle (model): the inputs of the last
    // published frame; a redraw wakes once iff its inputs differ from them or
    // the frame was invalidated, and the slab's published generation agrees.
    const seed = test_seed.get(680);
    errdefer test_seed.report(seed);
    var prng = std.Random.DefaultPrng.init(seed);
    const r = prng.random();
    var sv: [2]i32 = undefined;
    try std.testing.expectEqual(@as(usize, 0), linux.socketpair(linux.AF.UNIX, linux.SOCK.STREAM | linux.SOCK.CLOEXEC, 0, &sv));
    defer _ = linux.close(sv[1]);
    var b: Backend = .{};
    try std.testing.expect(b.attachSocket(sv[0], false));
    defer b.deinit();
    const grid = try std.testing.allocator.create([draw.rows_max][draw.cols_max]draw.Cell);
    defer std.testing.allocator.destroy(grid);
    const prev = try std.testing.allocator.create([draw.rows_max][draw.cols_max]draw.Cell);
    defer std.testing.allocator.destroy(prev);
    for (grid) |*row| row.* = @splat(.{});
    var prev_valid = false;
    // A window showing a doc (doc.zig): what it draws is its doc's hash, its
    // rect, its top line and its cursor line.
    var d: doc.Doc = .{};
    defer d.deinit(std.testing.allocator);
    var doc_lines = try doc.genDoc(r, &d, std.testing.allocator);
    const In = struct { rows: u16, cols: u16, cy: u16, cx: u16, vis: bool, glass: bool, scroll: f32, cell_h: u16, style: u8, prose: bool, view: bool, dh: u64, vx: u16, vw: u16, top: u64, cur: u64 };
    var in: In = .{ .rows = 24, .cols = 80, .cy = 0, .cx = 0, .vis = true, .glass = false, .scroll = 0, .cell_h = 24, .style = 2, .prose = false, .view = false, .dh = d.hash, .vx = 0, .vw = 80, .top = 0, .cur = 0 };
    var ops: [14]bool = @splat(true);
    var last: ?In = null;
    var last_cell_gen: u64 = 0;
    var cell_gen: u64 = 1;
    var woke: usize = 0;
    var quiet: usize = 0;
    for (0..test_seed.scale(2000)) |step| {
        // Swarm: every 40 redraws a fresh subset of inputs may change; the
        // rest are idle redraws, as the loop does.
        if (step % 40 == 0) for (&ops) |*o| {
            o.* = r.boolean();
        };
        const op = r.uintLessThan(u8, 17);
        if (op < ops.len and !ops[op]) continue;
        switch (op) {
            0 => {
                const c = &grid[r.uintLessThan(usize, in.rows)][r.uintLessThan(usize, in.cols)];
                c.cp = if (c.cp >= 'z') ' ' else c.cp + 1;
                cell_gen += 1;
            },
            1 => in.cx = r.uintLessThan(u16, in.cols),
            2 => in.cy = r.uintLessThan(u16, in.rows),
            3 => in.vis = !in.vis,
            4 => in.glass = !in.glass,
            5 => in.view = !in.view,
            6 => in.scroll = @floatFromInt(r.uintAtMost(u16, 40)),
            7 => in.cell_h = r.intRangeAtMost(u16, 16, 30),
            8 => prev_valid = false,
            9 => in.style = if (in.style == 2) 1 else 2,
            10 => in.prose = !in.prose,
            11 => {
                in.top = r.uintLessThan(u64, doc_lines);
                in.cur = r.uintLessThan(u64, doc_lines);
            },
            12 => {
                doc_lines = try doc.genDoc(r, &d, std.testing.allocator);
                in.dh = d.hash;
                in.top = 0;
                in.cur = 0;
            },
            13 => {
                in.vx = r.uintLessThan(u16, in.cols);
                in.vw = r.intRangeAtMost(u16, 1, in.cols - in.vx);
            },
            else => {},
        }
        b.glass = in.glass;
        b.scroll_y_px = in.scroll;
        b.cell_h = in.cell_h;
        b.prose_mode = in.prose;
        const was_valid = prev_valid;
        const gen0 = b.slab.?.hdr.pub_gen;
        const views = [_]doc_sgtg2.View{.{ .d = &d, .x = in.vx, .y = 0, .w = in.vw, .h = in.rows, .top = in.top, .cursor = in.cur }};
        b.publishGridSlice(grid, prev, &prev_valid, 0, in.rows, in.cols, in.cy, in.cx, in.style, in.vis, if (in.view) &views else &.{});
        prev_valid = true;
        // A hidden view's fields draw nothing.
        var seen = in;
        if (!seen.view) {
            seen.dh = 0;
            seen.vx = 0;
            seen.vw = 0;
            seen.top = 0;
            seen.cur = 0;
        }
        const changed = !was_valid or last == null or !std.meta.eql(last.?, seen) or last_cell_gen != cell_gen;
        const wakes = proto.drainWake(b.wake_fd);
        try std.testing.expectEqual(@as(u64, @intFromBool(changed)), wakes);
        try std.testing.expectEqual(gen0 + @intFromBool(changed), b.slab.?.hdr.pub_gen);
        if (changed) {
            last = seen;
            last_cell_gen = cell_gen;
            woke += 1;
        } else quiet += 1;
    }
    // Reach: both kinds of redraw happened, many times.
    try std.testing.expect(woke > 50);
    try std.testing.expect(quiet > 50);
}

test "deinit sends detach_surface for its surface, then closes the socket" {
    // Under kaj (native_bind) and standalone (attach_surface) alike.
    for ([_]bool{ true, false }) |via_kaj| {
        var sv: [2]i32 = undefined;
        try std.testing.expectEqual(@as(usize, 0), linux.socketpair(linux.AF.UNIX, linux.SOCK.STREAM | linux.SOCK.CLOEXEC, 0, &sv));
        const peer = sv[1];
        defer _ = linux.close(peer);
        var b: Backend = .{};
        try std.testing.expect(b.attachSocket(sv[0], via_kaj));
        const sid = b.surface_id;

        var buf: [256]u8 = undefined;
        var fds: [proto.MAX_CTRL_FDS]i32 = @splat(-1);
        const bind = try proto.recvMsgWithFds(peer, &buf, &fds);
        for (fds[0..bind.fd_count]) |fd| _ = linux.close(fd);
        const want_op: proto.KajOp = if (via_kaj) .native_bind else .attach_surface;
        try std.testing.expectEqual(@intFromEnum(want_op), bind.hdr.opcode);

        b.deinit();
        try std.testing.expect(!b.active);
        try std.testing.expect(b.probed);

        const det = try proto.recvMsgWithFds(peer, &buf, &fds);
        try std.testing.expectEqual(@intFromEnum(proto.KajOp.detach_surface), det.hdr.opcode);
        try std.testing.expectEqual(@as(usize, 0), det.fd_count);
        try std.testing.expectEqual(@as(usize, @sizeOf(proto.DetachSurfacePayload)), det.payload_len);
        var payload: proto.DetachSurfacePayload = undefined;
        @memcpy(std.mem.asBytes(&payload), buf[0..det.payload_len]);
        try std.testing.expectEqual(sid, payload.surface_id);
        // Our end is closed: the next read is EOF, not another message.
        try std.testing.expectError(error.Eof, proto.recvMsgWithFds(peer, &buf, &fds));

        // A second deinit (an exit path after exec! failed) sends nothing.
        b.deinit();
    }
}

test "nextKey drains the InputRing into Tern keys: text, specials, Ctrl/Alt, scroll lines" {
    const ring = try std.testing.allocator.create(proto.InputRing);
    defer std.testing.allocator.destroy(ring);
    ring.* = .{};
    var b: Backend = .{ .active = true, .input_ring = ring, .cell_h = 20 };
    const key = @intFromEnum(proto.InputKind.key);
    var e_utf8: proto.InputEvent = .{ .kind = key, .state = 1, .keysym = 0xe9, .utf8_len = 2 };
    @memcpy(e_utf8.utf8[0..2], "é");
    const evs = [_]proto.InputEvent{
        .{ .kind = key, .state = 1, .keysym = ':' },
        .{ .kind = key, .state = 0, .keysym = ':' }, // release: no key
        .{ .kind = key, .state = 1, .keysym = 0xffe1 }, // Shift_L alone: no key
        .{ .kind = key, .state = 2, .keysym = 'q' }, // repeat counts
        .{ .kind = key, .state = 1, .keysym = '!' },
        .{ .kind = key, .state = 1, .keysym = 0xff0d },
        .{ .kind = key, .state = 1, .keysym = 0xff1b },
        .{ .kind = key, .state = 1, .mods = 2, .keysym = 'C' },
        .{ .kind = key, .state = 1, .mods = 4, .keysym = 'x' },
        .{ .kind = key, .state = 1, .mods = 1, .keysym = 0xff52 },
        .{ .kind = key, .state = 1, .keysym = 0xffc2 },
        e_utf8,
        .{ .kind = @intFromEnum(proto.InputKind.pointer_motion), .x_px = 5 },
        .{ .kind = @intFromEnum(proto.InputKind.pointer_scroll), .dy_px = 50 }, // 2.5 lines down
        .{ .kind = @intFromEnum(proto.InputKind.pointer_scroll), .dy_px = -30 }, // 0.5 + -1.5: 1 up
        .{ .kind = @intFromEnum(proto.InputKind.pointer_scroll), .dy_px = 1e9 },
    };
    for (evs) |ev| try std.testing.expect(ring.push(ev));
    const want = [_]keys.Key{
        ':',                       'q',                   '!',                 keys.enter, keys.esc,
        keys.ctrlKey('c'),         'x' | keys.alt,        keys.up | keys.shift, keys.f1 + 4, 0xe9,
        keys.ctrlKey('e'),         keys.ctrlKey('e'),     keys.ctrlKey('y'),
    };
    for (want) |k| try std.testing.expectEqual(@as(?keys.Key, k), b.nextKey());
    // A flung scroll is capped, then the ring is empty.
    var n: usize = 0;
    while (b.nextKey()) |k| : (n += 1) try std.testing.expectEqual(keys.ctrlKey('e'), k);
    try std.testing.expectEqual(@as(usize, scroll_lines_max), n);
    try std.testing.expectEqual(ring.head, ring.tail);
    try std.testing.expectEqual(@as(?keys.Key, null), b.nextKey());
}
