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
    cell_w: u16 = 12,
    cell_h: u16 = 24,
    base_font_px: u16 = 20,
    scroll_y_px: f32 = 0,
    prose_mode: bool = false,
    req_seq: u64 = 1,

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

    fn attachSocket(self: *Backend, ctrl_fd: i32, via_kaj: bool) bool {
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
        const sid: u64 = 0x5445524E_00000000 | pid;
        self.writer = proto.SlabWriter.init(slab, sid);
        slab.hdr.base_font_px = self.base_font_px;
        slab.hdr.cell_w = self.cell_w;
        slab.hdr.cell_h = self.cell_h;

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
        self.active = true;
        return true;
    }

    pub fn deinit(self: *Backend) void {
        if (self.input_ring) |r| proto.munmapInputRing(r);
        if (self.slab) |s| proto.munmapSlab(s);
        if (self.slab_fd >= 0) _ = linux.close(self.slab_fd);
        if (self.wake_fd >= 0) _ = linux.close(self.wake_fd);
        if (self.input_fd >= 0) _ = linux.close(self.input_fd);
        if (self.ctrl_fd >= 0) _ = linux.close(self.ctrl_fd);
        self.* = .{};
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

    /// Translate Tern's 128-bit Cell grid directly into an SGTG v2 FrameSlot (zero ANSI escapes).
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
        if (!self.active or self.slab == null) return;
        const slot = self.writer.beginFrame();
        translateGridToSlot(slot, grid, prev, prev_valid, rows, cols, cy, cx, cursor_style, cursor_vis, self.cell_w, self.cell_h, self.scroll_y_px, self.prose_mode);
        _ = self.writer.commitFrame();
        if (self.wake_fd >= 0) proto.signalWake(self.wake_fd);
    }
};

pub var global: Backend = .{};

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
) void {
    const cw_f: f32 = @floatFromInt(@max(cell_w, 1));
    const ch_f: f32 = @floatFromInt(@max(cell_h, 1));
    const max_r: u16 = @min(rows_in, @min(@as(u16, @intCast(proto.MAX_ROWS)), @as(u16, draw.rows_max)));
    const max_c: u16 = if (max_r == 0) 0 else @min(cols_in, @min(@as(u16, @intCast(proto.MAX_CELLS / max_r)), @as(u16, draw.cols_max)));
    const total_cells: u32 = @as(u32, max_r) * @as(u32, max_c);

    slot.meta.flags = proto.FLAG_READY | proto.FLAG_FOCUSED | proto.FLAG_OPAQUE |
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
    slot.meta.bg_rgba = rgbToRgba(0x282c34, 255);
    slot.meta.fg_rgba = rgbToRgba(0xbbc2cf, 255);
    slot.meta.cursor_rgba = rgbToRgba(0x51afef, 255);
    slot.meta.cursor_text_rgba = rgbToRgba(0x282c34, 255);

    var span_n: u32 = 0;
    var utf8_n: u32 = 0;
    var img_n: u32 = 0;

    for (0..max_r) |r| {
        const changed = !prev_valid.* or !std.mem.eql(u8, std.mem.sliceAsBytes(grid[r][0..max_c]), std.mem.sliceAsBytes(prev[r][0..max_c]));
        if (changed) slot.meta.markRowDirty(r);

        // Detect Org heading rows for proportional prose rendering when prose_mode is enabled
        var emitted_prose = false;
        if (prose_mode and max_c > 2 and grid[r][0].cp == '*' and (grid[r][1].cp == ' ' or grid[r][1].cp == '*')) {
            if (span_n < proto.MAX_SPANS) {
                const start_off = utf8_n;
                var end_c: usize = max_c;
                while (end_c > 0 and grid[r][end_c - 1].cp == ' ') end_c -= 1;
                for (0..end_c) |c| {
                    var ub: [4]u8 = undefined;
                    const n = std.unicode.utf8Encode(grid[r][c].cp, &ub) catch continue;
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
                        .font_px = if (grid[r][1].cp == ' ') 26 else 22,
                        .face_id = @intFromEnum(proto.FontFaceId.prose_bold),
                        .flags = proto.SPAN_APPLY_SCROLL,
                        .fg_rgba = rgbToRgba(grid[r][0].fg, 255),
                    };
                    span_n += 1;
                    emitted_prose = true;
                }
            }
        }

        const base = r * max_c;
        var c: usize = 0;
        while (c < max_c) : (c += 1) {
            const cell = grid[r][c];
            if (emitted_prose) {
                slot.cells[base + c] = .{ .cp = ' ', .fg_rgba = slot.meta.fg_rgba, .bg_rgba = slot.meta.bg_rgba, .attrs = 0 };
                continue;
            }
            // Convert Kitty U+10EEEE image placeholder runs into direct GPU ImagePlacement
            if (cell.img_row == 1 and cell.img_col == 0 and cell.cp == draw.img_placeholder and img_n < proto.MAX_IMAGES) {
                var run_cols: usize = 1;
                while (c + run_cols < max_c and grid[r][c + run_cols].cp == draw.img_placeholder and grid[r][c + run_cols].img_row == 1) : (run_cols += 1) {}
                var run_rows: usize = 1;
                while (r + run_rows < max_r and grid[r + run_rows][c].cp == draw.img_placeholder and grid[r + run_rows][c].img_row == run_rows + 1) : (run_rows += 1) {}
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
        if (changed) @memcpy(prev[r][0..max_c], grid[r][0..max_c]);
    }
    slot.meta.span_count = span_n;
    slot.meta.utf8_len = utf8_n;
    slot.meta.image_count = img_n;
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
    translateGridToSlot(slot, grid, prev, &pv, 4, 16, 1, 0, proto.CURSOR_BAR, true, 12, 24, 4.0, true);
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
            translateGridToSlot(slot, grid, prev, &pv, ri, ci, 0, 0, proto.CURSOR_BLOCK, r.boolean(), 12, 24, 0.0, r.boolean());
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
