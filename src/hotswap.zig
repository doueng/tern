//! Live native hot-swap host runtime for Tern (Stage 1).
//! Static .bss `hot_slots` keeps `--dump-image` addresses invariant across swaps.
const std = @import("std");
const mk = @import("vim/motion_kernel_malm.zig");

pub const MalmModuleHeader = mk.MalmModuleHeader;
pub const MotionKernelVTable = mk.MotionKernelVTable;
pub const ScrollState = mk.ScrollState;
pub const WordClass = mk.WordClass;

pub const magic_mlm1: u32 = 0x4D4C4D31;
pub const max_hot_mods: usize = 8;
pub const max_swaps_cap: u32 = 128;
pub const slot_motion_kernel: usize = 0;

pub const SwapError = error{
    InvalidSlot,
    SwapCapReached,
    DlOpenFailed,
    MissingEntrySymbol,
    InvalidMagic,
    AbiVersionMismatch,
    SchemaHashMismatch,
    VTableSizeMismatch,
};

extern fn malm_hot_guard_call(
    func: *const fn (*anyopaque) callconv(.c) void,
    ctx: *anyopaque,
    err_buf: [*]u8,
    err_cap: usize,
) callconv(.c) c_int;

extern fn malm_host_trap_unwind(msg: [*]const u8, len: usize) callconv(.c) noreturn;
extern fn malm_dlopen(path: [*:0]const u8) callconv(.c) ?*anyopaque;
extern fn malm_dlsym(handle: *anyopaque, sym: [*:0]const u8) callconv(.c) ?*anyopaque;
extern fn malm_dlclose(handle: *anyopaque) callconv(.c) c_int;
extern fn malm_so_is_mapped(path: [*:0]const u8) callconv(.c) c_int;

const EntryFn = *const fn () callconv(.c) *const MalmModuleHeader;
const TrapCb = *const fn ([*]const u8, usize) callconv(.c) noreturn;
const SetTrapFn = *const fn (?TrapCb) callconv(.c) void;

pub const HotSlot = struct {
    name: [*:0]const u8 = "",
    initialized: bool = false,
    expected_schema_hash: u64 = 0,
    expected_abi_version: u32 = 1,
    vtable_size: u32 = 0,
    static_vtable: ?*const anyopaque = null,
    active_vtable: ?*const anyopaque = null,
    prev_vtable: ?*const anyopaque = null,
    active_handle: ?*anyopaque = null,
    prev_handle: ?*anyopaque = null,
    retiring_handle: ?*anyopaque = null,
    retiring_path: [256]u8 = @splat(0),
    active_path: [256]u8 = @splat(0),
    prev_path: [256]u8 = @splat(0),
    active_seq: u64 = 0,
    prev_seq: u64 = 0,
    swap_count: u32 = 0,
    unmap_failures: u32 = 0,
    rollback_count: u32 = 0,
    quarantined_seq: u64 = 0,
    last_fault: [128]u8 = @splat(0),
    last_fault_len: usize = 0,

    pub fn lastFaultSlice(self: *const HotSlot) []const u8 {
        return self.last_fault[0..self.last_fault_len];
    }
};

pub var hot_slots: [max_hot_mods]HotSlot = @splat(.{});
var initialized_defaults: bool = false;

pub fn initDefaults() void {
    if (initialized_defaults) return;
    registerSlot(
        slot_motion_kernel,
        "motion-kernel",
        mk.MotionKernelVTable_schema_hash,
        mk.MotionKernelVTable_abi_version,
        @sizeOf(MotionKernelVTable),
        @ptrCast(&mk.MotionKernelVTable_default),
    );
    initialized_defaults = true;
}

pub fn registerSlot(
    id: usize,
    name: [*:0]const u8,
    schema_hash: u64,
    abi_version: u32,
    vtable_size: u32,
    static_vt: *const anyopaque,
) void {
    std.debug.assert(id < max_hot_mods);
    hot_slots[id] = .{
        .name = name,
        .initialized = true,
        .expected_schema_hash = schema_hash,
        .expected_abi_version = abi_version,
        .vtable_size = vtable_size,
        .static_vtable = static_vt,
        .active_vtable = static_vt,
        .prev_vtable = static_vt,
    };
}

pub fn slotIdByName(name: []const u8) ?usize {
    initDefaults();
    for (&hot_slots, 0..) |*s, i| {
        if (!s.initialized) continue;
        if (std.mem.eql(u8, std.mem.span(s.name), name)) return i;
    }
    return null;
}

fn copyPath(dst: *[256]u8, src: []const u8) void {
    @memset(dst, 0);
    const n = @min(src.len, dst.len - 1);
    @memcpy(dst[0..n], src[0..n]);
}

pub fn tickFence() void {
    for (&hot_slots) |*slot| {
        if (slot.retiring_handle) |h| {
            _ = malm_dlclose(h);
            slot.retiring_handle = null;
            if (slot.retiring_path[0] != 0) {
                if (malm_so_is_mapped(@ptrCast(&slot.retiring_path)) > 0) slot.unmap_failures += 1;
                @memset(&slot.retiring_path, 0);
            }
        }
    }
}

pub fn loadSlot(slot_id: usize, so_path: []const u8) SwapError!u64 {
    initDefaults();
    if (slot_id >= max_hot_mods or !hot_slots[slot_id].initialized) return error.InvalidSlot;
    const slot = &hot_slots[slot_id];
    if (slot.unmap_failures >= max_swaps_cap) return error.SwapCapReached;
    tickFence();

    var path_z: [256]u8 = @splat(0);
    if (so_path.len >= path_z.len) return error.DlOpenFailed;
    @memcpy(path_z[0..so_path.len], so_path);

    const handle = malm_dlopen(@ptrCast(&path_z)) orelse return error.DlOpenFailed;
    errdefer _ = malm_dlclose(handle);

    const entry_raw = malm_dlsym(handle, "malm_hotswap_entry_v1") orelse return error.MissingEntrySymbol;
    const entry_fn: EntryFn = @ptrCast(@alignCast(entry_raw));
    const hdr = entry_fn();

    if (hdr.magic != magic_mlm1) return error.InvalidMagic;
    if (hdr.abi_version != slot.expected_abi_version) return error.AbiVersionMismatch;
    if (hdr.schema_hash != slot.expected_schema_hash) return error.SchemaHashMismatch;
    if (hdr.vtable_size != slot.vtable_size) return error.VTableSizeMismatch;

    if (malm_dlsym(handle, "malm_hotswap_set_trap_v1")) |set_raw| {
        const set_fn: SetTrapFn = @ptrCast(@alignCast(set_raw));
        set_fn(&malm_host_trap_unwind);
    }

    slot.retiring_handle = slot.prev_handle;
    slot.retiring_path = slot.prev_path;
    slot.prev_handle = slot.active_handle;
    slot.prev_path = slot.active_path;
    slot.prev_vtable = slot.active_vtable;
    slot.prev_seq = slot.active_seq;

    slot.active_handle = handle;
    copyPath(&slot.active_path, so_path);
    slot.active_vtable = hdr.vtable_ptr;
    slot.active_seq = hdr.build_seq;
    slot.swap_count += 1;
    return hdr.build_seq;
}

pub fn rollbackSlot(slot_id: usize, fault_msg: []const u8) void {
    const slot = &hot_slots[slot_id];
    slot.quarantined_seq = slot.active_seq;
    slot.active_vtable = if (slot.prev_vtable != slot.active_vtable and slot.prev_vtable != null)
        slot.prev_vtable
    else
        slot.static_vtable;
    slot.active_seq = slot.prev_seq;
    slot.rollback_count += 1;
    const n = @min(fault_msg.len, slot.last_fault.len);
    @memcpy(slot.last_fault[0..n], fault_msg[0..n]);
    slot.last_fault_len = n;
}

pub fn clampScrollGuarded(st: *ScrollState) bool {
    initDefaults();
    const shadow = st.*;
    const Ctx = struct {
        vt: *const MotionKernelVTable,
        s: *ScrollState,
    };
    const vt: *const MotionKernelVTable = @ptrCast(@alignCast(hot_slots[slot_motion_kernel].active_vtable.?));
    var ctx = Ctx{ .vt = vt, .s = st };
    const Tramp = struct {
        fn run(raw: *anyopaque) callconv(.c) void {
            const c: *Ctx = @ptrCast(@alignCast(raw));
            c.vt.clamp_scroll(c.s);
        }
    };
    var err_buf: [128]u8 = @splat(0);
    const code = malm_hot_guard_call(&Tramp.run, @ptrCast(&ctx), &err_buf, err_buf.len);
    if (code == 0) return true;
    const msg = std.mem.sliceTo(&err_buf, 0);
    rollbackSlot(slot_motion_kernel, if (msg.len > 0) msg else "trap");
    st.* = shadow;
    const fb: *const MotionKernelVTable = @ptrCast(@alignCast(hot_slots[slot_motion_kernel].active_vtable.?));
    fb.clamp_scroll(st);
    return false;
}

test "tern hotswap HotSlot clampScrollGuarded and panic rollback" {
    initDefaults();
    var s = ScrollState{ .top = 0, .cursor = 23, .lines = 100, .height = 24, .margin = 3 };
    try std.testing.expect(clampScrollGuarded(&s));
    try std.testing.expectEqual(@as(u32, 3), s.top);

    // Plant a panicking vtable and verify rollback restores shadow + re-runs static vtable
    const bad_vt = MotionKernelVTable{
        .classify_byte = mk.MotionKernelVTable_default.classify_byte,
        .soft_wrap_rows = mk.MotionKernelVTable_default.soft_wrap_rows,
        .clamp_scroll = struct {
            fn f(st: *ScrollState) callconv(.c) void {
                st.top = 999;
                const m = "tern planted trap";
                malm_host_trap_unwind(m.ptr, m.len);
            }
        }.f,
    };
    hot_slots[slot_motion_kernel].prev_vtable = @ptrCast(&mk.MotionKernelVTable_default);
    hot_slots[slot_motion_kernel].active_vtable = @ptrCast(&bad_vt);
    hot_slots[slot_motion_kernel].active_seq = 9;

    var s2 = ScrollState{ .top = 0, .cursor = 23, .lines = 100, .height = 24, .margin = 3 };
    try std.testing.expect(!clampScrollGuarded(&s2));
    try std.testing.expectEqual(@as(u32, 3), s2.top);
    try std.testing.expectEqual(@as(u32, 1), hot_slots[slot_motion_kernel].rollback_count);
    try std.testing.expectEqualStrings("tern planted trap", hot_slots[slot_motion_kernel].lastFaultSlice());
}
