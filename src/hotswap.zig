//! Live native hot-swap host runtime for Tern (Stage 1), pure Zig (zero C/libc).
//! Static .bss `hot_slots` keeps `--dump-image` addresses invariant across swaps.
const std = @import("std");
const builtin = @import("builtin");
const linux = std.os.linux;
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

// ---------------------------------------------------------------- Pure-Zig signal-safe guard

const JmpBuf = switch (builtin.cpu.arch) {
    .aarch64 => [22]u64, // x19..x28 (10), fp, lr, sp, d8..d15 (8) = 21 + pad
    .x86_64 => [8]u64, // rbx, rbp, r12..r15, rsp, rip
    else => @compileError("unsupported arch for hotswap guard"),
};

threadlocal var tls_jmp: JmpBuf = @splat(0);
threadlocal var tls_active: bool = false;
threadlocal var tls_err_buf: ?[*]u8 = null;
threadlocal var tls_err_cap: usize = 0;

fn saveCtxImpl() callconv(.naked) void {
    switch (builtin.cpu.arch) {
        .aarch64 => asm volatile (
            \\stp x19, x20, [x0, #0]
            \\stp x21, x22, [x0, #16]
            \\stp x23, x24, [x0, #32]
            \\stp x25, x26, [x0, #48]
            \\stp x27, x28, [x0, #64]
            \\stp x29, x30, [x0, #80]
            \\mov x1, sp
            \\str x1, [x0, #96]
            \\stp d8,  d9,  [x0, #104]
            \\stp d10, d11, [x0, #120]
            \\stp d12, d13, [x0, #136]
            \\stp d14, d15, [x0, #152]
            \\mov w0, #0
            \\ret
        ),
        .x86_64 => asm volatile (
            \\movq %%rbx, 0(%%rdi)
            \\movq %%rbp, 8(%%rdi)
            \\movq %%r12, 16(%%rdi)
            \\movq %%r13, 24(%%rdi)
            \\movq %%r14, 32(%%rdi)
            \\movq %%r15, 40(%%rdi)
            \\leaq 8(%%rsp), %%rax
            \\movq %%rax, 48(%%rdi)
            \\movq (%%rsp), %%rax
            \\movq %%rax, 56(%%rdi)
            \\xorl %%eax, %%eax
            \\ret
        ),
        else => unreachable,
    }
}

fn restoreCtxImpl() callconv(.naked) void {
    switch (builtin.cpu.arch) {
        .aarch64 => asm volatile (
            \\ldp x19, x20, [x0, #0]
            \\ldp x21, x22, [x0, #16]
            \\ldp x23, x24, [x0, #32]
            \\ldp x25, x26, [x0, #48]
            \\ldp x27, x28, [x0, #64]
            \\ldp x29, x30, [x0, #80]
            \\ldr x2, [x0, #96]
            \\mov sp, x2
            \\ldp d8,  d9,  [x0, #104]
            \\ldp d10, d11, [x0, #120]
            \\ldp d12, d13, [x0, #136]
            \\ldp d14, d15, [x0, #152]
            \\cmp w1, #0
            \\csinc w0, w1, wzr, ne
            \\ret
        ),
        .x86_64 => asm volatile (
            \\movq 0(%%rdi), %%rbx
            \\movq 8(%%rdi), %%rbp
            \\movq 16(%%rdi), %%r12
            \\movq 24(%%rdi), %%r13
            \\movq 32(%%rdi), %%r14
            \\movq 40(%%rdi), %%r15
            \\movq 48(%%rdi), %%rsp
            \\movl %%esi, %%eax
            \\testl %%eax, %%eax
            \\jnz 1f
            \\movl $1, %%eax
            \\1:
            \\jmpq *56(%%rdi)
        ),
        else => unreachable,
    }
}

inline fn saveCtx(buf: *JmpBuf) c_int {
    const f: *const fn (*JmpBuf) callconv(.c) c_int = @ptrCast(&saveCtxImpl);
    return f(buf);
}

inline fn restoreCtx(buf: *const JmpBuf, val: c_int) noreturn {
    const f: *const fn (*const JmpBuf, c_int) callconv(.c) noreturn = @ptrCast(&restoreCtxImpl);
    f(buf, val);
}

fn copyErrMsg(msg: []const u8) void {
    const buf = tls_err_buf orelse return;
    const cap = tls_err_cap;
    if (cap == 0) return;
    const n = @min(msg.len, cap - 1);
    if (n > 0) @memcpy(buf[0..n], msg[0..n]);
    buf[n] = 0;
}

fn hotSignalHandler(sig_in: linux.SIG) callconv(.c) void {
    const sig: c_int = @intCast(@backingInt(sig_in));
    if (!tls_active) {
        const dfl = linux.Sigaction{
            .handler = .{ .handler = linux.SIG.DFL },
            .mask = linux.sigemptyset(),
            .flags = 0,
        };
        _ = linux.sigaction(sig_in, &dfl, null);
        _ = linux.kill(linux.getpid(), sig_in);
        return;
    }
    const name: []const u8 = switch (sig_in) {
        .SEGV => "SIGSEGV",
        .BUS => "SIGBUS",
        .ILL => "SIGILL",
        .TRAP => "SIGTRAP",
        else => "signal",
    };
    copyErrMsg(name);
    tls_active = false;
    // Unblock the signal before unwinding so future faults are still caught.
    var set = linux.sigemptyset();
    linux.sigaddset(&set, sig_in);
    _ = linux.sigprocmask(linux.SIG.UNBLOCK, &set, null);
    restoreCtx(&tls_jmp, if (sig != 0) sig else 1);
}

pub fn malm_host_trap_unwind(msg: [*]const u8, len: usize) callconv(.c) noreturn {
    if (tls_active) {
        copyErrMsg(msg[0..len]);
        tls_active = false;
        restoreCtx(&tls_jmp, 255);
    }
    @trap();
}

/// Separate noinline helper so `saveCtx`'s dual-return does not clobber
/// locals in `hotGuardCall` across optimization levels.
noinline fn runGuardedInner(
    func: *const fn (*anyopaque) callconv(.c) void,
    ctx: *anyopaque,
) c_int {
    // Volatile prevents LLVM from sinking or caching across saveCtx.
    var fn_v: *const fn (*anyopaque) callconv(.c) void = func;
    var ctx_v: *anyopaque = ctx;
    const fn_ptr: *volatile *const fn (*anyopaque) callconv(.c) void = &fn_v;
    const ctx_ptr: *volatile *anyopaque = &ctx_v;

    const code = saveCtx(&tls_jmp);
    if (code == 0) {
        tls_active = true;
        fn_ptr.*(ctx_ptr.*);
        tls_active = false;
    }
    return code;
}

pub fn hotGuardCall(
    func: *const fn (*anyopaque) callconv(.c) void,
    ctx: *anyopaque,
    err_buf: [*]u8,
    err_cap: usize,
) c_int {
    const sa = linux.Sigaction{
        .handler = .{ .handler = hotSignalHandler },
        .mask = linux.sigemptyset(),
        .flags = linux.SA.NODEFER,
    };
    var old_segv: linux.Sigaction = undefined;
    var old_bus: linux.Sigaction = undefined;
    var old_ill: linux.Sigaction = undefined;
    var old_trap: linux.Sigaction = undefined;

    _ = linux.sigaction(.SEGV, &sa, &old_segv);
    _ = linux.sigaction(.BUS, &sa, &old_bus);
    _ = linux.sigaction(.ILL, &sa, &old_ill);
    _ = linux.sigaction(.TRAP, &sa, &old_trap);

    tls_err_buf = err_buf;
    tls_err_cap = err_cap;
    if (err_cap > 0) err_buf[0] = 0;

    const code = runGuardedInner(func, ctx);

    tls_active = false;
    tls_err_buf = null;
    tls_err_cap = 0;
    _ = linux.sigaction(.SEGV, &old_segv, null);
    _ = linux.sigaction(.BUS, &old_bus, null);
    _ = linux.sigaction(.ILL, &old_ill, null);
    _ = linux.sigaction(.TRAP, &old_trap, null);
    return code;
}

/// Scans `/proc/self/maps` in pure Zig to check whether `path` is still mapped.
/// Returns 1 if mapped, 0 if not mapped, -1 on open/read error.
pub fn soIsMapped(path: []const u8) c_int {
    if (path.len == 0) return 0;
    const fd_rc = linux.open("/proc/self/maps", .{ .ACCMODE = .RDONLY, .CLOEXEC = true }, 0);
    if (linux.errno(fd_rc) != .SUCCESS) return -1;
    const fd: i32 = @intCast(fd_rc);
    defer _ = linux.close(fd);

    var buf: [4096]u8 = undefined;
    var carry: usize = 0;
    while (true) {
        const n_rc = linux.read(fd, buf[carry..].ptr, buf.len - carry);
        switch (linux.errno(n_rc)) {
            .SUCCESS => {
                if (n_rc == 0) {
                    if (carry > 0 and std.mem.indexOf(u8, buf[0..carry], path) != null) return 1;
                    return 0;
                }
                const total = carry + n_rc;
                const chunk = buf[0..total];
                if (std.mem.indexOf(u8, chunk, path) != null) return 1;
                // Keep tail after last newline (or up to path.len) for cross-chunk matches.
                if (std.mem.lastIndexOfScalar(u8, chunk, '\n')) |nl| {
                    const rem = total - (nl + 1);
                    @memmove(buf[0..rem], chunk[nl + 1 .. total]);
                    carry = rem;
                } else {
                    const keep = @min(total, path.len);
                    @memmove(buf[0..keep], chunk[total - keep .. total]);
                    carry = keep;
                }
            },
            .INTR => continue,
            else => return -1,
        }
    }
}

fn dlOpen(path: [*:0]const u8) ?*anyopaque {
    _ = path;
    // Static libc-free binary cannot dlopen shared objects.
    return null;
}

fn dlSym(handle: *anyopaque, sym: [*:0]const u8) ?*anyopaque {
    _ = handle;
    _ = sym;
    return null;
}

fn dlClose(handle: *anyopaque) c_int {
    _ = handle;
    return 0;
}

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
            _ = dlClose(h);
            slot.retiring_handle = null;
            if (slot.retiring_path[0] != 0) {
                const p = std.mem.sliceTo(&slot.retiring_path, 0);
                if (soIsMapped(p) > 0) slot.unmap_failures += 1;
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

    const handle = dlOpen(@ptrCast(&path_z)) orelse return error.DlOpenFailed;
    errdefer _ = dlClose(handle);

    const entry_raw = dlSym(handle, "malm_hotswap_entry_v1") orelse return error.MissingEntrySymbol;
    const entry_fn: EntryFn = @ptrCast(@alignCast(entry_raw));
    const hdr = entry_fn();

    if (hdr.magic != magic_mlm1) return error.InvalidMagic;
    if (hdr.abi_version != slot.expected_abi_version) return error.AbiVersionMismatch;
    if (hdr.schema_hash != slot.expected_schema_hash) return error.SchemaHashMismatch;
    if (hdr.vtable_size != slot.vtable_size) return error.VTableSizeMismatch;

    if (dlSym(handle, "malm_hotswap_set_trap_v1")) |set_raw| {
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
    const code = hotGuardCall(&Tramp.run, @ptrCast(&ctx), &err_buf, err_buf.len);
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
    hot_slots[slot_motion_kernel].rollback_count = 0;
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

    // Plant a faulting vtable that raises SIGTRAP and verify pure-Zig signal rollback!
    const sig_vt = MotionKernelVTable{
        .classify_byte = mk.MotionKernelVTable_default.classify_byte,
        .soft_wrap_rows = mk.MotionKernelVTable_default.soft_wrap_rows,
        .clamp_scroll = struct {
            fn f(st: *ScrollState) callconv(.c) void {
                st.top = 777;
                _ = linux.kill(linux.getpid(), .TRAP);
            }
        }.f,
    };
    hot_slots[slot_motion_kernel].prev_vtable = @ptrCast(&mk.MotionKernelVTable_default);
    hot_slots[slot_motion_kernel].active_vtable = @ptrCast(&sig_vt);
    hot_slots[slot_motion_kernel].active_seq = 10;

    var s3 = ScrollState{ .top = 0, .cursor = 23, .lines = 100, .height = 24, .margin = 3 };
    try std.testing.expect(!clampScrollGuarded(&s3));
    try std.testing.expectEqual(@as(u32, 3), s3.top);
    try std.testing.expectEqual(@as(u32, 2), hot_slots[slot_motion_kernel].rollback_count);
    try std.testing.expectEqualStrings("SIGTRAP", hot_slots[slot_motion_kernel].lastFaultSlice());

    // Verify /proc/self/maps scanner works cleanly
    try std.testing.expectEqual(@as(c_int, 0), soIsMapped("/nonexistent/tern/hot/module.so"));
}
