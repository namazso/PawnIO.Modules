// SPDX-License-Identifier: LGPL-2.1-or-later
// LBEC28WW only. Neither addresses nor raw EC commands are caller-selectable.
#include <pawnio.inc>
#include <registry.inc>

const CMD = 0x6C;
const DATA = 0x68;
new owned = 0;
new measured = 0;

matches(const key[], const expected[]) {
    new value[64], len;
    if (reg_query_sz(''\\Registry\\Machine\\HARDWARE\\DESCRIPTION\\System\\BIOS'',
                     key, value, sizeof value, len) != STATUS_SUCCESS)
        return 0;
    for (new i = 0; i < sizeof value; i++) {
        if (value[i] != expected[i]) return 0;
        if (!value[i]) return 1;
    }
    return 0;
}

NTSTATUS:main() {
    if (get_arch() != ARCH_X64 || get_cpu_vendor() != CpuVendor_Intel ||
        !matches(''SystemManufacturer'', ''LENOVO'') ||
        !matches(''SystemProductName'', ''21HW'') ||
        !matches(''BIOSVersion'', ''LBCN28WW''))
        return STATUS_NOT_SUPPORTED;
    return STATUS_SUCCESS;
}

// Never consume an unexpected pending reply or overwrite a busy mailbox.
ready(want) {
    for (new i = 0; i < 500; i++) {
        new s = io_in_byte(CMD);
        if (s == 0xFF || (!want && (s & 1))) return 0;
        if ((s & 3) == want) return 1;
        microsleep(10);
    }
    return 0;
}

send_pair(cmd, arg) {
    if (!ready(0)) return 0;
    io_out_byte(CMD, cmd);
    if (!ready(0)) return 0;
    io_out_byte(DATA, arg);
    return 1;
}

tach(sub) {
    if (!send_pair(0xD5, sub) || !ready(1)) return -1;
    new lo = io_in_byte(DATA);
    if (!ready(1)) return -1;
    new hi = io_in_byte(DATA);
    return lo | (hi << 8);
}

NTSTATUS:restore() {
    measured = 0;
    if (!owned) return STATUS_SUCCESS;
    if (!send_pair(0xD5, 0x10) || !ready(0)) return STATUS_IO_TIMEOUT;
    owned = 0;
    return STATUS_SUCCESS;
}

/// Query both LBEC28WW tachometers. Hold exclusive EC access across the session.
/// @param in Unused
/// @param in_size Must be 0
/// @param out [0] and [1] are channel speeds in RPM, zero if stopped
/// @param out_size Must be 2
/// @return NTSTATUS, including an error for timeout or implausible speed
DEFINE_IOCTL_SIZED(ioctl_read_fans, 0, 2) {
    measured = 0;
    new a = tach(0x18);
    if (a < 0) return STATUS_IO_TIMEOUT;
    new b = tach(0x19);
    if (b < 0) return STATUS_IO_TIMEOUT;
    if (a > 7500 || b > 7500) return STATUS_DATA_ERROR;
    out[0] = a;
    out[1] = b;
    if (a >= 500 && b >= 500) measured = 1;
    return STATUS_SUCCESS;
}

/// Request one common speed after a successful dual tachometer sample.
/// @param in [0] is the target in hundreds of RPM, 15 through 75
/// @param in_size Must be 1
/// @param out Unused
/// @param out_size Must be 0
/// @return NTSTATUS indicating mailbox transfer, not physical fan response
/// @warning Monitor both temperatures and tachometers and call ioctl_auto on exit.
DEFINE_IOCTL_SIZED(ioctl_target, 1, 0) {
    new n = in[0];
    if (!measured || n < 15 || n > 75) return STATUS_INVALID_PARAMETER;
    measured = 0;
    owned = 1;
    if (!send_pair(0xD7, n) || !send_pair(0xC7, n) || !ready(0)) {
        restore();
        return STATUS_IO_TIMEOUT;
    }
    return STATUS_SUCCESS;
}

/// Request removal of both overrides if this instance attempted to set them.
/// @param in Unused
/// @param in_size Must be 0
/// @param out Unused
/// @param out_size Must be 0
/// @return NTSTATUS indicating mailbox transfer
DEFINE_IOCTL_SIZED(ioctl_auto, 0, 0) {
    return restore();
}

public NTSTATUS:unload() {
    return restore();
}
