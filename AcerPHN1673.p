//  PawnIO Modules - Modules for various hardware to be used with PawnIO.
//  Copyright (C) 2026  kaiizu
//
//  This library is free software; you can redistribute it and/or
//  modify it under the terms of the GNU Lesser General Public
//  License as published by the Free Software Foundation; either
//  version 2.1 of the License, or (at your option) any later version.
//
//  This library is distributed in the hope that it will be useful,
//  but WITHOUT ANY WARRANTY; without even the implied warranty of
//  MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the GNU
//  Lesser General Public License for more details.
//
//  You should have received a copy of the GNU Lesser General Public
//  License along with this library; if not, write to the Free Software
//  Foundation, Inc., 51 Franklin Street, Fifth Floor, Boston, MA  02110-1301  USA
//
//  SPDX-License-Identifier: LGPL-2.1-or-later

// Read-only sensors and settings of the Acer Predator Helios Neo 16 PHN16-73 (board Macan_ARX, BIOS V1.28)
// embedded controller, through its memory-mapped RAM. The DSDT declares the EC RAM as
// `OperationRegion ERAM, SystemMemory, 0xFE800500, 0x100` under \_SB.PC00.LPCB.EC0 (CTMP 0x58, GTMP 0x59,
// CPUF 0x5C and GPUF 0x6A big-endian, FANM 0x54, EFN1 0x49, EFN2 0x4A). The 0xAE4-0xAF4 bytes are in the same
// page, outside ERAM; their meaning was established by comparing them with the Acer gaming WMI interface on this
// machine (setting changes and repeated reads). The ERM4 factory power table sits in the same page.
// Nothing here writes the EC.

#include <registry.inc>

new VA:window = NULL;

stock bool:matches(const name[], const expected[]) {
    new value[64], len;
    if (reg_query_sz(''\\Registry\\Machine\\HARDWARE\\DESCRIPTION\\System\\BIOS'', name, value, sizeof value, len) != STATUS_SUCCESS)
        return false;
    if (len != reg_strlen(expected))
        return false;
    for (new i = 0; i < len; i++)
        if (value[i] != expected[i])
            return false;
    return true;
}

NTSTATUS:main() {
    if (get_arch() != ARCH_X64 || get_cpu_vendor() != CpuVendor_Intel)
        return STATUS_NOT_SUPPORTED;
    new fms = get_cpu_fms();
    if (cpu_fms_family(fms) != 6 || cpu_fms_model(fms) != 0xC6)
        return STATUS_NOT_SUPPORTED;
    if (!matches(''SystemManufacturer'', ''Acer'') || !matches(''SystemProductName'', ''Predator PHN16-73'')
        || !matches(''BaseBoardProduct'', ''Macan_ARX'') || !matches(''BIOSVersion'', ''V1.28''))
        return STATUS_NOT_SUPPORTED;
    window = io_space_map(0xFE800000, 0x1000);
    return window == NULL ? STATUS_UNSUCCESSFUL : STATUS_SUCCESS;
}

stock temperature(offset) {
    new v;
    if (virtual_read_byte(window + offset, v) != STATUS_SUCCESS || v < 1 || v > 125)
        return -1;
    return v;
}

stock rpm(offset) {
    for (new i = 0; i < 2; i++) {
        new hi, lo, after;
        if (virtual_read_byte(window + offset, hi) != STATUS_SUCCESS
            || virtual_read_byte(window + offset + 1, lo) != STATUS_SUCCESS
            || virtual_read_byte(window + offset, after) != STATUS_SUCCESS)
            return -1;
        if (hi == after) {
            new v = (hi << 8) | lo;
            return v <= 10000 ? v : -1;
        }
    }
    return -1;
}

/// Raw byte at a fixed window offset, or -1 when the read fails.
stock raw(offset) {
    new v;
    return virtual_read_byte(window + offset, v) == STATUS_SUCCESS ? v : -1;
}

/// Sample the four named ERAM sensors. Invalid readings are -1. A stopped fan is 0, reported only while the
/// CPU temperature is valid.
/// @param in Unused. No addresses or selectors are accepted.
/// @param in_size Must be zero.
/// @param out CPU and GPU Celsius, then CPU and GPU RPM.
/// @param out_size Must be four cells.
/// @return STATUS_SUCCESS for a sampled window, or an NTSTATUS error.
DEFINE_IOCTL_SIZED(ioctl_read_sensors, 0, 4) {
    if (in_size != 0)
        return STATUS_INVALID_PARAMETER;
    if (window == NULL)
        return STATUS_UNSUCCESSFUL;
    out[0] = temperature(0x558);
    out[1] = temperature(0x559);
    out[2] = rpm(0x55C);
    out[3] = rpm(0x56A);
    // An all-zero window would otherwise look like two stopped fans.
    if (out[0] == -1) {
        if (out[2] == 0)
            out[2] = -1;
        if (out[3] == 0)
            out[3] = -1;
    }
    return STATUS_SUCCESS;
}

/// Read the fixed ERAM setting bytes. Raw values; the client decodes and cross-checks them.
/// @param in Unused. No addresses or selectors are accepted.
/// @param in_size Must be zero.
/// @param out In order: FANM (0x554), its mirror (0xAF4), fan mode flags (0xAF0), cached CPU and GPU Custom
///            requests (0xAF1, 0xAF2), applied CPU and GPU requests EFN1/EFN2 (0x549, 0x54A), fan ownership and
///            USB charging status (0x564), battery health BHUS/BHCS and calibration bits (0x574), keyboard backlight
///            timeout (0x5F2), USB charging cutoff (0x5D2), panel type (0xAEA), panel id (0xAE4). -1 per failed read.
/// @param out_size Must be thirteen cells.
/// @return STATUS_SUCCESS for a sampled window, or an NTSTATUS error.
DEFINE_IOCTL_SIZED(ioctl_read_settings, 0, 13) {
    if (in_size != 0)
        return STATUS_INVALID_PARAMETER;
    if (window == NULL)
        return STATUS_UNSUCCESSFUL;
    static const offsets[13] = [0x554, 0xAF4, 0xAF0, 0xAF1, 0xAF2, 0x549, 0x54A, 0x564, 0x574, 0x5F2, 0x5D2, 0xAEA, 0xAE4];
    for (new i = 0; i < 13; i++)
        out[i] = raw(offsets[i]);
    return STATUS_SUCCESS;
}

/// Read the Acer ERM4 factory power table in the same page: the 8-byte signature ("Predator") at 0x400, then the
/// five 7-byte mode records at 0x4A0-0x4C6 (Quiet, Balanced, Performance, Turbo, Eco; one pad byte between records).
/// Captured at 0xFE800400 on this board with BIOS V1.28 (signature and records). Raw values for the client.
/// The records are read twice; a byte that differs between the passes is -1.
/// @param in Unused. No addresses or selectors are accepted.
/// @param in_size Must be zero.
/// @param out The 8 signature bytes, then the 39 bytes at 0x4A0-0x4C6. -1 per failed or unstable read.
/// @param out_size Must be forty-seven cells.
/// @return STATUS_SUCCESS for a sampled window, or an NTSTATUS error.
DEFINE_IOCTL_SIZED(ioctl_read_power_table, 0, 47) {
    if (in_size != 0)
        return STATUS_INVALID_PARAMETER;
    if (window == NULL)
        return STATUS_UNSUCCESSFUL;
    for (new i = 0; i < 8; i++)
        out[i] = raw(0x400 + i);
    for (new i = 0; i < 39; i++)
        out[8 + i] = raw(0x4A0 + i);
    for (new i = 0; i < 39; i++)
        if (raw(0x4A0 + i) != out[8 + i])
            out[8 + i] = -1;
    return STATUS_SUCCESS;
}

public NTSTATUS:unload() {
    if (window != NULL) {
        io_space_unmap(window, 0x1000);
        window = NULL;
    }
    return STATUS_SUCCESS;
}
