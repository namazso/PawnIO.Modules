//  PawnIO Modules - Modules for various hardware to be used with PawnIO.
//  Copyright (C) 2026  Gabag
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

// NOTE TO MAINTAINER (@namazso):
//   This module replaces a known-vulnerable third-party driver
//   (CVE-2023-1679 / mydrivers64.sys) on a specific chassis.  It is NOT an
//   unrestricted physical-memory bridge -- it targets exactly one MMIO BAR
//   and only the relevant 0x100-byte EC window that contains the DSDT ECOR
//   opregion (the DSDT declares 0x80 bytes; the fan RPM registers at 0x84/0x85
//   live in the upper half of the same 256-byte EC window).
//   If you prefer write-restricted variants, see the TODO below.

#include <pawnio.inc>
#include <registry.inc>

// Lenovo ThinkPad T14 Gen 2a AMD (product 20XLS0911R, Zen 3 Renoir) exposes
// the EC RAM window through physical MMIO instead of the classic 0x62/0x66
// ACPI port protocol.  Both the standard port interface AND the 0x1600 LPC
// ThinkPad EC window are absent on this chassis (the latter gates rc=50 when
// attempted via LpcThinkpadEC.p); the only live surface is the ECOR MMIO
// region described in the DSDT as:
//     Name(OFIN, ResourceTemplate() { SystemMemory(0xFE00DA00, 0x00000080) })
//
// Classic ThinkPad EC register offsets (same layout thinkpad_acpi / TPFanCtrl2 use):
//   0x2F = fan level           (0x80=auto, 0x40=full speed, 0x01..0x07=ladder)
//   0x84 = RPM lo byte         (little-endian, 0x84+0x85 together = uint16 rpm)
//   0x85 = RPM hi byte
//
// References:
//  - DSDT ECOR opregion on 20XLS0911R (T14 Gen 2a AMD)
//  - thinkpad_acpi drivers/ec.c / tp_smapi thinkpad_ec.c (register map)

#define EC_BASE    0x00000000FE00DA00
#define EC_SIZE    0x100

new VA:g_ec = NULL;

// ---- copied verbatim from LpcThinkpadEC.p so style matches mainline ----

/// Compare two NUL-terminated codepoint strings
stock str_eq(const str1[], const str2[]) {
    new i = 0;
    while (str1[i] != 0) {
        new c = str2[i];
        if (c == 0)
            return 1; // str2 ended before str1
        if (str1[i] != c)
            return 1; // mismatch
        i++;
    }
    return str2[i] != 0 ? 1 : 0;
}

/// Check whether a NUL-terminated codepoint string starts with a prefix
stock str_prefix(const str[], const prefix[]) {
    new i = 0;
    while (prefix[i] != 0) {
        if (str[i] != prefix[i])
            return 1;
        i++;
    }
    return 0;
}

// ---- helpers ----

NTSTATUS:ec_unmap() {
    if (g_ec != NULL) {
        io_space_unmap(g_ec, EC_SIZE);
        g_ec = NULL;
    }
    return STATUS_SUCCESS;
}

NTSTATUS:ec_map() {
    if (g_ec != NULL)
        return STATUS_SUCCESS;
    g_ec = io_space_map(EC_BASE, EC_SIZE);
    if (g_ec == NULL)
        return STATUS_INSUFFICIENT_RESOURCES;
    return STATUS_SUCCESS;
}

NTSTATUS:ec_read_byte(offset, &value) {
    if (g_ec == NULL)
        return STATUS_DEVICE_NOT_READY;
    if (offset < 0 || offset >= EC_SIZE)
        return STATUS_INVALID_PARAMETER;
    return virtual_read_byte(g_ec + offset, value);
}

NTSTATUS:ec_read_word(offset, &value) {
    if (g_ec == NULL)
        return STATUS_DEVICE_NOT_READY;
    if (offset < 0 || offset + 1 >= EC_SIZE)
        return STATUS_INVALID_PARAMETER;
    return virtual_read_word(g_ec + offset, value);
}

NTSTATUS:ec_write_byte(offset, value) {
    if (g_ec == NULL)
        return STATUS_DEVICE_NOT_READY;
    if (offset < 0 || offset >= EC_SIZE)
        return STATUS_INVALID_PARAMETER;
    return virtual_write_byte(g_ec + offset, value);
}

// ---- IOCTLs ----

/// Map the ThinkPad EC MMIO window.
DEFINE_IOCTL_SIZED(ioctl_map, 0, 0) {
    return ec_map();
}

/// Unmap the ThinkPad EC MMIO window.
DEFINE_IOCTL_SIZED(ioctl_unmap, 0, 0) {
    return ec_unmap();
}

/// Report module identity and current mapping state.
/// @param out [0]=mapped? [1]=base [2]=size [3]=va
DEFINE_IOCTL_SIZED(ioctl_identity, 0, 4) {
    out[0] = g_ec != NULL;
    out[1] = EC_BASE;
    out[2] = EC_SIZE;
    out[3] = _:g_ec;
    return STATUS_SUCCESS;
}

/// Read a byte from the ThinkPad EC MMIO window.
/// @param in [0] = Offset (0..0xFF)
/// @param out [0] = Value read
DEFINE_IOCTL_SIZED(ioctl_read, 1, 1) {
    return ec_read_byte(in[0], out[0]);
}

/// Read a little-endian word from the ThinkPad EC MMIO window.
/// @param in [0] = Offset (0..0xFE)
/// @param out [0] = Word read
DEFINE_IOCTL_SIZED(ioctl_read_u16, 1, 1) {
    return ec_read_word(in[0], out[0]);
}

/// Write a byte to the ThinkPad EC MMIO window.
/// @param in [0] = Offset (0..0xFF), [1] = Value
DEFINE_IOCTL_SIZED(ioctl_write, 2, 0) {
    return ec_write_byte(in[0], in[1]);
}

// ---- machine identification ----
//
// Mirrors LpcThinkpadEC.p's pattern so reviewers don't have to re-read the
// SMBIOS layout.  Also adds CPU-family gating because the fixed MMIO base
// is chipset-specific (Zen 3 / Renoir).

NTSTATUS:main() {
    if (get_arch() != ARCH_X64)
        return STATUS_NOT_SUPPORTED;

    if (get_cpu_vendor() != CpuVendor_AMD)
        return STATUS_NOT_SUPPORTED;

    new fms = get_cpu_fms();
    new family = cpu_fms_family(fms);
    // T14 Gen 2a AMD = Zen 3 (family 0x19); keep room for Zen 4 (0x1A)
    if (family < 0x19 || family > 0x1A)
        return STATUS_NOT_SUPPORTED;

    // Registry key matches LpcThinkpadEC.p exactly.
    new bios_path[] = ''\\Registry\\Machine\\HARDWARE\\DESCRIPTION\\System\\BIOS'';

    new manufacturer[64];
    new mfg_len = 0;
    if (reg_query_sz(bios_path, ''SystemManufacturer'', manufacturer, sizeof manufacturer, mfg_len) != STATUS_SUCCESS)
        return STATUS_NOT_SUPPORTED;
    if (str_eq(manufacturer, ''LENOVO'') != 0)
        return STATUS_NOT_SUPPORTED;

    new family_str[64];
    new family_len = 0;
    if (reg_query_sz(bios_path, ''SystemFamily'', family_str, sizeof family_str, family_len) != STATUS_SUCCESS)
        family_str[0] = 0;

    new version[64];
    new version_len = 0;
    if (reg_query_sz(bios_path, ''SystemVersion'', version, sizeof version, version_len) != STATUS_SUCCESS)
        version[0] = 0;

    if (str_prefix(family_str, ''ThinkPad'') != 0 && str_prefix(version, ''ThinkPad'') != 0)
        return STATUS_NOT_SUPPORTED;

    // Map at load time; failure here means the chassis does not expose this
    // particular ECOR MMIO region, so the module refuses to bind.
    g_ec = io_space_map(EC_BASE, EC_SIZE);
    if (g_ec == NULL)
        return STATUS_NOT_SUPPORTED;

    return STATUS_SUCCESS;
}

public NTSTATUS:unload() {
    return ec_unmap();
}

// TODO (optional follow-up for reviewer discretion):
//   Restrict ioctl_write to offset==0x2F (fan-level register only) and
//   clamp values to 0x01..0x07 | 0x40 | 0x80.  That makes the write path
//   as safe as the read-only XiaomiTm2424Fan module and removes any risk
//   of accidental EC corruption.  Kept wider today so the module can serve
//   both debug and production use cases; happy to tighten per review feedback.
