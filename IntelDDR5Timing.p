//  PawnIO Modules - Modules for various hardware to be used with PawnIO.
//  Copyright (C) 2026  ddr5_investigation contributors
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

#include <pawnio.inc>

// [RFC / EXPERIMENTAL] PawnIO Intel Arrow Lake (LGA1851) DDR5 Timing Control Module
// Allowlisted MC scheduler timing fields across all 4 DDR5 sub-channels
// (MC0 CH0 +0x00000, MC0 CH1 +0x00800, MC1 CH0 +0x10000, MC1 CH1 +0x10800).
//
// Notes:
// - Requires BIOS Realtime Memory Timing = Enabled (FSP-M RealtimeMemoryTiming = 1).
// - tCL/tCWL are excluded because they mirror DRAM MR0 and require MRW sync.
// - Kernel enforces bit-width and structural invariants (tRFC < tREFI, tRAS >= tRCD,
//   tFAW >= 4*tRRD_S); frequency-, SPD-ns-, and SPD5118-temperature-dependent limits
//   must be enforced by user-space tooling rather than arbitrary universal cycle caps.

#define PCI_VENDOR_ID_INTEL     0x8086
#define MCHBAR_BASE_REG_LOW     0x48
#define MCHBAR_BASE_REG_HIGH    0x4C
#define MCHBAREN                0x01
#define MCHBAR_SIZE_ARL         0x20000

// Arrow Lake (LGA1851) Timing IDs
const TimingId: {
    TIMING_TRCD = 0,    // 0xE138 [29:22]
    TIMING_TRCDW,       // 0xE13C [7:0]
    TIMING_TRP,         // 0xE000 [7:0]
    TIMING_TRAS,        // 0xE004 [21:13]
    TIMING_TFAW,        // 0xE138 [8:0]
    TIMING_TRRD_L,      // 0xE138 [14:9]
    TIMING_TRRD_S,      // 0xE138 [21:15]
    TIMING_TRTP,        // 0xE000 [26:20]
    TIMING_TREFI,       // 0xE4A0 [17:0]
    TIMING_TRFC,        // 0xE4A0 [30:18]
    TIMING_TRFCPB,      // 0xE4A4 [18:8]
    TIMING_TRDRD_SG,    // 0xE00C [6:0]
    TIMING_TRDRD_DG,    // 0xE00C [14:8]
    TIMING_TWRWR_SG,    // 0xE018 [6:0]
    TIMING_TWRWR_DG,    // 0xE018 [14:8]
};

new g_mchbar_addr = 0;
new VA:g_mchbar_va = NULL;

bool:is_arrow_lake(family, model) {
    new fm = (family << 8) | model;
    return fm == 0x06C6 || fm == 0x06C5 || fm == 0x06B5;
}

bool:get_timing_spec(TimingId:id, &offset, &bit_start, &bit_len) {
    switch (id) {
        case TIMING_TRCD:     { offset = 0xE138; bit_start = 22; bit_len = 8;  }
        case TIMING_TRCDW:    { offset = 0xE13C; bit_start = 0;  bit_len = 8;  }
        case TIMING_TRP:      { offset = 0xE000; bit_start = 0;  bit_len = 8;  }
        case TIMING_TRAS:     { offset = 0xE004; bit_start = 13; bit_len = 9;  }
        case TIMING_TFAW:     { offset = 0xE138; bit_start = 0;  bit_len = 9;  }
        case TIMING_TRRD_L:   { offset = 0xE138; bit_start = 9;  bit_len = 6;  }
        case TIMING_TRRD_S:   { offset = 0xE138; bit_start = 15; bit_len = 7;  }
        case TIMING_TRTP:     { offset = 0xE000; bit_start = 20; bit_len = 7;  }
        case TIMING_TREFI:    { offset = 0xE4A0; bit_start = 0;  bit_len = 18; }
        case TIMING_TRFC:     { offset = 0xE4A0; bit_start = 18; bit_len = 13; }
        case TIMING_TRFCPB:   { offset = 0xE4A4; bit_start = 8;  bit_len = 11; }
        case TIMING_TRDRD_SG: { offset = 0xE00C; bit_start = 0;  bit_len = 7;  }
        case TIMING_TRDRD_DG: { offset = 0xE00C; bit_start = 8;  bit_len = 7;  }
        case TIMING_TWRWR_SG: { offset = 0xE018; bit_start = 0;  bit_len = 7;  }
        case TIMING_TWRWR_DG: { offset = 0xE018; bit_start = 8;  bit_len = 7;  }
        default: return false;
    }
    return true;
}

NTSTATUS:read_field(offset, bit_start, bit_len, &out_val) {
    new dword = 0;
    new NTSTATUS:status = virtual_read_dword(g_mchbar_va + offset, dword);
    if (!NT_SUCCESS(status))
        return status;
    new mask = (1 << bit_len) - 1;
    out_val = ((dword & 0xFFFFFFFF) >> bit_start) & mask;
    return STATUS_SUCCESS;
}

bool:validate_structural(TimingId:id, val) {
    new cur = 0;
    if (id == TIMING_TREFI) {
        if (!NT_SUCCESS(read_field(0xE4A0, 18, 13, cur)) || val <= cur)
            return false;
    } else if (id == TIMING_TRFC) {
        if (!NT_SUCCESS(read_field(0xE4A0, 0, 18, cur)) || val >= cur)
            return false;
    } else if (id == TIMING_TRAS) {
        if (!NT_SUCCESS(read_field(0xE138, 22, 8, cur)) || val < cur)
            return false;
    } else if (id == TIMING_TRCD) {
        if (!NT_SUCCESS(read_field(0xE004, 13, 9, cur)) || val > cur)
            return false;
    } else if (id == TIMING_TFAW) {
        if (!NT_SUCCESS(read_field(0xE138, 15, 7, cur)) || val < 4 * cur)
            return false;
    }
    return true;
}

/// Read a timing field from MC0 CH0.
///
/// @param in [0] = TimingId
/// @param in_size Must be 1
/// @param out [0] = Current timing value (MC0 CH0)
/// @param out_size Must be 1
/// @return An NTSTATUS
DEFINE_IOCTL_SIZED(ioctl_read_timing, 1, 1) {
    if (g_mchbar_va == NULL)
        return STATUS_DEVICE_NOT_READY;

    new offset, bit_start, bit_len;
    if (!get_timing_spec(TimingId:in[0], offset, bit_start, bit_len))
        return STATUS_INVALID_PARAMETER;

    new val = 0;
    new NTSTATUS:status = read_field(offset, bit_start, bit_len, val);
    if (!NT_SUCCESS(status))
        return status;

    out[0] = val;
    return STATUS_SUCCESS;
}

/// Write a timing field across all 4 DDR5 sub-channels and read back MMIO registers.
/// Note: MMIO read-back confirms register acceptance only, not safe DRAM latching.
///
/// @param in [0] = TimingId, [1] = New value (in clock cycles, >= 1 and within field width)
/// @param in_size Must be 2
/// @param out [0] = Read-back value from MC0 CH0, [1] = 1 if all 4 sub-channel MMIO reads matched
/// @param out_size Must be 2
/// @return An NTSTATUS
DEFINE_IOCTL_SIZED(ioctl_write_timing, 2, 2) {
    if (g_mchbar_va == NULL)
        return STATUS_DEVICE_NOT_READY;

    new TimingId:id = TimingId:in[0];
    new offset, bit_start, bit_len;
    if (!get_timing_spec(id, offset, bit_start, bit_len))
        return STATUS_INVALID_PARAMETER;

    new mask = (1 << bit_len) - 1;
    new val = in[1];
    if (val < 1 || val > mask)
        return STATUS_INVALID_PARAMETER;

    if (!validate_structural(id, val))
        return STATUS_INVALID_PARAMETER;

    new sub_bases[4] = [0x00000, 0x00800, 0x10000, 0x10800];

    for (new i = 0; i < 4; i++) {
        new addr_off = sub_bases[i] + offset;
        if (addr_off < 0 || addr_off >= MCHBAR_SIZE_ARL)
            return STATUS_ACCESS_DENIED;

        new dword = 0;
        new NTSTATUS:status = virtual_read_dword(g_mchbar_va + addr_off, dword);
        if (!NT_SUCCESS(status))
            return status;

        dword &= 0xFFFFFFFF;
        new updated = ((dword & ~(mask << bit_start)) | ((val & mask) << bit_start)) & 0xFFFFFFFF;
        status = virtual_write_dword(g_mchbar_va + addr_off, updated);
        if (!NT_SUCCESS(status))
            return status;
    }

    new all_matched = 1;
    new rb0 = 0;
    for (new i = 0; i < 4; i++) {
        new addr_off = sub_bases[i] + offset;
        new rb = 0;
        new NTSTATUS:status = virtual_read_dword(g_mchbar_va + addr_off, rb);
        if (!NT_SUCCESS(status))
            return status;
        new extracted = ((rb & 0xFFFFFFFF) >> bit_start) & mask;
        if (i == 0)
            rb0 = extracted;
        if (extracted != val)
            all_matched = 0;
    }

    out[0] = rb0;
    out[1] = all_matched;
    return STATUS_SUCCESS;
}

NTSTATUS:main() {
    if (get_arch() != ARCH_X64 || get_cpu_vendor() != CpuVendor_Intel)
        return STATUS_NOT_SUPPORTED;

    new fms = get_cpu_fms();
    if (!is_arrow_lake(cpu_fms_family(fms), cpu_fms_model(fms)))
        return STATUS_NOT_SUPPORTED;

    new didvid = 0;
    new NTSTATUS:status = pci_config_read_dword(0, 0, 0, 0, didvid);
    if (!NT_SUCCESS(status) || (didvid & 0xFFFF) != PCI_VENDOR_ID_INTEL)
        return STATUS_NOT_SUPPORTED;

    new base_lo = 0, base_hi = 0;
    status = pci_config_read_dword(0, 0, 0, MCHBAR_BASE_REG_LOW, base_lo);
    if (!NT_SUCCESS(status) || !(base_lo & MCHBAREN))
        return STATUS_NOT_SUPPORTED;

    status = pci_config_read_dword(0, 0, 0, MCHBAR_BASE_REG_HIGH, base_hi);
    if (!NT_SUCCESS(status))
        return status;

    g_mchbar_addr = (((base_hi & 0xFFFFFFFF) << 32) | (base_lo & 0xFFFFFFFF)) & 0x3FFFFFF8000;
    if (g_mchbar_addr == 0)
        return STATUS_NOT_SUPPORTED;

    g_mchbar_va = io_space_map(g_mchbar_addr, MCHBAR_SIZE_ARL);
    if (g_mchbar_va == NULL)
        return STATUS_INSUFFICIENT_RESOURCES;

    return STATUS_SUCCESS;
}

public NTSTATUS:unload() {
    if (g_mchbar_va != NULL) {
        io_space_unmap(g_mchbar_va, MCHBAR_SIZE_ARL);
        g_mchbar_va = NULL;
    }
    return STATUS_SUCCESS;
}
