//  PawnIO Modules - Modules for various hardware to be used with PawnIO.
//  Copyright (C) 2026  MyOwnFanControl contributors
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
#include <registry.inc>

// Bounded GPU fan control & CPU fan feedback for HP Pavilion Gaming 15-dk2xxx
// (board 88E5, BIOS F.30).
//
// On HP 88E5 / BIOS F.30, the standard ACPI EC window (0x62/0x66, XRAM
// 0xF400..0xF4FF) only controls the CPU fan (0x15 RSTV, 0x19 FNTV). The
// secondary GPU fan target (0xEDB7) and real CPU fan feedback (0xF504) reside
// in ENE EC XRAM outside the 256-byte ACPI EC window and are accessed through
// the LPC-decoded ENE indirect I/O ports 0xFD61 (Addr Hi), 0xFD62 (Addr Lo),
// and 0xFD63 (Data).
//
// This module never exposes arbitrary port I/O or arbitrary XRAM access to
// usermode. It strictly verifies Intel x64 + LPC PCI DID/VID & Subsystem ID +
// SMBIOS board/BIOS strings, enforces the exact 20..59 target range and EC
// ownership invariants, and automatically restores BIOS auto control on unload.

#define PCI_BUS_LPC                 0x00
#define PCI_DEVICE_LPC              0x1F
#define PCI_FUNCTION_LPC            0x00
#define PCI_CFG_VENDOR_DEVICE       0x00
#define PCI_CFG_SUBSYSTEM           0x2C

// Intel Tiger Lake-U Premium LPC/eSPI (8086:A082) + HP board 88E5 (103C:88E5).
#define HP88E5_LPC_DIDVID           0xA0828086
#define HP88E5_LPC_SUBSYS           0x88E5103C

// ENE EC indirect XRAM I/O ports (declared in DSDT _CRS at 0xFD60..0xFD63).
#define ENE_PORT_ADDR_HI            0xFD61
#define ENE_PORT_ADDR_LO            0xFD62
#define ENE_PORT_DATA               0xFD63

// Verified ENE EC XRAM addresses on HP 88E5 / BIOS F.30.
#define XRAM_FANE_FNSW              0xF40F // bit 3 (0x08): GPU fan manual override
#define XRAM_FWPM                   0xF414 // must be 0xFF (BIOS default)
#define XRAM_RSTV                   0xF415 // must be 0x01 (CPU manual override active)
#define XRAM_GPU_TARGET             0xEDB7 // 20..59 manual target; 0xFF = BIOS Auto
#define XRAM_CPU_FEEDBACK           0xF504 // real CPU fan speed feedback

#define GPU_TARGET_MIN              20
#define GPU_TARGET_MAX              59
#define GPU_TARGET_BIOS_AUTO        0xFF
#define FNSW_GPU_OVERRIDE_BIT       0x08

new bool:g_owned = false;

/// Compare two NUL-terminated unpacked codepoint strings.
stock str_eq(const str1[], const str2[]) {
    new i = 0;
    while (str1[i] != 0) {
        new c = str2[i];
        if (c == 0)
            return 1;
        if (str1[i] != c)
            return 1;
        i++;
    }
    return str2[i] != 0 ? 1 : 0;
}

/// Read one byte from ENE EC XRAM while preserving 0xFD61/0xFD62.
stock xram_read_byte(addr) {
    new saved_hi = io_in_byte(ENE_PORT_ADDR_HI);
    new saved_lo = io_in_byte(ENE_PORT_ADDR_LO);

    io_out_byte(ENE_PORT_ADDR_HI, (addr >> 8) & 0xFF);
    io_out_byte(ENE_PORT_ADDR_LO, addr & 0xFF);
    new val = io_in_byte(ENE_PORT_DATA) & 0xFF;

    io_out_byte(ENE_PORT_ADDR_HI, saved_hi);
    io_out_byte(ENE_PORT_ADDR_LO, saved_lo);
    return val;
}

/// Write one byte to ENE EC XRAM while preserving 0xFD61/0xFD62, then read back.
stock bool:xram_write_verified(addr, val) {
    new saved_hi = io_in_byte(ENE_PORT_ADDR_HI);
    new saved_lo = io_in_byte(ENE_PORT_ADDR_LO);

    io_out_byte(ENE_PORT_ADDR_HI, (addr >> 8) & 0xFF);
    io_out_byte(ENE_PORT_ADDR_LO, addr & 0xFF);
    io_out_byte(ENE_PORT_DATA, val & 0xFF);
    new readback = io_in_byte(ENE_PORT_DATA) & 0xFF;

    io_out_byte(ENE_PORT_ADDR_HI, saved_hi);
    io_out_byte(ENE_PORT_ADDR_LO, saved_lo);
    return readback == (val & 0xFF);
}

/// Restore GPU fan to BIOS auto control if currently owned by this instance.
stock NTSTATUS:restore_bios_auto() {
    if (!g_owned)
        return STATUS_SUCCESS;

    if (!xram_write_verified(XRAM_GPU_TARGET, GPU_TARGET_BIOS_AUTO))
        return STATUS_IO_DEVICE_ERROR;

    new f40f = xram_read_byte(XRAM_FANE_FNSW);
    if (!xram_write_verified(XRAM_FANE_FNSW, f40f & ((~FNSW_GPU_OVERRIDE_BIT) & 0xFF)))
        return STATUS_IO_DEVICE_ERROR;

    if (xram_read_byte(XRAM_GPU_TARGET) != GPU_TARGET_BIOS_AUTO ||
        (xram_read_byte(XRAM_FANE_FNSW) & FNSW_GPU_OVERRIDE_BIT) != 0)
        return STATUS_IO_DEVICE_ERROR;

    g_owned = false;
    return STATUS_SUCCESS;
}

/// Read the 5 whitelisted fan state registers from ENE EC XRAM.
///
/// @param in Unused
/// @param in_size Must be 0
/// @param out [0] = XRAM 0xF40F (FANE/FNSW)
///            [1] = XRAM 0xEDB7 (GPU fan target; 0xFF = BIOS Auto)
///            [2] = XRAM 0xF414 (FWPM)
///            [3] = XRAM 0xF415 (RSTV)
///            [4] = XRAM 0xF504 (CPU fan feedback)
/// @param out_size Must be 5
/// @return An NTSTATUS
/// @warning Acquire the "\BaseNamedObjects\Access_EC" mutant before calling this
DEFINE_IOCTL_SIZED(ioctl_read_state, 0, 5) {
    out[0] = xram_read_byte(XRAM_FANE_FNSW);
    out[1] = xram_read_byte(XRAM_GPU_TARGET);
    out[2] = xram_read_byte(XRAM_FWPM);
    out[3] = xram_read_byte(XRAM_RSTV);
    out[4] = xram_read_byte(XRAM_CPU_FEEDBACK);
    return STATUS_SUCCESS;
}

/// Set GPU fan manual target step (20..59) and enable FNSW bit 3.
///
/// @param in [0] = GPU fan target step (must be 20..59)
/// @param in_size Must be 1
/// @param out Unused
/// @param out_size Must be 0
/// @return An NTSTATUS
/// @warning Acquire the "\BaseNamedObjects\Access_EC" mutant before calling this
DEFINE_IOCTL_SIZED(ioctl_set_gpu_fan, 1, 0) {
    new target = in[0];
    if (target < GPU_TARGET_MIN || target > GPU_TARGET_MAX)
        return STATUS_INVALID_PARAMETER;

    new f40f = xram_read_byte(XRAM_FANE_FNSW);
    new fwpm = xram_read_byte(XRAM_FWPM);
    new rstv = xram_read_byte(XRAM_RSTV);

    if (fwpm != 0xFF || rstv != 1)
        return STATUS_DEVICE_NOT_READY;

    if (!g_owned) {
        new edb7 = xram_read_byte(XRAM_GPU_TARGET);
        if ((f40f & FNSW_GPU_OVERRIDE_BIT) != 0 || edb7 != GPU_TARGET_BIOS_AUTO)
            return STATUS_DEVICE_BUSY;
    }

    if (!xram_write_verified(XRAM_GPU_TARGET, target))
        return STATUS_IO_DEVICE_ERROR;

    if (!xram_write_verified(XRAM_FANE_FNSW, f40f | FNSW_GPU_OVERRIDE_BIT)) {
        // Roll back GPU target if FNSW bit 3 could not be set.
        xram_write_verified(XRAM_GPU_TARGET, GPU_TARGET_BIOS_AUTO);
        return STATUS_IO_DEVICE_ERROR;
    }

    g_owned = true;
    return STATUS_SUCCESS;
}

/// Restore GPU fan to BIOS auto control (0xEDB7 = 0xFF, clear 0xF40F bit 3).
///
/// @param in Unused
/// @param in_size Must be 0
/// @param out Unused
/// @param out_size Must be 0
/// @return An NTSTATUS
/// @warning Acquire the "\BaseNamedObjects\Access_EC" mutant before calling this
DEFINE_IOCTL_SIZED(ioctl_restore_bios_auto, 0, 0) {
    return restore_bios_auto();
}

NTSTATUS:main() {
    if (get_arch() != ARCH_X64)
        return STATUS_NOT_SUPPORTED;
    if (get_cpu_vendor() != CpuVendor_Intel)
        return STATUS_NOT_SUPPORTED;

    // Gate 1: Verify Intel Tiger Lake-U LPC/eSPI controller + HP 88E5 subsystem ID.
    new pci_val = 0;
    new NTSTATUS:status = pci_config_read_dword(
        PCI_BUS_LPC, PCI_DEVICE_LPC, PCI_FUNCTION_LPC,
        PCI_CFG_VENDOR_DEVICE, pci_val);
    if (!NT_SUCCESS(status))
        return status;
    if (pci_val != HP88E5_LPC_DIDVID)
        return STATUS_NO_SUCH_DEVICE;

    status = pci_config_read_dword(
        PCI_BUS_LPC, PCI_DEVICE_LPC, PCI_FUNCTION_LPC,
        PCI_CFG_SUBSYSTEM, pci_val);
    if (!NT_SUCCESS(status))
        return status;
    if (pci_val != HP88E5_LPC_SUBSYS)
        return STATUS_NO_SUCH_DEVICE;

    // Gate 2: Verify SMBIOS baseboard and BIOS firmware revision.
    new bios_path[] = ''\\Registry\\Machine\\HARDWARE\\DESCRIPTION\\System\\BIOS'';

    new mfg[64];
    new mfg_len = 0;
    if (reg_query_sz(bios_path, ''BaseBoardManufacturer'', mfg, sizeof mfg, mfg_len) != STATUS_SUCCESS)
        return STATUS_NOT_SUPPORTED;
    if (str_eq(mfg, ''HP'') != 0)
        return STATUS_NOT_SUPPORTED;

    new board[64];
    new board_len = 0;
    if (reg_query_sz(bios_path, ''BaseBoardProduct'', board, sizeof board, board_len) != STATUS_SUCCESS)
        return STATUS_NOT_SUPPORTED;
    if (str_eq(board, ''88E5'') != 0)
        return STATUS_NOT_SUPPORTED;

    new bios_ver[64];
    new bios_len = 0;
    if (reg_query_sz(bios_path, ''BIOSVersion'', bios_ver, sizeof bios_ver, bios_len) != STATUS_SUCCESS)
        return STATUS_NOT_SUPPORTED;
    if (str_eq(bios_ver, ''F.30'') != 0)
        return STATUS_NOT_SUPPORTED;

    // Gate 3: Confirm live ENE EC response on 0xFD61..0xFD63.
    if (xram_read_byte(XRAM_FANE_FNSW) == 0xFF)
        return STATUS_NOT_SUPPORTED;

    return STATUS_SUCCESS;
}

public NTSTATUS:unload() {
    return restore_bios_auto();
}
