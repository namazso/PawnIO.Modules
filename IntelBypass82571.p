//  PawnIO Modules - Modules for various hardware to be used with PawnIO.
//  Copyright (C) 2026  Umar Jamil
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

// PawnIO Intel 82571 bypass adapter module
//
// Controls the bypass relays of the Intel PRO/1000 PT/PF Quad Port Bypass
// Server Adapters (EXPI9014PTBLK, EXPI9024PTBLK, EXPI9014PFBLK, ...). These
// carry two dual-port 82571 controllers; each controller is one bypass pair
// (port A <-> port B are joined by mechanical relays while in bypass).
//
// The relay controller is not reachable through the network driver. It is
// driven by two software-definable pins on each PCI function of a controller:
//   CTRL.SDP0      (data bit 18, direction bit 22)
//   CTRL_EXT.SDP2  (data bit 6,  direction bit 10)
// A 4-bit command is presented as: bits 0-1 on function 0, bits 2-3 on
// function 1. The relay state is read back on CTRL_EXT.SDP3 (bit 7) of
// function 1. Command values and timings match Silicom's bpctl driver
// (INTEL_IF_SERIES code paths), which drives the same circuit on Linux.
//
// What this module exposes, and nothing else:
//   - only PCI functions whose device and subsystem IDs are a known Intel
//     bypass adapter (table below), and only both functions of one controller;
//   - only one page of BAR0 is mapped, and only CTRL, STATUS and CTRL_EXT
//     inside it are touched;
//   - writes change only the SDP0 and SDP2 data/direction bits (read-modify-
//     write); every other bit is written back as it was read, except the
//     self-clearing CTRL.RST, which is always written as 0;
//   - IOCTLs take a pair index and a mode, never an address, offset or raw
//     register value, and only the bypass controller's documented commands
//     can be sent.

#define PCI_VENDOR_ID_INTEL     0x8086

#define MAX_PAIRS               8
#define MAP_SIZE                PAGE_SIZE

#define REG_CTRL                0x0000
#define REG_STATUS              0x0008
#define REG_CTRL_EXT            0x0018

#define CTRL_SDP0_DATA          BIT(18)
#define CTRL_SDP0_IODIR         BIT(22)
#define CTRL_RST                BIT(26)
#define CTRL_EXT_SDP2_DATA      BIT(6)
#define CTRL_EXT_SDP3_DATA      BIT(7)
#define CTRL_EXT_SDP2_IODIR     BIT(10)

// Bypass controller commands (4-bit).
#define CMD_RESET_WDT           0x1     // watchdog keep-alive
#define CMD_DIS_BYPASS_CAP      0x4     // relays to normal, no bypass at power-off
#define CMD_PWROFF_BYPASS_ON    0x5     // bypass when power is lost
#define CMD_BYPASS_ON           0x6     // relays to bypass now
#define CMD_WDT_BASE            0x7     // 0x7..0xE: arm watchdog, see g_wdt_ms
#define CMD_OFF                 0xF     // end of command / idle

#define DELAY_CMD_US            2000    // between commands
#define DELAY_BYPASS_US         4000    // after a relay-changing command

#define WDT_STEPS               8
new const g_wdt_ms[WDT_STEPS] = [ 1000, 1500, 2000, 3000, 4000, 8000, 16000, 32000 ];

new g_count = 0;
new g_bus[MAX_PAIRS];
new g_dev[MAX_PAIRS];
new g_did[MAX_PAIRS];
new g_subsys[MAX_PAIRS];
new g_pa[MAX_PAIRS][2];
new VA:g_va[MAX_PAIRS][2];

/// Known Intel 82571 bypass adapters (device ID, subsystem 8086:xxxx).
bool:is_bypass_adapter(did, ssvid, ssid) {
    if (ssvid != PCI_VENDOR_ID_INTEL)
        return false;
    if (did == 0x10A0 && (ssid == 0x10A0 || ssid == 0x11A0))   // PT Quad Port Bypass (copper)
        return true;
    if (did == 0x105E && ssid == 0x10A0)                       // PT Quad Port Bypass, 105E variant
        return true;
    if (did == 0x10A1 && ssid == 0x11A1)                       // PF Quad Port Bypass (fiber)
        return true;
    return false;
}

/// Read and decode BAR0 of a function. Fails if memory decode is off.
NTSTATUS:read_bar0(bus, dev, fn, &pa) {
    new cmd = 0;
    new NTSTATUS:status = pci_config_read_dword(bus, dev, fn, 0x04, cmd);
    if (!NT_SUCCESS(status))
        return status;
    if ((cmd & 0x2) == 0)
        return STATUS_DEVICE_NOT_READY;

    new lo = 0;
    status = pci_config_read_dword(bus, dev, fn, 0x10, lo);
    if (!NT_SUCCESS(status))
        return status;
    lo &= 0xFFFFFFFF;
    if (lo & 0x1)
        return STATUS_NOT_SUPPORTED;

    new addr = lo & 0xFFFFFFF0;
    if (((lo >> 1) & 0x3) == 0x2) {
        new hi = 0;
        status = pci_config_read_dword(bus, dev, fn, 0x14, hi);
        if (!NT_SUCCESS(status))
            return status;
        addr |= (hi & 0xFFFFFFFF) << 32;
    }
    if (addr == 0 || (addr & (MAP_SIZE - 1)) != 0)
        return STATUS_DEVICE_NOT_READY;

    pa = addr;
    return STATUS_SUCCESS;
}

/// Read IDs of a function. Returns false if absent or not a bypass adapter.
bool:probe_function(bus, dev, fn, &did, &subsys) {
    new id = 0;
    if (!NT_SUCCESS(pci_config_read_dword(bus, dev, fn, 0x00, id)))
        return false;
    id &= 0xFFFFFFFF;
    if ((id & 0xFFFF) != PCI_VENDOR_ID_INTEL)
        return false;

    new ss = 0;
    if (!NT_SUCCESS(pci_config_read_dword(bus, dev, fn, 0x2C, ss)))
        return false;
    ss &= 0xFFFFFFFF;

    did = (id >> 16) & 0xFFFF;
    subsys = ss;
    return is_bypass_adapter(did, ss & 0xFFFF, (ss >> 16) & 0xFFFF);
}

Void:unmap_all() {
    for (new i = 0; i < MAX_PAIRS; ++i) {
        for (new fn = 0; fn < 2; ++fn) {
            if (g_va[i][fn] != NULL) {
                io_space_unmap(g_va[i][fn], MAP_SIZE);
                g_va[i][fn] = NULL;
            }
        }
    }
    g_count = 0;
}

NTSTATUS:rd32(idx, fn, reg, &value) {
    new v = 0;
    new NTSTATUS:status = virtual_read_dword(g_va[idx][fn] + reg, v);
    value = v & 0xFFFFFFFF;
    return status;
}

NTSTATUS:wr32(idx, fn, reg, value) {
    new NTSTATUS:status = virtual_write_dword(g_va[idx][fn] + reg, value & 0xFFFFFFFF);
    if (!NT_SUCCESS(status))
        return status;
    new flush = 0;
    return rd32(idx, fn, REG_STATUS, flush);
}

/// Check that a pair is still where it was mapped and is responding.
NTSTATUS:check_pair(idx) {
    if (idx < 0 || idx >= g_count)
        return STATUS_INVALID_PARAMETER;
    for (new fn = 0; fn < 2; ++fn) {
        new pa = 0;
        new NTSTATUS:status = read_bar0(g_bus[idx], g_dev[idx], fn, pa);
        if (!NT_SUCCESS(status))
            return status;
        if (pa != g_pa[idx][fn])
            return STATUS_INVALID_DEVICE_STATE;
        new st = 0;
        status = rd32(idx, fn, REG_STATUS, st);
        if (!NT_SUCCESS(status))
            return status;
        if (st == 0xFFFFFFFF)
            return STATUS_DEVICE_NOT_READY;     // function in D3 / not decoding
    }
    return STATUS_SUCCESS;
}

/// Drive SDP0 (bit 0 of value) and SDP2 (bit 1) of one function as outputs.
NTSTATUS:write_pins(idx, fn, value) {
    new ctrl = 0;
    new NTSTATUS:status = rd32(idx, fn, REG_CTRL, ctrl);
    if (!NT_SUCCESS(status))
        return status;
    if (ctrl == 0xFFFFFFFF)
        return STATUS_DEVICE_NOT_READY;
    ctrl &= ~CTRL_RST;
    ctrl |= CTRL_SDP0_IODIR;
    status = wr32(idx, fn, REG_CTRL, ctrl);
    if (!NT_SUCCESS(status))
        return status;
    ctrl &= ~CTRL_SDP0_DATA;
    if (value & 0x1)
        ctrl |= CTRL_SDP0_DATA;
    status = wr32(idx, fn, REG_CTRL, ctrl);
    if (!NT_SUCCESS(status))
        return status;

    new ext = 0;
    status = rd32(idx, fn, REG_CTRL_EXT, ext);
    if (!NT_SUCCESS(status))
        return status;
    if (ext == 0xFFFFFFFF)
        return STATUS_DEVICE_NOT_READY;
    ext |= CTRL_EXT_SDP2_IODIR;
    status = wr32(idx, fn, REG_CTRL_EXT, ext);
    if (!NT_SUCCESS(status))
        return status;
    ext &= ~CTRL_EXT_SDP2_DATA;
    if (value & 0x2)
        ext |= CTRL_EXT_SDP2_DATA;
    return wr32(idx, fn, REG_CTRL_EXT, ext);
}

/// Present one 4-bit command to the bypass controller, then wait.
NTSTATUS:send_cmd(idx, cmd, delay_us) {
    new NTSTATUS:status = write_pins(idx, 0, cmd & 0x3);
    if (!NT_SUCCESS(status))
        return status;
    status = write_pins(idx, 1, (cmd >> 2) & 0x3);
    if (!NT_SUCCESS(status))
        return status;
    return microsleep(delay_us);
}

/// Get number of bypass pairs found.
///
/// @param in Unused
/// @param in_size Unused
/// @param out [0] = Number of pairs
/// @param out_size Must be 1
/// @return An NTSTATUS
DEFINE_IOCTL_SIZED(ioctl_get_count, 0, 1) {
    out[0] = g_count;
    return STATUS_SUCCESS;
}

/// Get location and IDs of a bypass pair.
///
/// @param in [0] = Pair index
/// @param in_size Must be 1
/// @param out [0] = PCI bus, [1] = PCI device, [2] = device ID,
///            [3] = subsystem (SSID << 16 | SSVID)
/// @param out_size Must be 4
/// @return An NTSTATUS
DEFINE_IOCTL_SIZED(ioctl_get_info, 1, 4) {
    new idx = in[0];
    if (idx < 0 || idx >= g_count)
        return STATUS_INVALID_PARAMETER;
    out[0] = g_bus[idx];
    out[1] = g_dev[idx];
    out[2] = g_did[idx];
    out[3] = g_subsys[idx];
    return STATUS_SUCCESS;
}

/// Read the relay state of a pair.
///
/// @param in [0] = Pair index
/// @param in_size Must be 1
/// @param out [0] = 1 if the relays report bypass, 0 if normal
/// @param out_size Must be 1
/// @return An NTSTATUS
DEFINE_IOCTL_SIZED(ioctl_get_bypass, 1, 1) {
    new idx = in[0];
    new NTSTATUS:status = check_pair(idx);
    if (!NT_SUCCESS(status))
        return status;
    new ext = 0;
    status = rd32(idx, 1, REG_CTRL_EXT, ext);
    if (!NT_SUCCESS(status))
        return status;
    out[0] = (ext & CTRL_EXT_SDP3_DATA) ? 1 : 0;
    return STATUS_SUCCESS;
}

/// Switch a pair into or out of bypass now.
///
/// Leaving bypass also re-arms bypass-on-power-loss.
///
/// @param in [0] = Pair index, [1] = 1 for bypass, 0 for normal
/// @param in_size Must be 2
/// @param out Unused
/// @param out_size Unused
/// @return An NTSTATUS
DEFINE_IOCTL_SIZED(ioctl_set_bypass, 2, 0) {
    new idx = in[0];
    new NTSTATUS:status = check_pair(idx);
    if (!NT_SUCCESS(status))
        return status;
    if (in[1]) {
        status = send_cmd(idx, CMD_BYPASS_ON, DELAY_BYPASS_US);
    } else {
        status = send_cmd(idx, CMD_DIS_BYPASS_CAP, DELAY_BYPASS_US);
        if (NT_SUCCESS(status))
            status = send_cmd(idx, CMD_PWROFF_BYPASS_ON, DELAY_BYPASS_US);
    }
    if (!NT_SUCCESS(status))
        return status;
    return send_cmd(idx, CMD_OFF, DELAY_CMD_US);
}

/// Choose whether a pair bypasses when power is lost.
///
/// Either choice also leaves the relays in normal mode now. 0 makes the
/// adapter behave as a plain NIC (links drop when the host is off).
///
/// @param in [0] = Pair index, [1] = 1 to bypass at power loss, 0 not to
/// @param in_size Must be 2
/// @param out Unused
/// @param out_size Unused
/// @return An NTSTATUS
DEFINE_IOCTL_SIZED(ioctl_set_power_off_bypass, 2, 0) {
    new idx = in[0];
    new NTSTATUS:status = check_pair(idx);
    if (!NT_SUCCESS(status))
        return status;
    status = send_cmd(idx, in[1] ? CMD_PWROFF_BYPASS_ON : CMD_DIS_BYPASS_CAP, DELAY_BYPASS_US);
    if (!NT_SUCCESS(status))
        return status;
    return send_cmd(idx, CMD_OFF, DELAY_CMD_US);
}

/// Arm or disarm the bypass watchdog of a pair.
///
/// Once armed, the relays switch to bypass unless ioctl_kick_watchdog is
/// called within the timeout. The timeout is rounded up to the next supported
/// step (1, 1.5, 2, 3, 4, 8, 16 or 32 seconds). 0 disarms the watchdog and
/// leaves the relays in normal mode with bypass-on-power-loss armed.
///
/// @param in [0] = Pair index, [1] = Timeout in milliseconds, 0 to disarm
/// @param in_size Must be 2
/// @param out [0] = Timeout armed in milliseconds, 0 if disarmed
/// @param out_size Must be 1
/// @return An NTSTATUS
DEFINE_IOCTL_SIZED(ioctl_set_watchdog, 2, 1) {
    new idx = in[0];
    new timeout = in[1];
    if (timeout < 0)
        return STATUS_INVALID_PARAMETER;
    new NTSTATUS:status = check_pair(idx);
    if (!NT_SUCCESS(status))
        return status;

    if (timeout == 0) {
        status = send_cmd(idx, CMD_DIS_BYPASS_CAP, DELAY_BYPASS_US);
        if (NT_SUCCESS(status))
            status = send_cmd(idx, CMD_PWROFF_BYPASS_ON, DELAY_BYPASS_US);
        out[0] = 0;
    } else {
        new step = WDT_STEPS - 1;
        for (new i = 0; i < WDT_STEPS; ++i) {
            if (timeout <= g_wdt_ms[i]) {
                step = i;
                break;
            }
        }
        status = send_cmd(idx, CMD_DIS_BYPASS_CAP, DELAY_BYPASS_US);
        if (NT_SUCCESS(status))
            status = send_cmd(idx, CMD_WDT_BASE + step, DELAY_CMD_US);
        out[0] = g_wdt_ms[step];
    }
    if (!NT_SUCCESS(status))
        return status;
    return send_cmd(idx, CMD_OFF, DELAY_CMD_US);
}

/// Reset the bypass watchdog of a pair (keep-alive).
///
/// @param in [0] = Pair index
/// @param in_size Must be 1
/// @param out Unused
/// @param out_size Unused
/// @return An NTSTATUS
DEFINE_IOCTL_SIZED(ioctl_kick_watchdog, 1, 0) {
    new idx = in[0];
    new NTSTATUS:status = check_pair(idx);
    if (!NT_SUCCESS(status))
        return status;
    status = send_cmd(idx, CMD_RESET_WDT, DELAY_CMD_US);
    if (!NT_SUCCESS(status))
        return status;
    return send_cmd(idx, CMD_OFF, DELAY_CMD_US);
}

NTSTATUS:main() {
    if (get_arch() != ARCH_X64)
        return STATUS_NOT_SUPPORTED;

    g_count = 0;
    for (new bus = 0; bus < 256 && g_count < MAX_PAIRS; ++bus) {
        for (new dev = 0; dev < 32 && g_count < MAX_PAIRS; ++dev) {
            new did0 = 0, ss0 = 0, did1 = 0, ss1 = 0;
            if (!probe_function(bus, dev, 0, did0, ss0))
                continue;
            if (!probe_function(bus, dev, 1, did1, ss1))
                continue;
            if (did0 != did1 || ss0 != ss1)
                continue;

            new pa0 = 0, pa1 = 0;
            if (!NT_SUCCESS(read_bar0(bus, dev, 0, pa0)) || !NT_SUCCESS(read_bar0(bus, dev, 1, pa1))) {
                debug_print("IntelBypass82571: %x:%x has memory decode off, skipped\n", bus, dev);
                continue;
            }

            new idx = g_count;
            g_va[idx][0] = io_space_map(pa0, MAP_SIZE);
            g_va[idx][1] = io_space_map(pa1, MAP_SIZE);
            if (g_va[idx][0] == NULL || g_va[idx][1] == NULL) {
                g_count = idx + 1;      // so unmap_all frees the partial mapping
                unmap_all();
                return STATUS_INSUFFICIENT_RESOURCES;
            }
            g_bus[idx] = bus;
            g_dev[idx] = dev;
            g_did[idx] = did0;
            g_subsys[idx] = ss0;
            g_pa[idx][0] = pa0;
            g_pa[idx][1] = pa1;
            g_count = idx + 1;
            debug_print("IntelBypass82571: pair %d at %x:%x, device %x, subsystem %x\n", idx, bus, dev, did0, ss0);
        }
    }

    if (g_count == 0)
        return STATUS_NOT_SUPPORTED;
    return STATUS_SUCCESS;
}

public NTSTATUS:unload() {
    unmap_all();
    return STATUS_SUCCESS;
}
