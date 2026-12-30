//  PawnIO Modules - Modules for various hardware to be used with PawnIO.
//  Copyright (C) 2026  AW203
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

// Scoped xHCI Interrupter Moderation (IMOD) register access.
//
// Discovers PCI xHCI host controllers (class code 0x0C0330) at load time,
// maps only each controller's Runtime Register Space (starting at BAR0 + RTSOFF),
// and exposes read/write access strictly to valid Interrupter Moderation (IMOD)
// registers (RTSOFF + 0x24 + i * 0x20, for 0 <= i < HCSPARAMS1.MaxIntrs).

#define MAX_XHCI_CONTROLLERS        16

#define PCI_MAX_BUS                 256
#define PCI_MAX_DEVICE              32
#define PCI_MAX_FUNCTION            8

#define PCI_CFG_VENDOR_DEVICE       0x00
#define PCI_CFG_COMMAND             0x04
#define PCI_CFG_CLASS_REV           0x08
#define PCI_CFG_HEADER_TYPE         0x0E
#define PCI_CFG_BAR0_LOW            0x10
#define PCI_CFG_BAR0_HIGH           0x14

#define PCI_COMMAND_MEMORY          0x0002
#define PCI_HEADER_TYPE_MASK        0x7F
#define PCI_HEADER_MULTIFUNCTION    0x80
#define PCI_CLASS_XHCI              0x0C0330

#define PCI_BAR_IO_SPACE            0x01
#define PCI_BAR_MEM_TYPE_MASK       0x06
#define PCI_BAR_MEM_TYPE_32BIT      0x00
#define PCI_BAR_MEM_TYPE_64BIT      0x04
#define PCI_BAR_MEM_ADDR_MASK       0xFFFFFFF0

#define XHCI_CAP_MAP_SIZE           0x100
#define XHCI_CAP_CAPLENGTH          0x00
#define XHCI_CAP_HCSPARAMS1         0x04
#define XHCI_CAP_RTSOFF             0x18

#define XHCI_MIN_CAPLENGTH          0x20
#define XHCI_MAX_INTRS              1024
#define XHCI_RTSOFF_MASK            0xFFFFFFE0
#define XHCI_MAX_RTSOFF             0x100000

#define XHCI_RT_INTR_BASE           0x20
#define XHCI_INTR_STRIDE            0x20
#define XHCI_INTR_IMOD_OFFSET       0x04

new g_ctrl_count = 0;
new g_ctrl_didvid[MAX_XHCI_CONTROLLERS];
new g_ctrl_bdf[MAX_XHCI_CONTROLLERS];
new g_ctrl_bar[MAX_XHCI_CONTROLLERS];
new g_ctrl_max_intrs[MAX_XHCI_CONTROLLERS];
new g_ctrl_rtsoff[MAX_XHCI_CONTROLLERS];
new g_ctrl_rt_size[MAX_XHCI_CONTROLLERS];
new VA:g_ctrl_rt_va[MAX_XHCI_CONTROLLERS];

bool:read_bar0(bus, device, function, &bar_addr) {
    new bar_lo = 0;
    if (!NT_SUCCESS(pci_config_read_dword(bus, device, function, PCI_CFG_BAR0_LOW, bar_lo)))
        return false;
    bar_lo &= 0xFFFFFFFF;
    if (bar_lo == 0 || bar_lo == 0xFFFFFFFF || (bar_lo & PCI_BAR_IO_SPACE) != 0)
        return false;

    new bar_type = bar_lo & PCI_BAR_MEM_TYPE_MASK;
    if (bar_type != PCI_BAR_MEM_TYPE_32BIT && bar_type != PCI_BAR_MEM_TYPE_64BIT)
        return false;

    new bar_hi = 0;
    if (bar_type == PCI_BAR_MEM_TYPE_64BIT) {
        if (!NT_SUCCESS(pci_config_read_dword(bus, device, function, PCI_CFG_BAR0_HIGH, bar_hi)))
            return false;
        bar_hi &= 0xFFFFFFFF;
    }

    bar_addr = (bar_hi << 32) | (bar_lo & PCI_BAR_MEM_ADDR_MASK);
    return bar_addr != 0;
}

bool:probe_xhci_function(bus, device, function, didvid) {
    new class_rev = 0;
    if (!NT_SUCCESS(pci_config_read_dword(bus, device, function, PCI_CFG_CLASS_REV, class_rev)))
        return false;
    if (((class_rev >>> 8) & 0xFFFFFF) != PCI_CLASS_XHCI)
        return false;

    new command = 0;
    if (!NT_SUCCESS(pci_config_read_word(bus, device, function, PCI_CFG_COMMAND, command)))
        return false;
    command &= 0xFFFF;
    if (command == 0xFFFF || (command & PCI_COMMAND_MEMORY) == 0)
        return false;

    new bar_addr = 0;
    if (!read_bar0(bus, device, function, bar_addr))
        return false;

    new VA:cap_va = io_space_map(bar_addr, XHCI_CAP_MAP_SIZE);
    if (cap_va == NULL)
        return false;

    new caplength = 0;
    new hcsparams1 = 0;
    new rtsoff_raw = 0;
    new bool:cap_ok = NT_SUCCESS(virtual_read_byte(cap_va + XHCI_CAP_CAPLENGTH, caplength)) &&
                      NT_SUCCESS(virtual_read_dword(cap_va + XHCI_CAP_HCSPARAMS1, hcsparams1)) &&
                      NT_SUCCESS(virtual_read_dword(cap_va + XHCI_CAP_RTSOFF, rtsoff_raw));

    io_space_unmap(cap_va, XHCI_CAP_MAP_SIZE);

    if (!cap_ok)
        return false;

    caplength &= 0xFF;
    hcsparams1 &= 0xFFFFFFFF;
    rtsoff_raw &= 0xFFFFFFFF;
    if (caplength < XHCI_MIN_CAPLENGTH || caplength == 0xFF || hcsparams1 == 0xFFFFFFFF || rtsoff_raw == 0xFFFFFFFF)
        return false;

    new max_intrs = (hcsparams1 >>> 8) & 0x7FF;
    if (max_intrs < 1 || max_intrs > XHCI_MAX_INTRS)
        return false;

    new rtsoff = rtsoff_raw & XHCI_RTSOFF_MASK;
    if (rtsoff < caplength || rtsoff > XHCI_MAX_RTSOFF)
        return false;

    new rt_size = XHCI_RT_INTR_BASE + (max_intrs * XHCI_INTR_STRIDE);
    new VA:rt_va = io_space_map(bar_addr + rtsoff, rt_size);
    if (rt_va == NULL)
        return false;

    new idx = g_ctrl_count;
    g_ctrl_didvid[idx] = didvid & 0xFFFFFFFF;
    g_ctrl_bdf[idx] = (bus << 16) | (device << 8) | function;
    g_ctrl_bar[idx] = bar_addr;
    g_ctrl_max_intrs[idx] = max_intrs;
    g_ctrl_rtsoff[idx] = rtsoff;
    g_ctrl_rt_size[idx] = rt_size;
    g_ctrl_rt_va[idx] = rt_va;
    g_ctrl_count++;
    return true;
}

NTSTATUS:controller_is_active(ctrl) {
    new bdf = g_ctrl_bdf[ctrl];
    new bus = (bdf >>> 16) & 0xFF;
    new device = (bdf >>> 8) & 0xFF;
    new function = bdf & 0xFF;

    new didvid = 0;
    new NTSTATUS:status = pci_config_read_dword(bus, device, function, PCI_CFG_VENDOR_DEVICE, didvid);
    if (!NT_SUCCESS(status) || (didvid & 0xFFFFFFFF) != g_ctrl_didvid[ctrl])
        return STATUS_DEVICE_NOT_READY;

    new command = 0;
    status = pci_config_read_word(bus, device, function, PCI_CFG_COMMAND, command);
    command &= 0xFFFF;
    if (!NT_SUCCESS(status) || command == 0xFFFF || (command & PCI_COMMAND_MEMORY) == 0)
        return STATUS_DEVICE_NOT_READY;

    new bar_addr = 0;
    if (!read_bar0(bus, device, function, bar_addr) || bar_addr != g_ctrl_bar[ctrl])
        return STATUS_DEVICE_NOT_READY;

    return STATUS_SUCCESS;
}

/// Return the number of discovered xHCI controllers.
///
/// @param in Unused
/// @param in_size Must be 0
/// @param out [0] = controller count
/// @param out_size Must be 1
/// @return An NTSTATUS
DEFINE_IOCTL_SIZED(ioctl_get_controller_count, 0, 1) {
    out[0] = g_ctrl_count;
    return STATUS_SUCCESS;
}

/// Return PCI identity and runtime metadata for a discovered xHCI controller.
///
/// @param in [0] = controller index (0 .. count - 1)
/// @param in_size Must be 1
/// @param out [0] = (device ID << 16) | vendor ID
///            [1] = (bus << 16) | (device << 8) | function
///            [2] = HCSPARAMS1.MaxIntrs
///            [3] = RTSOFF
/// @param out_size Must be 4
/// @return An NTSTATUS
DEFINE_IOCTL_SIZED(ioctl_get_controller_info, 1, 4) {
    new ctrl = in[0];
    if (ctrl < 0 || ctrl >= g_ctrl_count)
        return STATUS_INVALID_PARAMETER;

    out[0] = g_ctrl_didvid[ctrl];
    out[1] = g_ctrl_bdf[ctrl];
    out[2] = g_ctrl_max_intrs[ctrl];
    out[3] = g_ctrl_rtsoff[ctrl];
    return STATUS_SUCCESS;
}

/// Read an Interrupter Moderation (IMOD) register.
///
/// @param in [0] = controller index (0 .. count - 1)
///           [1] = interrupter index (0 .. MaxIntrs - 1)
/// @param in_size Must be 2
/// @param out [0] = 32-bit IMOD register value (IMODI[15:0], IMODC[31:16])
/// @param out_size Must be 1
/// @return An NTSTATUS
DEFINE_IOCTL_SIZED(ioctl_read_imod, 2, 1) {
    new ctrl = in[0];
    new intr = in[1];
    if (ctrl < 0 || ctrl >= g_ctrl_count)
        return STATUS_INVALID_PARAMETER;
    if (intr < 0 || intr >= g_ctrl_max_intrs[ctrl])
        return STATUS_INVALID_PARAMETER;
    if (g_ctrl_rt_va[ctrl] == NULL)
        return STATUS_DEVICE_NOT_READY;

    new NTSTATUS:status = controller_is_active(ctrl);
    if (!NT_SUCCESS(status))
        return status;

    new VA:imod_va = g_ctrl_rt_va[ctrl] + (XHCI_RT_INTR_BASE + (intr * XHCI_INTR_STRIDE) + XHCI_INTR_IMOD_OFFSET);
    new value = 0;
    status = virtual_read_dword(imod_va, value);
    if (!NT_SUCCESS(status))
        return status;

    out[0] = value & 0xFFFFFFFF;
    return STATUS_SUCCESS;
}

/// Write an Interrupter Moderation (IMOD) register.
///
/// @param in [0] = controller index (0 .. count - 1)
///           [1] = interrupter index (0 .. MaxIntrs - 1)
///           [2] = 32-bit IMOD value (IMODI[15:0], IMODC[31:16])
/// @param in_size Must be 3
/// @param out Unused
/// @param out_size Must be 0
/// @return An NTSTATUS
DEFINE_IOCTL_SIZED(ioctl_write_imod, 3, 0) {
    new ctrl = in[0];
    new intr = in[1];
    new value = in[2];
    if (ctrl < 0 || ctrl >= g_ctrl_count)
        return STATUS_INVALID_PARAMETER;
    if (intr < 0 || intr >= g_ctrl_max_intrs[ctrl])
        return STATUS_INVALID_PARAMETER;
    if (value < 0 || value > 0xFFFFFFFF)
        return STATUS_INVALID_PARAMETER;
    if (g_ctrl_rt_va[ctrl] == NULL)
        return STATUS_DEVICE_NOT_READY;

    new NTSTATUS:status = controller_is_active(ctrl);
    if (!NT_SUCCESS(status))
        return status;

    new VA:imod_va = g_ctrl_rt_va[ctrl] + (XHCI_RT_INTR_BASE + (intr * XHCI_INTR_STRIDE) + XHCI_INTR_IMOD_OFFSET);
    return virtual_write_dword(imod_va, value);
}

NTSTATUS:main() {
    if (get_arch() != ARCH_X64)
        return STATUS_NOT_SUPPORTED;

    for (new bus = 0; bus < PCI_MAX_BUS && g_ctrl_count < MAX_XHCI_CONTROLLERS; ++bus) {
        for (new device = 0; device < PCI_MAX_DEVICE && g_ctrl_count < MAX_XHCI_CONTROLLERS; ++device) {
            new bool:multifunction = false;

            for (new function = 0; function < PCI_MAX_FUNCTION && g_ctrl_count < MAX_XHCI_CONTROLLERS; ++function) {
                if (function > 0 && !multifunction)
                    break;

                new didvid = 0;
                if (!NT_SUCCESS(pci_config_read_dword(bus, device, function, PCI_CFG_VENDOR_DEVICE, didvid))) {
                    if (function == 0)
                        break;
                    continue;
                }

                new vendor_id = didvid & 0xFFFF;
                if (vendor_id == 0xFFFF || vendor_id == 0x0000) {
                    if (function == 0)
                        break;
                    continue;
                }

                new header_type = 0;
                if (!NT_SUCCESS(pci_config_read_byte(bus, device, function, PCI_CFG_HEADER_TYPE, header_type))) {
                    if (function == 0)
                        break;
                    continue;
                }

                if (function == 0)
                    multifunction = (header_type & PCI_HEADER_MULTIFUNCTION) != 0;

                if ((header_type & PCI_HEADER_TYPE_MASK) != 0)
                    continue;

                probe_xhci_function(bus, device, function, didvid);
            }
        }
    }

    if (g_ctrl_count == 0)
        return STATUS_NO_SUCH_DEVICE;

    return STATUS_SUCCESS;
}

public NTSTATUS:unload() {
    for (new i = 0; i < g_ctrl_count; ++i) {
        if (g_ctrl_rt_va[i] != NULL) {
            io_space_unmap(g_ctrl_rt_va[i], g_ctrl_rt_size[i]);
            g_ctrl_rt_va[i] = NULL;
        }
        g_ctrl_didvid[i] = 0;
        g_ctrl_bdf[i] = 0;
        g_ctrl_bar[i] = 0;
        g_ctrl_max_intrs[i] = 0;
        g_ctrl_rtsoff[i] = 0;
        g_ctrl_rt_size[i] = 0;
    }
    g_ctrl_count = 0;
    return STATUS_SUCCESS;
}
