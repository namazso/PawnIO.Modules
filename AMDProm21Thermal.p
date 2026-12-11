//  PawnIO AMD Promontory 21 thermal module - reads the AMD Promontory 21
//  chipset temperature sensor exposed via the xHCI controller's
//  vendor-specific MMIO registers.
//  Copyright (C) 2026  TempMonitor project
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
//  Foundation, Inc., 51 Franklin Street, Fifth Floor, Boston, MA
//  02110-1301  USA
//
//  SPDX-License-Identifier: LGPL-2.1-or-later

//  Protocol facts, sourced from the Linux prom21-xhci driver and the final
//  upstream match table (xhci-pci-prom21, kernel commit 29381088ac50, merged
//  into usb-testing 2026-10-11):
//  - The sensor lives behind AMD Promontory 21 xHCI controllers, PCI vendor
//    0x1022. Prom21 is used both as a single chip and daisy-chained, and
//    board reports do not line up with chipsets, so the IDs are grouped by
//    generation rather than by die count: 0x43F7 / 0x43F9 / 0x43FA for the
//    600 series (B650/X670, B665, A620), 0x43FC / 0x43FD for the 800 series.
//  - Device 0x43F7 was confirmed as the temperature-bearing xHCI on a B650
//    board via Windows PnP, and 0x43FC has been reported on a single-chip
//    X870 board. Those confirm the device IDs, not the read path: the read
//    path has not been validated end to end on hardware yet. The module is
//    read-only and fails soft, so an untested match degrades to a skipped
//    controller or an unavailable reading rather than a fault.
//  - On each controller's MMIO BAR0 there is a vendor-specific
//    index/data register pair at offsets 0x3000 / 0x3008.
//  - Write the temperature selector 0x0001E520 to the index register,
//    then read the data register: the low 8 bits are the raw reading.
//  - The previous index value is saved and restored around every read
//    (the index register is shared with other users, e.g. firmware).
//
//  Client contract (cells are 8 bytes, -C64). An out value of 0 means the
//  reading is unavailable, so the host does not need to interpret error codes:
//
//    ioctl_get_count(in: -, out[1]: number of controllers found)
//    ioctl_get_temp_raw(in[1]: controller index, out[1]: raw byte 1..255, 0 if unavailable)
//
//  Conversion to Celsius happens on the host (kept out of the module so that
//  recalibration never requires a new signed release):
//      celsius = raw * 0.9066 - 78.624
//  The constants were cross-checked against HWiNFO64; see the kernel driver
//  documentation for how they were derived.

#include <pawnio.inc>

// PawnIO AMD Promontory 21 xHCI temperature driver

#define PCI_VENDOR_ID_AMD 0x1022

#define XHCI_DEVICE_0 0x43F7   // 600 series (B650/X670), device ID confirmed on real hardware
#define XHCI_DEVICE_1 0x43F9   // B665 (600 series, suggested by AMD, in upstream 29381088ac50)
#define XHCI_DEVICE_2 0x43FA   // A620 (600 series, suggested by AMD, in upstream 29381088ac50)
#define XHCI_DEVICE_3 0x43FC   // 800 series (matched by Linux prom21-xhci, reported on X870)
#define XHCI_DEVICE_4 0x43FD   // 800 series (matched by Linux prom21-xhci)

// Board-dependent: a single Prom21 board exposes one xHCI, a daisy-chained
// (two-die) board two. Four slots leave headroom for hybrid layouts at zero
// memory cost.
#define MAX_CONTROLLERS 4

#define INDEX_REG_OFFSET 0x3000
#define DATA_REG_OFFSET 0x3008
#define TEMP_SELECTOR 0x0001E520

// The vendor registers live at 0x3000..0x3010, so a fixed 16 KiB window
// always covers them regardless of the actual BAR length. Reads and writes
// are confined to the two vendor registers, so mapping beyond the BAR's own
// size is harmless.
#define MAP_SIZE 0x4000

#define PCI_REG_VENDOR_DEVICE 0x00
#define PCI_REG_COMMAND 0x04
#define PCI_REG_BAR0 0x10
#define PCI_REG_HEADER_TYPE 0x0E

#define PCI_COMMAND_MEMORY 0x02
#define PCI_HEADER_MULTIFUNCTION 0x80
#define PCI_BAR_IO_SPACE 0x1
#define PCI_BAR_TYPE_MASK 0x6
#define PCI_BAR_TYPE_64BIT 0x4
#define PCI_BAR_ADDR_MASK 0xFFFFFFF0

new g_bar[MAX_CONTROLLERS];
new g_bdf[MAX_CONTROLLERS];
new VA:g_va[MAX_CONTROLLERS];
new g_count = 0;

// Final upstream match table (xhci-pci-prom21, kernel commit 29381088ac50):
// 0x43F7 / 0x43F9 / 0x43FA for the 600 series, 0x43FC / 0x43FD for the 800
// series. See the header comment for verification status.
bool:is_prom21_xhci(device_id) {
    switch (device_id) {
        case XHCI_DEVICE_0, XHCI_DEVICE_1, XHCI_DEVICE_2,
             XHCI_DEVICE_3, XHCI_DEVICE_4:
            return true;
    }
    return false;
}

// Read the 64-bit memory base address of a BAR0 (offset 0x10, upper half at
// 0x14 only when the BAR declares itself 64-bit). The 64-bit type field is
// bits 2:1 of the low dword, so a 64-bit BAR reads 0x4 here, not 0x2.
NTSTATUS:read_bar0(bus, device, function, &addr) {
    new bar_lo = 0;
    new NTSTATUS:status = pci_config_read_dword(bus, device, function, PCI_REG_BAR0, bar_lo);
    if (!NT_SUCCESS(status))
        return status;

    if ((bar_lo & PCI_BAR_IO_SPACE) != 0)   // I/O space BAR, not our device
        return STATUS_NOT_SUPPORTED;
    if (bar_lo == 0xFFFFFFFF)               // no response (absent or disabled)
        return STATUS_NOT_FOUND;
    if ((bar_lo & PCI_BAR_ADDR_MASK) == 0)  // not assigned by firmware
        return STATUS_NOT_FOUND;

    new bar_hi = 0;
    if ((bar_lo & PCI_BAR_TYPE_MASK) == PCI_BAR_TYPE_64BIT) {
        status = pci_config_read_dword(bus, device, function, PCI_REG_BAR0 + 4, bar_hi);
        if (!NT_SUCCESS(status))
            return status;
    }

    // Keep the upper dword: masking the combined address with the BAR-low mask
    // would silently truncate a 64-bit BAR to the low 32 bits and map an
    // unrelated physical range.
    addr = ((bar_hi & 0xFFFFFFFF) << 32) | (bar_lo & PCI_BAR_ADDR_MASK);
    return addr == 0 ? STATUS_NOT_FOUND : STATUS_SUCCESS;
}

NTSTATUS:scan_controllers() {
    for (new bus = 0; bus < 256; ++bus) {
        for (new device = 0; device < 32; ++device) {
            // Function 0 determines device presence and multifunctionality —
            // this only affects the scan depth; function 0's own vendor is not
            // assumed (the xHCI function of a multifunction device may not be
            // function 0).
            new header_type = 0;
            new NTSTATUS:status = pci_config_read_word(bus, device, 0, PCI_REG_HEADER_TYPE, header_type);
            if (!NT_SUCCESS(status))
                continue;
            // An absent slot reads back as all ones. Without this check its
            // multifunction bit looks set and every empty slot costs eight
            // config reads instead of one.
            if (header_type == 0xFFFF)
                continue;
            new max_function = (header_type & PCI_HEADER_MULTIFUNCTION) != 0 ? 8 : 1;

            for (new function = 0; function < max_function; ++function) {
                // Vendor and device ID are two 16-bit halves of one dword;
                // a word read here would only return the vendor ID.
                new vid_did = 0;
                status = pci_config_read_dword(bus, device, function, PCI_REG_VENDOR_DEVICE, vid_did);
                if (!NT_SUCCESS(status))
                    continue;
                if ((vid_did & 0xFFFF) != PCI_VENDOR_ID_AMD)
                    continue;
                new device_id = (vid_did >>> 16) & 0xFFFF;
                if (!is_prom21_xhci(device_id))
                    continue;

                new addr = 0;
                if (!NT_SUCCESS(read_bar0(bus, device, function, addr)))
                    continue;
                if (addr == 0)
                    continue;

                if (g_count >= MAX_CONTROLLERS)
                    return STATUS_SUCCESS;

                g_bar[g_count] = addr;
                g_bdf[g_count] = (bus << 16) | (device << 8) | function;
                g_count++;
            }
        }
    }
    return STATUS_SUCCESS;
}

NTSTATUS:main() {
    if (get_arch() != ARCH_X64)
        return STATUS_NOT_SUPPORTED;
    if (get_cpu_vendor() != CpuVendor_AMD)
        return STATUS_NOT_SUPPORTED;

    new NTSTATUS:status = scan_controllers();
    if (!NT_SUCCESS(status))
        return status;

    // Loading on a machine without a Prom21 xHCI has no use, and failing here
    // lets the host tell "unsupported hardware" from "loaded but no reading".
    if (g_count == 0)
        return STATUS_NOT_SUPPORTED;

    for (new i = 0; i < g_count; ++i) {
        g_va[i] = io_space_map(g_bar[i], MAP_SIZE);
        // A failed mapping only affects that controller (g_va stays NULL),
        // it does not take down the whole module.
        debug_print(''AMDProm21Thermal: controller %d BDF %x BAR0 0x%x mapped %d\n'',
            i, g_bdf[i], g_bar[i], _:(g_va[i] != NULL));
    }

    return STATUS_SUCCESS;
}

/// Number of Prom21 xHCI controllers found.
///
/// @param in Unused
/// @param in_size Must be 0
/// @param out [0] = controller count
/// @param out_size Must be 1
/// @return An NTSTATUS
DEFINE_IOCTL_SIZED(ioctl_get_count, 0, 1) {
    out[0] = g_count;
    return STATUS_SUCCESS;
}

/// Raw temperature reading of one controller (low 8 bits).
///
/// Protocol per read: save index -> write selector -> read data -> restore.
/// The register pair is only valid while the xHCI function is active, so a
/// suspended controller yields 0 rather than a reading.
/// @param in [0] = controller index
/// @param in_size Must be 1
/// @param out [0] = raw byte 1..255, 0 when the reading is unavailable
///            (controller suspended, function disabled, or invalid data)
/// @param out_size Must be 1
/// @return STATUS_SUCCESS on a valid reading, STATUS_INVALID_PARAMETER for an
///         out of range index, or STATUS_DEVICE_NOT_READY when the controller
///         cannot be read
/// @note Consumers must convert the raw value on the host side.
DEFINE_IOCTL_SIZED(ioctl_get_temp_raw, 1, 1) {
    new index = in[0];
    if (index < 0 || index >= MAX_CONTROLLERS)
        return STATUS_INVALID_PARAMETER;
    if (g_va[index] == NULL)
        return STATUS_DEVICE_NOT_READY;

    // The register pair is only valid while the xHCI function is active: the
    // kernel driver refuses to read from a suspended parent for the same
    // reason. Memory decoding off means D3 (or an otherwise disabled
    // function), where the BAR reads back as bus fill.
    new bdf = g_bdf[index];
    new command = 0;
    new NTSTATUS:status = pci_config_read_word(
        (bdf >> 16) & 0xFF, (bdf >> 8) & 0xFF, bdf & 0xFF, PCI_REG_COMMAND, command);
    if (!NT_SUCCESS(status))
        return status;
    if ((command & PCI_COMMAND_MEMORY) == 0)
        return STATUS_DEVICE_NOT_READY;

    new previous = 0;
    status = virtual_read_dword(g_va[index] + INDEX_REG_OFFSET, previous);
    if (!NT_SUCCESS(status))
        return status;

    status = virtual_write_dword(g_va[index] + INDEX_REG_OFFSET, TEMP_SELECTOR);
    if (!NT_SUCCESS(status))
        return status;

    new data = 0;
    status = virtual_read_dword(g_va[index] + DATA_REG_OFFSET, data);

    // Restore the previous index value (driver discipline: the index register
    // is a shared resource, every read sequence must restore it).
    virtual_write_dword(g_va[index] + INDEX_REG_OFFSET, previous);

    if (!NT_SUCCESS(status))
        return status;

    // An unresponsive function returns all ones. Converting those low 8 bits
    // would yield 255, i.e. a plausible-looking 152.6 C.
    if ((data & 0xFFFFFFFF) == 0xFFFFFFFF)
        out[0] = 0;
    else
        out[0] = data & 0xFF;

    return STATUS_SUCCESS;
}

public NTSTATUS:unload() {
    for (new i = 0; i < MAX_CONTROLLERS; ++i) {
        if (g_va[i] != NULL) {
            io_space_unmap(g_va[i], MAP_SIZE);
            g_va[i] = NULL;
        }
    }
    return STATUS_SUCCESS;
}
