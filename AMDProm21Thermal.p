//  PawnIO AMD Promontory 21 thermal module - reads the AMD Promontory 21
//  chipset temperature sensor exposed via the xHCI controller's
//  vendor-specific MMIO registers.
//  Copyright (C) 2026  TempMonitor project
//  Copyright (C) 2026  Encidia (PCI power-state check, per-call mapping and
//  index restore verification, adapted from pull request #186:
//  https://github.com/namazso/PawnIO.Modules/pull/186)
//
//  This library is free software; you can redistribute it and/or
//  modify it under the terms of the GNU Lesser General Public
//  License as published by the Free Software Foundation;
//  version 2.1 of the License.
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
//  SPDX-License-Identifier: LGPL-2.1-only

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
//  - The register pair is only valid while the controller is active (D0).
//    The module checks power state, memory decoding and the BAR0 base on
//    every sample, and maps only the 12-byte window for that one call.
//
//  Client contract (cells are 8 bytes, -C64):
//
//    ioctl_get_count(in: -, out[1]: number of controllers found)
//    ioctl_get_temp_raw(in[1]: controller index, out[1]: raw byte 1..255)
//
//  ioctl_get_temp_raw only writes out[0] on STATUS_SUCCESS. It returns:
//    STATUS_INVALID_PARAMETER  index out of range
//    STATUS_DEVICE_NOT_READY   controller suspended / not in D0, memory
//                              decoding off, or the power-management
//                              capability is missing or malformed
//    STATUS_DEVICE_CONFIGURATION_ERROR
//                              BAR0 moved since discovery. Reload the module
//                              to rescan if the change persists.
//    STATUS_RETRY              another client changed the index register
//                              between our selector write and read-back; the
//                              foreign value is left untouched
//    STATUS_DEVICE_DATA_ERROR  the data register read back as bus fill or 0
//    STATUS_IO_DEVICE_ERROR    the previous index value could not be restored
//    other NTSTATUS            propagated PCI/MMIO access failures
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

// Only the 12 bytes holding the index register (0x0) and the data register
// (0x8) are mapped, and only for the duration of one sample.
#define SAMPLE_WINDOW_SIZE 12
#define DATA_IN_WINDOW (DATA_REG_OFFSET - INDEX_REG_OFFSET)

#define PCI_CLASS_XHCI 0x0C0330

#define PCI_REG_VENDOR_DEVICE 0x00
#define PCI_REG_COMMAND 0x04
#define PCI_REG_CLASS_REVISION 0x08
#define PCI_REG_HEADER_TYPE 0x0E
#define PCI_REG_BAR0 0x10
#define PCI_REG_CAPABILITIES 0x34

#define PCI_COMMAND_MEMORY 0x02
#define PCI_STATUS_CAP_LIST 0x00100000   // status bit 20, read in the dword at 0x04
#define PCI_HEADER_MULTIFUNCTION 0x80
#define PCI_BAR_IO_SPACE 0x1
#define PCI_BAR_TYPE_MASK 0x6
#define PCI_BAR_TYPE_64BIT 0x4
#define PCI_BAR_ADDR_MASK 0xFFFFFFF0

#define PCI_CAP_ID_PM 0x01
#define PCI_PM_CSR_POWER_MASK 0x3
#define PCI_PM_D0 0x0
#define PCI_CAP_MAX_WALK 48

// BAR0 must cover the 0x3000 offset; PCI BAR sizes are powers of two, so any
// usable BAR is at least 16 KiB and therefore aligned to 16 KiB.
#define BAR_MIN_ALIGN 0x4000
#define BAR_MIN_BASE 0x100000
#define BAR_MAX_HIGH 0xFFFFF

new g_bar[MAX_CONTROLLERS];
new g_bdf[MAX_CONTROLLERS];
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
// Prefetchable BARs are not expected for this register block and are skipped.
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

    // Low nibble: 0x0 = 32-bit non-prefetchable, 0x4 = 64-bit non-prefetchable.
    // Prefetchable (prefetch bit 0x8) and reserved encodings are rejected.
    new bar_type = bar_lo & 0xF;
    if (bar_type != 0x0 && bar_type != PCI_BAR_TYPE_64BIT)
        return STATUS_NOT_SUPPORTED;

    new bar_hi = 0;
    if (bar_type == PCI_BAR_TYPE_64BIT) {
        status = pci_config_read_dword(bus, device, function, PCI_REG_BAR0 + 4, bar_hi);
        if (!NT_SUCCESS(status))
            return status;
        // Keep the address in the positive 64-bit range and reject absurd
        // values that cannot be a real memory BAR.
        if (bar_hi > BAR_MAX_HIGH)
            return STATUS_NOT_SUPPORTED;
    }

    // Keep the upper dword: masking the combined address with the BAR-low mask
    // would silently truncate a 64-bit BAR to the low 32 bits and map an
    // unrelated physical range.
    addr = (bar_hi << 32) | (bar_lo & PCI_BAR_ADDR_MASK);
    if (addr < BAR_MIN_BASE || (addr & (BAR_MIN_ALIGN - 1)) != 0 || addr == 0xFFFFC000)
        return STATUS_INVALID_DEVICE_STATE;
    return STATUS_SUCCESS;
}

// Walk the conventional PCI capability list, reject broken chains, and
// require a power-management capability reporting D0. Never force a resume.
NTSTATUS:check_power(bus, device, function) {
    new link = 0;
    new NTSTATUS:status = pci_config_read_byte(bus, device, function, PCI_REG_CAPABILITIES, link);
    if (!NT_SUCCESS(status))
        return status;

    for (new count = 0; count < PCI_CAP_MAX_WALK; ++count) {
        if (link < 0x40 || link > 0xFC || (link & 3) != 0)
            return STATUS_DEVICE_NOT_READY;

        new cap = 0;
        status = pci_config_read_word(bus, device, function, link, cap);
        if (!NT_SUCCESS(status))
            return status;

        if ((cap & 0xFF) == PCI_CAP_ID_PM) {
            if (link > 0xF8)
                return STATUS_DEVICE_NOT_READY;
            new pmcsr = 0;
            status = pci_config_read_word(bus, device, function, link + 4, pmcsr);
            if (!NT_SUCCESS(status))
                return status;
            if ((pmcsr & PCI_PM_CSR_POWER_MASK) != PCI_PM_D0)
                return STATUS_DEVICE_NOT_READY;
            return STATUS_SUCCESS;
        }
        link = (cap >>> 8) & 0xFF;
    }
    return STATUS_DEVICE_NOT_READY;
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

                // Only normal-header USB xHCI functions carry the register block.
                new class_rev = 0;
                status = pci_config_read_dword(bus, device, function, PCI_REG_CLASS_REVISION, class_rev);
                if (!NT_SUCCESS(status))
                    continue;
                if ((class_rev >>> 8) != PCI_CLASS_XHCI)
                    continue;
                new fn_header = 0;
                status = pci_config_read_byte(bus, device, function, PCI_REG_HEADER_TYPE, fn_header);
                if (!NT_SUCCESS(status))
                    continue;
                if ((fn_header & 0x7F) != 0)
                    continue;

                new addr = 0;
                if (!NT_SUCCESS(read_bar0(bus, device, function, addr)))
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

    // Nothing is mapped at load; the BDF and BAR0 are logged for diagnostics.
    // A controller that is suspended at load can still be found here and will
    // simply report STATUS_DEVICE_NOT_READY until it is active again.
    for (new i = 0; i < g_count; ++i) {
        debug_print(''AMDProm21Thermal: controller %d BDF %x BAR0 0x%x_%x\n'',
            i, g_bdf[i], (g_bar[i] >>> 32) & 0xFFFFFFFF, g_bar[i] & 0xFFFFFFFF);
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

// Sample one 12-byte register window (index at +0, data at +8). The index
// register is shared, so the previous value is restored even when the data
// read fails. If another client changed the index while we sampled, its value
// is left alone and STATUS_RETRY is returned.
NTSTATUS:sample(VA:window, &raw) {
    new saved = 0;
    new NTSTATUS:status = virtual_read_dword(window, saved);
    if (!NT_SUCCESS(status))
        return status;
    if (saved == 0xFFFFFFFF)
        return STATUS_DEVICE_NOT_READY;

    if (saved != TEMP_SELECTOR) {
        status = virtual_write_dword(window, TEMP_SELECTOR);
        if (!NT_SUCCESS(status))
            return status;
    }

    new data = 0;
    new NTSTATUS:data_status = virtual_read_dword(window + DATA_IN_WINDOW, data);

    new observed = 0;
    new NTSTATUS:check = virtual_read_dword(window, observed);
    if (NT_SUCCESS(check) && observed != TEMP_SELECTOR)
        return STATUS_RETRY;

    if (saved != TEMP_SELECTOR) {
        new NTSTATUS:restore = virtual_write_dword(window, saved);
        if (!NT_SUCCESS(restore))
            return STATUS_IO_DEVICE_ERROR;
        restore = virtual_read_dword(window, observed);
        if (!NT_SUCCESS(restore) || observed != saved)
            return STATUS_IO_DEVICE_ERROR;
    }

    if (!NT_SUCCESS(check))
        return check;
    if (!NT_SUCCESS(data_status))
        return data_status;

    // An unresponsive function returns all ones. Converting those low 8 bits
    // would yield 255, i.e. a plausible-looking 152.6 C.
    if (data == 0xFFFFFFFF)
        return STATUS_DEVICE_DATA_ERROR;
    raw = data & 0xFF;
    if (raw == 0)
        return STATUS_DEVICE_DATA_ERROR;
    return STATUS_SUCCESS;
}

/// Raw temperature reading of one controller (low 8 bits).
///
/// Protocol per read: verify the device is active and BAR0 still matches ->
/// map the 12-byte register window -> save index -> write selector -> read
/// data -> restore and verify index -> unmap. The register pair is only valid
/// in D0. A suspended controller is never woken.
/// @param in [0] = controller index from ioctl_get_count
/// @param in_size Must be 1
/// @param out [0] = raw byte 1..255, written only on STATUS_SUCCESS
/// @param out_size Must be 1
/// @return STATUS_SUCCESS on a valid reading; STATUS_INVALID_PARAMETER for an
///         out of range index; STATUS_DEVICE_NOT_READY when the controller is
///         suspended or disabled; STATUS_DEVICE_CONFIGURATION_ERROR if BAR0
///         moved since discovery; STATUS_RETRY when another client changed the
///         index register during the read; STATUS_DEVICE_DATA_ERROR when the
///         data register read back as bus fill or 0; STATUS_IO_DEVICE_ERROR
///         when the previous index value could not be restored; or another
///         NTSTATUS from the underlying PCI/MMIO access
/// @note Consumers must convert the raw value on the host side. Hold the
///       global Access_PCI mutex around calls to coordinate with other
///       PCI-touching clients; the D0 check is a snapshot and does not hold a
///       runtime power reference.
DEFINE_IOCTL_SIZED(ioctl_get_temp_raw, 1, 1) {
    new index = in[0];
    if (index < 0 || index >= g_count)
        return STATUS_INVALID_PARAMETER;

    new bdf = g_bdf[index];
    new bus = (bdf >> 16) & 0xFF;
    new device = (bdf >> 8) & 0xFF;
    new function = bdf & 0xFF;

    // Re-validate config space on every sample: the device may have been
    // disabled, powered down or moved into D3 since load.
    new command = 0;
    new NTSTATUS:status = pci_config_read_dword(
        bus, device, function, PCI_REG_COMMAND, command);
    if (!NT_SUCCESS(status))
        return status;
    if (command == 0xFFFFFFFF)
        return STATUS_DEVICE_NOT_READY;
    if ((command & (PCI_STATUS_CAP_LIST | PCI_COMMAND_MEMORY)) != (PCI_STATUS_CAP_LIST | PCI_COMMAND_MEMORY))
        return STATUS_DEVICE_NOT_READY;

    status = check_power(bus, device, function);
    if (!NT_SUCCESS(status))
        return status;

    // Resource rebalancing can move BAR0 even when the controller is in D0.
    // This is a snapshot. Never follow a new base without rediscovery.
    new addr = 0;
    status = read_bar0(bus, device, function, addr);
    if (!NT_SUCCESS(status))
        return status;
    if (addr != g_bar[index])
        return STATUS_DEVICE_CONFIGURATION_ERROR;

    new VA:window = io_space_map(addr + INDEX_REG_OFFSET, SAMPLE_WINDOW_SIZE);
    if (window == NULL)
        return STATUS_INSUFFICIENT_RESOURCES;

    new raw = 0;
    status = sample(window, raw);
    io_space_unmap(window, SAMPLE_WINDOW_SIZE);

    if (!NT_SUCCESS(status))
        return status;

    out[0] = raw;
    return STATUS_SUCCESS;
}