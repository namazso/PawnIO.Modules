// SPDX-License-Identifier: LGPL-2.1-only
// Temperature-only interface for the AMD 1022:43FC PROM21 xHCI endpoint.
// Reference (register descriptions and empirical Celsius conversion):
// https://github.com/torvalds/linux/blob/master/Documentation/hwmon/prom21-xhci.rst
//
// Only the PCI bus is supplied by the client. No arbitrary address, data,
// selector, or PCI write operation is exposed. Mapping lifetime is one sample.

#include <pawnio.inc>

#define PROM_DIDVID        0x43FC1022
#define PROM_CLASS         0x0C0330
#define PROM_INDEX         0x3000
#define PROM_WINDOW        12
#define PROM_TEMP          0x0001E520
#define PROM_ABI           0x50323101

// Walk the conventional PCI capability list, reject broken chains, and
// require a power-management capability reporting D0. Never force a resume.
NTSTATUS:check_power(bus) {
    new link, cap, pmcsr;
    new NTSTATUS:s = pci_config_read_byte(bus, 0, 0, 0x34, link);
    if (!NT_SUCCESS(s))
        return s;
    for (new count = 0; count < 48; ++count) {
        if (link < 0x40 || link > 0xFC || (link & 3) != 0)
            return STATUS_DEVICE_NOT_READY;
        s = pci_config_read_word(bus, 0, 0, link, cap);
        if (!NT_SUCCESS(s))
            return s;
        if ((cap & 0xFF) == 1) {
            if (link > 0xF8)
                return STATUS_DEVICE_NOT_READY;
            s = pci_config_read_word(bus, 0, 0, link + 4, pmcsr);
            if (!NT_SUCCESS(s))
                return s;
            if ((pmcsr & 3) != 0)
                return STATUS_DEVICE_NOT_READY;
            return STATUS_SUCCESS;
        }
        link = (cap >>> 8) & 0xFF;
    }
    return STATUS_DEVICE_NOT_READY;
}

NTSTATUS:get_window(bus, &base) {
    new id, rev, header, cmd, lo, hi = 0;
    new NTSTATUS:s = pci_config_read_dword(bus, 0, 0, 0, id);
    if (!NT_SUCCESS(s))
        return s;
    if (id != PROM_DIDVID)
        return STATUS_NO_SUCH_DEVICE;
    s = pci_config_read_dword(bus, 0, 0, 0x08, rev);
    if (!NT_SUCCESS(s))
        return s;
    if ((rev >>> 8) != PROM_CLASS)
        return STATUS_NOT_SUPPORTED;
    s = pci_config_read_byte(bus, 0, 0, 0x0E, header);
    if (!NT_SUCCESS(s))
        return s;
    if ((header & 0x7F) != 0)
        return STATUS_NOT_SUPPORTED;
    s = pci_config_read_dword(bus, 0, 0, 0x04, cmd);
    if (!NT_SUCCESS(s))
        return s;
    if (cmd == 0xFFFFFFFF || (cmd & 0x00100002) != 0x00100002)
        return STATUS_DEVICE_NOT_READY;
    s = pci_config_read_dword(bus, 0, 0, 0x10, lo);
    if (!NT_SUCCESS(s))
        return s;
    // BAR0 must be a non-prefetchable memory BAR, 32 or 64 bit.
    if ((lo & 0xF) == 4) {
        s = pci_config_read_dword(bus, 0, 0, 0x14, hi);
        if (!NT_SUCCESS(s))
            return s;
        if (hi > 0xFFFFF)
            return STATUS_NOT_SUPPORTED;
    } else if ((lo & 0xF) != 0) {
        return STATUS_NOT_SUPPORTED;
    }
    base = (hi << 32) | (lo & 0xFFFFFFF0);
    // Any BAR fitting the two registers must span at least 16 KiB.
    if (base < 0x100000 || (base & 0x3FFF) != 0 || base == 0xFFFFC000)
        return STATUS_INVALID_DEVICE_STATE;
    return check_power(bus);
}

// After selecting the temperature, attempt restoration even on a failed
// data read. Do not overwrite a different index if another client raced us.
NTSTATUS:sample(VA:window, &raw) {
    new saved, observed, data;
    new NTSTATUS:s = virtual_read_dword(window, saved);
    if (!NT_SUCCESS(s))
        return s;
    if (saved == 0xFFFFFFFF)
        return STATUS_DEVICE_NOT_READY;
    if (saved != PROM_TEMP) {
        s = virtual_write_dword(window, PROM_TEMP);
        if (!NT_SUCCESS(s))
            return s;
    }
    s = virtual_read_dword(window + 8, data);
    new NTSTATUS:check = virtual_read_dword(window, observed);
    if (NT_SUCCESS(check) && observed != PROM_TEMP)
        return STATUS_RETRY;
    if (saved != PROM_TEMP) {
        new NTSTATUS:restore = virtual_write_dword(window, saved);
        if (!NT_SUCCESS(restore))
            return STATUS_IO_DEVICE_ERROR;
        restore = virtual_read_dword(window, observed);
        if (!NT_SUCCESS(restore) || observed != saved)
            return STATUS_IO_DEVICE_ERROR;
    }
    if (!NT_SUCCESS(check))
        return check;
    if (!NT_SUCCESS(s))
        return s;
    raw = data & 0xFF;
    if (raw == 0 || data == 0xFFFFFFFF)
        return STATUS_DEVICE_DATA_ERROR;
    return STATUS_SUCCESS;
}

/// Sample one AMD PROM21 xHCI temperature at PCI bus:00.0.
/// @param in [0] = bus number from the active PnP node, range 1..255
/// @param in_size Must be 1
/// @param out [0] raw temperature byte, [1] bus, [2] DID/VID, [3] ABI tag
/// @param out_size Must be 4
/// @return An NTSTATUS. Only STATUS_SUCCESS carries a sample.
/// @note Hold the global Access_PCI mutex. Temperature in degrees Celsius
///       equals (raw * 9066 - 786240) / 10000. Do not poll sleeping devices.
DEFINE_IOCTL_SIZED(ioctl_prom21_temp, 1, 4) {
    new bus = in[0];
    if (bus < 1 || bus > 255)
        return STATUS_INVALID_PARAMETER;
    new base, raw;
    new NTSTATUS:s = get_window(bus, base);
    if (!NT_SUCCESS(s))
        return s;
    new VA:window = io_space_map(base + PROM_INDEX, PROM_WINDOW);
    if (window == NULL)
        return STATUS_INSUFFICIENT_RESOURCES;
    s = sample(window, raw);
    io_space_unmap(window, PROM_WINDOW);
    if (!NT_SUCCESS(s))
        return s;
    out[0] = raw;
    out[1] = bus;
    out[2] = PROM_DIDVID;
    out[3] = PROM_ABI;
    return STATUS_SUCCESS;
}

NTSTATUS:main() {
    if (get_arch() != ARCH_X64 || get_cpu_vendor() != CpuVendor_AMD)
        return STATUS_NOT_SUPPORTED;
    return STATUS_SUCCESS;
}

public NTSTATUS:unload() {
    return STATUS_SUCCESS;
}
