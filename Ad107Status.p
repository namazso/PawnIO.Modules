// SPDX-License-Identifier: LGPL-2.1-or-later
// AD107 review candidate. Target-specific read-only diagnostic. No arbitrary
// bus, address, length, physical address or write parameter is accepted.
// Both offsets are hypotheses from adjacent Ada parts pending vendor review.
// No signature or authorization to run on hardware is implied by compilation.
#include <pawnio.inc>

#define AD107_DIDVID 0x28E010DE
#define ASUS_BOARD 0x18ED1043

// Validate the PM capability while avoiding loops and invalid links.
// PCI 01:00.0 on the specific FX507VV. No power transition is requested.
NTSTATUS:check_awake() {
    new flags;
    new NTSTATUS:status = pci_config_read_word(1, 0, 0, 0x06, flags);
    if (!NT_SUCCESS(status))
        return status;
    if (flags == 0xFFFF || !(flags & 0x10))
        return STATUS_DEVICE_NOT_READY;

    new link;
    status = pci_config_read_byte(1, 0, 0, 0x34, link);
    if (!NT_SUCCESS(status))
        return status;
    for (new n = 0; n < 48; n++) {
        if (link < 0x40 || link > 0xFC || (link & 3))
            return STATUS_DEVICE_NOT_READY;
        new cap;
        status = pci_config_read_word(1, 0, 0, link, cap);
        if (!NT_SUCCESS(status))
            return status;
        if ((cap & 0xFF) == 1) {
            if (link > 0xF8)
                return STATUS_DEVICE_NOT_READY;
            new pm;
            status = pci_config_read_word(1, 0, 0, link + 4, pm);
            if (!NT_SUCCESS(status))
                return status;
            if (pm & 3)
                return STATUS_DEVICE_NOT_READY;
            return STATUS_SUCCESS;
        }
        link = (cap >>> 8) & 0xFF;
    }
    return STATUS_DEVICE_NOT_READY;
}

NTSTATUS:target_window(&base) {
    base = 0;
    new value;
    new NTSTATUS:status = pci_config_read_dword(1, 0, 0, 0, value);
    if (!NT_SUCCESS(status))
        return status;
    if (value != AD107_DIDVID)
        return STATUS_NOT_SUPPORTED;
    status = pci_config_read_dword(1, 0, 0, 0x2C, value);
    if (!NT_SUCCESS(status))
        return status;
    if (value != ASUS_BOARD)
        return STATUS_NOT_SUPPORTED;
    status = pci_config_read_dword(1, 0, 0, 8, value);
    if (!NT_SUCCESS(status))
        return status;
    if (value != 0x030000A1 && value != 0x030200A1)
        return STATUS_NOT_SUPPORTED;
    status = pci_config_read_byte(1, 0, 0, 0x0E, value);
    if (!NT_SUCCESS(status))
        return status;
    if (value & 0x7F)
        return STATUS_NOT_SUPPORTED;
    status = check_awake();
    if (!NT_SUCCESS(status))
        return status;
    status = pci_config_read_word(1, 0, 0, 4, value);
    if (!NT_SUCCESS(status))
        return status;
    if (value == 0xFFFF || !(value & 2))
        return STATUS_DEVICE_NOT_READY;

    // The target's non-prefetchable 16 MiB BAR0 must be a 32-bit window.
    // Reject other layouts instead of guessing. Never size a BAR by writing.
    status = pci_config_read_dword(1, 0, 0, 0x10, value);
    if (!NT_SUCCESS(status))
        return status;
    if (value < 0x01000000 || value > 0xFE000000 || (value & 0xFFFFFF))
        return STATUS_DEVICE_NOT_READY;
    base = value;
    return STATUS_SUCCESS;
}

/// Read one raw word from the candidate PMU status pair on the supported board.
/// @param in [0] logical field only, 0 = SAFETY_CTRL, 1 = DCLS_SECURITY.
/// @param in_size Exactly one cell.
/// @param out [0] raw unsigned 32-bit word only on success. No interpretation.
/// @param out_size Exactly one cell.
/// @return NTSTATUS. Any failure invalidates the output.
DEFINE_IOCTL_SIZED(ioctl_ad107_status, 1, 1) {
    out[0] = 0;
    new field = in[0];
    if (field != 0 && field != 1)
        return STATUS_INVALID_PARAMETER;
    new base;
    new NTSTATUS:status = target_window(base);
    if (!NT_SUCCESS(status))
        return status;
    new VA:view = io_space_map(base + (field == 0 ? 0x10A2F4 : 0x10A3B8), 4);
    if (view == NULL)
        return STATUS_INSUFFICIENT_RESOURCES;
    new confirm;
    status = target_window(confirm);
    new raw = 0;
    if (NT_SUCCESS(status)) {
        if (confirm == base)
            status = virtual_read_dword(view, raw);
        else
            status = STATUS_DEVICE_NOT_READY;
    }
    io_space_unmap(view, 4);
    if (!NT_SUCCESS(status))
        return status;
    if (raw < 0 || raw > 0xFFFFFFFF || raw == 0xFFFFFFFF || (raw >>> 16) == 0xBADF)
        return STATUS_DEVICE_NOT_READY;
    out[0] = raw;
    return STATUS_SUCCESS;
}

NTSTATUS:main() {
    if (get_arch() != ARCH_X64)
        return STATUS_NOT_SUPPORTED;
    return STATUS_SUCCESS;
}
public NTSTATUS:unload() {
    return STATUS_SUCCESS;
}
