// SPDX-License-Identifier: LGPL-2.1-or-later
// Lenovo LOQ 15IRH8 (82XV), BIOS LZCN45WW. Read-only EFAN telemetry.

#include <pawnio.inc>
#include <registry.inc>

#define EFAN_BASE 0xFE0B0F00
#define EFAN_READ_SIZE 0xB6

// Offsets from the EFAN field in the machine's active GameZone SSDT.
static const FanOffsets[5] = [ 0x38, 0x74, 0xB0, 0xB4, 0xB5 ];
static VA:efan = NULL;

static bool:bios_value_matches(const name[], const expected[]) {
    new key[] = ''\\Registry\\Machine\\HARDWARE\\DESCRIPTION\\System\\BIOS'';
    new value[32];
    new length;
    if (reg_query_sz(key, name, value, sizeof value, length) != STATUS_SUCCESS)
        return false;

    new i = 0;
    while (expected[i] != 0) {
        if (value[i] != expected[i])
            return false;
        i++;
    }
    return value[i] == 0;
}

NTSTATUS:main() {
    if (get_arch() != ARCH_X64 || get_cpu_vendor() != CpuVendor_Intel)
        return STATUS_NOT_SUPPORTED;
    if (!bios_value_matches(''SystemManufacturer'', ''LENOVO'') ||
        !bios_value_matches(''SystemProductName'', ''82XV'') ||
        !bios_value_matches(''BIOSVersion'', ''LZCN45WW''))
        return STATUS_NOT_SUPPORTED;

    efan = io_space_map(EFAN_BASE, EFAN_READ_SIZE);
    return efan == NULL ? STATUS_INSUFFICIENT_RESOURCES : STATUS_SUCCESS;
}

/// Read the three last-step targets and both fan tachometers.
/// @param in Unused.
/// @param in_size Must be 0.
/// @param out [0..4] = CRP9, GRP9, ERP9, FA1S, FA2S in units of 100 RPM.
/// @param out_size Must be 5.
/// @return NTSTATUS; the output is valid only on success.
DEFINE_IOCTL_SIZED(ioctl_read_fan_targets, 0, 5) {
    if (in_size != 0)
        return STATUS_INVALID_PARAMETER;
    if (efan == NULL)
        return STATUS_DEVICE_NOT_READY;

    new values[sizeof FanOffsets];
    for (new i = 0; i < sizeof FanOffsets; i++) {
        new NTSTATUS:status = virtual_read_byte(efan + FanOffsets[i], values[i]);
        if (!NT_SUCCESS(status))
            return status;
        if (values[i] == 0xFF)
            return STATUS_DEVICE_NOT_READY;
    }

    for (new i = 0; i < sizeof FanOffsets; i++)
        out[i] = values[i];
    return STATUS_SUCCESS;
}

public NTSTATUS:unload() {
    if (efan != NULL) {
        io_space_unmap(efan, EFAN_READ_SIZE);
        efan = NULL;
    }
    return STATUS_SUCCESS;
}
