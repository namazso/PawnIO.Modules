// SPDX-License-Identifier: LGPL-2.1-or-later
// Lenovo Legion Pro 7 16IAX10H (83F5), Q7CN83WW, EC 1.80 only.
//
// Reference: Lenovo DS574156, Q7CN83WW, SetupUtility and SetupMenuService,
// "Display Settings" / "Power Button Led Brightness Control". Both routines
// use the same transaction. DSDT EC0.LECR, WIBE and WOBF describe the
// handshake. WMAF reports a profile for ID 4 but has no setter for that ID.

#include <pawnio.inc>
#include <registry.inc>

const LED_STATUS = 0x5B4;
const LED_DATA = 0x5B0;
const OBF = 1;
const IBF = 2;
const POLLS = 100;

static bool:g_ready = false;

static bool:bios_is(const path[], const name[], const expected[]) {
    new actual[48], len = 0;
    if (reg_query_sz(path, name, actual, sizeof actual, len) != STATUS_SUCCESS)
        return false;
    if (len != reg_strlen(expected))
        return false;
    for (new i = 0; i < len; i++) {
        if (actual[i] != expected[i])
            return false;
    }
    return true;
}

// Wait for the last byte to be consumed. Before the final write, pending
// output belongs to another transaction. Never drain it to force progress.
static NTSTATUS:wait_phase(bool:reply) {
    for (new i = 0; i < POLLS; i++) {
        new flags = io_in_byte(LED_STATUS);
        if (flags == 0xFF)
            return STATUS_NO_SUCH_DEVICE;
        if (!reply && (flags & OBF))
            return STATUS_DEVICE_PROTOCOL_ERROR;
        if (!(flags & IBF) && (!reply || (flags & OBF)))
            return STATUS_SUCCESS;
        if (i + 1 < POLLS)
            microsleep2(10);
    }
    return STATUS_IO_TIMEOUT;
}

/// Request a power-button LED brightness on the verified 83F5 firmware.
/// @param in [0] Requested percentage. Exactly 0, 30, 60 or 100.
/// @param in_size Must be 1.
/// @param out [0] Opaque EC reply byte on transport success only.
/// @param out_size Must be 1.
/// @return STATUS_SUCCESS means that one reply arrived, not verified light output.
/// @warning The caller must hold the Access_EC mutex for the complete call.
///          This does not exclude the OS ACPI interpreter. Do not poll or retry
///          partial transfers. No other mailbox client may be active.
DEFINE_IOCTL_SIZED(ioctl_set_power_led, 1, 1) {
    if (!g_ready)
        return STATUS_DEVICE_NOT_READY;

    // Check the whole cell. Neither a port nor a raw byte comes from the caller.
    new level;
    switch (in[0]) {
        case 100: level = 0x00;
        case 60:  level = 0x08;
        case 30:  level = 0x07;
        case 0:   level = 0x01;
        default:  return STATUS_INVALID_PARAMETER;
    }

    new flags = io_in_byte(LED_STATUS);
    if (flags == 0xFF)
        return STATUS_NO_SUCH_DEVICE;
    if (flags & (IBF | OBF))
        return STATUS_DEVICE_BUSY;

    // Keep this instance disabled after an incomplete transaction. This is
    // a fault latch, not a system-wide lock. No retries or recovery writes.
    g_ready = false;
    io_out_byte(LED_STATUS, 0xCD);
    new NTSTATUS:status = wait_phase(false);
    if (status != STATUS_SUCCESS)
        return status;

    io_out_byte(LED_DATA, 0x01);
    status = wait_phase(false);
    if (status != STATUS_SUCCESS)
        return status;

    io_out_byte(LED_DATA, level);
    status = wait_phase(true);
    if (status != STATUS_SUCCESS)
        return status;

    out[0] = io_in_byte(LED_DATA);
    g_ready = true;
    return STATUS_SUCCESS;
}

NTSTATUS:main() {
    g_ready = false;
    if (get_arch() != ARCH_X64 || get_cpu_vendor() != CpuVendor_Intel)
        return STATUS_NOT_SUPPORTED;

    new path[] = ''\\Registry\\Machine\\HARDWARE\\DESCRIPTION\\System\\BIOS'';
    if (!bios_is(path, ''SystemManufacturer'', ''LENOVO'') ||
        !bios_is(path, ''SystemProductName'', ''83F5'') ||
        !bios_is(path, ''SystemFamily'', ''Legion Pro 7 16IAX10H'') ||
        !bios_is(path, ''BIOSVersion'', ''Q7CN83WW''))
        return STATUS_NOT_SUPPORTED;

    new v = 0;
    if (reg_query_dword(path, ''ECFirmwareMajorRelease'', v) != STATUS_SUCCESS || v != 1)
        return STATUS_NOT_SUPPORTED;
    if (reg_query_dword(path, ''ECFirmwareMinorRelease'', v) != STATUS_SUCCESS || v != 80)
        return STATUS_NOT_SUPPORTED;

    // PCH LPC/eSPI bridge at 80:1f.0, including the Lenovo subsystem ID.
    if (pci_config_read_dword(0x80, 31, 0, 0, v) != STATUS_SUCCESS || v != 0x7F0C8086)
        return STATUS_NO_SUCH_DEVICE;
    if (pci_config_read_dword(0x80, 31, 0, 0x2C, v) != STATUS_SUCCESS || v != 0x3D6C17AA)
        return STATUS_NO_SUCH_DEVICE;

    // Resolve the stall routine before any command. Loading never touches the EC.
    if (get_proc_address(''KeStallExecutionProcessor'') == VAProc:0)
        return STATUS_NOT_SUPPORTED;
    microsleep2(0);
    g_ready = true;
    return STATUS_SUCCESS;
}
