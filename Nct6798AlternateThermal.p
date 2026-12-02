// SPDX-License-Identifier: LGPL-2.1-or-later
#include <pawnio.inc>

const superio_index = 0x2E;
const superio_data = 0x2F;
const chip_id = 0xD42B;
const monitor_device = 0x0B;
const monitor_base = 0x0290;
const alternate_base = 0x0A00;

read_config(reg) {
    io_out_byte(superio_index, reg);
    return io_in_byte(superio_data);
}

read_config_word(reg) {
    new high = read_config(reg);
    return (high << 8) | read_config(reg + 1);
}

select_device(device) {
    io_out_byte(superio_index, 0x07);
    io_out_byte(superio_data, device);
}

bool:detect_monitor_window() {
    io_out_byte(superio_index, 0x87);
    io_out_byte(superio_index, 0x87);

    new bool:matched = false;
    if (read_config_word(0x20) == chip_id) {
        new previous_device = read_config(0x07);
        select_device(monitor_device);
        if (read_config(0x07) == monitor_device &&
            read_config_word(0x60) == monitor_base &&
            read_config_word(0x64) == alternate_base &&
            read_config_word(0x64) == alternate_base) {
            matched = true;
        }
        select_device(previous_device);
        if (read_config(0x07) != previous_device) {
            matched = false;
        }
    }

    io_out_byte(superio_index, 0xAA);
    return matched;
}

/// Read three temperature bytes from the verified NCT6798D alternate monitor window.
/// @param in_size Must be 0. The caller cannot supply a port, address, or register.
/// @param out [0] CPU (signed byte), [1] motherboard, [2] CPU package (unsigned bytes).
/// @param out_size Must be 3. Values are raw bytes and valid only on success.
/// @return NTSTATUS. No temperature values are returned for an unsupported chip/window.
/// @warning Hold the Access_ISABUS.HTP.Method mutex from before this call until it returns.
DEFINE_IOCTL_SIZED(ioctl_read_board_temperatures, 0, 3) {
    if (in_size != 0) {
        return STATUS_INVALID_PARAMETER;
    }
    if (!detect_monitor_window()) {
        return STATUS_NO_SUCH_DEVICE;
    }

    new cpu = io_in_byte(alternate_base + 0x71);
    new board = io_in_byte(alternate_base + 0x10);
    new package = io_in_byte(alternate_base + 0x52);
    if ((cpu == 0xFF && board == 0xFF && package == 0xFF) ||
        (cpu == 0 && board == 0 && package == 0)) {
        return STATUS_DEVICE_DATA_ERROR;
    }

    out[0] = cpu;
    out[1] = board;
    out[2] = package;
    return STATUS_SUCCESS;
}

NTSTATUS:main() {
    if (get_arch() != ARCH_X64) {
        return STATUS_NOT_SUPPORTED;
    }
    return STATUS_SUCCESS;
}
