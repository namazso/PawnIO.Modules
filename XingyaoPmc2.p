// SPDX-License-Identifier: LGPL-2.1-or-later
#include <registry.inc>

// Serialize charge and fan transactions across clients with Global\Access_ISABUS.HTP.Method.

#define PMC_DATA 0x68
#define PMC_STATUS 0x6C
#define OBF 1
#define IBF 2

#define PMC_BIOS_KEY ''\\Registry\\Machine\\HARDWARE\\DESCRIPTION\\System\\BIOS''

NTSTATUS:check_platform_identity(const key[], const expected[]) {
    new value[64], len;
    new NTSTATUS:status = reg_query_sz(PMC_BIOS_KEY, key, value, sizeof value, len);
    if (status != STATUS_SUCCESS)
        return status;
    for (new i = 0; i < len; ++i) {
        if (expected[i] == 0 || toupper(value[i]) != expected[i])
            return STATUS_NOT_SUPPORTED;
    }
    return expected[len] == 0 ? STATUS_SUCCESS : STATUS_NOT_SUPPORTED;
}

NTSTATUS:check_platform() {
    new NTSTATUS:status = check_platform_identity(''BaseBoardProduct'', ''XINGYAO SERIES-P916F-PTL'');
    if (status != STATUS_SUCCESS)
        return status;
    status = check_platform_identity(''SystemManufacturer'', ''MECHREVO'');
    if (status != STATUS_SUCCESS)
        return status;
    return check_platform_identity(''BIOSVersion'', ''1.00'');
}

NTSTATUS:main() {
    return check_platform();
}

NTSTATUS:wait_status(mask, expected) {
    for (new i = 0; i < 250; ++i) {
        new status = io_in_byte(PMC_STATUS);
        if (status == 0xFF)
            return STATUS_DEVICE_NOT_READY;
        if ((status & mask) == expected)
            return STATUS_SUCCESS;
        microsleep(1000);
    }
    return STATUS_IO_TIMEOUT;
}

NTSTATUS:send(command, value) {
    // Do not consume pending data belonging to another transaction.
    new NTSTATUS:status = wait_status(IBF, 0);
    if (status != STATUS_SUCCESS)
        return status;
    if (io_in_byte(PMC_STATUS) & OBF)
        return STATUS_DEVICE_BUSY;
    io_out_byte(PMC_STATUS, command);
    status = wait_status(IBF, 0);
    if (status != STATUS_SUCCESS)
        return status;
    io_out_byte(PMC_DATA, value);
    return wait_status(IBF, 0);
}

/// Read one battery charge limit field.
/// @param in [0] = 0x12 for enable state, 0x13 for lower threshold, or 0x14 for upper threshold
/// @param in_size Must be 1
/// @param out [0] = Enable state (0 or 1) or threshold in percent
/// @param out_size Must be 1
DEFINE_IOCTL_SIZED(ioctl_charge_get, 1, 1) {
    if (in[0] < 0x12 || in[0] > 0x14)
        return STATUS_INVALID_PARAMETER;
    new NTSTATUS:status = send(0xF1, in[0]);
    if (status != STATUS_SUCCESS)
        return status;
    status = wait_status(OBF, OBF);
    if (status != STATUS_SUCCESS)
        return status;
    out[0] = io_in_byte(PMC_DATA);
    return STATUS_SUCCESS;
}

/// Set the charge limit state or one threshold.
/// @param in [0] = 0xF1 for state, 0xF2 for lower threshold, or 0xF3 for upper threshold.
///           [1] = 0x10 to disable, 0x11 to enable, or a threshold from 0 to 100 percent.
/// @param in_size Must be 2
/// @param out Unused
/// @param out_size Must be 0
DEFINE_IOCTL_SIZED(ioctl_charge_set, 2, 0) {
    if (out_size != 0)
        return STATUS_INVALID_PARAMETER;
    if (in[0] == 0xF1 && (in[1] == 0x10 || in[1] == 0x11))
        return send(in[0], in[1]);
    if ((in[0] == 0xF2 || in[0] == 0xF3) && in[1] >= 0 && in[1] <= 100) {
        new NTSTATUS:status = send(in[0], in[1]);
        if (status != STATUS_SUCCESS)
            return status;
        status = wait_status(OBF, OBF);
        if (status != STATUS_SUCCESS)
            return status;
        if (io_in_byte(PMC_DATA) != in[1])
            return STATUS_DEVICE_DATA_ERROR;
        return STATUS_SUCCESS;
    }
    return STATUS_INVALID_PARAMETER;
}

#define FAN_QUERY 0xD5
#define FAN_RESTORE_AUTO 0x10
#define FAN_MAIN_TARGET 0xD7
#define FAN_SECONDARY_TARGET 0xD8
#define FAN_MAIN_MIN_RPM 1200
#define FAN_SECONDARY_MIN_RPM 1000
#define FAN_START_RPM 2000
#define FAN_MAX_RPM 7500

NTSTATUS:fan_query(command, parameter, &value) {
    new NTSTATUS:status = send(command, parameter);
    if (status != STATUS_SUCCESS)
        return status;
    status = wait_status(OBF, OBF);
    if (status == STATUS_SUCCESS)
        value = io_in_byte(PMC_DATA);
    return status;
}

NTSTATUS:fan_read_rpm(high_selector, low_selector, &rpm) {
    for (new i = 0; i < 3; ++i) {
        new high, low, high_again;
        new NTSTATUS:status = fan_query(FAN_QUERY, high_selector, high);
        if (status != STATUS_SUCCESS)
            return status;
        status = fan_query(FAN_QUERY, low_selector, low);
        if (status != STATUS_SUCCESS)
            return status;
        status = fan_query(FAN_QUERY, high_selector, high_again);
        if (status != STATUS_SUCCESS)
            return status;
        if (high == high_again) {
            rpm = (high << 8) | low;
            return rpm <= 16000 ? STATUS_SUCCESS : STATUS_DEVICE_DATA_ERROR;
        }
    }
    return STATUS_DEVICE_DATA_ERROR;
}

NTSTATUS:fan_read_pair(&main_rpm, &secondary_rpm) {
    new NTSTATUS:status = fan_read_rpm(0x19, 0x18, main_rpm);
    if (status != STATUS_SUCCESS)
        return status;
    return fan_read_rpm(0x17, 0x16, secondary_rpm);
}

/// Read coherent tachometer samples for both fans.
/// @param in Unused
/// @param in_size Must be 0
/// @param out [0] = Main fan RPM, [1] = Secondary fan RPM
/// @param out_size Must be 2
DEFINE_IOCTL_SIZED(ioctl_fan_read_rpm, 0, 2) {
    if (in_size != 0)
        return STATUS_INVALID_PARAMETER;
    new NTSTATUS:status = check_platform();
    if (status != STATUS_SUCCESS)
        return status;
    return fan_read_pair(out[0], out[1]);
}

/// Set independent fan RPM targets in 100 RPM steps.
/// A fan below its minimum running speed requires a target of at least 2000 RPM.
/// A failure can follow a partial write. Use ioctl_fan_restore_auto for cleanup.
/// @param in [0] = Main fan RPM (1200-7500), [1] = Secondary fan RPM (1000-7500)
/// @param in_size Must be 2
/// @param out Unused
/// @param out_size Must be 0
DEFINE_IOCTL_SIZED(ioctl_fan_set_rpm, 2, 0) {
    if (out_size != 0 || in[0] < FAN_MAIN_MIN_RPM || in[0] > FAN_MAX_RPM || in[0] % 100 != 0
        || in[1] < FAN_SECONDARY_MIN_RPM || in[1] > FAN_MAX_RPM || in[1] % 100 != 0)
        return STATUS_INVALID_PARAMETER;
    new NTSTATUS:status = check_platform();
    if (status != STATUS_SUCCESS)
        return status;
    new mode;
    status = fan_query(0xE7, 0x11, mode);
    if (status != STATUS_SUCCESS)
        return status;
    if (mode < 1 || mode > 3)
        return STATUS_NOT_SUPPORTED;
    new main_rpm, secondary_rpm;
    status = fan_read_pair(main_rpm, secondary_rpm);
    if (status != STATUS_SUCCESS)
        return status;
    if ((main_rpm < FAN_MAIN_MIN_RPM && in[0] < FAN_START_RPM)
        || (secondary_rpm < FAN_SECONDARY_MIN_RPM && in[1] < FAN_START_RPM))
        return STATUS_DEVICE_NOT_READY;
    status = send(FAN_MAIN_TARGET, in[0] / 100);
    if (status != STATUS_SUCCESS)
        return status;
    // Do not retry on failure; the first fan may already be in manual mode.
    return send(FAN_SECONDARY_TARGET, in[1] / 100);
}

/// Return both fans to firmware automatic control.
/// @param in Unused
/// @param in_size Must be 0
/// @param out Unused
/// @param out_size Must be 0
DEFINE_IOCTL_SIZED(ioctl_fan_restore_auto, 0, 0) {
    if (in_size != 0 || out_size != 0)
        return STATUS_INVALID_PARAMETER;
    new NTSTATUS:status = check_platform();
    if (status != STATUS_SUCCESS)
        return status;
    return send(FAN_QUERY, FAN_RESTORE_AUTO);
}
