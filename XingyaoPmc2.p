// SPDX-License-Identifier: LGPL-2.1-or-later
#include <registry.inc>

#define PMC_DATA 0x68
#define PMC_STATUS 0x6C
#define OBF 1
#define IBF 2

bool:is_supported_board(const board[], len) {
    for (new i = 0; i + 4 < len; ++i) {
        if (toupper(board[i]) == 'P' && board[i + 1] == '9'
            && board[i + 2] == '1' && board[i + 3] == '6' && toupper(board[i + 4]) == 'F')
            return true;
    }
    return false;
}

NTSTATUS:main() {
    new board[64], len;
    new NTSTATUS:status = reg_query_sz(
        ''\\Registry\\Machine\\HARDWARE\\DESCRIPTION\\System\\BIOS'',
        ''BaseBoardProduct'', board, sizeof board, len);
    if (status != STATUS_SUCCESS)
        return status;
    return is_supported_board(board, len) ? STATUS_SUCCESS : STATUS_NOT_SUPPORTED;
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

// Unlike charge control, fan access requires an exact, validated firmware identity.
#define PMC_BIOS_KEY ''\\Registry\\Machine\\HARDWARE\\DESCRIPTION\\System\\BIOS''
#define FAN_QUERY 0xD5
#define FAN_RESTORE_AUTO 0x10
#define FAN_MAIN_TARGET 0xD7
#define FAN_SECONDARY_TARGET 0xD8
#define FAN_MAIN_MIN_RPM 1200
#define FAN_SECONDARY_MIN_RPM 1000
#define FAN_START_RPM 2000
#define FAN_MAX_RPM 7500

NTSTATUS:check_fan_identity(const key[], const expected[]) {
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

NTSTATUS:check_fan_platform() {
    new NTSTATUS:status = check_fan_identity(''BaseBoardProduct'', ''XINGYAO SERIES-P916F-PTL'');
    if (status != STATUS_SUCCESS)
        return status;
    status = check_fan_identity(''SystemManufacturer'', ''MECHREVO'');
    if (status != STATUS_SUCCESS)
        return status;
    return check_fan_identity(''BIOSVersion'', ''1.00'');
}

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

// Callers must serialize these operations with charge transactions.
DEFINE_IOCTL_SIZED(ioctl_fan_read_rpm, 0, 2) {
    if (in_size != 0)
        return STATUS_INVALID_PARAMETER;
    new NTSTATUS:status = check_fan_platform();
    if (status != STATUS_SUCCESS)
        return status;
    return fan_read_pair(out[0], out[1]);
}

// Takes two nonzero RPM targets in 100 RPM steps; firmware auto is a separate operation.
DEFINE_IOCTL_SIZED(ioctl_fan_set_rpm, 2, 0) {
    if (out_size != 0 || in[0] < FAN_MAIN_MIN_RPM || in[0] > FAN_MAX_RPM || in[0] % 100 != 0
        || in[1] < FAN_SECONDARY_MIN_RPM || in[1] > FAN_MAX_RPM || in[1] % 100 != 0)
        return STATUS_INVALID_PARAMETER;
    new NTSTATUS:status = check_fan_platform();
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

DEFINE_IOCTL_SIZED(ioctl_fan_restore_auto, 0, 0) {
    if (in_size != 0 || out_size != 0)
        return STATUS_INVALID_PARAMETER;
    new NTSTATUS:status = check_fan_platform();
    if (status != STATUS_SUCCESS)
        return status;
    return send(FAN_QUERY, FAN_RESTORE_AUTO);
}
