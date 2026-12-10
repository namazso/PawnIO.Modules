//  PawnIO Modules - Modules for various hardware to be used with PawnIO.
//  Copyright (C) 2026  Antoine Trapet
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
#include <registry.inc>

// Thermal mode, fan speeds and temperatures for the Minisforum V3 tablet
// (board HPPAC, AMD Ryzen 7 8840U).
//
// Besides the standard ACPI EC interface on 0x62/0x66, the V3 EC answers a
// vendor command channel on 0x6C (command/status) and 0x68 (data). No ACPI
// table declares it; it is used by the BIOS Setup/OemDxe modules and by the
// vendor's Windows app (Minisforum Space, through WinRing0). The handshake is
// the usual one: wait IBF clear, write command, wait IBF clear, write
// argument, and for queries wait OBF set and read the data port.
//
// Rather than exposing raw port access, this module only implements the
// fixed set of commands the vendor firmware and software already send:
//
//   0xDE 0x01/0x02/0x03  set thermal mode (quiet / balanced / performance)
//   0xDE 0x04            query thermal mode -> 0xB0 / 0xB1 / 0xB2
//   0xD5 0x18/0x19       CPU fan RPM, low / high byte
//   0xD5 0x16/0x17       system fan RPM, low / high byte
//   0xDD 0x20            CPU temperature, degrees C
//   0xDD 0x21            system temperature, degrees C
//
// The thermal mode is the same setting as the BIOS Setup "FAN Mode" option and
// also selects the sustained power limit (STAPM) applied by the firmware.
//
// References: disassembly of minisforum.dll (Minisforum Space 1.0.4,
// getThermalMode/setThermalMode/getFanSpeed), and the firmware analysis in
// https://github.com/mudkipme/awesome-minisforum-v3/pull/53 (BIOS 1.05/1.06,
// EC 8.8), which lists the same commands from the BIOS Setup module.

#define EC_CMD_PORT     0x6C
#define EC_DATA_PORT    0x68
#define EC_STS_OBF      0x01
#define EC_STS_IBF      0x02

#define EC_POLL_US      50
#define EC_POLL_TRIES   1000    // 50 ms
#define EC_PACE_US      3000    // the BIOS spaces commands ~3 ms apart

#define EC_CMD_FAN      0xD5
#define EC_CMD_TEMP     0xDD
#define EC_CMD_MODE     0xDE

#define FAN_CPU_LO      0x18
#define FAN_CPU_HI      0x19
#define FAN_SYS_LO      0x16
#define FAN_SYS_HI      0x17
#define TEMP_CPU        0x20
#define TEMP_SYS        0x21
#define MODE_QUERY      0x04
#define MODE_REPLY_BASE 0xB0

#define MODE_QUIET       1
#define MODE_BALANCED    2
#define MODE_PERFORMANCE 3

/// Compare two NUL-terminated codepoint strings
///
/// @param str1 Unpacked string (one codepoint per cell)
/// @param str2 Unpacked string (one codepoint per cell)
/// @return 0 if equal, nonzero otherwise
stock str_eq(const str1[], const str2[]) {
    new i = 0;
    while (str1[i] != 0) {
        new c = str2[i];
        if (c == 0)
            return 1;
        if (str1[i] != c)
            return 1;
        i++;
    }
    return str2[i] != 0 ? 1 : 0;
}

/// Check that a BIOS registry value equals the expected string
///
/// @param name Value name under HARDWARE\DESCRIPTION\System\BIOS
/// @param expected Unpacked expected string
/// @return true if the value exists and matches
stock bool:bios_value_is(const name[], const expected[]) {
    new bios_path[] = ''\\Registry\\Machine\\HARDWARE\\DESCRIPTION\\System\\BIOS'';
    new value[96];
    new len = 0;
    if (reg_query_sz(bios_path, name, value, sizeof value, len) != STATUS_SUCCESS)
        return false;
    return str_eq(value, expected) == 0;
}

stock NTSTATUS:ec_wait_ibf_clear() {
    for (new i = 0; i < EC_POLL_TRIES; i++) {
        if ((io_in_byte(EC_CMD_PORT) & EC_STS_IBF) == 0)
            return STATUS_SUCCESS;
        microsleep2(EC_POLL_US);
    }
    return STATUS_IO_TIMEOUT;
}

stock NTSTATUS:ec_wait_obf_set() {
    for (new i = 0; i < EC_POLL_TRIES; i++) {
        if ((io_in_byte(EC_CMD_PORT) & EC_STS_OBF) != 0)
            return STATUS_SUCCESS;
        microsleep2(EC_POLL_US);
    }
    return STATUS_IO_TIMEOUT;
}

/// Send a command and its argument, without reading a reply.
stock NTSTATUS:ec_send(cmd, arg) {
    new NTSTATUS:status = ec_wait_ibf_clear();
    if (!NT_SUCCESS(status))
        return status;
    io_out_byte(EC_CMD_PORT, cmd);

    status = ec_wait_ibf_clear();
    if (!NT_SUCCESS(status))
        return status;
    io_out_byte(EC_DATA_PORT, arg);

    microsleep(EC_PACE_US);
    return STATUS_SUCCESS;
}

/// Send a command and its argument, then read the one-byte reply.
stock NTSTATUS:ec_query(cmd, arg, &value) {
    // Drop a stale byte left in the output buffer, so it is not taken as our reply
    if ((io_in_byte(EC_CMD_PORT) & EC_STS_OBF) != 0)
        io_in_byte(EC_DATA_PORT);

    new NTSTATUS:status = ec_wait_ibf_clear();
    if (!NT_SUCCESS(status))
        return status;
    io_out_byte(EC_CMD_PORT, cmd);

    status = ec_wait_ibf_clear();
    if (!NT_SUCCESS(status))
        return status;
    io_out_byte(EC_DATA_PORT, arg);

    status = ec_wait_obf_set();
    if (!NT_SUCCESS(status))
        return status;
    value = io_in_byte(EC_DATA_PORT);

    microsleep(EC_PACE_US);
    return STATUS_SUCCESS;
}

/// Read a 16-bit fan value: high, low, then high again. If the high byte moved
/// by one, resolve the torn read from the low byte; otherwise retry.
stock NTSTATUS:ec_read_fan(lo_index, hi_index, &rpm) {
    for (new attempt = 0; attempt < 3; attempt++) {
        new hi1 = 0, lo = 0, hi2 = 0;
        new NTSTATUS:status = ec_query(EC_CMD_FAN, hi_index, hi1);
        if (!NT_SUCCESS(status))
            return status;
        status = ec_query(EC_CMD_FAN, lo_index, lo);
        if (!NT_SUCCESS(status))
            return status;
        status = ec_query(EC_CMD_FAN, hi_index, hi2);
        if (!NT_SUCCESS(status))
            return status;
        if (hi1 == hi2) {
            rpm = (hi1 << 8) | lo;
            return STATUS_SUCCESS;
        }
        // The value crossed a 256 boundary during the read (the RPM jitters by
        // a few hundred around its mean). lo was read in between: a high lo
        // belongs below the boundary, a low lo above it.
        if (hi1 - hi2 == 1 || hi2 - hi1 == 1) {
            new hi = hi1 > hi2 ? hi1 : hi2;
            if (lo >= 0x80)
                hi--;
            rpm = (hi << 8) | lo;
            return STATUS_SUCCESS;
        }
    }
    return STATUS_DEVICE_BUSY;
}

stock NTSTATUS:ec_get_mode(&mode) {
    new reply = 0;
    new NTSTATUS:status = ec_query(EC_CMD_MODE, MODE_QUERY, reply);
    if (!NT_SUCCESS(status))
        return status;
    // 0xB0 / 0xB1 / 0xB2 = quiet / balanced / performance
    if (reply < MODE_REPLY_BASE || reply > MODE_REPLY_BASE + 2)
        return STATUS_INVALID_DEVICE_STATE;
    mode = reply - MODE_REPLY_BASE + 1;
    return STATUS_SUCCESS;
}

/// Get the current thermal mode.
///
/// @param in Unused
/// @param in_size Must be 0
/// @param out [0] = Mode: 1 = quiet, 2 = balanced, 3 = performance
/// @param out_size Must be 1
/// @return An NTSTATUS
/// @warning You should acquire the "\BaseNamedObjects\Access_EC" mutant before calling this
DEFINE_IOCTL_SIZED(ioctl_get_thermal_mode, 0, 1) {
    new mode = 0;
    new NTSTATUS:status = ec_get_mode(mode);
    if (!NT_SUCCESS(status))
        return status;
    out[0] = mode;
    return STATUS_SUCCESS;
}

/// Set the thermal mode. This is the same setting as the BIOS Setup "FAN Mode"
/// option; it persists across reboots.
///
/// @param in [0] = Mode: 1 = quiet, 2 = balanced, 3 = performance
/// @param in_size Must be 1
/// @param out Unused
/// @param out_size Unused
/// @return An NTSTATUS
/// @note Read the mode back with ioctl_get_thermal_mode to confirm the EC applied it.
/// @warning You should acquire the "\BaseNamedObjects\Access_EC" mutant before calling this
DEFINE_IOCTL_SIZED(ioctl_set_thermal_mode, 1, 0) {
    new mode = in[0];
    if (mode < MODE_QUIET || mode > MODE_PERFORMANCE)
        return STATUS_INVALID_PARAMETER;
    return ec_send(EC_CMD_MODE, mode);
}

/// Read both fan speeds.
///
/// @param in Unused
/// @param in_size Must be 0
/// @param out [0] = CPU fan RPM, [1] = system fan RPM
/// @param out_size Must be 2
/// @return An NTSTATUS
/// @note 0 means the fan is stopped. The BIOS treats 0xFFFF as "not available".
/// @warning You should acquire the "\BaseNamedObjects\Access_EC" mutant before calling this
DEFINE_IOCTL_SIZED(ioctl_read_fans, 0, 2) {
    new cpu = 0, sys = 0;
    new NTSTATUS:status = ec_read_fan(FAN_CPU_LO, FAN_CPU_HI, cpu);
    if (!NT_SUCCESS(status))
        return status;
    status = ec_read_fan(FAN_SYS_LO, FAN_SYS_HI, sys);
    if (!NT_SUCCESS(status))
        return status;
    out[0] = cpu;
    out[1] = sys;
    return STATUS_SUCCESS;
}

/// Read the EC temperature sensors.
///
/// @param in Unused
/// @param in_size Must be 0
/// @param out [0] = CPU temperature in degrees C, [1] = system temperature in degrees C
/// @param out_size Must be 2
/// @return An NTSTATUS
/// @warning You should acquire the "\BaseNamedObjects\Access_EC" mutant before calling this
DEFINE_IOCTL_SIZED(ioctl_read_temps, 0, 2) {
    new cpu = 0, sys = 0;
    new NTSTATUS:status = ec_query(EC_CMD_TEMP, TEMP_CPU, cpu);
    if (!NT_SUCCESS(status))
        return status;
    status = ec_query(EC_CMD_TEMP, TEMP_SYS, sys);
    if (!NT_SUCCESS(status))
        return status;
    out[0] = cpu;
    out[1] = sys;
    return STATUS_SUCCESS;
}

NTSTATUS:main() {
    if (get_arch() != ARCH_X64)
        return STATUS_NOT_SUPPORTED;
    if (get_cpu_vendor() != CpuVendor_AMD)
        return STATUS_NOT_SUPPORTED;

    // On other machines these ports may belong to something else (they sit
    // next to the i8042 keyboard controller window), so require an exact
    // DMI match before touching them.
    if (!bios_value_is(''SystemManufacturer'', ''Micro Computer (HK) Tech Limited''))
        return STATUS_NOT_SUPPORTED;
    if (!bios_value_is(''SystemProductName'', ''V3''))
        return STATUS_NOT_SUPPORTED;
    if (!bios_value_is(''BaseBoardProduct'', ''HPPAC''))
        return STATUS_NOT_SUPPORTED;

    // An unimplemented port reads as 0xFF, which is never a valid EC status.
    if (io_in_byte(EC_CMD_PORT) == 0xFF)
        return STATUS_NO_SUCH_DEVICE;

    // Health check: the read-only mode query must return a known reply.
    new mode = 0;
    new NTSTATUS:status = STATUS_NO_SUCH_DEVICE;
    for (new attempt = 0; attempt < 3 && !NT_SUCCESS(status); attempt++)
        status = ec_get_mode(mode);
    if (!NT_SUCCESS(status))
        return STATUS_NO_SUCH_DEVICE;

    return STATUS_SUCCESS;
}
