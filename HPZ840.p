// SPDX-License-Identifier: LGPL-2.1-or-later
// Hardware reference: swarced/hp-z840-fan-control and kiwimato/hpz-ecfan (MIT).
// Clients must hold the Access_ISABUS.HTP.Method system mutex for every IOCTL.
#include <pawnio.inc>

const BASE = 0x800;
const PAGE = 0x8FF;
const CONTROL = BASE + 0x04;
const MB_DEVICE = BASE + 0xE5;
const MB_RX = BASE + 0xE6;
const MB_TX = BASE + 0xE7;
const MB_DATA = BASE + 0xE8;
const MB_REGISTER = BASE + 0xE9;
const MB_GO = BASE + 0xF0;

static const MAIN_TACH[] = [0x72, 0x70, 0x64, 0x66, 0x68, 0x6A];
static const CASE_TACH[] = [0x28, 0x2A, 0x2C, 0x2E];
static const TEMP[] = [0x50, 0x51, 0x54];

NTSTATUS:main() {
    if (get_arch() != ARCH_X64 || get_cpu_vendor() != CpuVendor_Intel)
        return STATUS_NOT_SUPPORTED;

    new value = 0;
    new NTSTATUS:result = pci_config_read_dword(0, 0x1F, 0, 0, value);
    if (!NT_SUCCESS(result) || value != 0x8D448086)
        return STATUS_NO_SUCH_DEVICE;

    result = pci_config_read_dword(0, 0x1F, 0, 0x2C, value);
    if (!NT_SUCCESS(result) || value != 0x2129103C)
        return STATUS_NO_SUCH_DEVICE;

    return STATUS_SUCCESS;
}

ec_byte(page, offset) {
    new previous = io_in_byte(PAGE) & 0x0F;
    io_out_byte(PAGE, page);
    new value = io_in_byte(BASE + offset);
    if (value == 0xFF)
        value = io_in_byte(BASE + offset);
    io_out_byte(PAGE, previous);
    return value;
}

main_rpm(channel) {
    new offset = MAIN_TACH[channel];
    new rpm = ec_byte(0, offset) | (ec_byte(0, offset + 1) << 8);
    return rpm <= 12000 ? rpm : 0;
}

main_pwm(channel, value) {
    new previous = io_in_byte(PAGE) & 0x0F;
    io_out_byte(PAGE, 0);
    new control = io_in_byte(CONTROL);
    if (control != 0xFF) {
        io_out_byte(CONTROL, control & 0xFE);
        io_out_byte(PAGE, 1);
        io_out_byte(BASE + 0x98 + channel, value);
        io_out_byte(PAGE, 0);
        io_out_byte(CONTROL, control | 1);
    }
    io_out_byte(PAGE, previous);
}

bool:mailbox_idle() {
    for (new i = 0; i < 80; i++) {
        if (!(io_in_byte(MB_GO) & 1))
            return true;
        microsleep(1000);
    }
    return false;
}

// A negative result indicates a mailbox timeout. Nonnegative values are bytes.
nct_transfer(reg, value) {
    new previous = io_in_byte(PAGE) & 0x0F;
    io_out_byte(PAGE, 0);
    new result = -1;
    if (mailbox_idle()) {
        io_out_byte(MB_DEVICE, 0x2E);
        io_out_byte(MB_DATA, value < 0 ? reg : value);
        if (value >= 0)
            io_out_byte(MB_REGISTER, reg);
        io_out_byte(MB_TX, value < 0 ? 1 : 2);
        io_out_byte(MB_RX, value < 0 ? 1 : 0);
        io_out_byte(MB_GO, 1);
        if (mailbox_idle())
            result = value < 0 ? io_in_byte(MB_DATA) : 0;
    }
    io_out_byte(PAGE, previous);
    return result;
}

nct_read(reg) {
    for (new i = 0; i < 3; i++) {
        new first = nct_transfer(reg, -1);
        if (first >= 0 && first == nct_transfer(reg, -1))
            return first;
    }
    return -1;
}

bool:nct_write_floor(channel, value) {
    new reg = 0x64 + channel;
    for (new i = 0; i < 3; i++) {
        nct_transfer(reg, value);
        if (nct_read(reg) == value)
            return true;
    }
    return false;
}

nct_rpm(fan) {
    new low = nct_read(CASE_TACH[fan]);
    new high = nct_read(CASE_TACH[fan] + 1);
    if (low < 0 || high < 0)
        return -1;
    new count = low | (high << 8);
    return count == 0 || count == 0xFFFF ? 0 : 4680000 / count;
}

bool:nct_detected() {
    return nct_read(0x3E) == 0x1A && nct_read(0x1D) == 0x91;
}

NTSTATUS:chassis_limits(floor[3], ceiling[3]) {
    if (!nct_detected())
        return STATUS_NO_SUCH_DEVICE;
    new config = nct_read(0x40);
    if (config < 0 || (config & 3) != 1)
        return STATUS_DEVICE_NOT_READY;
    for (new i = 0; i < 3; i++) {
        floor[i] = nct_read(0x64 + i);
        ceiling[i] = nct_read(0x38 + i);
        if (floor[i] <= 0 || ceiling[i] < floor[i])
            return STATUS_DEVICE_NOT_READY;
    }
    return STATUS_SUCCESS;
}

bool:cpus_cool() {
    for (new i = 0; i < 2; i++) {
        new temperature = ec_byte(0, TEMP[i]);
        if (temperature < 1 || temperature >= 75)
            return false;
    }
    return true;
}

/// Read CPU, ambient and six motherboard fan values.
/// @param in Unused
/// @param in_size Must be 0
/// @param out [0..2] temperature C, [3..8] RPM, [9..14] raw PWM bytes
/// @param out_size Must be 15
/// @return An NTSTATUS
DEFINE_IOCTL_SIZED(ioctl_main_status, 0, 15) {
    for (new i = 0; i < sizeof TEMP; i++)
        out[i] = ec_byte(0, TEMP[i]);
    for (new i = 0; i < sizeof MAIN_TACH; i++) {
        out[3 + i] = main_rpm(i);
        out[9 + i] = ec_byte(1, 0x98 + i);
    }
    return STATUS_SUCCESS;
}

/// Read all chassis fan tachometers and PWM readings over the EC mailbox.
/// @param in Unused
/// @param in_size Must be 0
/// @param out [0..3] RPM, [4..6] actual PWM, [7..9] PWM floor, [10] Config1
/// @param out_size Must be 11
/// @return An NTSTATUS
DEFINE_IOCTL_SIZED(ioctl_chassis_status, 0, 11) {
    if (!nct_detected())
        return STATUS_NO_SUCH_DEVICE;
    for (new i = 0; i < sizeof CASE_TACH; i++)
        out[i] = nct_rpm(i);
    for (new i = 0; i < 3; i++) {
        out[4 + i] = nct_read(0x30 + i);
        out[7 + i] = nct_read(0x64 + i);
    }
    out[10] = nct_read(0x40);
    return STATUS_SUCCESS;
}

/// Return the chassis PWM floors and limits with the automatic curve active.
/// @param in Unused
/// @param in_size Must be 0
/// @param out [0..2] original floors, [3..5] controller ceilings; order Rear0, Rear1, Front pair
/// @param out_size Must be 6
/// @return An NTSTATUS
/// @warning Hold the Access_ISABUS.HTP.Method system mutex around the call.
DEFINE_IOCTL_SIZED(ioctl_chassis_limits, 0, 6) {
    new floor[3], ceiling[3];
    new NTSTATUS:result = chassis_limits(floor, ceiling);
    if (!NT_SUCCESS(result))
        return result;
    for (new i = 0; i < 3; i++) {
        out[i] = floor[i];
        out[i + 3] = ceiling[i];
    }
    return STATUS_SUCCESS;
}

/// Set raised chassis PWM floors for one bounded three-second interval.
/// @param in [0..2] requested minimums as percentages (0 = original floor), order Rear0, Rear1, Front pair
/// @param in_size Must be 3
/// @param out [0..2] applied PWM floors, [3..5] effective duties, [6..9] chassis tach RPM
/// @param out_size Must be 10
/// @return An NTSTATUS. Original floors are restored and verified before success.
/// @warning Hold the Access_ISABUS.HTP.Method system mutex around the call.
DEFINE_IOCTL_SIZED(ioctl_chassis_hold, 3, 10) {
    for (new i = 0; i < 3; i++) {
        if (in[i] < 0 || in[i] > 100)
            return STATUS_INVALID_PARAMETER;
    }

    new floor[3], ceiling[3];
    new NTSTATUS:result = chassis_limits(floor, ceiling);
    if (!NT_SUCCESS(result))
        return result;

    new bool:attempted[3];
    new bool:any_changed = false;
    for (new i = 0; i < 3; i++) {
        new target = (in[i] * 255 + 50) / 100;
        if (target > ceiling[i])
            target = ceiling[i];
        if (target < floor[i])
            target = floor[i];
        out[i] = target;
        if (target == floor[i])
            continue;

        attempted[i] = true;
        if (!nct_write_floor(i, target)) {
            result = STATUS_IO_DEVICE_ERROR;
            break;
        }
        any_changed = true;
    }

    if (NT_SUCCESS(result)) {
        if (any_changed)
            microsleep(3000000);
        for (new i = 0; i < 3; i++) {
            out[i + 3] = nct_read(0x30 + i);
            if (out[i + 3] < 0 || nct_read(0x64 + i) != out[i])
                result = STATUS_IO_DEVICE_ERROR;
        }
        for (new i = 0; i < sizeof CASE_TACH; i++)
            out[i + 6] = nct_rpm(i);
    }

    // Restore every attempted write, including the write whose readback failed.
    for (new i = 2; i >= 0; i--) {
        if (attempted[i] && !nct_write_floor(i, floor[i]))
            result = STATUS_DEVICE_HARDWARE_ERROR;
    }
    return result;
}

/// Briefly raise one CPU/RAM fan to a fixed speed, read its tach, then restore.
/// @param in [0] channel index CPU0, CPU1, Mem1 through Mem4
/// @param in_size Must be 1
/// @param out [0] baseline RPM, [1] raised RPM, [2] old PWM, [3] applied PWM, [4] restored PWM
/// @param out_size Must be 5
/// @return An NTSTATUS
DEFINE_IOCTL_SIZED(ioctl_main_pulse, 1, 5) {
    new channel = in[0];
    if (channel < 0 || channel >= sizeof MAIN_TACH)
        return STATUS_INVALID_PARAMETER;
    if (!cpus_cool())
        return STATUS_DEVICE_NOT_READY;

    new original = ec_byte(1, 0x98 + channel);
    new before = main_rpm(channel);
    if (original < 0x0D || original > 0x30 || before == 0)
        return STATUS_DEVICE_NOT_READY;

    main_pwm(channel, 0x40);
    new applied = ec_byte(1, 0x98 + channel);
    new raised = 0;
    if (applied == 0x40) {
        for (new i = 0; i < 20; i++) {
            microsleep(900000);
            raised = main_rpm(channel);
            if (raised > before + 100 || !cpus_cool() || ec_byte(1, 0x98 + channel) != 0x40)
                break;
        }
    }
    // A fan speed that the firmware has since raised takes priority.
    new current = ec_byte(1, 0x98 + channel);
    if (current == 0x40 || current == 0xFF)
        main_pwm(channel, original);

    out[0] = before;
    out[1] = raised;
    out[2] = original;
    out[3] = applied;
    out[4] = ec_byte(1, 0x98 + channel);
    return STATUS_SUCCESS;
}

/// Briefly raise the minimum speed of one chassis channel with its curve active.
/// @param in [0] channel index Rear1, Rear2 or Front
/// @param in_size Must be 1
/// @param out [0..1] initial RPM, [2..3] raised RPM, [4] old floor,
///            [5] applied floor, [6] restored floor. Second RPM applies to Front only.
/// @param out_size Must be 7
/// @return An NTSTATUS
DEFINE_IOCTL_SIZED(ioctl_chassis_pulse, 1, 7) {
    new channel = in[0];
    if (channel < 0 || channel > 2)
        return STATUS_INVALID_PARAMETER;
    if (!nct_detected())
        return STATUS_NO_SUCH_DEVICE;
    new config = nct_read(0x40);
    if (config < 0 || (config & 3) != 1)
        return STATUS_DEVICE_NOT_READY;

    new reg = 0x64 + channel;
    new floor = nct_read(reg);
    new duty = nct_read(0x30 + channel);
    new ceiling = nct_read(0x38 + channel);
    new target = floor > duty ? floor + 40 : duty + 40;
    if (target > ceiling)
        target = ceiling;
    if (floor <= 0 || duty <= 0 || target < floor + 15 || target < duty + 15)
        return STATUS_DEVICE_NOT_READY;

    out[0] = nct_rpm(channel);
    out[1] = channel == 2 ? nct_rpm(3) : 0;
    if (out[0] <= 0 || (channel == 2 && out[1] <= 0))
        return STATUS_DEVICE_NOT_READY;

    new bool:applied = nct_write_floor(channel, target);
    out[5] = nct_read(reg);
    out[2] = 0;
    out[3] = 0;
    if (applied) {
        microsleep(6000000);
        out[2] = nct_rpm(channel);
        out[3] = channel == 2 ? nct_rpm(3) : 0;
    }
    nct_write_floor(channel, floor);
    out[4] = floor;
    out[6] = nct_read(reg);
    return STATUS_SUCCESS;
}
