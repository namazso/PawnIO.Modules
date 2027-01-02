//  PawnIO Modules - Modules for various hardware to be used with PawnIO.
//  Copyright (C) 2027  GPU-Solution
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

// Read-only temperatures for Intel 82599 adapters with SFP+ cages:
//  - the SFP+ transceiver, when it implements SFF-8472 diagnostics;
//  - the SMSC EMC14xx sensor that some boards place next to the controller,
//    which has no sensor of its own (e.g. HPE 560SFP+, 103C:17D3).
//
// Both sit on an I2C bus that the 82599 drives through the I2CCTL register.
// That bus is shared with the network driver and the firmware, so every access
// happens while holding the PHY bit of SW_FW_SYNC, which is itself guarded by
// the SWSM semaphore. A semaphore owned by someone else is never forcibly
// released here: the request fails with STATUS_DEVICE_BUSY instead.
//
// References:
//  - Intel 82599 10 GbE Controller Datasheet: I2CCTL, SWSM, SW_FW_SYNC
//  - Linux ixgbe: ixgbe_phy.c (I2C), ixgbe_common.c (semaphores, board sensor)
//  - Linux emc1403: SMSC identification and temperature registers
//  - SFF-8472: diagnostic monitoring type (A0h, 92), temperature (A2h, 96-97)

#define PCI_VENDOR_ID_INTEL     0x8086

#define PCI_CFG_VENDOR_DEVICE   0x00
#define PCI_CFG_COMMAND         0x04
#define PCI_COMMAND_MEMORY      0x02
#define PCI_CFG_BAR0_LOW        0x10
#define PCI_CFG_BAR0_HIGH       0x14
#define PCI_BAR_IO_SPACE        0x01
#define PCI_BAR_MEM_TYPE_MASK   0x06
#define PCI_BAR_MEM_TYPE_64BIT  0x04
#define PCI_BAR_MEM_ADDR_MASK   0xFFFFFFF0

// Only the two register pages in use are mapped.
#define CTRL_PAGE               0x00000
#define REG_STATUS              0x008
#define REG_I2CCTL              0x028
#define SEM_PAGE                0x10000
#define REG_SWSM                0x140
#define REG_SW_FW_SYNC          0x160

#define STATUS_LAN_ID_SHIFT     2
#define STATUS_LAN_ID_MASK      0x3

#define I2C_CLK_IN              0x1
#define I2C_CLK_OUT             0x2
#define I2C_DATA_IN             0x4
#define I2C_DATA_OUT            0x8

#define SWSM_SMBI               0x1
#define SWSM_SWESMBI            0x2
#define SYNC_PHY0_SM            0x2
#define SYNC_PHY1_SM            0x4
#define SYNC_FW_SHIFT           5

#define SEM_POLL_US             100
#define SEM_POLL_COUNT          500
#define SYNC_POLL_US            5000
#define SYNC_POLL_COUNT         20

// I2C standard mode timing in microseconds, as used by ixgbe.
#define T_HD_STA                4
#define T_LOW                   5
#define T_HIGH                  4
#define T_SU_STA                5
#define T_SU_STO                4
#define T_BUF                   5
#define T_RISE                  1
#define T_FALL                  1
#define T_SETTLE                3
#define CLOCK_STRETCH_COUNT     500
#define ACK_POLL_COUNT          10

#define SFP_ADDR_ID             0xA0
#define SFP_ADDR_DIAG           0xA2
#define SFP_IDENTIFIER          0
#define SFP_IDENTIFIER_SFP      0x03
#define SFP_DIAG_TYPE           92
#define SFP_DIAG_IMPLEMENTED    0x40
#define SFP_DIAG_INTERNAL_CAL   0x20
#define SFP_DIAG_ADDR_CHANGE    0x04
#define SFP_TEMPERATURE         96

#define EMC_ADDR                0xF8
#define EMC_MANUFACTURER        0xFE
#define EMC_MANUFACTURER_SMSC   0x5D
#define EMC_CHANNEL_COUNT       4

// Internal diode, then external diodes 1 to 3.
new const g_emc_registers[EMC_CHANNEL_COUNT] = [ 0x00, 0x01, 0x23, 0x2A ];

new VA:g_ctrl = NULL;
new VA:g_sem = NULL;

bool:is_supported_device(device_id) {
    switch (device_id) {
        // 82599 variants with a directly attached SFP+ cage. The QSFP one is
        // left out on purpose, its I2C bus needs an extra arbitration step.
        case 0x10FB, 0x1507, 0x1529, 0x154A, 0x154D, 0x1557:
            return true;
    }
    return false;
}

NTSTATUS:get_bar0(bus, device, function, &bar0) {
    bar0 = 0;

    new value = 0;
    new NTSTATUS:status = pci_config_read_dword(bus, device, function, PCI_CFG_VENDOR_DEVICE, value);
    if (!NT_SUCCESS(status))
        return status;
    if ((value & 0xFFFF) != PCI_VENDOR_ID_INTEL || !is_supported_device((value >> 16) & 0xFFFF))
        return STATUS_NOT_SUPPORTED;

    status = pci_config_read_word(bus, device, function, PCI_CFG_COMMAND, value);
    if (!NT_SUCCESS(status))
        return status;
    if (!(value & PCI_COMMAND_MEMORY))
        return STATUS_DEVICE_NOT_READY;

    new low = 0;
    status = pci_config_read_dword(bus, device, function, PCI_CFG_BAR0_LOW, low);
    if (!NT_SUCCESS(status))
        return status;
    if (low & PCI_BAR_IO_SPACE)
        return STATUS_NOT_SUPPORTED;

    new high = 0;
    if ((low & PCI_BAR_MEM_TYPE_MASK) == PCI_BAR_MEM_TYPE_64BIT) {
        status = pci_config_read_dword(bus, device, function, PCI_CFG_BAR0_HIGH, high);
        if (!NT_SUCCESS(status))
            return status;
    }

    bar0 = ((high & 0xFFFFFFFF) << 32) | (low & PCI_BAR_MEM_ADDR_MASK);
    return bar0 == 0 ? STATUS_NOT_SUPPORTED : STATUS_SUCCESS;
}

Void:unmap_registers() {
    if (g_ctrl != NULL)
        io_space_unmap(g_ctrl, PAGE_SIZE);
    if (g_sem != NULL)
        io_space_unmap(g_sem, PAGE_SIZE);
    g_ctrl = NULL;
    g_sem = NULL;
}

NTSTATUS:map_registers(bar0) {
    g_ctrl = io_space_map(bar0 + CTRL_PAGE, PAGE_SIZE);
    g_sem = io_space_map(bar0 + SEM_PAGE, PAGE_SIZE);
    if (g_ctrl == NULL || g_sem == NULL) {
        unmap_registers();
        return STATUS_INSUFFICIENT_RESOURCES;
    }
    return STATUS_SUCCESS;
}

reg_read(VA:va) {
    new value = 0xFFFFFFFF;
    virtual_read_dword(va, value);
    return value & 0xFFFFFFFF;
}

// Registers are posted, reading STATUS flushes the write.
Void:reg_write(VA:va, value) {
    virtual_write_dword(va, value);
    reg_read(g_ctrl + REG_STATUS);
}

Void:release_swsm() {
    reg_write(g_sem + REG_SWSM, reg_read(g_sem + REG_SWSM) & ~(SWSM_SMBI | SWSM_SWESMBI));
}

bool:acquire_swsm() {
    // Reading SWSM sets SMBI, it is ours if it used to be clear.
    new i;
    for (i = 0; i < SEM_POLL_COUNT; i++) {
        if (!(reg_read(g_sem + REG_SWSM) & SWSM_SMBI))
            break;
        microsleep(SEM_POLL_US);
    }
    if (i == SEM_POLL_COUNT)
        return false;

    // SWESMBI only sticks while the firmware does not hold it.
    for (i = 0; i < SEM_POLL_COUNT; i++) {
        reg_write(g_sem + REG_SWSM, reg_read(g_sem + REG_SWSM) | SWSM_SWESMBI);
        if (reg_read(g_sem + REG_SWSM) & SWSM_SWESMBI)
            return true;
        microsleep(SEM_POLL_US);
    }

    release_swsm();
    return false;
}

bool:acquire_phy(mask) {
    for (new i = 0; i < SYNC_POLL_COUNT; i++) {
        if (!acquire_swsm())
            return false;

        new sync = reg_read(g_sem + REG_SW_FW_SYNC);
        new bool:available = !(sync & (mask | (mask << SYNC_FW_SHIFT)));
        if (available)
            reg_write(g_sem + REG_SW_FW_SYNC, sync | mask);
        release_swsm();

        if (available)
            return true;
        microsleep(SYNC_POLL_US);
    }
    return false;
}

Void:release_phy(mask) {
    // The PHY bit must not leak, so keep trying for longer than when acquiring.
    for (new i = 0; i < SYNC_POLL_COUNT; i++) {
        if (acquire_swsm()) {
            reg_write(g_sem + REG_SW_FW_SYNC, reg_read(g_sem + REG_SW_FW_SYNC) & ~mask);
            release_swsm();
            return;
        }
    }
}

bool:i2c_get_data() {
    return (reg_read(g_ctrl + REG_I2CCTL) & I2C_DATA_IN) != 0;
}

Void:i2c_set_data(bool:high) {
    new value = reg_read(g_ctrl + REG_I2CCTL);
    reg_write(g_ctrl + REG_I2CCTL, high ? (value | I2C_DATA_OUT) : (value & ~I2C_DATA_OUT));
    microsleep2(T_SETTLE);
}

bool:i2c_raise_clock() {
    reg_write(g_ctrl + REG_I2CCTL, reg_read(g_ctrl + REG_I2CCTL) | I2C_CLK_OUT);
    for (new i = 0; i < CLOCK_STRETCH_COUNT; i++) {
        microsleep2(T_RISE);
        if (reg_read(g_ctrl + REG_I2CCTL) & I2C_CLK_IN)
            return true;
    }
    return false;
}

Void:i2c_lower_clock() {
    reg_write(g_ctrl + REG_I2CCTL, reg_read(g_ctrl + REG_I2CCTL) & ~I2C_CLK_OUT);
    microsleep2(T_FALL);
}

bool:i2c_start() {
    i2c_set_data(true);
    new bool:ok = i2c_raise_clock() && i2c_get_data();
    microsleep2(T_SU_STA);
    i2c_set_data(false);
    microsleep2(T_HD_STA);
    i2c_lower_clock();
    microsleep2(T_LOW);
    return ok;
}

Void:i2c_stop() {
    i2c_set_data(false);
    i2c_raise_clock();
    microsleep2(T_SU_STO);
    i2c_set_data(true);
    microsleep2(T_BUF);
}

bool:i2c_write_bit(bool:bit) {
    i2c_set_data(bit);
    // The line not following a released SDA means somebody else is driving it.
    new bool:ok = (!bit || i2c_get_data()) && i2c_raise_clock();
    microsleep2(T_HIGH);
    i2c_lower_clock();
    microsleep2(T_LOW);
    return ok;
}

bool:i2c_write_byte(value) {
    for (new i = 7; i >= 0; i--) {
        if (!i2c_write_bit(((value >> i) & 1) != 0))
            return false;
    }

    i2c_set_data(true);
    new bool:ok = i2c_raise_clock();
    microsleep2(T_HIGH);
    new bool:ack = false;
    for (new i = 0; i < ACK_POLL_COUNT && !ack; i++) {
        ack = !i2c_get_data();
        microsleep2(1);
    }
    i2c_lower_clock();
    microsleep2(T_LOW);
    return ok && ack;
}

bool:i2c_read_byte(&value, bool:last) {
    value = 0;
    i2c_set_data(true);
    for (new i = 7; i >= 0; i--) {
        if (!i2c_raise_clock())
            return false;
        microsleep2(T_HIGH);
        if (i2c_get_data())
            value |= 1 << i;
        i2c_lower_clock();
        microsleep2(T_LOW);
    }
    return i2c_write_bit(last);
}

// Clock out whatever a confused target may still be sending.
Void:i2c_recover() {
    i2c_set_data(true);
    for (new i = 0; i < 9; i++) {
        i2c_raise_clock();
        microsleep2(T_HIGH);
        i2c_lower_clock();
        microsleep2(T_LOW);
    }
    i2c_start();
    i2c_stop();
}

/// Read one or two consecutive bytes, returned as a big endian value.
bool:i2c_read(address, offset, count, &value) {
    value = 0;
    new bool:ok = i2c_start()
        && i2c_write_byte(address)
        && i2c_write_byte(offset)
        && i2c_start()
        && i2c_write_byte(address | 1);

    for (new i = 0; i < count && ok; i++) {
        new data = 0;
        ok = i2c_read_byte(data, i == count - 1);
        value = (value << 8) | data;
    }

    if (ok)
        i2c_stop();
    else
        i2c_recover();
    return ok;
}

NTSTATUS:read_sfp_temperature(&raw) {
    new value = 0;
    if (!i2c_read(SFP_ADDR_ID, SFP_IDENTIFIER, 1, value))
        return STATUS_NO_MEDIA_IN_DEVICE;
    if (value != SFP_IDENTIFIER_SFP)
        return STATUS_NOT_SUPPORTED;

    if (!i2c_read(SFP_ADDR_ID, SFP_DIAG_TYPE, 1, value))
        return STATUS_IO_DEVICE_ERROR;
    if ((value & (SFP_DIAG_IMPLEMENTED | SFP_DIAG_INTERNAL_CAL | SFP_DIAG_ADDR_CHANGE))
        != (SFP_DIAG_IMPLEMENTED | SFP_DIAG_INTERNAL_CAL))
        return STATUS_NOT_SUPPORTED;

    // Both bytes have to come from a single transfer to be coherent.
    if (!i2c_read(SFP_ADDR_DIAG, SFP_TEMPERATURE, 2, value))
        return STATUS_IO_DEVICE_ERROR;

    raw = SIGN_EXTEND16(value);
    return STATUS_SUCCESS;
}

// Map the adapter and take ownership of its I2C bus.
NTSTATUS:open_bus(bus, device, function, &mask, &lan_id) {
    if (bus < 0 || bus > 0xFF || device < 0 || device > 0x1F || function < 0 || function > 0x07)
        return STATUS_INVALID_PARAMETER;

    new bar0 = 0;
    new NTSTATUS:status = get_bar0(bus, device, function, bar0);
    if (!NT_SUCCESS(status))
        return status;

    status = map_registers(bar0);
    if (!NT_SUCCESS(status))
        return status;

    // All ones means that the function does not decode, it may be in D3.
    new device_status = reg_read(g_ctrl + REG_STATUS);
    if (device_status == 0xFFFFFFFF) {
        unmap_registers();
        return STATUS_DEVICE_NOT_READY;
    }

    lan_id = (device_status >> STATUS_LAN_ID_SHIFT) & STATUS_LAN_ID_MASK;
    mask = lan_id ? SYNC_PHY1_SM : SYNC_PHY0_SM;
    if (!acquire_phy(mask)) {
        unmap_registers();
        return STATUS_DEVICE_BUSY;
    }
    return STATUS_SUCCESS;
}

Void:close_bus(mask) {
    release_phy(mask);
    unmap_registers();
}

/// Read the temperature of the SFP+ module plugged into an Intel 82599 port.
///
/// @param in [0] = Bus, [1] = Device, [2] = Function
/// @param in_size Must be 3
/// @param out [0] = Signed temperature in units of 1/256 degrees Celsius
/// @param out_size Must be 1
/// @return An NTSTATUS
/// @retval STATUS_NOT_SUPPORTED Not a supported adapter, or the module has no internally calibrated diagnostics
/// @retval STATUS_DEVICE_NOT_READY The adapter is disabled or powered down
/// @retval STATUS_DEVICE_BUSY The driver or the firmware is using the bus, try again later
/// @retval STATUS_NO_MEDIA_IN_DEVICE No module answered
/// @note A call takes a few milliseconds, polling once every few seconds is plenty.
DEFINE_IOCTL_SIZED(ioctl_read_sfp_temperature, 3, 1) {
    new mask = 0;
    new lan_id = 0;
    new NTSTATUS:status = open_bus(in[0], in[1], in[2], mask, lan_id);
    if (!NT_SUCCESS(status))
        return status;

    new raw = 0;
    status = read_sfp_temperature(raw);
    close_bus(mask);

    if (NT_SUCCESS(status))
        out[0] = raw;
    return status;
}

/// Read the SMSC EMC14xx board sensor of an Intel 82599 adapter.
///
/// The sensor is only wired to the function that reports LAN ID 0, which can be
/// either PCI function depending on the board. Callers should try both.
///
/// @param in [0] = Bus, [1] = Device, [2] = Function
/// @param in_size Must be 3
/// @param out [0] = Internal diode, [1..3] = External diodes 1 to 3, in degrees Celsius
/// @param out_size Must be 4
/// @return An NTSTATUS
/// @retval STATUS_NOT_SUPPORTED Not a supported adapter, or not the function with the sensor
/// @retval STATUS_DEVICE_NOT_READY The adapter is disabled or powered down
/// @retval STATUS_DEVICE_BUSY The driver or the firmware is using the bus, try again later
/// @retval STATUS_NO_SUCH_DEVICE The board has no such sensor
/// @note Which external diodes exist depends on the board, unused ones read as a constant.
DEFINE_IOCTL_SIZED(ioctl_read_board_temperatures, 3, 4) {
    new mask = 0;
    new lan_id = 0;
    new NTSTATUS:status = open_bus(in[0], in[1], in[2], mask, lan_id);
    if (!NT_SUCCESS(status))
        return status;

    new values[EMC_CHANNEL_COUNT];
    new value = 0;
    if (lan_id != 0)
        status = STATUS_NOT_SUPPORTED;
    else if (!i2c_read(EMC_ADDR, EMC_MANUFACTURER, 1, value) || value != EMC_MANUFACTURER_SMSC)
        status = STATUS_NO_SUCH_DEVICE;

    for (new i = 0; i < EMC_CHANNEL_COUNT && NT_SUCCESS(status); i++) {
        if (!i2c_read(EMC_ADDR, g_emc_registers[i], 1, values[i]))
            status = STATUS_IO_DEVICE_ERROR;
    }
    close_bus(mask);

    if (NT_SUCCESS(status)) {
        for (new i = 0; i < EMC_CHANNEL_COUNT; i++)
            out[i] = values[i];
    }
    return status;
}

NTSTATUS:main() {
    if (get_arch() != ARCH_X64)
        return STATUS_NOT_SUPPORTED;

    for (new bus = 0; bus <= 0xFF; bus++) {
        for (new device = 0; device <= 0x1F; device++) {
            new value = 0;
            if (!NT_SUCCESS(pci_config_read_dword(bus, device, 0, PCI_CFG_VENDOR_DEVICE, value)))
                continue;
            if ((value & 0xFFFF) == PCI_VENDOR_ID_INTEL && is_supported_device((value >> 16) & 0xFFFF))
                return STATUS_SUCCESS;
        }
    }
    return STATUS_NOT_SUPPORTED;
}
