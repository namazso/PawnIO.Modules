//  PawnIO Modules - Modules for various hardware to be used with PawnIO.
//  Copyright (C) 2026  NumaDeck contributors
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

// Read-only memory temperatures of Intel Xeon and Core X processors.
//
// On these platforms the sensors of the DIMMs are on an SMBus behind the
// memory controller of each processor, out of reach of the chipset SMBus
// modules. The hardware already polls them, and the power control unit (PCU)
// keeps the temperature of each channel, in degrees Celsius, in one byte of
// its PCI configuration space. This module only reads those bytes.
//
// References:
//  - Intel Xeon E5 v3 / v4 datasheets, volume 2 (registers), PCU devices
//  - https://github.com/yhemery/intel-dimm (Linux hwmon driver)

#define PCI_VENDOR_ID_INTEL     0x8086
#define PCI_MAX_BUS             0x100
#define PCI_CFG_VENDOR_DEVICE   0x00

#define MAX_SOCKETS             8
#define MAX_CHANNELS            8

// Layout of the registers of one processor generation.
#define LAYOUT_NONE             0
#define LAYOUT_SANDY_BRIDGE     1   // E5 v1 and v2: one PCU function, 4 channels
#define LAYOUT_HASWELL          2   // E5/E7 v3 and v4: one PCU function per memory controller
#define LAYOUT_SKYLAKE          3   // Scalable 1st and 2nd gen: 6 channels
#define LAYOUT_ICE_LAKE         4   // Scalable 3rd to 5th gen: 8 channels

new g_layout = LAYOUT_NONE;
new g_device = 0;
new g_function = 0;
new g_didvid = 0;
new g_socket_count = 0;
new g_buses[MAX_SOCKETS];

/// Select the PCU device of this processor.
///
/// @return false if the processor is not supported
bool:select_layout() {
    new fms = get_cpu_fms();
    if (cpu_fms_family(fms) != 0x06)
        return false;

    switch (cpu_fms_model(fms)) {
        case 0x2D: { g_layout = LAYOUT_SANDY_BRIDGE; g_device = 10; g_function = 0; g_didvid = 0x3CC08086; }
        case 0x3E: { g_layout = LAYOUT_SANDY_BRIDGE; g_device = 10; g_function = 0; g_didvid = 0x0EC08086; }
        case 0x3F: { g_layout = LAYOUT_HASWELL; g_device = 30; g_function = 0; g_didvid = 0x2F988086; }
        case 0x4F: { g_layout = LAYOUT_HASWELL; g_device = 30; g_function = 0; g_didvid = 0x6F988086; }
        case 0x55: { g_layout = LAYOUT_SKYLAKE; g_device = 30; g_function = 0; g_didvid = 0x20808086; }
        case 0x6A: { g_layout = LAYOUT_ICE_LAKE; g_device = 30; g_function = 2; g_didvid = 0x345A8086; }
        case 0x8F, 0xCF: { g_layout = LAYOUT_ICE_LAKE; g_device = 30; g_function = 2; g_didvid = 0x325A8086; }
        default: return false;
    }
    return true;
}

/// Location of the temperature of a channel in the PCU.
///
/// @param channel Channel, from 0 to MAX_CHANNELS - 1
/// @param function PCI function that has it
/// @param offset Offset of the byte
/// @return false if the generation does not have this channel
bool:locate_channel(channel, &function, &offset) {
    function = g_function;
    offset = 0;
    switch (g_layout) {
        case LAYOUT_SANDY_BRIDGE:
            offset = channel < 4 ? 0x60 + channel : 0;
        case LAYOUT_HASWELL: {
            // Channels 0 to 3: first controller, function 0. 4 to 7: second one, function 4.
            function = channel < 4 ? 0 : 4;
            offset = 0x60 + (channel & 3);
        }
        case LAYOUT_SKYLAKE:
            offset = channel < 3 ? 0x94 + channel : channel < 6 ? 0x98 + channel - 3 : 0;
        case LAYOUT_ICE_LAKE:
            offset = 0xC8 + (channel >> 1) * 4 + (channel & 1);
    }
    return offset != 0;
}

/// Get the processors found and their generation.
///
/// @param in Unused
/// @param in_size Must be 0
/// @param out [0] = Number of processors
///            [1] = Register layout (1 = Sandy/Ivy Bridge, 2 = Haswell/Broadwell, 3 = Skylake, 4 = Ice Lake and newer)
///            [2] = (device ID << 16) | vendor ID of the PCU
/// @param out_size Must be 3
/// @return An NTSTATUS
DEFINE_IOCTL_SIZED(ioctl_identity, 0, 3) {
    out[0] = g_socket_count;
    out[1] = g_layout;
    out[2] = g_didvid;
    return STATUS_SUCCESS;
}

/// Read the temperature of the memory of one processor.
///
/// @param in [0] = Processor, from 0 to the number of processors - 1, by PCI bus number
/// @param in_size Must be 1
/// @param out [0..7] = Temperature of the hottest DIMM of each channel in degrees Celsius, 0 if the channel is empty or does not exist
/// @param out_size Must be 8
/// @return An NTSTATUS
/// @warning You should acquire the "\BaseNamedObjects\Access_PCI" mutant before calling this
DEFINE_IOCTL_SIZED(ioctl_read_channels, 1, 8) {
    new socket = in[0];
    if (socket < 0 || socket >= g_socket_count)
        return STATUS_INVALID_PARAMETER;

    for (new channel = 0; channel < MAX_CHANNELS; ++channel) {
        out[channel] = 0;

        new function, offset;
        if (!locate_channel(channel, function, offset))
            continue;

        new value = 0;
        new NTSTATUS:status = pci_config_read_byte(g_buses[socket], g_device, function, offset, value);
        // The function of the second controller does not exist on processors with only one.
        if (NT_SUCCESS(status) && value != 0xFF)
            out[channel] = value;
    }
    return STATUS_SUCCESS;
}

NTSTATUS:main() {
    if (get_arch() != ARCH_X64)
        return STATUS_NOT_SUPPORTED;
    if (get_cpu_vendor() != CpuVendor_Intel)
        return STATUS_NOT_SUPPORTED;
    if (!select_layout())
        return STATUS_NOT_SUPPORTED;

    // Each processor has the PCU on a bus of its own.
    for (new bus = 0; bus < PCI_MAX_BUS && g_socket_count < MAX_SOCKETS; ++bus) {
        new didvid = 0;
        new NTSTATUS:status = pci_config_read_dword(bus, g_device, g_function, PCI_CFG_VENDOR_DEVICE, didvid);
        if (NT_SUCCESS(status) && didvid == g_didvid)
            g_buses[g_socket_count++] = bus;
    }

    return g_socket_count > 0 ? STATUS_SUCCESS : STATUS_NO_SUCH_DEVICE;
}
