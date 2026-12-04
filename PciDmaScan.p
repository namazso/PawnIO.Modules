//  PawnIO Modules - Modules for various hardware to be used with PawnIO.
//  Copyright (C) 2026  DMA Detection contributors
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

// PciDmaScan - PCIe configuration-space checks for detecting DMA attack
// hardware (FPGA cards that impersonate ordinary PCIe devices).
//
// Surface:
//   - ioctl_read_config: read-only copy of one function's 4 KiB config
//     space. No writes.
//   - ioctl_probe: fixed write/read-back tests on a type 0 (endpoint)
//     header only. Offsets are derived by the module from the device's own
//     capability lists; the caller only picks bus/device/function. Every
//     tested register is restored to its original value immediately. The
//     tested registers are read-only by spec (IDs, class code, capability
//     headers, MSI 64-bit flag, PCIe Capabilities, MSI-X table size, DSN,
//     VSEC header, VC resource status) or harmless RW controls (Device
//     Control UR reporting enable, LTR max snoop latency). The only
//     non-restored write clears the UR Detected status bit (RW1C), and only
//     when it is already set.
//   - Never touches BARs, the Command register, bridges, or memory.
//
// Real silicon ignores writes to read-only fields; emulated config space in
// DMA cards frequently accepts them or ignores writes to RW fields.

#define CFG_SIZE        0x1000
#define MAX_PROBES      64
#define PROBE_OUT_SIZE  129

#define T_HDR_IDS        1
#define T_HDR_CLASS      2
#define T_CAP_HDR        3
#define T_MSI_64BIT      4
#define T_PCIE_CAPREG    5
#define T_PCIE_URRE      6
#define T_PCIE_UR_RW1C   7
#define T_MSIX_TABLESIZE 8
#define T_EXT_HDR        9
#define T_DSN            10
#define T_VSEC_HDR       11
#define T_VC_STATUS      12
#define T_LTR_SNOOP      13

bool:valid_bdf(bus, dev, fn) {
    return bus >= 0 && bus <= 255 && dev >= 0 && dev <= 31 && fn >= 0 && fn <= 7;
}

NTSTATUS:cfg_read(bus, dev, fn, off, width, &value) {
    value = 0;
    if (width == 1)
        return pci_config_read_byte(bus, dev, fn, off, value);
    if (width == 2)
        return pci_config_read_word(bus, dev, fn, off, value);
    if (width == 4)
        return pci_config_read_dword(bus, dev, fn, off, value);
    return STATUS_INVALID_PARAMETER;
}

NTSTATUS:cfg_write(bus, dev, fn, off, width, value) {
    if (width == 1)
        return pci_config_write_byte(bus, dev, fn, off, value);
    if (width == 2)
        return pci_config_write_word(bus, dev, fn, off, value);
    if (width == 4)
        return pci_config_write_dword(bus, dev, fn, off, value);
    return STATUS_INVALID_PARAMETER;
}

record(out[], &count, test, off, width, bool:expect_writable, bool:changed, before, after) {
    if (count >= MAX_PROBES)
        return;
    out[1 + count * 2] = test | ((expect_writable ? 1 : 0) << 8) | ((changed ? 1 : 0) << 9) | (off << 16) | (width << 32);
    out[2 + count * 2] = (before & 0xFFFFFFFF) | ((after & 0xFFFFFFFF) << 32);
    count++;
}

probe(bus, dev, fn, out[], &count, test, off, width, xor_mask, bool:zero, bool:expect_writable) {
    if (count >= MAX_PROBES || off < 0 || off + width > CFG_SIZE || (off & (width - 1)) != 0)
        return;
    new before = 0;
    if (!NT_SUCCESS(cfg_read(bus, dev, fn, off, width, before)))
        return;
    new mask = (1 << (width * 8)) - 1;
    cfg_write(bus, dev, fn, off, width, zero ? 0 : ((before ^ xor_mask) & mask));
    new after = 0;
    cfg_read(bus, dev, fn, off, width, after);
    cfg_write(bus, dev, fn, off, width, before);
    record(out, count, test, off, width, expect_writable, after != before, before, after);
}

NTSTATUS:run_probes(bus, dev, fn, out[]) {
    new count = 0;
    new ids = 0;
    new NTSTATUS:status = pci_config_read_dword(bus, dev, fn, 0, ids);
    if (!NT_SUCCESS(status))
        return status;
    if ((ids & 0xFFFF) == 0xFFFF)
        return STATUS_DEVICE_DOES_NOT_EXIST;

    new hdr = 0;
    status = pci_config_read_byte(bus, dev, fn, 0x0E, hdr);
    if (!NT_SUCCESS(status))
        return status;
    if ((hdr & 0x7F) != 0)
        return STATUS_NOT_SUPPORTED;

    probe(bus, dev, fn, out, count, T_HDR_IDS, 0x00, 4, 0, true, false);
    probe(bus, dev, fn, out, count, T_HDR_CLASS, 0x08, 4, 0, true, false);

    new sts = 0;
    pci_config_read_word(bus, dev, fn, 0x06, sts);
    if (sts & 0x10) {
        new p = 0;
        pci_config_read_byte(bus, dev, fn, 0x34, p);
        p &= 0xFC;
        for (new n = 0; p >= 0x40 && n < 48; n++) {
            new cap_id = 0;
            new next = 0;
            pci_config_read_byte(bus, dev, fn, p, cap_id);
            pci_config_read_byte(bus, dev, fn, p + 1, next);
            probe(bus, dev, fn, out, count, T_CAP_HDR, p, 2, 0, true, false);
            if (cap_id == 0x05)
                probe(bus, dev, fn, out, count, T_MSI_64BIT, p + 2, 2, 0x0080, false, false);
            if (cap_id == 0x10) {
                probe(bus, dev, fn, out, count, T_PCIE_CAPREG, p + 2, 2, 0x00F0, false, false);
                probe(bus, dev, fn, out, count, T_PCIE_URRE, p + 8, 2, 0x0008, false, true);
                new devsta = 0;
                pci_config_read_word(bus, dev, fn, p + 0x0A, devsta);
                if (devsta & 0x0008) {
                    pci_config_write_word(bus, dev, fn, p + 0x0A, 0x0008);
                    new after = 0;
                    pci_config_read_word(bus, dev, fn, p + 0x0A, after);
                    record(out, count, T_PCIE_UR_RW1C, p + 0x0A, 2, true, (after & 0x0008) == 0, devsta, after);
                }
            }
            if (cap_id == 0x11)
                probe(bus, dev, fn, out, count, T_MSIX_TABLESIZE, p + 2, 1, 0x01, false, false);
            p = next & 0xFC;
        }
    }

    new e = 0x100;
    for (new n = 0; e >= 0x100 && e < CFG_SIZE && n < 64; n++) {
        new h = 0;
        if (!NT_SUCCESS(pci_config_read_dword(bus, dev, fn, e, h)) || h == 0 || h == 0xFFFFFFFF)
            break;
        new ext_id = h & 0xFFFF;
        probe(bus, dev, fn, out, count, T_EXT_HDR, e, 2, 0, true, false);
        if (ext_id == 0x03)
            probe(bus, dev, fn, out, count, T_DSN, e + 4, 4, 0x1, false, false);
        if (ext_id == 0x0B)
            probe(bus, dev, fn, out, count, T_VSEC_HDR, e + 4, 2, 0x1, false, false);
        if (ext_id == 0x02)
            probe(bus, dev, fn, out, count, T_VC_STATUS, e + 0x1A, 2, 0x1, false, false);
        if (ext_id == 0x18)
            probe(bus, dev, fn, out, count, T_LTR_SNOOP, e + 4, 2, 0x1, false, true);
        e = (h >>> 20) & 0xFFC;
    }

    out[0] = count;
    return STATUS_SUCCESS;
}

/// Read the full configuration space of one PCI function. Read-only.
///
/// @param in [0] = bus, [1] = device, [2] = function
/// @param in_size Must be 3
/// @param out 512 cells, two dwords per cell, low dword first. Dwords that
///            cannot be read are 0xFFFFFFFF.
/// @param out_size Must be 512
/// @return An NTSTATUS
DEFINE_IOCTL_SIZED(ioctl_read_config, 3, 512) {
    new bus = in[0];
    new dev = in[1];
    new fn = in[2];
    if (!valid_bdf(bus, dev, fn))
        return STATUS_INVALID_PARAMETER;

    new v = 0;
    new NTSTATUS:status = pci_config_read_dword(bus, dev, fn, 0, v);
    if (!NT_SUCCESS(status))
        return status;

    for (new i = 0; i < CFG_SIZE / 4; i++) {
        if (!NT_SUCCESS(pci_config_read_dword(bus, dev, fn, i * 4, v)))
            v = 0xFFFFFFFF;
        if (i & 1)
            out[i >> 1] |= (v & 0xFFFFFFFF) << 32;
        else
            out[i >> 1] = v & 0xFFFFFFFF;
    }
    return STATUS_SUCCESS;
}

/// Run the fixed config-space write tests on one endpoint function.
///
/// @param in [0] = bus, [1] = device, [2] = function
/// @param in_size Must be 3
/// @param out [0] = entry count, then two cells per entry:
///            [a] = test | expect_writable << 8 | changed << 9 | offset << 16 | width << 32
///            [b] = before | after << 32
/// @param out_size Must be 129
/// @return An NTSTATUS. STATUS_NOT_SUPPORTED for non-endpoint headers.
DEFINE_IOCTL_SIZED(ioctl_probe, 3, PROBE_OUT_SIZE) {
    new bus = in[0];
    new dev = in[1];
    new fn = in[2];
    if (!valid_bdf(bus, dev, fn))
        return STATUS_INVALID_PARAMETER;
    return run_probes(bus, dev, fn, out);
}

NTSTATUS:main() {
    if (get_arch() != ARCH_X64)
        return STATUS_NOT_SUPPORTED;

    // Require a host bridge at 00:00.0 that reports a PCIe-era config space
    // (non-0xFFFF vendor, class 06/00).
    new ids = 0;
    new NTSTATUS:status = pci_config_read_dword(0, 0, 0, 0, ids);
    if (!NT_SUCCESS(status))
        return status;
    if ((ids & 0xFFFF) == 0xFFFF)
        return STATUS_NOT_SUPPORTED;
    new class_rev = 0;
    status = pci_config_read_dword(0, 0, 0, 0x08, class_rev);
    if (!NT_SUCCESS(status))
        return status;
    if (((class_rev >>> 16) & 0xFFFF) != 0x0600)
        return STATUS_NOT_SUPPORTED;
    return STATUS_SUCCESS;
}

public NTSTATUS:unload() {
    return STATUS_SUCCESS;
}
