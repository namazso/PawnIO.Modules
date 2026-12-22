//  PawnIO Modules - Modules for various hardware to be used with PawnIO.
//  Copyright (C) 2026  HonorFanCurve contributors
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
//
//  HonorBrnFan - Fan telemetry and safe speed control for the Honor MagicBook
//  X16 Pro (HONOR BRN-HXX / BRN-HXX-PCB, AMD Ryzen 7 7840HS).
//
//  On this platform the standard 8-bit ACPI EmbeddedControl space (0x00..0xFF)
//  contains no fan registers. Instead, the DSDT (\_SB.PCI0.LPC0.EC0) accesses
//  extended 16-bit EC registers via the MMIO mailbox "SMA2" at physical address
//  0xFE0B0990 (size 0x80) using RDER (CMDB=0x80) and WTER (CMDB=0x29 / DAT0=0x4D
//  unlock followed by CMDB=0x81). Fan 0 tachometer is read by DSDT GFNS at
//  0x0A00..0x0A01; target level (0..10), fan mode (0/1/4), and 1s escalation
//  debounce counters reside in the same 0x0A00..0x0A19 fan control block.
//
//  SAFETY GUARANTEES:
//  1. Load-time hardware validation runs BEFORE mapping MMIO:
//     - x86-64 + AMD CPU
//     - PCI LPC bridge 00:14.3 DIDVID == 0x790E1022 and SUBSYS == 0x204A1EE7
//     - SMBIOS/DMI SystemManufacturer == "HONOR", SystemProductName == "BRN-HXX",
//       BaseBoardProduct == "BRN-HXX-PCB"
//     - Read-only probe of SMA2 CMDB != 0xFF
//  2. Maps ONLY SMA2 (0xFE0B0990..0xFE0B0A0F). Never exposes arbitrary physical,
//     MMIO, I/O, PCI, or EC addresses to user mode.
//  3. Reads are fixed to fan/thermal telemetry bytes 0x0A00..0x0A19.
//  4. Writes are strictly whitelisted to:
//     - 0x0A18 (target fan level):     0..10 only
//     - 0x0A19 (fan mode/state):       0 (off/Zero-RPM), 1 (manual), or 4 (EC Auto)
//     - 0x0A10 / 0x0A12 (EC debounce): 0 only (prevents EC 15s ramp-up pulse)

#include <pawnio.inc>
#include <registry.inc>

// AMD FCH LPC Bridge (DSDT \_SB.PCI0.LPC0 _ADR = 0x00140003) + HONOR BRN-HXX subsystem
#define PCI_BUS_LPC             0x00
#define PCI_DEV_LPC             0x14
#define PCI_FN_LPC              0x03
#define PCI_CFG_VENDOR_DEVICE   0x00
#define PCI_CFG_SUBSYSTEM       0x2C
#define BRN_LPC_DIDVID          0x790E1022
#define BRN_LPC_SUBSYS          0x204A1EE7

// DSDT \_SB.PCI0.LPC0.EC0 OperationRegion (SMA2, SystemMemory, 0xFE0B0990, 0x80)
#define SMA2_PHYS               0x00000000FE0B0990
#define SMA2_SIZE               0x80

#define SMA2_CMDB               0x00
#define SMA2_STAT               0x01
#define SMA2_NUMB               0x02
#define SMA2_DAT0               0x03
#define SMA2_DAT1               0x04
#define SMA2_DAT2               0x05

// DSDT RDER/WTER command bytes
#define EC_CMD_UNLOCK           0x29
#define EC_UNLOCK_MAGIC         0x4D
#define EC_CMD_RDER             0x80
#define EC_CMD_WTER             0x81

// Fixed extended EC fan registers (0x0A00..0x0A19)
#define REG_FAN0_RPM_HI         0x0A00
#define REG_FAN0_RPM_LO         0x0A01
#define REG_RPM_DIV100          0x0A04
#define REG_FAN_GEAR_CUR        0x0A08
#define REG_TEMP_A              0x0A0A
#define REG_TEMP_B              0x0A0B
#define REG_DEBOUNCE_A          0x0A10
#define REG_DEBOUNCE_B          0x0A12
#define REG_FAN_LEVEL           0x0A18
#define REG_FAN_MODE            0x0A19

#define FAN_LEVEL_MIN           0
#define FAN_LEVEL_MAX           10

// Polling and polite backoff to avoid colliding with ACPI/WMI SMA2 bursts
#define POLL_US                 150
#define POLL_MAX_ITERS          3000
#define QUIET_CHECK_US          2600
#define RETRY_BACKOFF_US        15000
#define MAX_SMA2_RETRIES        4

new VA:g_sma2_va = NULL;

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

bool:is_honor_brn_hxx() {
    new didvid = 0;
    if (!NT_SUCCESS(pci_config_read_dword(PCI_BUS_LPC, PCI_DEV_LPC, PCI_FN_LPC, PCI_CFG_VENDOR_DEVICE, didvid)))
        return false;
    if ((didvid & 0xFFFFFFFF) != BRN_LPC_DIDVID)
        return false;

    new subsys = 0;
    if (!NT_SUCCESS(pci_config_read_dword(PCI_BUS_LPC, PCI_DEV_LPC, PCI_FN_LPC, PCI_CFG_SUBSYSTEM, subsys)))
        return false;
    if ((subsys & 0xFFFFFFFF) != BRN_LPC_SUBSYS)
        return false;

    if (!reg_resolve_imports())
        return false;

    new bios_path[] = ''\\Registry\\Machine\\HARDWARE\\DESCRIPTION\\System\\BIOS'';

    new buf[64];
    new len = 0;
    if (reg_query_sz(bios_path, ''SystemManufacturer'', buf, sizeof buf, len) != STATUS_SUCCESS)
        return false;
    if (str_eq(buf, ''HONOR'') != 0)
        return false;

    if (reg_query_sz(bios_path, ''SystemProductName'', buf, sizeof buf, len) != STATUS_SUCCESS)
        return false;
    if (str_eq(buf, ''BRN-HXX'') != 0)
        return false;

    if (reg_query_sz(bios_path, ''BaseBoardProduct'', buf, sizeof buf, len) != STATUS_SUCCESS)
        return false;
    if (str_eq(buf, ''BRN-HXX-PCB'') != 0)
        return false;

    return true;
}

NTSTATUS:sma2_wait_idle() {
    for (new i = 0; i < POLL_MAX_ITERS; i++) {
        new cmd = 0;
        new NTSTATUS:st = virtual_read_byte(g_sma2_va + SMA2_CMDB, cmd);
        if (!NT_SUCCESS(st))
            return st;
        if ((cmd & 0xFF) == 0)
            return STATUS_SUCCESS;
        microsleep(POLL_US);
    }
    return STATUS_IO_TIMEOUT;
}

// Wait until SMA2 is idle; if firmware/ACPI was actively using it, wait for a
// continuous 2.6 ms quiet gap (> DSDT Sleep(2)) so we do not collide mid-burst.
NTSTATUS:sma2_wait_quiet() {
    new cmd = 0;
    new NTSTATUS:st = virtual_read_byte(g_sma2_va + SMA2_CMDB, cmd);
    if (!NT_SUCCESS(st))
        return st;
    if ((cmd & 0xFF) == 0)
        return STATUS_SUCCESS;

    for (new attempt = 0; attempt < 25; attempt++) {
        st = sma2_wait_idle();
        if (!NT_SUCCESS(st))
            return st;
        microsleep(QUIET_CHECK_US);
        st = virtual_read_byte(g_sma2_va + SMA2_CMDB, cmd);
        if (!NT_SUCCESS(st))
            return st;
        if ((cmd & 0xFF) == 0)
            return STATUS_SUCCESS;
    }
    return STATUS_DEVICE_BUSY;
}

NTSTATUS:ec_rder_once(addr, &val) {
    new NTSTATUS:st = sma2_wait_quiet();
    if (!NT_SUCCESS(st))
        return st;

    st = virtual_write_byte(g_sma2_va + SMA2_DAT0, (addr >> 8) & 0xFF);
    if (!NT_SUCCESS(st)) return st;
    st = virtual_write_byte(g_sma2_va + SMA2_DAT1, addr & 0xFF);
    if (!NT_SUCCESS(st)) return st;
    st = virtual_write_byte(g_sma2_va + SMA2_NUMB, 1);
    if (!NT_SUCCESS(st)) return st;
    st = virtual_write_byte(g_sma2_va + SMA2_CMDB, EC_CMD_RDER);
    if (!NT_SUCCESS(st)) return st;

    st = sma2_wait_idle();
    if (!NT_SUCCESS(st))
        return st;

    new raw = 0, cmd_after = 0;
    st = virtual_read_byte(g_sma2_va + SMA2_DAT0, raw);
    if (!NT_SUCCESS(st))
        return st;
    st = virtual_read_byte(g_sma2_va + SMA2_CMDB, cmd_after);
    if (!NT_SUCCESS(st))
        return st;

    if ((cmd_after & 0xFF) != 0)
        return STATUS_DEVICE_BUSY;

    val = raw & 0xFF;
    return STATUS_SUCCESS;
}

NTSTATUS:ec_rder_fan_only(addr, &val) {
    if (addr != REG_FAN0_RPM_HI && addr != REG_FAN0_RPM_LO &&
        addr != REG_RPM_DIV100 && addr != REG_FAN_GEAR_CUR &&
        addr != REG_TEMP_A && addr != REG_TEMP_B &&
        addr != REG_DEBOUNCE_A && addr != REG_DEBOUNCE_B &&
        addr != REG_FAN_LEVEL && addr != REG_FAN_MODE)
        return STATUS_ACCESS_DENIED;

    new NTSTATUS:st = STATUS_DEVICE_BUSY;
    for (new retry = 0; retry < MAX_SMA2_RETRIES; retry++) {
        st = ec_rder_once(addr, val);
        if (NT_SUCCESS(st))
            return STATUS_SUCCESS;
        microsleep(RETRY_BACKOFF_US);
    }
    return st;
}

NTSTATUS:ec_wter_fan_only(addr, val) {
    if (addr == REG_FAN_LEVEL) {
        if (val < FAN_LEVEL_MIN || val > FAN_LEVEL_MAX)
            return STATUS_INVALID_PARAMETER;
    } else if (addr == REG_FAN_MODE) {
        if (val != 0 && val != 1 && val != 4)
            return STATUS_INVALID_PARAMETER;
    } else if (addr == REG_DEBOUNCE_A || addr == REG_DEBOUNCE_B) {
        if (val != 0)
            return STATUS_INVALID_PARAMETER;
    } else {
        return STATUS_ACCESS_DENIED;
    }

    new NTSTATUS:st = sma2_wait_quiet();
    if (!NT_SUCCESS(st))
        return st;

    // Step 1: DSDT WTER unlock (DAT0 = 0x4D, CMDB = 0x29)
    st = virtual_write_byte(g_sma2_va + SMA2_DAT0, EC_UNLOCK_MAGIC);
    if (!NT_SUCCESS(st)) return st;
    st = virtual_write_byte(g_sma2_va + SMA2_CMDB, EC_CMD_UNLOCK);
    if (!NT_SUCCESS(st)) return st;

    st = sma2_wait_idle();
    if (!NT_SUCCESS(st))
        return st;

    // Step 2: DSDT WTER write (DAT0=hi, DAT1=lo, DAT2=val, NUMB=1, CMDB=0x81)
    st = virtual_write_byte(g_sma2_va + SMA2_DAT0, (addr >> 8) & 0xFF);
    if (!NT_SUCCESS(st)) return st;
    st = virtual_write_byte(g_sma2_va + SMA2_DAT1, addr & 0xFF);
    if (!NT_SUCCESS(st)) return st;
    st = virtual_write_byte(g_sma2_va + SMA2_DAT2, val & 0xFF);
    if (!NT_SUCCESS(st)) return st;
    st = virtual_write_byte(g_sma2_va + SMA2_NUMB, 1);
    if (!NT_SUCCESS(st)) return st;
    st = virtual_write_byte(g_sma2_va + SMA2_CMDB, EC_CMD_WTER);
    if (!NT_SUCCESS(st)) return st;

    return sma2_wait_idle();
}

/// Read validated fan and EC thermal telemetry from 0x0A00..0x0A19.
///
/// @param in Unused
/// @param in_size Must be 0
/// @param out [0] = Fan0 tachometer RPM (0x0A00..0x0A01, big-endian u16)
///            [1] = Target RPM / 100 (0x0A04)
///            [2] = Current active gear 0..10 (0x0A08)
///            [3] = EC CPU temperature byte in C (0x0A0A)
///            [4] = EC filtered temperature byte in C (0x0A0B)
///            [5] = Target fan level 0..10 (0x0A18)
///            [6] = EC fan mode/state 0..4 (0x0A19)
/// @param out_size Must be 7
/// @return An NTSTATUS
DEFINE_IOCTL_SIZED(ioctl_read_telemetry, 0, 7) {
    if (g_sma2_va == NULL)
        return STATUS_DEVICE_NOT_READY;

    new hi = 0, lo = 0, rpm100 = 0, gear = 0, ta = 0, tb = 0, lvl = 0, mode = 0;
    new valid = 0;
    new NTSTATUS:st = STATUS_DEVICE_BUSY;

    for (new attempt = 0; attempt < MAX_SMA2_RETRIES; attempt++) {
        st = ec_rder_fan_only(REG_FAN0_RPM_HI, hi);
        if (!NT_SUCCESS(st)) { microsleep(RETRY_BACKOFF_US); continue; }
        st = ec_rder_fan_only(REG_FAN0_RPM_LO, lo);
        if (!NT_SUCCESS(st)) { microsleep(RETRY_BACKOFF_US); continue; }
        st = ec_rder_fan_only(REG_RPM_DIV100, rpm100);
        if (!NT_SUCCESS(st)) { microsleep(RETRY_BACKOFF_US); continue; }
        st = ec_rder_fan_only(REG_FAN_GEAR_CUR, gear);
        if (!NT_SUCCESS(st)) { microsleep(RETRY_BACKOFF_US); continue; }
        st = ec_rder_fan_only(REG_TEMP_A, ta);
        if (!NT_SUCCESS(st)) { microsleep(RETRY_BACKOFF_US); continue; }
        st = ec_rder_fan_only(REG_TEMP_B, tb);
        if (!NT_SUCCESS(st)) { microsleep(RETRY_BACKOFF_US); continue; }
        st = ec_rder_fan_only(REG_FAN_LEVEL, lvl);
        if (!NT_SUCCESS(st)) { microsleep(RETRY_BACKOFF_US); continue; }
        st = ec_rder_fan_only(REG_FAN_MODE, mode);
        if (!NT_SUCCESS(st)) { microsleep(RETRY_BACKOFF_US); continue; }

        new rpm = (hi << 8) | lo;
        new rpm100_ok = (rpm100 == 0) || (rpm100 >= 10 && rpm100 <= 70);
        if (rpm <= 9500 && rpm100_ok && gear <= 10 && lvl <= 10 && mode <= 4 &&
            ta >= 5 && ta <= 115 && tb >= 5 && tb <= 115) {
            valid = 1;
            break;
        }
        microsleep(RETRY_BACKOFF_US);
    }

    if (!valid)
        return STATUS_DEVICE_BUSY;

    out[0] = (hi << 8) | lo;
    out[1] = rpm100;
    out[2] = gear;
    out[3] = ta;
    out[4] = tb;
    out[5] = lvl;
    out[6] = mode;
    return STATUS_SUCCESS;
}

/// Set fan mode (0x0A19) and target level (0x0A18) with strict bounds checking.
///
/// @param in [0] = mode: 0 (Zero-RPM/off), 1 (manual), or 4 (EC Auto)
///           [1] = target level: 0..10
/// @param in_size Must be 2
/// @param out Unused
/// @param out_size Must be 0
/// @return An NTSTATUS
DEFINE_IOCTL_SIZED(ioctl_set_fan, 2, 0) {
    if (g_sma2_va == NULL)
        return STATUS_DEVICE_NOT_READY;

    new mode = in[0];
    new level = in[1];

    if (mode != 0 && mode != 1 && mode != 4)
        return STATUS_INVALID_PARAMETER;
    if (level < FAN_LEVEL_MIN || level > FAN_LEVEL_MAX)
        return STATUS_INVALID_PARAMETER;

    new NTSTATUS:st = ec_wter_fan_only(REG_FAN_MODE, mode);
    if (!NT_SUCCESS(st))
        return st;

    return ec_wter_fan_only(REG_FAN_LEVEL, level);
}

/// Check current EC fan state, reset 1s escalation debounce timers while holding
/// a manual/custom curve level, and re-assert target level only if drifted.
///
/// @param in  [0] = target mode: 0 (Zero-RPM), 1 (manual), or 4 (EC Auto)
///            [1] = target level: 0..10
/// @param in_size Must be 2
/// @param out [0] = 1 if target mode/level was written, 0 if already holding
///            [1] = previous 0x0A19 value observed
///            [2] = previous 0x0A18 value observed
///            [3] = current gear (0x0A08)
/// @param out_size Must be 4
/// @return An NTSTATUS
DEFINE_IOCTL_SIZED(ioctl_sync_fan, 2, 4) {
    if (g_sma2_va == NULL)
        return STATUS_DEVICE_NOT_READY;

    new mode = in[0];
    new level = in[1];

    if (mode != 0 && mode != 1 && mode != 4)
        return STATUS_INVALID_PARAMETER;
    if (level < FAN_LEVEL_MIN || level > FAN_LEVEL_MAX)
        return STATUS_INVALID_PARAMETER;

    new cur_mode = 0, cur_lvl = 0, cur_gear = 0, db_a = 0, db_b = 0;
    new valid = 0;
    new NTSTATUS:st = STATUS_DEVICE_BUSY;

    for (new attempt = 0; attempt < MAX_SMA2_RETRIES; attempt++) {
        st = ec_rder_fan_only(REG_FAN_MODE, cur_mode);
        if (!NT_SUCCESS(st)) { microsleep(RETRY_BACKOFF_US); continue; }
        st = ec_rder_fan_only(REG_FAN_LEVEL, cur_lvl);
        if (!NT_SUCCESS(st)) { microsleep(RETRY_BACKOFF_US); continue; }
        st = ec_rder_fan_only(REG_FAN_GEAR_CUR, cur_gear);
        if (!NT_SUCCESS(st)) { microsleep(RETRY_BACKOFF_US); continue; }

        if (mode == 0 || mode == 1) {
            st = ec_rder_fan_only(REG_DEBOUNCE_A, db_a);
            if (!NT_SUCCESS(st)) { microsleep(RETRY_BACKOFF_US); continue; }
            st = ec_rder_fan_only(REG_DEBOUNCE_B, db_b);
            if (!NT_SUCCESS(st)) { microsleep(RETRY_BACKOFF_US); continue; }
        } else {
            db_a = 0;
            db_b = 0;
        }

        if (cur_mode <= 4 && cur_lvl <= 10 && cur_gear <= 10 && db_a <= 30 && db_b <= 30) {
            valid = 1;
            break;
        }
        microsleep(RETRY_BACKOFF_US);
    }

    if (!valid)
        return STATUS_DEVICE_BUSY;

    if (mode == 0 || mode == 1) {
        if (db_a != 0) {
            st = ec_wter_fan_only(REG_DEBOUNCE_A, 0);
            if (!NT_SUCCESS(st)) return st;
        }
        if (db_b != 0) {
            st = ec_wter_fan_only(REG_DEBOUNCE_B, 0);
            if (!NT_SUCCESS(st)) return st;
        }
    }

    out[0] = 0;
    out[1] = cur_mode;
    out[2] = cur_lvl;
    out[3] = cur_gear;

    new need_write = 0;
    if (mode == 0) {
        if (cur_mode != 0 || cur_lvl != 0 || cur_gear != 0)
            need_write = 1;
    } else if (mode == 1) {
        if (cur_lvl != level || cur_mode == 0)
            need_write = 1;
    } else {
        if (cur_mode != 4)
            need_write = 1;
    }

    if (need_write) {
        for (new w = 0; w < 2; w++) {
            st = ec_wter_fan_only(REG_FAN_MODE, mode);
            if (!NT_SUCCESS(st)) return st;
            st = ec_wter_fan_only(REG_FAN_LEVEL, level);
            if (!NT_SUCCESS(st)) return st;

            new chk_lvl = 0;
            if (NT_SUCCESS(ec_rder_fan_only(REG_FAN_LEVEL, chk_lvl)) && chk_lvl == level)
                break;
            microsleep(RETRY_BACKOFF_US);
        }
        out[0] = 1;
    }

    return STATUS_SUCCESS;
}

NTSTATUS:reject_load() {
    if (g_sma2_va != NULL) {
        io_space_unmap(g_sma2_va, SMA2_SIZE);
        g_sma2_va = NULL;
    }
    return STATUS_NOT_SUPPORTED;
}

NTSTATUS:main() {
    if (get_arch() != ARCH_X64)
        return STATUS_NOT_SUPPORTED;
    if (get_cpu_vendor() != CpuVendor_AMD)
        return STATUS_NOT_SUPPORTED;
    if (!is_honor_brn_hxx()) {
        debug_print("HonorBrnFan: unsupported platform, declining\n");
        return STATUS_NOT_SUPPORTED;
    }

    g_sma2_va = io_space_map(SMA2_PHYS, SMA2_SIZE);
    if (g_sma2_va == NULL)
        return STATUS_INSUFFICIENT_RESOURCES;

    new probe = 0;
    new NTSTATUS:st = virtual_read_byte(g_sma2_va + SMA2_CMDB, probe);
    if (!NT_SUCCESS(st) || (probe & 0xFF) == 0xFF) {
        debug_print("HonorBrnFan: SMA2 unreadable or 0xFF, declining\n");
        return reject_load();
    }

    debug_print("HonorBrnFan: loaded on HONOR BRN-HXX\n");
    return STATUS_SUCCESS;
}

public NTSTATUS:unload() {
    if (g_sma2_va != NULL) {
        io_space_unmap(g_sma2_va, SMA2_SIZE);
        g_sma2_va = NULL;
    }
    return STATUS_SUCCESS;
}
