
//  PawnIO Modules - Modules for various hardware to be used with PawnIO.
//  Copyright (C) 2026 namazso <admin@namazso.eu>
//
//  This library is free software; you can redistribute it and/or
//  modify it under the terms of the GNU Lesser General Public
//  License as published by the Free Software Foundation; either
//  version 2.1 of the License, or (at your option) any later version.
//
//  This library is distributed in the hope that it will be useful,
//  but WITHOUT ANY WARRANTY; without even the implied warranty of
//  MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE. See the GNU
//  Lesser General Public License for more details.
//
//  You should have received a copy of the GNU Lesser General Public
//  License along with this library; if not, write to the Free Software
//  Foundation, Inc., 51 Franklin Street, Fifth Floor, Boston, MA 02110-1301 USA
//
//  SPDX-License-Identifier: LGPL-2.1-or-later

#include <pawnio.inc>

// PC speaker and Intel 8254 static clock-gating management.
//
// Exports:
//   ioctl_batch
//   ioctl_is_pit_wakeup_needed
//   ioctl_wakeup_pit

// ============================================================
// PC speaker registers
// ============================================================

const PORT_PIT_CH2 = 0x42;
const PORT_PIT_MODE = 0x43;
const PORT_PPI_B = 0x61;

const PPI_B_TIMER2_GATE = BIT(0);
const PPI_B_SPEAKER_EN = BIT(1);

const PPI_B_WRITE_MASK =
    PPI_B_TIMER2_GATE | PPI_B_SPEAKER_EN;

const PIT_SC_MASK = 0xC0;
const PIT_SC_CH2 = 0x80;
const PIT_SC_READBACK = 0xC0;

const PIT_RB_RESERVED = BIT(0);
const PIT_RB_CNT0 = BIT(1);
const PIT_RB_CNT1 = BIT(2);
const PIT_RB_CNT2 = BIT(3);

// ============================================================
// Speaker command encoding
// ============================================================

const CMD_OPCODE_SHIFT = 56;
const CMD_PAYLOAD_MASK = 0x00FFFFFFFFFFFFFF;

const OP_NOP = 0x00;
const OP_PIT_MODE = 0x01;
const OP_PIT_CH2_COUNT = 0x02;
const OP_PIT_CH2_WRITE = 0x03;
const OP_PIT_CH2_READ = 0x04;
const OP_PPI_WRITE = 0x05;
const OP_PPI_READ = 0x06;
const OP_STALL = 0x07;

const MAX_BATCH_COMMANDS = 64;

const MAX_STALL_PER_CMD_US = 50;
const MAX_STALL_PER_BATCH_US = 1000;

// ============================================================
// Intel PCI configuration
// ============================================================

const PCI_VENDOR_INTEL = 0x8086;

const PCH_BUS = 0;
const PCH_DEVICE = 31;

const PCH_FUNCTION_LPC = 0;
const PCH_FUNCTION_P2SB = 1;

const PCI_REG_DIDVID = 0x00;
const PCI_REG_COMMAND = 0x04;
const PCI_REG_SBREG_BAR = 0x10;
const PCI_REG_SBREG_BARH = 0x14;

const PCI_COMMAND_MEMORY = BIT(1);

// ============================================================
// Supported CPU models
// ============================================================

const INTEL_FAMILY_CORE = 0x06;

const CPU_ALDERLAKE_S = 0x97;
const CPU_ALDERLAKE_P = 0x9A;

const CPU_RAPTORLAKE = 0xB7;
const CPU_RAPTORLAKE_P = 0xBA;
const CPU_RAPTORLAKE_S = 0xBF;

// ============================================================
// Supported LPC/eSPI device IDs
// ============================================================

// Alder Lake mobile PCH.
const PCH_ADL_P = 0x5182;

// Intel 600-series desktop PCH.
const PCH_Q670 = 0x7A83;
const PCH_Z690 = 0x7A84;
const PCH_H670 = 0x7A85;
const PCH_B660 = 0x7A86;
const PCH_H610 = 0x7A87;
const PCH_W680 = 0x7A88;

// Intel 600-series mobile HX PCH.
const PCH_HM670 = 0x7A8C;
const PCH_WM690 = 0x7A8D;

// Intel 700-series desktop PCH.
const PCH_Z790 = 0x7A04;
const PCH_H770 = 0x7A05;
const PCH_B760 = 0x7A06;

// Intel 700-series mobile HX PCH.
const PCH_HM770 = 0x7A0C;
const PCH_WM790 = 0x7A0D;

// ============================================================
// Expected P2SB bridge identifiers
// ============================================================

const P2SB_ADL_P = 0x51A0;
const P2SB_600 = 0x7AA0;
const P2SB_700 = 0x7A20;

// ============================================================
// Intel PCR register layouts
// ============================================================

const PCR_BASE_MOBILE = 0xFD000000;
const PCR_BASE_DESKTOP = 0xE0000000;

const PCR_PID_ITSS_ADL_RPL = 0xC4;
const PCR_OFFSET_ITSSPRC = 0x3300;

// ITSS Power Reduction Control.
//
// Bit 2: 8254 Static Clock Gating Enable.
//
// 0: static clock gating disabled.
// 1: 8254 timer statically disabled.

const ITSSPRC_CGE8254 = BIT(2);

const MMIO_PAGE_SIZE = 0x1000;

// ============================================================
// Platform descriptor
// ============================================================

enum PitPlatform {
    PIT_PLATFORM_UNKNOWN = 0,
    PIT_PLATFORM_ADL_MOBILE,
    PIT_PLATFORM_600_DESKTOP,
    PIT_PLATFORM_700_DESKTOP
};

// ============================================================
// CPU model validation
// ============================================================

bool:is_mobile_cpu_model(model) {
    switch (model) {
        case CPU_ALDERLAKE_P,
             CPU_RAPTORLAKE_P: {
            return true;
        }
    }

    return false;
}

bool:is_desktop_cpu_model(model) {
    switch (model) {
        case CPU_ALDERLAKE_S,
             CPU_RAPTORLAKE,
             CPU_RAPTORLAKE_S: {
            return true;
        }
    }

    return false;
}

// ============================================================
// PCH identification
// ============================================================

PitPlatform:classify_pch(device_id) {
    switch (device_id) {
        case PCH_ADL_P: {
            return PIT_PLATFORM_ADL_MOBILE;
        }

        case PCH_Q670,
             PCH_Z690,
             PCH_H670,
             PCH_B660,
             PCH_H610,
             PCH_W680,
             PCH_HM670,
             PCH_WM690: {
            return PIT_PLATFORM_600_DESKTOP;
        }

        case PCH_Z790,
             PCH_H770,
             PCH_B760,
             PCH_HM770,
             PCH_WM790: {
            return PIT_PLATFORM_700_DESKTOP;
        }
    }

    return PIT_PLATFORM_UNKNOWN;
}

// ============================================================
// PCI read helper
// ============================================================

NTSTATUS:read_pch_config(
    function,
    offset,
    &value
) {
    value = 0;

    new NTSTATUS:status = pci_config_read_dword(
        PCH_BUS,
        PCH_DEVICE,
        function,
        offset,
        value
    );

    if (!NT_SUCCESS(status))
        return status;

    value &= 0xFFFFFFFF;

    if (value == 0xFFFFFFFF)
        return STATUS_DEVICE_NOT_READY;

    return STATUS_SUCCESS;
}

// ============================================================
// Validate Intel CPU and PCH
// ============================================================

/// Determine whether the current platform has an explicitly
/// supported Intel static clock-gating layout.
///
/// Unsupported platforms are rejected.
///
/// No PCI or MMIO addresses are accepted from user mode.

NTSTATUS:detect_pit_platform(
    &expected_p2sb,
    &expected_pcr_base,
    &itss_pid,
    &itssprc_offset
) {
    expected_p2sb = 0;
    expected_pcr_base = 0;
    itss_pid = 0;
    itssprc_offset = 0;

    if (get_arch() != ARCH_X64)
        return STATUS_NOT_SUPPORTED;

    if (get_cpu_vendor() != CpuVendor_Intel)
        return STATUS_NOT_SUPPORTED;

    new fms = get_cpu_fms();

    new family = cpu_fms_family(fms);
    new model = cpu_fms_model(fms);

    if (family != INTEL_FAMILY_CORE)
        return STATUS_NOT_SUPPORTED;

    new didvid = 0;

    new NTSTATUS:status = read_pch_config(
        PCH_FUNCTION_LPC,
        PCI_REG_DIDVID,
        didvid
    );

    if (!NT_SUCCESS(status))
        return status;

    if (didvid == 0)
        return STATUS_DEVICE_NOT_READY;

    new vendor_id =
        didvid & 0xFFFF;

    new device_id =
        (didvid >>> 16) & 0xFFFF;

    // Strict Intel PCI vendor validation.
    if (vendor_id != PCI_VENDOR_INTEL)
        return STATUS_NOT_SUPPORTED;

    new PitPlatform:platform =
        classify_pch(device_id);

    switch (platform) {
        case PIT_PLATFORM_ADL_MOBILE: {
            if (!is_mobile_cpu_model(model))
                return STATUS_NOT_SUPPORTED;

            expected_p2sb =
                P2SB_ADL_P;

            expected_pcr_base =
                PCR_BASE_MOBILE;
        }

        case PIT_PLATFORM_600_DESKTOP: {
            if (!is_desktop_cpu_model(model))
                return STATUS_NOT_SUPPORTED;

            expected_p2sb =
                P2SB_600;

            expected_pcr_base =
                PCR_BASE_DESKTOP;
        }

        case PIT_PLATFORM_700_DESKTOP: {
            if (!is_desktop_cpu_model(model))
                return STATUS_NOT_SUPPORTED;

            expected_p2sb =
                P2SB_700;

            expected_pcr_base =
                PCR_BASE_DESKTOP;
        }

        default: {
            return STATUS_NOT_SUPPORTED;
        }
    }

    itss_pid =
        PCR_PID_ITSS_ADL_RPL;

    itssprc_offset =
        PCR_OFFSET_ITSSPRC;

    debug_print(
        ''PcSpeaker: Intel CPU=%x PCH=%x\n'',
        model,
        device_id
    );

    return STATUS_SUCCESS;
}

// ============================================================
// Calculate PCR address
// ============================================================

stock calculate_pcr_address(
    base,
    pid,
    offset
) {
    return base
        | ((offset & 0x0F0000) << 8)
        | ((pid & 0xFF) << 16)
        | (offset & 0xFFFF);
}

// ============================================================
// Resolve actual ITSSPRC mapping
// ============================================================

/// Validate the P2SB bridge and its currently configured BAR.
///
/// Does not unhide P2SB or modify PCI configuration.

NTSTATUS:resolve_itssprc_address(
    &physical_address
) {
    physical_address = 0;

    new expected_p2sb;
    new expected_pcr_base;
    new itss_pid;
    new itssprc_offset;

    new NTSTATUS:status = detect_pit_platform(
        expected_p2sb,
        expected_pcr_base,
        itss_pid,
        itssprc_offset
    );

    if (!NT_SUCCESS(status))
        return status;

    // Validate P2SB vendor and device.
    new p2sb_didvid = 0;

    status = read_pch_config(
        PCH_FUNCTION_P2SB,
        PCI_REG_DIDVID,
        p2sb_didvid
    );

    if (!NT_SUCCESS(status))
        return status;

    if ((p2sb_didvid & 0xFFFF) !=
        PCI_VENDOR_INTEL)
        return STATUS_NOT_SUPPORTED;

    if (((p2sb_didvid >>> 16) & 0xFFFF) !=
        expected_p2sb)
        return STATUS_NOT_SUPPORTED;

    // Verify that the memory decoder is enabled.
    new command = 0;

    status = read_pch_config(
        PCH_FUNCTION_P2SB,
        PCI_REG_COMMAND,
        command
    );

    if (!NT_SUCCESS(status))
        return status;

    if ((command & PCI_COMMAND_MEMORY) == 0)
        return STATUS_DEVICE_NOT_READY;

    // Read the configured SBREG BAR.
    new bar_low = 0;
    new bar_high = 0;

    status = read_pch_config(
        PCH_FUNCTION_P2SB,
        PCI_REG_SBREG_BAR,
        bar_low
    );

    if (!NT_SUCCESS(status))
        return status;

    status = read_pch_config(
        PCH_FUNCTION_P2SB,
        PCI_REG_SBREG_BARH,
        bar_high
    );

    if (!NT_SUCCESS(status))
        return status;

    // Reject I/O-space BARs.
    if ((bar_low & BIT(0)) != 0)
        return STATUS_NOT_SUPPORTED;

    // Only support validated below-4GB layouts.
    if (bar_high != 0)
        return STATUS_NOT_SUPPORTED;

    new pcr_base =
        bar_low & 0xFFFFFFF0;

    // The actual BAR must match the supported layout.
    if (pcr_base != expected_pcr_base)
        return STATUS_NOT_SUPPORTED;

    physical_address = calculate_pcr_address(
        pcr_base,
        itss_pid,
        itssprc_offset
    );

    debug_print(
        ''PcSpeaker: ITSSPRC physical=%x\n'',
        physical_address
    );

    return STATUS_SUCCESS;
}

// ============================================================
// ITSSPRC clock-gating access
// ============================================================

/// Read ITSSPRC or clear its static PIT clock-gating bit.
///
/// wakeup = false:
///     Read-only operation.
///
/// wakeup = true:
///     Clear CGE8254 if set, then verify.
///
/// Must not be called with interrupts disabled.

NTSTATUS:access_pit_clock(
    bool:wakeup,
    &before,
    &after
) {
    before = 0;
    after = 0;

    new physical_address = 0;

    new NTSTATUS:status =
        resolve_itssprc_address(
            physical_address
        );

    if (!NT_SUCCESS(status))
        return status;

    new page_base =
        physical_address &
        ~(MMIO_PAGE_SIZE - 1);

    new page_offset =
        physical_address &
        (MMIO_PAGE_SIZE - 1);

    new VA:mmio = io_space_map(
        page_base,
        MMIO_PAGE_SIZE
    );

    if (mmio == NULL)
        return STATUS_INSUFFICIENT_RESOURCES;

    new VA:reg =
        mmio + page_offset;

    status = virtual_read_dword(
        reg,
        before
    );

    if (NT_SUCCESS(status)) {
        before &= 0xFFFFFFFF;
        after = before;

        // Reject inaccessible or invalid register reads.
        if (before == 0xFFFFFFFF) {
            status = STATUS_DEVICE_NOT_READY;
        } else if (
            wakeup &&
            (before & ITSSPRC_CGE8254) != 0
        ) {
            // Only clear the documented clock-gating bit.
            new updated =
                before & ~ITSSPRC_CGE8254;

            status = virtual_write_dword(
                reg,
                updated
            );

            if (NT_SUCCESS(status)) {
                status = virtual_read_dword(
                    reg,
                    after
                );

                if (NT_SUCCESS(status)) {
                    after &= 0xFFFFFFFF;

                    if (after == 0xFFFFFFFF) {
                        status =
                            STATUS_DEVICE_NOT_READY;
                    } else if (
                        (after & ITSSPRC_CGE8254) != 0
                    ) {
                        status =
                            STATUS_ACCESS_DENIED;
                    }
                }
            }
        }
    }

    // Release the temporary mapping.
    io_space_unmap(
        mmio,
        MMIO_PAGE_SIZE
    );

    return status;
}

// ============================================================
// IOCTL: Is PIT wake-up needed?
// ============================================================

/// Determine whether static 8254 clock gating is enabled.
///
/// Input:
///     None.
///
/// Output:
///     [0] 0 = wake-up not needed
///         1 = wake-up needed
///
/// Unsupported platforms return STATUS_NOT_SUPPORTED.
/// Inaccessible registers return an error.

DEFINE_IOCTL_SIZED(
    ioctl_is_pit_wakeup_needed,
    0,
    1
) {
    new before = 0;
    new after = 0;

    new NTSTATUS:status =
        access_pit_clock(
            false,
            before,
            after
        );

    if (!NT_SUCCESS(status))
        return status;

    out[0] =
        (before & ITSSPRC_CGE8254) != 0;

    return STATUS_SUCCESS;
}

// ============================================================
// IOCTL: Wake up PIT
// ============================================================

/// Disable static 8254 clock gating.
///
/// Input:
///     None.
///
/// Output:
///     None.
///
/// Returns success if CGE8254 was already clear
/// or was successfully cleared.
///
/// Unsupported or inaccessible platforms return
/// an appropriate error.
///
/// This operation affects all three PIT channels.

DEFINE_IOCTL_SIZED(
    ioctl_wakeup_pit,
    0,
    0
) {
    new before = 0;
    new after = 0;

    new NTSTATUS:status =
        access_pit_clock(
            true,
            before,
            after
        );

    if (!NT_SUCCESS(status))
        return status;

    debug_print(
        ''PcSpeaker: PIT wakeup before=%x after=%x\n'',
        before,
        after
    );

    return STATUS_SUCCESS;
}

// ============================================================
// Original speaker batch helpers
// ============================================================

stock cmd_opcode(cmd) {
    return
        (cmd >>> CMD_OPCODE_SHIFT) & 0xFF;
}

stock cmd_payload(cmd) {
    return cmd & CMD_PAYLOAD_MASK;
}

/// Check whether a mode/command byte affects
/// PIT counter 2 exclusively.

bool:is_pit_command_allowed(value) {
    // Mode set and counter latch share the same
    // counter select field.
    if ((value & PIT_SC_MASK) == PIT_SC_CH2)
        return true;

    // Read-back is permitted only for counter 2.
    if ((value & PIT_SC_MASK) == PIT_SC_READBACK)
        return
            (value & PIT_RB_CNT2) != 0
            && (value & (
                PIT_RB_CNT0 |
                PIT_RB_CNT1
            )) == 0
            && (value & PIT_RB_RESERVED) == 0;

    return false;
}

/// Validate a single command.

NTSTATUS:validate_command(
    cmd,
    &stall_budget
) {
    new op = cmd_opcode(cmd);
    new payload = cmd_payload(cmd);

    switch (op) {
        case OP_NOP,
             OP_PIT_CH2_COUNT,
             OP_PIT_CH2_WRITE,
             OP_PIT_CH2_READ,
             OP_PPI_WRITE,
             OP_PPI_READ: {
            // Payloads are masked during execution.
        }

        case OP_PIT_MODE: {
            if (!is_pit_command_allowed(
                payload & 0xFF
            ))
                return STATUS_ACCESS_DENIED;
        }

        case OP_STALL: {
            new us =
                payload & 0xFFFF;

            if (us > MAX_STALL_PER_CMD_US)
                return STATUS_INVALID_PARAMETER;

            stall_budget += us;

            if (stall_budget > MAX_STALL_PER_BATCH_US)
                return STATUS_INVALID_PARAMETER;
        }

        default: {
            return STATUS_INVALID_PARAMETER;
        }
    }

    return STATUS_SUCCESS;
}

/// Execute a single validated speaker command.

execute_command(cmd) {
    new op = cmd_opcode(cmd);
    new payload = cmd_payload(cmd);

    switch (op) {
        case OP_PIT_MODE: {
            io_out_byte(
                PORT_PIT_MODE,
                payload & 0xFF
            );
        }

        case OP_PIT_CH2_COUNT: {
            io_out_byte(
                PORT_PIT_CH2,
                payload & 0xFF
            );

            io_out_byte(
                PORT_PIT_CH2,
                (payload >>> 8) & 0xFF
            );
        }

        case OP_PIT_CH2_WRITE: {
            io_out_byte(
                PORT_PIT_CH2,
                payload & 0xFF
            );
        }

        case OP_PIT_CH2_READ: {
            return io_in_byte(
                PORT_PIT_CH2
            );
        }

        case OP_PPI_WRITE: {
            new mask =
                (payload >>> 8) &
                PPI_B_WRITE_MASK;

            new value =
                payload & mask;

            new updated =
                (io_in_byte(PORT_PPI_B) & ~mask)
                | value;

            io_out_byte(
                PORT_PPI_B,
                updated
            );

            return updated;
        }

        case OP_PPI_READ: {
            return io_in_byte(
                PORT_PPI_B
            );
        }

        case OP_STALL: {
            microsleep2(
                payload & 0xFFFF
            );
        }
    }

    return 0;
}

// ============================================================
// IOCTL: Speaker command batch
// ============================================================

/// Run a batch of PC speaker commands.
///
/// Each input cell:
///
///     [63:56] opcode
///     [55:0] payload
///
/// Opcode table:
///
/// 0x00 NOP
/// 0x01 PIT_MODE
/// 0x02 PIT_CH2_COUNT
/// 0x03 PIT_CH2_WRITE
/// 0x04 PIT_CH2_READ
/// 0x05 PPI_WRITE
/// 0x06 PPI_READ
/// 0x07 STALL
///
/// PIT_MODE:
///     [7:0] command byte
///
/// PIT_CH2_COUNT:
///     [15:0] divisor
///
/// PIT_CH2_WRITE:
///     [7:0] byte
///
/// PPI_WRITE:
///     [15:8] mask
///     [7:0] value
///
/// STALL:
///     [15:0] microseconds
///
/// All commands are validated before execution.
///
/// Maximum stall:
///     50 microseconds per command.
///     1000 microseconds per batch.
///
/// HalMakeBeep equivalent:
///
///     0x0500_0000_0000_0300
///     0x0100_0000_0000_00B6
///     0x0200_0000_0000_0000 | divisor
///     0x0500_0000_0000_0303
///
/// Silence:
///
///     0x0500_0000_0000_0300
///
/// @param in One command per cell
/// @param in_size Command count, 1 to 64
/// @param out One result per command
/// @param out_size Zero or at least in_size
/// @return NTSTATUS

DEFINE_IOCTL(ioctl_batch) {
    if (in_size < 1)
        return STATUS_BUFFER_TOO_SMALL;

    if (in_size > MAX_BATCH_COMMANDS)
        return STATUS_INVALID_PARAMETER;

    if (out_size != 0 &&
        out_size < in_size)
        return STATUS_BUFFER_TOO_SMALL;

    // Validate all commands before execution.
    new stall_budget = 0;

    for (new i = 0; i < in_size; i++) {
        new NTSTATUS:status =
            validate_command(
                in[i],
                stall_budget
            );

        if (!NT_SUCCESS(status)) {
            debug_print(
                ''PcSpeaker: command %d rejected\n'',
                i
            );

            return status;
        }
    }

    new results[MAX_BATCH_COMMANDS];

    interrupts_disable();

    for (new i = 0; i < in_size; i++) {
        results[i] =
            execute_command(in[i]);
    }

    interrupts_enable();

    if (out_size != 0) {
        copy(
            out,
            results,
            in_size,
            0,
            0,
            out_size
        );
    }

    return STATUS_SUCCESS;
}

// ============================================================
// Module initialization
// ============================================================

NTSTATUS:main() {
    if (get_arch() != ARCH_X64)
        return STATUS_NOT_SUPPORTED;

    // Resolve KeStallExecutionProcessor in advance.
    // OP_STALL executes with interrupts disabled.
    microsleep2(0);

    // Keep normal speaker functionality available
    // on Intel, AMD and other x64 platforms.
    //
    // Intel-specific validation is performed only
    // by the two PIT wake-up IOCTLs.
    //
    // Never modify clock gating automatically.

    return STATUS_SUCCESS;
}
