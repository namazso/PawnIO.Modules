//  PawnIO Modules - Modules for various hardware to be used with PawnIO.
//  Copyright (C) 2026  Celso Naemen <180766906+celsonaemen@users.noreply.github.com>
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

#define MSR_POWER_CTL                    0x000001FC
#define MSR_IA32_THERM_STATUS            0x0000019C
#define MSR_PACKAGE_THERM_STATUS         0x000001B1
#define MSR_CORE_PERF_LIMIT_REASONS      0x0000064F

// MSR_POWER_CTL
#define ENABLE_BIDIR_PROCHOT             (1 << 0)
// Documented as VR_THERM_ALERT_DISABLE_LOCK only for CPUID signature 06_AAH
// (Meteor Lake) in Intel SDM Vol. 4. Never interpret it on any other model.
#define VR_THERM_ALERT_DISABLE_LOCK      (1 << 23)
#define MODEL_METEOR_LAKE                0xAA

// IA32_THERM_STATUS / IA32_PACKAGE_THERM_STATUS
#define THERM_STATUS                     (1 << 0)
#define THERM_STATUS_LOG                 (1 << 1)
#define THERM_PROCHOT_EVENT              (1 << 2)
#define THERM_PROCHOT_LOG                (1 << 3)

// Log bits that are "read/write 0 to clear". Only the ones that currently read
// as 1 are ever written back as 1, so a bit this CPU does not implement is
// never written with a 1. Package status also carries the HFI status bit (26),
// which is cleared by a 0 write and must be preserved (see Linux therm_throt).
#define THERM_CORE_LOG_MASK              ((1 << 1) | (1 << 3) | (1 << 5) | (1 << 7) | (1 << 9) | (1 << 11) | (1 << 13) | (1 << 15))
#define THERM_PKG_LOG_MASK               ((1 << 1) | (1 << 3) | (1 << 5) | (1 << 7) | (1 << 9) | (1 << 11) | (1 << 26))
// Cascade Lake erratum SKZ57: writing 1 to these may fault.
#define THERM_ERRATUM_SKZ57_BITS         ((1 << 13) | (1 << 15))

// MSR_CORE_PERF_LIMIT_REASONS
#define PERF_LIMIT_PROCHOT_STATUS        (1 << 0)
#define PERF_LIMIT_PROCHOT_LOG           (1 << 16)
#define PERF_LIMIT_LOG_MASK              0xFFFF0000

// ioctl_clear_prochot_log selection flags
#define CLEAR_PROCHOT_LOG                (1 << 0)
#define CLEAR_THERMAL_STATUS_LOG         (1 << 1)
#define CLEAR_PERF_LIMIT_PROCHOT_LOG     (1 << 2)
#define CLEAR_ALL_KNOWN                  (CLEAR_PROCHOT_LOG | CLEAR_THERMAL_STATUS_LOG | CLEAR_PERF_LIMIT_PROCHOT_LOG)

// Response / lock encodings reported to callers
#define RESPONSE_IGNORE                  0
#define RESPONSE_ENABLED                 1
#define RESPONSE_MIXED                   2
#define LOCK_UNLOCKED                    0
#define LOCK_LOCKED                      1
#define LOCK_UNKNOWN                     2

// Operation selector for apply_response()
#define OP_SET_OFF                       0
#define OP_SET_ON                        1
#define OP_RESTORE                       2

#define MAX_CPUS                         256

new g_fms = 0;
new g_cpu_count = 0;
new bool:g_has_package_thermal = false;
new g_original_enabled[MAX_CPUS];
new bool:g_original_saved = false;
new bool:g_restore_on_unload = true;

bool:lock_bit_documented() {
    return cpu_fms_family(g_fms) == 0x06 && cpu_fms_model(g_fms) == MODEL_METEOR_LAKE;
}

get_lock_state(power_ctl) {
    if (!lock_bit_documented())
        return LOCK_UNKNOWN;
    return (power_ctl & VR_THERM_ALERT_DISABLE_LOCK) != 0 ? LOCK_LOCKED : LOCK_UNLOCKED;
}

response_aggregate(enabled_count) {
    if (enabled_count == 0)
        return RESPONSE_IGNORE;
    if (enabled_count == g_cpu_count)
        return RESPONSE_ENABLED;
    return RESPONSE_MIXED;
}

// Change ENABLE_BIDIR_PROCHOT on the CPU the caller is currently pinned to.
//
// Returns STATUS_ACCESS_DENIED when the transition is refused because of a
// documented lock (Meteor Lake bit 23) so callers can tell it apart from a
// write that was silently ignored (STATUS_UNSUCCESSFUL).
NTSTATUS:set_response_on_current_cpu(bool:enabled, &readback) {
    new current = 0;
    new NTSTATUS:status = msr_read(MSR_POWER_CTL, current);
    if (!NT_SUCCESS(status))
        return status;

    new bool:is_enabled = (current & ENABLE_BIDIR_PROCHOT) != 0;
    if (is_enabled == enabled) {
        readback = current;
        return STATUS_SUCCESS;
    }

    if (get_lock_state(current) == LOCK_LOCKED)
        return STATUS_ACCESS_DENIED;

    new requested = enabled
        ? current | ENABLE_BIDIR_PROCHOT
        : current & ~ENABLE_BIDIR_PROCHOT;

    status = msr_write(MSR_POWER_CTL, requested);
    if (!NT_SUCCESS(status))
        return status;

    status = msr_read(MSR_POWER_CTL, readback);
    if (!NT_SUCCESS(status))
        return status;

    if (((readback & ENABLE_BIDIR_PROCHOT) != 0) != enabled)
        return STATUS_UNSUCCESSFUL;

    return STATUS_SUCCESS;
}

// Apply a response change to every logical processor.
//
// MSR_POWER_CTL is documented as package scope in one SDM table and core scope
// in another, so every logical processor is written. Set operations stop at the
// first failure (the state may then be partially applied; the status ioctl
// reports it as MIXED). Restore keeps going so one failure does not leave other
// processors unrestored.
//
// @param first_raw Receives the verified MSR_POWER_CTL of logical processor 0
NTSTATUS:apply_response(op, &first_raw) {
    new NTSTATUS:result = STATUS_SUCCESS;

    for (new cpu = 0; cpu < g_cpu_count; cpu++) {
        new old[2];
        new NTSTATUS:status = cpu_set_affinity(cpu, old);
        if (!NT_SUCCESS(status)) {
            if (NT_SUCCESS(result))
                result = status;
            if (op == OP_RESTORE)
                continue;
            break;
        }

        new bool:target = false;
        if (op == OP_SET_ON)
            target = true;
        else if (op == OP_RESTORE)
            target = g_original_enabled[cpu] != 0;

        new readback = 0;
        status = set_response_on_current_cpu(target, readback);
        if (cpu == 0)
            first_raw = readback;

        new NTSTATUS:restore_status = cpu_restore_affinity(old);

        if (!NT_SUCCESS(status)) {
            if (NT_SUCCESS(result))
                result = status;
            if (op != OP_RESTORE)
                break;
        } else if (!NT_SUCCESS(restore_status) && NT_SUCCESS(result)) {
            result = restore_status;
        }
    }

    return result;
}

// Clear one "write 0 to clear" log bit of a thermal-style MSR.
//
// Only log bits that currently read as 1 are written back as 1 (so a bit this
// CPU does not implement is never written with a 1), and the selected log bit
// is written as 0. Nothing is written when the log bit is already clear.
//
// @param was_set Incremented when the log bit was set before clearing
// @param asserted Set to 1 when the live status bit is still asserted afterwards
//                 (the log is then expected to latch again, which is not a failure)
NTSTATUS:clear_log_bit(msr, preserve_mask, log_bit, status_bit, &was_set, &asserted) {
    new value = 0;
    new NTSTATUS:status = msr_read(msr, value);
    if (!NT_SUCCESS(status))
        return status;

    if ((value & log_bit) == 0) {
        if ((value & status_bit) != 0)
            asserted = 1;
        return STATUS_SUCCESS;
    }

    was_set++;

    new write_value = (value & preserve_mask) & ~log_bit;
    status = msr_write(msr, write_value);
    if (!NT_SUCCESS(status) && (write_value & THERM_ERRATUM_SKZ57_BITS) != 0)
        status = msr_write(msr, write_value & ~THERM_ERRATUM_SKZ57_BITS);
    if (!NT_SUCCESS(status))
        return status;

    status = msr_read(msr, value);
    if (!NT_SUCCESS(status))
        return status;

    if ((value & status_bit) != 0)
        asserted = 1;

    // Still latched while the signal is no longer asserted: the clear did not take.
    if ((value & log_bit) != 0 && (value & status_bit) == 0)
        return STATUS_UNSUCCESSFUL;

    return STATUS_SUCCESS;
}

/// Read the bi-directional PROCHOT response, lock state and thermal status.
///
/// The response is read on every logical processor.
///
/// @param in Unused
/// @param in_size Must be 0
/// @param out [0] = current response (0 = all ignore external PROCHOT, 1 = all respond, 2 = mixed)
///            [1] = response captured when the module loaded (same encoding)
///            [2] = raw MSR_POWER_CTL of logical processor 0
///            [3] = raw IA32_THERM_STATUS of logical processor 0
///            [4] = raw IA32_PACKAGE_THERM_STATUS of logical processor 0 (0 if unsupported)
///            [5] = lock state (0 = unlocked, 1 = locked on at least one processor,
///                  2 = unknown: the lock bit is only documented for CPUID 06_AAH)
///            [6] = number of logical processors whose core PROCHOT log is set
///            [7] = raw MSR_CORE_PERF_LIMIT_REASONS of logical processor 0 (0 if unsupported)
///            [8] = flags: bit 0 = package thermal MSR present,
///                         bit 1 = MSR_CORE_PERF_LIMIT_REASONS readable
///            [9] = number of logical processors
/// @param out_size Must be 10
/// @return An NTSTATUS
DEFINE_IOCTL_SIZED(ioctl_bidir_prochot_status, 0, 10) {
    new enabled_count = 0;
    new prochot_log_count = 0;
    new lock = lock_bit_documented() ? LOCK_UNLOCKED : LOCK_UNKNOWN;
    new perf_supported = 0;
    new NTSTATUS:result = STATUS_SUCCESS;

    for (new cpu = 0; cpu < g_cpu_count; cpu++) {
        new old[2];
        new NTSTATUS:status = cpu_set_affinity(cpu, old);
        if (!NT_SUCCESS(status)) {
            result = status;
            break;
        }

        new power_ctl = 0;
        new core_thermal = 0;
        new package_thermal = 0;
        new perf_limit = 0;

        status = msr_read(MSR_POWER_CTL, power_ctl);
        if (NT_SUCCESS(status))
            status = msr_read(MSR_IA32_THERM_STATUS, core_thermal);
        if (NT_SUCCESS(status) && g_has_package_thermal)
            status = msr_read(MSR_PACKAGE_THERM_STATUS, package_thermal);

        new NTSTATUS:perf_status = msr_read(MSR_CORE_PERF_LIMIT_REASONS, perf_limit);

        new NTSTATUS:restore_status = cpu_restore_affinity(old);

        if (!NT_SUCCESS(status)) {
            result = status;
            break;
        }
        if (!NT_SUCCESS(restore_status)) {
            result = restore_status;
            break;
        }

        if ((power_ctl & ENABLE_BIDIR_PROCHOT) != 0)
            enabled_count++;
        if ((core_thermal & THERM_PROCHOT_LOG) != 0)
            prochot_log_count++;
        if (get_lock_state(power_ctl) == LOCK_LOCKED)
            lock = LOCK_LOCKED;
        if (NT_SUCCESS(perf_status))
            perf_supported = 1;

        if (cpu == 0) {
            out[2] = power_ctl;
            out[3] = core_thermal;
            out[4] = package_thermal;
            out[7] = NT_SUCCESS(perf_status) ? perf_limit : 0;
        }
    }

    if (!NT_SUCCESS(result))
        return result;

    new original_count = 0;
    for (new i = 0; i < g_cpu_count; i++)
        if (g_original_enabled[i] != 0)
            original_count++;

    out[0] = response_aggregate(enabled_count);
    out[1] = response_aggregate(original_count);
    out[5] = lock;
    out[6] = prochot_log_count;
    out[8] = (g_has_package_thermal ? 1 : 0) | (perf_supported << 1);
    out[9] = g_cpu_count;
    return STATUS_SUCCESS;
}

/// Enable or disable the CPU response to an externally asserted PROCHOT input.
///
/// This changes only ENABLE_BIDIR_PROCHOT in MSR_POWER_CTL, on every logical
/// processor. It does not disable the processor's internal thermal monitor or
/// THERMTRIP protection.
///
/// @param in [0] = requested response state (0 = ignore, 1 = respond)
/// @param in_size Must be 1
/// @param out [0] = verified response (0 = all ignore, 1 = all respond)
///            [1] = verified raw MSR_POWER_CTL of logical processor 0
/// @param out_size Must be 2
/// @return An NTSTATUS
/// @retval STATUS_ACCESS_DENIED The transition is refused by a documented lock
/// @retval STATUS_UNSUCCESSFUL The write was accepted but did not change the bit
/// @warning Disabling the response removes protection requested by other platform components.
DEFINE_IOCTL_SIZED(ioctl_set_bidir_prochot, 1, 2) {
    if (in[0] != 0 && in[0] != 1)
        return STATUS_INVALID_PARAMETER;

    new first_raw = 0;
    new NTSTATUS:status = apply_response(in[0] != 0 ? OP_SET_ON : OP_SET_OFF, first_raw);
    if (!NT_SUCCESS(status))
        return status;

    out[0] = in[0];
    out[1] = first_raw;
    return STATUS_SUCCESS;
}

/// Disable the CPU response to external PROCHOT and keep it disabled on unload.
///
/// Same as ioctl_set_bidir_prochot with 0, but afterwards unloading the module
/// intentionally preserves the disabled state. That preservation stays in effect
/// until ioctl_restore_bidir_prochot is called, even if ioctl_set_bidir_prochot
/// is used in between. Firmware or a processor reset
/// may initialize the MSR again, so callers that require this policy across
/// boots must reapply it.
///
/// @param in Unused
/// @param in_size Must be 0
/// @param out [0] = verified response (0 = all ignore external input)
///            [1] = verified raw MSR_POWER_CTL of logical processor 0
/// @param out_size Must be 2
/// @return An NTSTATUS
/// @warning Disabling the response removes protection requested by other platform components.
DEFINE_IOCTL_SIZED(ioctl_keep_bidir_off, 0, 2) {
    new first_raw = 0;
    new NTSTATUS:status = apply_response(OP_SET_OFF, first_raw);
    if (!NT_SUCCESS(status))
        return status;

    g_restore_on_unload = false;
    out[0] = RESPONSE_IGNORE;
    out[1] = first_raw;
    return STATUS_SUCCESS;
}

/// Restore the per-processor response state saved at module load and restore
/// the normal unload behavior.
///
/// @param in Unused
/// @param in_size Must be 0
/// @param out [0] = verified response (0 = all ignore, 1 = all respond, 2 = mixed,
///                  which is the correct result if processors differed at load)
///            [1] = verified raw MSR_POWER_CTL of logical processor 0
/// @param out_size Must be 2
/// @return An NTSTATUS
DEFINE_IOCTL_SIZED(ioctl_restore_bidir_prochot, 0, 2) {
    if (!g_original_saved)
        return STATUS_DEVICE_NOT_READY;

    new first_raw = 0;
    new NTSTATUS:status = apply_response(OP_RESTORE, first_raw);
    if (!NT_SUCCESS(status))
        return status;

    new original_count = 0;
    for (new i = 0; i < g_cpu_count; i++)
        if (g_original_enabled[i] != 0)
            original_count++;

    g_restore_on_unload = true;
    out[0] = response_aggregate(original_count);
    out[1] = first_raw;
    return STATUS_SUCCESS;
}

/// Clear latched PROCHOT-related log bits without touching MSR_POWER_CTL.
///
/// This works whether or not ENABLE_BIDIR_PROCHOT can be changed, because it
/// only writes the "write 0 to clear" log bits. Every other log bit that is
/// currently set is written back unchanged. It runs on every logical processor
/// (the package register is written once per processor, which is idempotent).
///
/// If PROCHOT is still being asserted the log will latch again immediately;
/// that is reported in the flags and is not an error.
///
/// @param in [0] = what to clear, OR of:
///             1 = PROCHOT#/FORCEPR# log (bit 3) in IA32_THERM_STATUS and
///                 IA32_PACKAGE_THERM_STATUS
///             2 = thermal status log (bit 1) in the same two registers
///             4 = PROCHOT log (bit 16) in MSR_CORE_PERF_LIMIT_REASONS, if readable
/// @param in_size Must be 1
/// @param out [0] = number of logical processors processed
///            [1] = flags after clearing: bit 0 = core PROCHOT still asserted on any processor,
///                  bit 1 = package PROCHOT still asserted, bit 2 = perf limit register readable,
///                  bit 3 = perf limit PROCHOT still asserted
///            [2] = number of processors where a selected core log was set before clearing
///            [3] = number of times a selected package log was found set before clearing
///                  (the package register is shared, so this is normally 1 per package, not per processor)
/// @param out_size Must be 4
/// @return An NTSTATUS
/// @retval STATUS_INVALID_PARAMETER in[0] is zero or contains unknown bits
/// @retval STATUS_UNSUCCESSFUL A selected log stayed set although its signal is not asserted
DEFINE_IOCTL_SIZED(ioctl_clear_prochot_log, 1, 4) {
    if (in[0] == 0 || (in[0] & ~CLEAR_ALL_KNOWN) != 0)
        return STATUS_INVALID_PARAMETER;

    new want_prochot = (in[0] & CLEAR_PROCHOT_LOG) != 0;
    new want_thermal = (in[0] & CLEAR_THERMAL_STATUS_LOG) != 0;
    new want_perf = (in[0] & CLEAR_PERF_LIMIT_PROCHOT_LOG) != 0;

    new core_was_set = 0;
    new pkg_was_set = 0;
    new flags = 0;
    new NTSTATUS:result = STATUS_SUCCESS;
    new processed = 0;

    for (new cpu = 0; cpu < g_cpu_count; cpu++) {
        new old[2];
        new NTSTATUS:status = cpu_set_affinity(cpu, old);
        if (!NT_SUCCESS(status)) {
            result = status;
            break;
        }

        new asserted_core = 0;
        new asserted_pkg = 0;
        new asserted_perf = 0;

        if (want_prochot)
            status = clear_log_bit(MSR_IA32_THERM_STATUS, THERM_CORE_LOG_MASK,
                THERM_PROCHOT_LOG, THERM_PROCHOT_EVENT, core_was_set, asserted_core);
        if (NT_SUCCESS(status) && want_thermal)
            status = clear_log_bit(MSR_IA32_THERM_STATUS, THERM_CORE_LOG_MASK,
                THERM_STATUS_LOG, THERM_STATUS, core_was_set, asserted_core);

        if (NT_SUCCESS(status) && g_has_package_thermal) {
            if (want_prochot)
                status = clear_log_bit(MSR_PACKAGE_THERM_STATUS, THERM_PKG_LOG_MASK,
                    THERM_PROCHOT_LOG, THERM_PROCHOT_EVENT, pkg_was_set, asserted_pkg);
            if (NT_SUCCESS(status) && want_thermal)
                status = clear_log_bit(MSR_PACKAGE_THERM_STATUS, THERM_PKG_LOG_MASK,
                    THERM_STATUS_LOG, THERM_STATUS, pkg_was_set, asserted_pkg);
        }

        if (NT_SUCCESS(status) && want_perf) {
            new probe = 0;
            // Not every CPU has this register; an unreadable one is skipped, not an error.
            if (NT_SUCCESS(msr_read(MSR_CORE_PERF_LIMIT_REASONS, probe))) {
                flags |= (1 << 2);
                new unused = 0;
                status = clear_log_bit(MSR_CORE_PERF_LIMIT_REASONS, PERF_LIMIT_LOG_MASK,
                    PERF_LIMIT_PROCHOT_LOG, PERF_LIMIT_PROCHOT_STATUS, unused, asserted_perf);
            }
        }

        new NTSTATUS:restore_status = cpu_restore_affinity(old);

        if (asserted_core != 0)
            flags |= (1 << 0);
        if (asserted_pkg != 0)
            flags |= (1 << 1);
        if (asserted_perf != 0)
            flags |= (1 << 3);

        if (!NT_SUCCESS(status)) {
            result = status;
            break;
        }
        if (!NT_SUCCESS(restore_status)) {
            result = restore_status;
            break;
        }

        processed++;
    }

    if (!NT_SUCCESS(result))
        return result;

    out[0] = processed;
    out[1] = flags;
    out[2] = core_was_set;
    out[3] = pkg_was_set;
    return STATUS_SUCCESS;
}

NTSTATUS:main() {
    if (get_arch() != ARCH_X64 || get_cpu_vendor() != CpuVendor_Intel)
        return STATUS_NOT_SUPPORTED;

    // Deliberately limited to family 6 (the only family this was designed and
    // reviewed for). Newer Intel families, such as the 0x18 used by IntelMCHBAR.p
    // for Nova Lake, are rejected until they are validated.
    g_fms = get_cpu_fms();
    if (cpu_fms_family(g_fms) != 0x06)
        return STATUS_NOT_SUPPORTED;

    g_cpu_count = cpu_count();
    if (g_cpu_count < 1 || g_cpu_count > MAX_CPUS)
        return STATUS_NOT_SUPPORTED;

    new leaf[4];
    cpuid(0, 0, leaf);
    if (leaf[0] < 6)
        return STATUS_NOT_SUPPORTED;

    // CPUID.06H:EAX[6] = Package Thermal Management (IA32_PACKAGE_THERM_STATUS)
    cpuid(6, 0, leaf);
    g_has_package_thermal = ((leaf[0] >> 6) & 1) != 0;

    for (new cpu = 0; cpu < g_cpu_count; cpu++) {
        new old[2];
        new NTSTATUS:status = cpu_set_affinity(cpu, old);
        if (!NT_SUCCESS(status))
            return status;

        new power_ctl = 0;
        status = msr_read(MSR_POWER_CTL, power_ctl);
        new NTSTATUS:restore_status = cpu_restore_affinity(old);
        if (!NT_SUCCESS(status))
            return status;
        if (!NT_SUCCESS(restore_status))
            return restore_status;

        g_original_enabled[cpu] = (power_ctl & ENABLE_BIDIR_PROCHOT) != 0 ? 1 : 0;
    }

    g_original_saved = true;
    return STATUS_SUCCESS;
}

public NTSTATUS:unload() {
    if (!g_original_saved || !g_restore_on_unload)
        return STATUS_SUCCESS;

    new first_raw = 0;
    new NTSTATUS:status = apply_response(OP_RESTORE, first_raw);
    if (NT_SUCCESS(status))
        g_original_saved = false;

    return status;
}
