// SPDX-License-Identifier: LGPL-2.1-or-later
// Intel server iMC telemetry. ABI v1, Haswell-EP register layout.
// Intel Xeon E5 v3 Datasheet Vol. 2: MTR, CHN_TEMP_CFG, DIMMTEMPSTAT.
// Timing candidates: CoreFreq x86_64 HSW_EP_IMC (SNB_EP_IMC).
#include <pawnio.inc>

#define ABI_VERSION 1
#define LAYOUT_HSW_EP 1
#define HSW_EP_MODEL 0x3F
#define INTEL_ID(%1) (((%1) << 16) | 0x8086)

static imc_bus = -1;
static channels[2];

static read_cfg(bus, device, func, offset)
{
    new value;
    new NTSTATUS:status = pci_config_read_dword(bus, device, func, offset, value);
    if (!NT_SUCCESS(status) || (value & 0xFFFFFFFF) == 0xFFFFFFFF)
        return -1;
    return value & 0xFFFFFFFF;
}

// Only the primary iMC vendor/device ID is probed during bus discovery.
// Multiple matches need a socket mapping that this ABI does not provide.
static find_bus()
{
    new found = -1;
    for (new bus = 0; bus < 256; bus++) {
        if (read_cfg(bus, 19, 0, 0) != INTEL_ID(0x2FA8))
            continue;
        if (found != -1)
            return -1;
        found = bus;
    }
    return found;
}

// Pair each TAD with its thermal function. Adjacent error-reporting
// functions are deliberately excluded. Controller 1 has only CH0/1 here.
static channel_matches(mc, ch)
{
    new tad = 19 + 3 * mc;
    new thermal = tad + 1 + (ch / 2);
    new main_id = mc ? 0x2F68 : 0x2FA8;
    new tad_id = main_id + 2 + ch;
    new thermal_id = (mc ? 0x2FD0 : 0x2FB0) + (ch / 2) * 4 + (ch % 2);
    return read_cfg(imc_bus, tad, 0, 0) == INTEL_ID(main_id)
        && read_cfg(imc_bus, tad, ch + 2, 0) == INTEL_ID(tad_id)
        && read_cfg(imc_bus, thermal, ch % 2, 0) == INTEL_ID(thermal_id);
}

/// Identify the interface and the matched register layout.
/// @param in Unused.
/// @param in_size Must be zero.
/// @param out ABI version, CPU family, CPU model, layout ID.
/// @param out_size Must be four cells.
/// @return STATUS_SUCCESS or STATUS_INVALID_PARAMETER for invalid sizes.
DEFINE_IOCTL_SIZED(ioctl_identity, 0, 4)
{
    if (in_size != 0)
        return STATUS_INVALID_PARAMETER;
    out[0] = ABI_VERSION;
    out[1] = 6;
    out[2] = HSW_EP_MODEL;
    out[3] = LAYOUT_HSW_EP;
    return STATUS_SUCCESS;
}

/// Return the channel masks discovered at module initialization.
/// @param in Unused.
/// @param in_size Must be zero.
/// @param out One mask per controller. Bit n identifies physical channel n.
///            A zero mask indicates an absent or unrecognized controller.
///            Slot population and memory technology are in the channel MTRs.
/// @param out_size Must be two cells.
/// @return STATUS_SUCCESS or STATUS_INVALID_PARAMETER for invalid sizes.
DEFINE_IOCTL_SIZED(ioctl_topology, 0, 2)
{
    if (in_size != 0)
        return STATUS_INVALID_PARAMETER;
    out[0] = channels[0];
    out[1] = channels[1];
    return STATUS_SUCCESS;
}

/// Read one verified channel. No PCI coordinates or offsets are accepted.
/// @param in Controller index and channel index as reported by ioctl_topology.
/// @param in_size Must be two cells.
/// @param out TC_DBP, TC_RFTP, CHN_TEMP_CFG, MTR[0..2], DIMMTEMPSTAT[0..2].
///            Each cell holds a zero-extended DWORD or -1 for an unavailable read.
/// @param out_size Must be nine cells.
/// @return STATUS_INVALID_PARAMETER for bad sizes or indices,
///         STATUS_NO_SUCH_DEVICE if the channel identity changed,
///         STATUS_SUCCESS for a completed pass, possibly with unavailable cells.
DEFINE_IOCTL_SIZED(ioctl_channel_snapshot, 2, 9)
{
    new mc = in[0];
    new ch = in[1];
    if (mc < 0 || mc >= sizeof channels || ch < 0 || ch >= 4)
        return STATUS_INVALID_PARAMETER;
    if (!(channels[mc] & (1 << ch)))
        return STATUS_INVALID_PARAMETER;
    if (!channel_matches(mc, ch))
        return STATUS_NO_SUCH_DEVICE;

    new tad = 19 + 3 * mc;
    new dev = tad + 1 + (ch / 2);
    new fn = ch % 2;
    out[0] = read_cfg(imc_bus, dev, fn, 0x200);
    out[1] = read_cfg(imc_bus, dev, fn, 0x214);
    out[2] = read_cfg(imc_bus, dev, fn, 0x108);
    for (new slot = 0; slot < 3; slot++) {
        out[3 + slot] = read_cfg(imc_bus, tad, ch + 2, 0x80 + slot * 4);
        out[6 + slot] = read_cfg(imc_bus, dev, fn, 0x150 + slot * 4);
    }
    return STATUS_SUCCESS;
}

// E5 v3 vol. 2 sections 2.1.13-15. Segment 0 serves CH0/1.
// Never change the control register. Require TSOD device type, clock released,
// writes disabled, no reset/start/polling and no reserved slots.
#define TSOD_CONTROL_MASK 0xFC000788
#define TSOD_CONTROL_IDLE 0x3C000000
#define SMB_TRIGGER 0x80000000
#define SMB_VALID 0x80000000
#define SMB_BUSY 0x10000000
#define SMB_ERROR 0x20000000

static tsod_read(dev, sa, ctrl)
{
    // Leave pointer-mode access alone. Only issue a word read of the JEDEC
    // ambient temperature register. Neither the command nor data is caller supplied.
    new prev = read_cfg(imc_bus, dev, 0, 0x184);
    if ((prev & 0xC0000000) || read_cfg(imc_bus, dev, 0, 0x188) != ctrl)
        return -1;
    new stat = read_cfg(imc_bus, dev, 0, 0x180);
    if (stat & (SMB_ERROR | SMB_BUSY))
        return -1;
    new cmd = 0x20050000 | (sa << 24);
    if (!NT_SUCCESS(pci_config_write_dword(imc_bus, dev, 0, 0x184, SMB_TRIGGER | cmd)))
        return -1;

    // RDO can still refer to the previous transaction. Require a transition.
    new started = 0;
    // Bound PCI traffic. A Windows timer sleep can let another poll overwrite
    // RDATA before we resume, even if our command register is unchanged.
    for (new i = 0; i < 256; i++) {
        stat = read_cfg(imc_bus, dev, 0, 0x180);
        if (stat & SMB_ERROR)
            return -1;
        if ((stat & SMB_BUSY) || !(stat & SMB_VALID)) {
            started = 1;
        } else if (started) {
            if (read_cfg(imc_bus, dev, 0, 0x184) != cmd
                || read_cfg(imc_bus, dev, 0, 0x188) != ctrl)
                return -1;
            return stat & 0xFFFF;
        }
    }
    return -1;
}

/// Read TSOD words on a verified DDR3 channel. Caller holds SMBus and PCI locks.
/// @param in Controller and channel (0 or 1) from ioctl_topology.
/// @param out Three JEDEC temperature words in host order, -1 when unavailable.
/// @return STATUS_SUCCESS, STATUS_INVALID_PARAMETER or STATUS_NO_SUCH_DEVICE.
DEFINE_IOCTL_SIZED(ioctl_tsod_channel, 2, 3)
{
    new mc = in[0];
    new ch = in[1];
    if (mc < 0 || mc >= sizeof channels || ch < 0 || ch > 1
        || !(channels[mc] & (1 << ch)))
        return STATUS_INVALID_PARAMETER;
    if (!channel_matches(mc, ch))
        return STATUS_NO_SUCH_DEVICE;
    for (new i = 0; i < 3; i++)
        out[i] = -1;
    new dev = 19 + 3 * mc;
    new ctrl = read_cfg(imc_bus, dev, 0, 0x188);
    if ((ctrl & TSOD_CONTROL_MASK) != TSOD_CONTROL_IDLE)
        return STATUS_SUCCESS;
    new cfg = read_cfg(imc_bus, dev + 1, ch, 0x108);
    if (cfg == -1 || !(cfg & (1 << 29)))
        return STATUS_SUCCESS;
    new present = 0;
    for (new i = 0; i < 3; i++) {
        new mtr = read_cfg(imc_bus, dev, ch + 2, 0x80 + i * 4);
        if (mtr == -1 || (mtr & 0x104000) == 0x104000)
            return STATUS_SUCCESS;
        if (mtr & 0x4000)
            present |= 1 << i;
    }
    for (new i = 0; i < 3; i++) {
        new sa = ch * 4 + i;
        if ((present & (1 << i)) && (ctrl & (1 << sa))) {
            out[i] = tsod_read(dev, sa, ctrl);
            if (out[i] == -1)
                break;
        }
    }
    return STATUS_SUCCESS;
}

NTSTATUS:main()
{
    if (get_arch() != ARCH_X64 || get_cpu_vendor() != CpuVendor_Intel)
        return STATUS_NOT_SUPPORTED;
    new fms = get_cpu_fms();
    if (cpu_fms_family(fms) != 6 || cpu_fms_model(fms) != HSW_EP_MODEL)
        return STATUS_NOT_SUPPORTED;

    imc_bus = find_bus();
    if (imc_bus < 0)
        return STATUS_NOT_SUPPORTED;

    for (new mc = 0; mc < sizeof channels; mc++) {
        channels[mc] = 0;
        for (new ch = 0; ch < (mc ? 2 : 4); ch++)
            if (channel_matches(mc, ch))
                channels[mc] |= 1 << ch;
    }
    return (channels[0] | channels[1]) ? STATUS_SUCCESS : STATUS_NOT_SUPPORTED;
}
