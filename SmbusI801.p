//  PawnIO Modules - Modules for various hardware to be used with PawnIO.
//  Copyright (C) 2025  Steve-Tech <me@stevetech.au>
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

#include "sleepmode.inc"

// PawnIO i801 Driver
// Many parts of this was ported from the Linux kernel codebase.
// See https://git.kernel.org/pub/scm/linux/kernel/git/torvalds/linux.git/tree/drivers/i2c/busses/i2c-i801.c

#define PCI_VENDOR_ID_INTEL 0x8086

/*
 * Data for SMBus Messages
 */
#define I2C_SMBUS_BLOCK_MAX	32	/* As specified in SMBus standard */
#define I2C_SMBUS_ADDR_MAX	0x7F	/* Addressing is 7 bit */

/* i2c_smbus_xfer read or write markers */
#define I2C_SMBUS_READ	1
#define I2C_SMBUS_WRITE	0

/* SMBus transaction types (size parameter in the above functions)
   Note: these no longer correspond to the (arbitrary) PIIX4 internal codes! */
#define I2C_SMBUS_QUICK			    0
#define I2C_SMBUS_BYTE			    1
#define I2C_SMBUS_BYTE_DATA		    2
#define I2C_SMBUS_WORD_DATA		    3
#define I2C_SMBUS_PROC_CALL		    4
#define I2C_SMBUS_BLOCK_DATA	    5
#define I2C_SMBUS_I2C_BLOCK_BROKEN  6
#define I2C_SMBUS_BLOCK_PROC_CALL   7		/* SMBus 2.0 */
#define I2C_SMBUS_I2C_BLOCK_DATA    8

/* I801 SMBus register offsets (relative to the host base, see reg_* helpers) */
#define SMBHSTSTS	0
#define SMBHSTCNT	2
#define SMBHSTCMD	3
#define SMBHSTADD	4
#define SMBHSTDAT0	5
#define SMBHSTDAT1	6
#define SMBBLKDAT	7
#define SMBPEC		8		/* ICH3 and later */
#define SMBAUXSTS	12	/* ICH4 and later */
#define SMBAUXCTL	13	/* ICH4 and later */
#define SMBSLVSTS	16	/* ICH3 and later */
#define SMBSLVCMD	17	/* ICH3 and later */
#define SMBNTFDADD	20	/* ICH3 and later */

/* PCI Address Constants */
#define PCICMD		0x004
#define SMBMBAR     0x010
#define SMB_BASE	0x020
#define SMBHSTCFG	0x040
#define TCOBASE		0x050
#define TCOCTL		0x054

#define SMBMBAR_SIZE    0x18

#define PCICMD_MMBIT	0x02

/* Host configuration bits for SMBHSTCFG */
#define SMBHSTCFG_HST_EN		BIT(0)
#define SMBHSTCFG_SMB_SMI_EN	BIT(1)
#define SMBHSTCFG_I2C_EN		BIT(2)
#define SMBHSTCFG_SPD_WD		BIT(4)

/* Auxiliary status register bits, ICH4+ only */
#define SMBAUXSTS_CRCE			BIT(0)
#define SMBAUXSTS_STCO			BIT(1)

/* Auxiliary control register bits, ICH4+ only */
#define SMBAUXCTL_CRC			BIT(0)
#define SMBAUXCTL_E32B			BIT(1)

/* I801 command constants */
#define I801_QUICK				0x00
#define I801_BYTE				0x04
#define I801_BYTE_DATA			0x08
#define I801_WORD_DATA			0x0C
#define I801_PROC_CALL			0x10
#define I801_BLOCK_DATA			0x14
#define I801_I2C_BLOCK_DATA		0x18	/* ICH5 and later */
#define I801_BLOCK_PROC_CALL	0x1C

/* I801 Host Control register bits */
#define SMBHSTCNT_INTREN		BIT(0)
#define SMBHSTCNT_KILL			BIT(1)
#define SMBHSTCNT_LAST_BYTE		BIT(5)
#define SMBHSTCNT_START			BIT(6)
#define SMBHSTCNT_PEC_EN		BIT(7)	/* ICH3 and later */

/* I801 Hosts Status register bits */
#define SMBHSTSTS_BYTE_DONE		BIT(7)
#define SMBHSTSTS_INUSE_STS		BIT(6)
#define SMBHSTSTS_SMBALERT_STS	BIT(5)
#define SMBHSTSTS_FAILED		BIT(4)
#define SMBHSTSTS_BUS_ERR		BIT(3)
#define SMBHSTSTS_DEV_ERR		BIT(2)
#define SMBHSTSTS_INTR			BIT(1)
#define SMBHSTSTS_HOST_BUSY		BIT(0)

#define STATUS_ERROR_FLAGS	(SMBHSTSTS_FAILED | SMBHSTSTS_BUS_ERR | \
                 SMBHSTSTS_DEV_ERR)

#define STATUS_FLAGS		(SMBHSTSTS_BYTE_DONE | SMBHSTSTS_INTR | \
                 STATUS_ERROR_FLAGS)

#define SMBUS_LEN_SENTINEL (I2C_SMBUS_BLOCK_MAX + 1)

// A 32 byte block process at 10MHz is 62.3ms, 80ms should be plenty
#define MAX_TIMEOUT 80

// PCI slot addresses
// In order of most to least common
new pci_addresses[4][3] = [
    [0x00, 0x1f, 0x4],
    [0x00, 0x1f, 0x3],
    [0x00, 0x1f, 0x1],
    [0x80, 0x1f, 0x4],
    // These are only used by a few server boards
    // which PawnIO is very unlikely to be running on
    /* [0x00, 0x0f, 0x0],
    // These are also secondary addresses, which aren't handled by this driver
    [0x00, 0x11, 0x1],
    [0x00, 0x11, 0x3],
    [0x03, 0x00, 0x3],
    [0x03, 0x00, 0x4], */
];

new pci_addr[3];
// Access method selected at init: I/O ports (preferred) or memory-mapped BAR.
new bool:i801_use_mmio = false;
new VA:i801_mmio_base = NULL;    // mapped SMBMBAR, only valid when i801_use_mmio
new i801_io_smba = 0;           // SMB_BASE I/O port base, used for transactions and identification
new write_protection_enabled;

/*
 * Register access helpers.
 *
 * The i801 host registers are reachable either through legacy I/O ports
 * (SMB_BASE, PCI cfg 0x20) or a memory-mapped BAR (SMBMBAR, PCI cfg 0x10).
 * I/O-port access is the universally supported interface and is what BIOS,
 * the Linux kernel's default path, and vendor tools use on client PCHs.
 * The memory-mapped BAR is only used as a fallback for controllers that do
 * not expose a usable I/O BAR, because on many client chipsets the BAR is
 * present in config space but not actually functional, which made every
 * transaction fail (manifesting as RAM/SPD no longer being detected).
 */
NTSTATUS:reg_read_byte(offset, &value)
{
    if (i801_use_mmio)
        return virtual_read_byte(i801_mmio_base + offset, value);
    value = io_in_byte(i801_io_smba + offset);
    return STATUS_SUCCESS;
}

NTSTATUS:reg_write_byte(offset, value)
{
    if (i801_use_mmio)
        return virtual_write_byte(i801_mmio_base + offset, value);
    io_out_byte(i801_io_smba + offset, value);
    return STATUS_SUCCESS;
}

// Read a 16-bit register as two consecutive byte reads (low then high).
//
// The i801 word registers are adjacent byte registers (e.g. SMBHSTDAT0 low,
// SMBHSTDAT1 high), so composing from byte reads is exact. This deliberately
// avoids the io_in_word / virtual_read_word word natives: no shipped PawnIO
// module exercises io_in_word, and referencing a native the installed driver
// does not implement makes the whole module fail to load with E_INVALIDARG
// (PawnIO binds every referenced native at load, even on unexecuted paths).
// The superio (LpcIO) module composes words from byte reads for the same reason.
NTSTATUS:reg_read_word(offset, &value)
{
    new NTSTATUS:status;
    new lo, hi;
    status = reg_read_byte(offset, lo);
    if (!NT_SUCCESS(status))
        return status;
    status = reg_read_byte(offset + 1, hi);
    if (!NT_SUCCESS(status))
        return status;
    value = (lo & 0xff) | ((hi & 0xff) << 8);
    return STATUS_SUCCESS;
}

NTSTATUS:i801_init()
{
    new NTSTATUS:status;
    new pci_config;
    new bool:found = false;

    for (new i; i < sizeof pci_addresses; i++) {
        // Check the vendor ID
        status = pci_config_read_word(pci_addresses[i][0], pci_addresses[i][1], pci_addresses[i][2], 0x00, pci_config);
        if (!NT_SUCCESS(status) || pci_config != PCI_VENDOR_ID_INTEL)
            continue;
        // Check the device class is SMBUS (Base 0Ch, Sub 05h)
        status = pci_config_read_word(pci_addresses[i][0], pci_addresses[i][1], pci_addresses[i][2], 0x0A, pci_config);
        if (!NT_SUCCESS(status) || pci_config != 0x0c05)
            continue;
        // Check the device ID
        status = pci_config_read_word(pci_addresses[i][0], pci_addresses[i][1], pci_addresses[i][2], 0x02, pci_config);
        if (!NT_SUCCESS(status))
            continue;
        pci_addr = pci_addresses[i];
        found = true;
        break;
    }

    if (!found)
        return STATUS_NOT_SUPPORTED;

    // Check SMBus is enabled
    status = pci_config_read_byte(pci_addr[0], pci_addr[1], pci_addr[2], SMBHSTCFG, pci_config);
    if (!NT_SUCCESS(status) || !(pci_config & SMBHSTCFG_HST_EN))
        return STATUS_NOT_SUPPORTED;

    write_protection_enabled = (pci_config & SMBHSTCFG_SPD_WD) != 0;

    // Get the SMBus I/O base address (SMB_BASE, bit 0 = 1 indicating I/O mapped).
    // I/O-port access is preferred: it is the universally supported interface on
    // the i801 and works on client PCHs whose memory-mapped BAR is non-functional.
    status = pci_config_read_dword(pci_addr[0], pci_addr[1], pci_addr[2], SMB_BASE, pci_config);
    if (NT_SUCCESS(status) && (pci_config & 0x1))
        i801_io_smba = pci_config & 0xffe0;

    if (i801_io_smba != 0) {
        i801_use_mmio = false;
        return STATUS_SUCCESS;
    }

    // No usable I/O BAR: fall back to the memory-mapped BAR (SMBMBAR). This is
    // needed on controllers that expose only the memory-mapped interface.
    // Bit 0 indicates memory or IO mapping (0 indicating memory mapped)
    status = pci_config_read_qword(pci_addr[0], pci_addr[1], pci_addr[2], SMBMBAR, pci_config);
    if (!NT_SUCCESS(status) || (pci_config & 0x1))
        return STATUS_NOT_SUPPORTED;

    // Bits 1-2 indicates address range (10b for 64-bit, otherwise 32-bit).
    // Decode the width before masking: only a 64-bit BAR owns the upper dword,
    // for a 32-bit one it belongs to whatever register follows.
    new bar_type = pci_config & 0x6;
    if (bar_type == 0b000)
        pci_config &= 0xffffffff;
    else if (bar_type != 0b100)
        // 1 MB below (01b) and reserved (11b) types aren't supported
        return STATUS_NOT_SUPPORTED;

    // An unassigned BAR reads back as nothing but its type bits, so the raw
    // value can be nonzero while the base masks down to physical address zero.
    // Mapping that would point every later access at low physical memory.
    new smba_pa = pci_config & 0xffffffffffffff00;
    if (smba_pa == 0)
        return STATUS_NOT_SUPPORTED;

    // Map MMIO space
    i801_mmio_base = io_space_map(smba_pa, SMBMBAR_SIZE);
    if (i801_mmio_base == NULL) {
        debug_print(''Failed to map MMIO space\n'');
        return STATUS_IO_DEVICE_ERROR;
    }
    i801_use_mmio = true;

    return STATUS_SUCCESS;
}

NTSTATUS:i801_get_block_len(&len)
{
    reg_read_byte(SMBHSTDAT0, len);

    if (len < 1 || len > I2C_SMBUS_BLOCK_MAX) {
        len = 0;
        debug_print(''Illegal SMBus block read size %u\n'', len);
        return STATUS_DEVICE_PROTOCOL_ERROR;
    }

    return STATUS_SUCCESS;
}

// Make sure the SMBus host is ready to start transmitting.
NTSTATUS:i801_check_pre()
{
    new hststs;

    reg_read_byte(SMBHSTSTS, hststs);
    if (hststs & SMBHSTSTS_HOST_BUSY) {
        debug_print(''SMBus is busy, can't use it!\n'');
        return STATUS_DEVICE_BUSY;
    }

    hststs &= STATUS_FLAGS;
    if (hststs) {
        debug_print(''Clearing status flags (%x)\n'', hststs);
        reg_write_byte(SMBHSTSTS, hststs);
    }

    return STATUS_SUCCESS;
}

i801_kill() {
    // In byte-by-byte block mode the controller keeps SMBCLK low while
    // BYTE_DONE is set. A pending BYTE_DONE must be acknowledged before
    // KILL can release HOST_BUSY reliably.
    new hststs;
    reg_read_byte(SMBHSTSTS, hststs);
    if (hststs & SMBHSTSTS_BYTE_DONE)
        reg_write_byte(SMBHSTSTS, SMBHSTSTS_BYTE_DONE);

    // try to stop the current command
    reg_write_byte(SMBHSTCNT, SMBHSTCNT_KILL);
    microsleep(1000);
    reg_write_byte(SMBHSTCNT, 0);

    // Check if it worked
    reg_read_byte(SMBHSTSTS, hststs);
    if ((hststs & SMBHSTSTS_HOST_BUSY) ||
        !(hststs & SMBHSTSTS_FAILED))
        debug_print(''Failed terminating the transaction\n'');
}

NTSTATUS:i801_hststs_to_ntstatus(hststs)
{
    new NTSTATUS:status = STATUS_SUCCESS;

    if (hststs & SMBHSTSTS_FAILED) {
        status = STATUS_IO_DEVICE_ERROR;
        debug_print(''Transaction failed\n'');
    }
    if (hststs & SMBHSTSTS_DEV_ERR) {
        status = STATUS_NO_SUCH_DEVICE;
        debug_print(''No response\n'');
    }
    if (hststs & SMBHSTSTS_BUS_ERR) {
        status = STATUS_RETRY;
        debug_print(''Lost arbitration\n'');
    }

    return status;
}

NTSTATUS:i801_wait_intr(&hststs, size)
{
    // 100 khz period in microseconds
    const clock_us = 10;

    // Don't wait more than MAX_TIMEOUT ms for the transaction to complete
    new deadline = get_tick_count() + MAX_TIMEOUT;

    // 10 start bits (start + slave address + rd/wr + ack)
    // 9 bits per byte (byte + ack)
    microsleep_long((10 + (9 * size)) * clock_us);
    do {
        // Only check for result once per clock cycle
        // Also allows for 1 stop bit
        microsleep_short(clock_us);
        reg_read_byte(SMBHSTSTS, hststs);

        if (!(hststs & SMBHSTSTS_HOST_BUSY) &&
            (hststs & (STATUS_ERROR_FLAGS | SMBHSTSTS_INTR))) {
            hststs &= STATUS_ERROR_FLAGS;
            return STATUS_SUCCESS;
        }
    } while (get_tick_count() < deadline);

    return STATUS_IO_TIMEOUT;
}

NTSTATUS:i801_transaction(xact, &hststs, size)
{
    new old_hstcnt;
    reg_read_byte(SMBHSTCNT, old_hstcnt);
    reg_write_byte(SMBHSTCNT, old_hstcnt & ~SMBHSTCNT_INTREN);

    reg_write_byte(SMBHSTCNT, xact | SMBHSTCNT_START);

    new NTSTATUS:status = i801_wait_intr(hststs, size);
    // restore previous HSTCNT, enabling interrupts if previously enabled
    reg_write_byte(SMBHSTCNT, old_hstcnt);
    return status;
}

// Wait for a single byte to be transferred in byte-by-byte block mode.
// Returns STATUS_SUCCESS; hststs is set to the error flags (0 = no error).
NTSTATUS:i801_wait_byte_done(&hststs)
{
    const clock_us = 10; // one clock cycle at 100 kHz

    new deadline = get_tick_count() + MAX_TIMEOUT;

    do {
        microsleep_short(clock_us);
        reg_read_byte(SMBHSTSTS, hststs);
    } while ((hststs & (STATUS_ERROR_FLAGS | SMBHSTSTS_BYTE_DONE)) == 0 && (get_tick_count() < deadline));

    if ((hststs & (STATUS_ERROR_FLAGS | SMBHSTSTS_BYTE_DONE)) == 0)
        return STATUS_IO_TIMEOUT;

    hststs &= STATUS_ERROR_FLAGS;
    return STATUS_SUCCESS;
}

// Byte-by-byte block transaction for I2C_SMBUS_I2C_BLOCK_DATA.
// Unlike i801_block_transaction_by_block this does NOT use block-buffer mode (E32B).
// The caller must already have written SMBHSTADD and SMBHSTDAT1 (read offset) or
// SMBHSTCMD (write offset) before calling this function.
// in[0]  = number of bytes to transfer
// in[1..] = bytes to write (write path only)
// out[0] = number of bytes transferred
// out[1..] = bytes read (read path only)
NTSTATUS:i801_i2c_blk_byte_by_byte(read_write, in[33], out[33], &hststs)
{
    new NTSTATUS:status = i801_check_pre();
    if (!NT_SUCCESS(status))
        return status;

    new len = in[0];

    if (read_write == I2C_SMBUS_WRITE) {
        reg_write_byte(SMBHSTDAT0, len);
        reg_write_byte(SMBBLKDAT, in[1]);
    }

    new smbcmd;
    if (read_write == I2C_SMBUS_READ)
        smbcmd = I801_I2C_BLOCK_DATA;
    else
        smbcmd = I801_BLOCK_DATA;

    // LAST_BYTE has to be visible before BYTE_DONE for the previous byte is
    // acknowledged. For a one-byte read it therefore has to be set before START.
    if (len == 1 && read_write == I2C_SMBUS_READ)
        smbcmd |= SMBHSTCNT_LAST_BYTE;

    reg_write_byte(SMBHSTCNT, smbcmd | SMBHSTCNT_START);

    for (new i = 1; i <= len; i++) {
        new NTSTATUS:byte_status = i801_wait_byte_done(hststs);
        if (!NT_SUCCESS(byte_status))
            return byte_status;
        if (hststs)
            return i801_hststs_to_ntstatus(hststs);

        if (read_write == I2C_SMBUS_READ) {
            reg_read_byte(SMBBLKDAT, out[i]);

            // Program LAST_BYTE while the controller is still paused on the
            // penultimate BYTE_DONE. Clearing BYTE_DONE then starts the last byte.
            if (i == len - 1)
                reg_write_byte(SMBHSTCNT, smbcmd | SMBHSTCNT_LAST_BYTE);
        }

        if (read_write == I2C_SMBUS_WRITE && i + 1 <= len)
            reg_write_byte(SMBBLKDAT, in[i + 1]);

        // signal SMBBLKDAT ready
        reg_write_byte(SMBHSTSTS, SMBHSTSTS_BYTE_DONE);
    }

    out[0] = len;

    status = i801_wait_intr(hststs, len);
    return status;
}

NTSTATUS:i801_block_transaction_by_block(read_write, command, in[33], out[33], &hststs)
{
    hststs = 0;
    new NTSTATUS:status, len, xact;
    // We don't know the return size, so lets just wait the minimum amount of time
    // write lacks repeated address
    new size = 2 + read_write;

    switch (command) {
    case I2C_SMBUS_BLOCK_PROC_CALL:
        xact = I801_BLOCK_PROC_CALL;
    case I2C_SMBUS_BLOCK_DATA:
        xact = I801_BLOCK_DATA;
    default:
        return STATUS_NOT_SUPPORTED;
    }

    /* Set block buffer mode */
    new smbauxctl;
    reg_read_byte(SMBAUXCTL, smbauxctl);
    reg_write_byte(SMBAUXCTL, smbauxctl | SMBAUXCTL_E32B);

    if (read_write == I2C_SMBUS_WRITE) {
        len = in[0];
        size += len;
        reg_write_byte(SMBHSTDAT0, len);
        new smbhstcnt;
        reg_read_byte(SMBHSTCNT, smbhstcnt);
        for (new i = 0; i < len; i++)
            reg_write_byte(SMBBLKDAT, in[i+1]);
    }

    // size = command + count + address (read only) + data...
    status = i801_transaction(xact, hststs, size);
    if (!NT_SUCCESS(status)) {
        goto cleanup;
    }

    if (hststs) {
        status = STATUS_SUCCESS; // the transaction succeeded, but we got an error back
        goto cleanup;
    }

    if (read_write == I2C_SMBUS_READ ||
        command == I2C_SMBUS_BLOCK_PROC_CALL) {
        status = i801_get_block_len(len);
        if (!NT_SUCCESS(status)) {
            goto cleanup;
        }

        out[0] = len;
        new hstcnt;
        reg_read_byte(SMBHSTCNT, hstcnt);
        for (new i = 0; i < len; i++)
            reg_read_byte(SMBBLKDAT, out[i + 1]);
    }
cleanup:
    reg_read_byte(SMBAUXCTL, smbauxctl);
    reg_write_byte(SMBAUXCTL, smbauxctl & ~SMBAUXCTL_E32B);
    return status;
}

Void:i801_set_hstadd(addr, read_write)
{
    reg_write_byte(SMBHSTADD, ((addr & 0x7f) << 1) | (read_write & 0x01));
}

NTSTATUS:i801_simple_transaction(addr, hstcmd, read_write, command, in, &out, &hststs)
{
    new xact, size = command;

    switch (command) {
    case I2C_SMBUS_QUICK:
        {
            i801_set_hstadd(addr, read_write);
            xact = I801_QUICK;
        }
    case I2C_SMBUS_BYTE:
        {
            i801_set_hstadd(addr, read_write);
            if (read_write == I2C_SMBUS_WRITE)
                reg_write_byte(SMBHSTCMD, hstcmd);
            xact = I801_BYTE;
        }
    case I2C_SMBUS_BYTE_DATA:
        {
            i801_set_hstadd(addr, read_write);
            if (read_write == I2C_SMBUS_WRITE)
                reg_write_byte(SMBHSTDAT0, in);
            reg_write_byte(SMBHSTCMD, hstcmd);
            xact = I801_BYTE_DATA;
            size += read_write;
        }
    case I2C_SMBUS_WORD_DATA:
        {
            i801_set_hstadd(addr, read_write);
            if (read_write == I2C_SMBUS_WRITE) {
                reg_write_byte(SMBHSTDAT0, in & 0xff);
                reg_write_byte(SMBHSTDAT1, (in & 0xff00) >>> 8);
            }
            reg_write_byte(SMBHSTCMD, hstcmd);
            xact = I801_WORD_DATA;
            size += read_write;
        }
    case I2C_SMBUS_PROC_CALL:
        {
            i801_set_hstadd(addr, read_write);
            reg_write_byte(SMBHSTDAT0, in & 0xff);
            reg_write_byte(SMBHSTDAT1, (in & 0xff00) >>> 8);
            reg_write_byte(SMBHSTCMD, hstcmd);
            read_write = I2C_SMBUS_READ;
            xact = I801_PROC_CALL;
        }
    default:
        {
            debug_print(''Unsupported transaction %d\n'', command);
            return STATUS_NOT_SUPPORTED;
        }
    }

    new NTSTATUS:status = i801_transaction(xact, hststs, size);
    if (!NT_SUCCESS(status))
        return status;


    if (!hststs && read_write != I2C_SMBUS_WRITE) {
        switch (command) {
        case I2C_SMBUS_BYTE, I2C_SMBUS_BYTE_DATA:
            {
                reg_read_byte(SMBHSTDAT0, out);
            }
        case I2C_SMBUS_WORD_DATA, I2C_SMBUS_PROC_CALL:
            {
                reg_read_word(SMBHSTDAT0, out);
            }
        }
    }

    return STATUS_SUCCESS;
}

NTSTATUS:i801_smbus_block_transaction(addr, hstcmd, read_write, command, in[33], out[33], &hststs)
{
    if (read_write == I2C_SMBUS_READ && command == I2C_SMBUS_BLOCK_DATA)
        /* Mark block length as invalid */
        out[0] = SMBUS_LEN_SENTINEL;
    else if (in[0] < 1 || in[0] > I2C_SMBUS_BLOCK_MAX)
        return STATUS_INVALID_PARAMETER;

    if (command == I2C_SMBUS_BLOCK_PROC_CALL)
        /* Needs to be flagged as write transaction */
        i801_set_hstadd(addr, I2C_SMBUS_WRITE);
    else
        i801_set_hstadd(addr, read_write);

    // For I2C block reads the ICH5 datasheet (p.240) requires the offset/command
    // byte to be written to SMBHSTDAT1 instead of SMBHSTCMD.
    if (command == I2C_SMBUS_I2C_BLOCK_DATA && read_write == I2C_SMBUS_READ)
        reg_write_byte(SMBHSTDAT1, hstcmd);
    else
        reg_write_byte(SMBHSTCMD, hstcmd);

    // I2C block data uses byte-by-byte mode; SMBus block and proc-call use block-buffer mode.
    if (command == I2C_SMBUS_I2C_BLOCK_DATA)
        return i801_i2c_blk_byte_by_byte(read_write, in, out, hststs);

    // if (priv->features & FEATURE_BLOCK_BUFFER)
    // 	return i801_block_transaction_by_block(data, read_write, command);
    // else
    // 	return i801_block_transaction_byte_by_byte(data, read_write, command);
    return i801_block_transaction_by_block(read_write, command, in, out, hststs);
}

NTSTATUS:i801_inuse(bool:inuse)
{
    if (inuse) {
        // Wait for device to be unlocked by BIOS/ACPI
        // Linux doesn't do this, since some BIOSes might not unlock it
        new deadline = get_tick_count() + MAX_TIMEOUT;
        new is_inuse;
        reg_read_byte(SMBHSTSTS, is_inuse);
        is_inuse &= SMBHSTSTS_INUSE_STS;
        while (is_inuse && (get_tick_count() < deadline)) {
            microsleep(250);
            reg_read_byte(SMBHSTSTS, is_inuse);
            is_inuse &= SMBHSTSTS_INUSE_STS;
        }

        if (is_inuse) {
            debug_print(''SMBus device is in use by BIOS/ACPI\n'');
            return STATUS_IO_TIMEOUT;
        }
        return STATUS_SUCCESS;
    } else {
        // Unlock the SMBus device for use by BIOS/ACPI, and clear status flags
        // if not done already.
        reg_write_byte(SMBHSTSTS, SMBHSTSTS_INUSE_STS | STATUS_FLAGS);
        return STATUS_SUCCESS;
    }
}

NTSTATUS:i801_access_simple(addr, read_write, command, size, in, &out)
{
    new NTSTATUS:status, hststs, smbauxctl;
    new bool:acquired = false;

    status = i801_inuse(true);
    if (!NT_SUCCESS(status))
        goto unlock;

    // INUSE_STS is ours only past this point, so only now may we release it
    acquired = true;

    status = i801_check_pre();
    if (!NT_SUCCESS(status))
        goto unlock;

    status = reg_read_byte(SMBAUXCTL, smbauxctl);
    if (!NT_SUCCESS(status))
        goto unlock;

    status = reg_write_byte(SMBAUXCTL, smbauxctl & (~SMBAUXCTL_CRC));
    if (!NT_SUCCESS(status))
        goto unlock;

    switch (size) {
        case I2C_SMBUS_QUICK, I2C_SMBUS_BYTE, I2C_SMBUS_BYTE_DATA, I2C_SMBUS_WORD_DATA, I2C_SMBUS_PROC_CALL:
            status = i801_simple_transaction(addr, command, read_write, size, in, out, hststs);
        default:
            {
                debug_print(''Unsupported simple transaction %d\n'', size);
                status = STATUS_NOT_SUPPORTED;
                goto unlock;
            }
    }


    if (!NT_SUCCESS(status)) {
        i801_kill();
        goto unlock;
    }

    status = i801_hststs_to_ntstatus(hststs);

unlock:
    if (acquired)
        i801_inuse(false);

    return status;
}

NTSTATUS:i801_access_block(addr, read_write, command, size, in[33], out[33])
{
    new NTSTATUS:status, hststs, smbauxctl;
    new bool:acquired = false;

    status = i801_inuse(true);
    if (!NT_SUCCESS(status))
        goto unlock;

    // INUSE_STS is ours only past this point, so only now may we release it
    acquired = true;

    status = i801_check_pre();
    if (!NT_SUCCESS(status))
        goto unlock;

    status = reg_read_byte(SMBAUXCTL, smbauxctl);
    if (!NT_SUCCESS(status))
        goto unlock;

    status = reg_write_byte(SMBAUXCTL, smbauxctl & (~SMBAUXCTL_CRC));
    if (!NT_SUCCESS(status))
        goto unlock;

    switch (size) {
        case I2C_SMBUS_BLOCK_DATA, I2C_SMBUS_BLOCK_PROC_CALL, I2C_SMBUS_I2C_BLOCK_DATA:
            status = i801_smbus_block_transaction(addr, command, read_write, size, in, out, hststs);
        default:
            {
                debug_print(''Unsupported block transaction %d\n'', size);
                status = STATUS_NOT_SUPPORTED;
                goto unlock;
            }
    }

    if (!NT_SUCCESS(status)) {
        i801_kill();
        goto unlock;
    }

    status = i801_hststs_to_ntstatus(hststs);

unlock:
    if (acquired)
        i801_inuse(false);

    return status;
}

/// Identify the SMBus controller.
///
/// @param in Unused
/// @param in_size Unused
/// @param out [0] = Type of the SMBus controller, [1] = I/O Base address, [2] = PCI Identifiers
/// @param out_size Must be 3
/// @return An NTSTATUS
DEFINE_IOCTL_SIZED(ioctl_identity, 0, 3) {
    new NTSTATUS:status;

    out[0] = CHAR4_CONST('i', '8', '0', '1');

    out[1] = i801_io_smba;

    // Read the PCI vendor/device ID
    new pci_ids;
    status = pci_config_read_dword(pci_addr[0], pci_addr[1], pci_addr[2], 0x00, pci_ids);
    if (!NT_SUCCESS(status))
        return status;

    // Read the PCI subsystem vendor/device ID
    new pci_subsys_ids;
    status = pci_config_read_dword(pci_addr[0], pci_addr[1], pci_addr[2], 0x2C, pci_subsys_ids);
    if (!NT_SUCCESS(status))
        return status;

    out[2] = pci_ids | (pci_subsys_ids << 32);

    return STATUS_SUCCESS;
}

/// Set the SMBus clock frequency.
///
/// @param in [0] = Frequency in Hz or -1 for no change
/// @param in_size Must be 1
/// @param out [0] = Previous frequency in Hz
/// @param out_size Must be 1
/// @note The i801 SMBus controller use a fixed clock frequency of 100kHz.
/// @return An NTSTATUS
DEFINE_IOCTL_SIZED(ioctl_clock_freq, 1, 1) {
    new new_freq = in[0];
    if (new_freq != -1) {
        return STATUS_NOT_SUPPORTED;
    }

    out[0] = 100000;

    return STATUS_SUCCESS;
}

/// Get the SMBus SPD write protection status from host config.
///
/// @param in [0] Unused
/// @param in_size Unused
/// @param out [0] = SPD write protection status (0 = disabled, 1 = enabled)
/// @param out_size Must be 1
/// @return An NTSTATUS
DEFINE_IOCTL_SIZED(ioctl_write_protection, 0, 1) {
    out[0] = write_protection_enabled;

    return STATUS_SUCCESS;
}

/// SMBus transfer.
///
/// Performs a transfer of data over the SMBus using the specified command.
/// I2C_SMBUS_QUICK (protocol 0) only requires the address and read/write parameters, command must be left as 0.
/// I2C_SMBUS_BYTE (1), I2C_SMBUS_BYTE_DATA (2), and I2C_SMBUS_WORD_DATA (3) require the address, read/write, command, and data (write only) parameters.
/// I2C_SMBUS_PROC_CALL (4) requires the address, command, and data parameters.
/// I2C_SMBUS_BLOCK_DATA (5) requires the address, read/write, command, data parameters.
/// I2C_SMBUS_BLOCK_PROC_CALL (7) requires the address, command, data parameters.
///
/// @param in [0] = Address, [1] = Read(1)/Write(0), [2] = Command, [3] = Protocol, [4..9] Data
/// @param in_size Must be between 4 and 9
/// @param out [0..5] = Length then Data (byte packed)
/// @param out_size Must be between 0 and 5
/// @return An NTSTATUS
/// @warning You should acquire the "\BaseNamedObjects\Access_SMBUS.HTP.Method" mutant before calling this
DEFINE_IOCTL(ioctl_smbus_xfer) {
    if (in_size < 4)
        return STATUS_BUFFER_TOO_SMALL;

    new address = in[0];
    new read_write = in[1];
    new command = in[2];
    new hstcmd = in[3];

    // Validate before any PCI or controller change. Only the low bit of the
    // direction reaches SMBHSTADD, while the rest of the driver compares the
    // whole value against I2C_SMBUS_WRITE, so e.g. 2 would start a write and
    // then be read back as if it were a read. The value also lands in the
    // transfer time estimate, where a large one turns into a huge busy wait.
    if (read_write != I2C_SMBUS_READ && read_write != I2C_SMBUS_WRITE)
        return STATUS_INVALID_PARAMETER;

    // Anything wider than 7 bits would silently alias a different slave
    if (address < 0 || address > I2C_SMBUS_ADDR_MAX)
        return STATUS_INVALID_PARAMETER;

    new NTSTATUS:status;
    new pci_cmd_original;
    new bool:pci_cmd_enabled_here = false;

    // Memory-space decoding is only required for the memory-mapped access path.
    // The I/O-port path needs no PCICMD changes (I/O decode is left as BIOS set it).
    if (i801_use_mmio)
    {
        status = pci_config_read_word(pci_addr[0], pci_addr[1], pci_addr[2], PCICMD, pci_cmd_original);
        if (!NT_SUCCESS(status))
            return status;

        //PCI CMD memory decoding not enabled
        if (0 == (pci_cmd_original & PCICMD_MMBIT))
        {
            //Enable it for the duration of this call
            status = pci_config_write_word(pci_addr[0], pci_addr[1], pci_addr[2], PCICMD, pci_cmd_original | PCICMD_MMBIT);
            if (!NT_SUCCESS(status))
                return status;

            pci_cmd_enabled_here = true;
        }
    }

    switch (hstcmd) {
    case I2C_SMBUS_QUICK:
        {
            new unused;
            status = i801_access_simple(address, read_write, command, hstcmd, 0, unused);
        }
    case I2C_SMBUS_BYTE, I2C_SMBUS_BYTE_DATA, I2C_SMBUS_WORD_DATA:
        {
            new unused;
            if (read_write == I2C_SMBUS_WRITE) {
                if (in_size < 5) {
                    status = STATUS_BUFFER_TOO_SMALL;
                    goto getout;
                }

                new data = in[4];

                status = i801_access_simple(address, read_write, command, hstcmd, data, unused);
            } else {
                // read_write == I2C_SMBUS_READ
                if (out_size < 1) {
                    status = STATUS_BUFFER_TOO_SMALL;
                    goto getout;
                }

                status = i801_access_simple(address, read_write, command, hstcmd, unused, out[0]);
            }
        }
    case I2C_SMBUS_BLOCK_DATA:
        {
            if (read_write == I2C_SMBUS_WRITE) {
                // 4 parameters, 5 cells of data
                if (in_size < (4 + 5)) {
                    status = STATUS_BUFFER_TOO_SMALL;
                    goto getout;
                }

                new in_data[I2C_SMBUS_BLOCK_MAX + 1];
                unpack_bytes_le(in, in_data, I2C_SMBUS_BLOCK_MAX + 1, 4 * 8, 0);

                new unused[I2C_SMBUS_BLOCK_MAX + 1];

                status = i801_access_block(address, read_write, command, hstcmd, in_data, unused);
            } else {
                // read_write == I2C_SMBUS_READ
                if (out_size < 5) {
                    status = STATUS_BUFFER_TOO_SMALL;
                    goto getout;
                }

                new unused[I2C_SMBUS_BLOCK_MAX + 1];
                new out_data[I2C_SMBUS_BLOCK_MAX + 1];

                status = i801_access_block(address, read_write, command, hstcmd, unused, out_data);

                if (!NT_SUCCESS(status))
                    goto getout;

                out[0] = out_data[0];
                pack_bytes_le(out_data, out, I2C_SMBUS_BLOCK_MAX, 1, 8);
            }
        }
    case I2C_SMBUS_I2C_BLOCK_DATA:
        {
            if (read_write == I2C_SMBUS_WRITE) {
                // 4 parameters + 5 cells of packed data (length byte + up to 32 bytes)
                if (in_size < (4 + 5)) {
                    status = STATUS_BUFFER_TOO_SMALL;
                    goto getout;
                }

                new in_data[I2C_SMBUS_BLOCK_MAX + 1];
                unpack_bytes_le(in, in_data, I2C_SMBUS_BLOCK_MAX + 1, 4 * 8, 0);

                new unused[I2C_SMBUS_BLOCK_MAX + 1];

                status = i801_access_block(address, read_write, command, hstcmd, in_data, unused);
            } else {
                // read_write == I2C_SMBUS_READ
                // in[4] = requested byte count (set by caller)
                if (in_size < 5) {
                    status = STATUS_BUFFER_TOO_SMALL;
                    goto getout;
                }

                if (out_size < 5) {
                    status = STATUS_BUFFER_TOO_SMALL;
                    goto getout;
                }

                new in_data[I2C_SMBUS_BLOCK_MAX + 1];
                in_data[0] = in[4]; // requested length

                new out_data[I2C_SMBUS_BLOCK_MAX + 1];

                status = i801_access_block(address, read_write, command, hstcmd, in_data, out_data);

                if (!NT_SUCCESS(status))
                    goto getout;

                out[0] = out_data[0];
                pack_bytes_le(out_data, out, I2C_SMBUS_BLOCK_MAX, 1, 8);
            }
        }
    case I2C_SMBUS_PROC_CALL:
        {
            if (in_size < 5) {
                status = STATUS_BUFFER_TOO_SMALL;
                goto getout;
            }

            if (out_size < 1) {
                status = STATUS_BUFFER_TOO_SMALL;
                goto getout;
            }

            new data = in[4];

            status = i801_access_simple(address, read_write, command, hstcmd, data, out[0]);
        }
    case I2C_SMBUS_BLOCK_PROC_CALL:
        {
            // 4 parameters, 5 cells of data
            if (in_size < (4 + 5)) {
                status = STATUS_BUFFER_TOO_SMALL;
                goto getout;
            }

            if (out_size < 5) {
                status = STATUS_BUFFER_TOO_SMALL;
                goto getout;
            }

            new in_data[I2C_SMBUS_BLOCK_MAX + 1];
            unpack_bytes_le(in, in_data, I2C_SMBUS_BLOCK_MAX + 1, 4 * 8, 0);

            new out_data[I2C_SMBUS_BLOCK_MAX + 1];

            status = i801_access_block(address, I2C_SMBUS_WRITE, command, I2C_SMBUS_BLOCK_PROC_CALL, in_data, out_data);

            if (!NT_SUCCESS(status))
                goto getout;

            out[0] = out_data[0];
            pack_bytes_le(out_data, out, I2C_SMBUS_BLOCK_MAX, 1, 8);
        }
        default:
        {
            debug_print(''Unsupported transaction %d\n'', hstcmd);
            status = STATUS_NOT_SUPPORTED;
        }
    }

getout:
    //Undo only the bit we set, and only if we were the ones to set it.
    //Re-read rather than rewriting the whole word from the entry snapshot,
    //so an unrelated change made meanwhile isn't clobbered.
    if (pci_cmd_enabled_here)
    {
        new pci_cmd_current;
        new NTSTATUS:restore_status = pci_config_read_word(pci_addr[0], pci_addr[1], pci_addr[2], PCICMD, pci_cmd_current);
        if (NT_SUCCESS(restore_status))
            restore_status = pci_config_write_word(pci_addr[0], pci_addr[1], pci_addr[2], PCICMD, pci_cmd_current & ~PCICMD_MMBIT);

        //Leaving decoding enabled is worth reporting even if the transfer worked
        if (NT_SUCCESS(status) && !NT_SUCCESS(restore_status))
            status = restore_status;
    }

    return status;
}

NTSTATUS:main() {
    if (get_arch() != ARCH_X64)
        return STATUS_NOT_SUPPORTED;

    return i801_init();
}

public NTSTATUS:unload() {
    if (i801_mmio_base != NULL)
        io_space_unmap(i801_mmio_base, SMBMBAR_SIZE);
    return STATUS_SUCCESS;
}
