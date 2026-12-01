"""Compile the module and exercise its actual wait function in a user-mode Pawn VM."""
import argparse
from pathlib import Path
import re
import subprocess
from tempfile import TemporaryDirectory

FLAGS = ['-C64', '-;+', '-(+', '-p']

def run(source, pawncc, pawnrun, combined):
    source = source.resolve()
    module = (source / 'SmbusI801.p').read_text()
    start = module.index('NTSTATUS:i801_wait_intr(')
    end = module.index('NTSTATUS:i801_transaction(', start)
    wait = module[start:end]
    stub = """const NO_SLEEPMODE_IOCTL = 1;
const i801_smba = 0;
const NTSTATUS:STATUS_SUCCESS = NTSTATUS:0;
const NTSTATUS:STATUS_IO_TIMEOUT = NTSTATUS:1;
new wall, quantum, polls, sleeps, spins, first_poll_time;
new busy_polls, finish_flags, last_sleep, last_spin, token;
stock Void:microsleep(us) {
    sleeps++;
    last_sleep = us;
    wall += (quantum > 0) ? ((us + quantum - 1) / quantum) * quantum : us;
}
stock Void:microsleep2(us) { spins++; last_spin = us; wall += us; }
stock get_tick_count() { return wall / 1000; }
stock virtual_read_byte(reg, &value) {
    if (reg != SMBHSTSTS) { token = -100; }
    if (polls == 0) { first_poll_time = wall; }
    value = (polls++ < busy_polls) ? token : finish_flags;
}
"""
    constants = []
    for name in ['SMBHSTSTS','SMBHSTSTS_HOST_BUSY','SMBHSTSTS_INTR','SMBHSTSTS_DEV_ERR',
                 'SMBHSTSTS_BUS_ERR','SMBHSTSTS_FAILED','MAX_TIMEOUT']:
        constants.append(re.search(r'^#define '+name+r'\s+([^\n/]+)', module, re.M).group(0))
    # The upstream mask is a multiline macro. Take the full definition from the module.
    mask = re.search(r'^#define STATUS_ERROR_FLAGS[^\n]+\n[^\n]+',module,re.M).group()
    macros = '#define BIT(%0) (1 << (%0))\n' + '\n'.join(constants+[mask])
    cases = """
new const sizes[] = [1,6,32];
main() {
    for (new mode = 0; mode < 3; mode++) {
        set_sleep_mode(SleepMode:mode);
        for (new i = 0; i < sizeof sizes; i++) {
            for (new coarse = 0; coarse <= 1; coarse++) {
                quantum = coarse * 15625;
                for (new scenario = 0; scenario < 9; scenario++) {
                    wall = polls = sleeps = spins = 0;
                    last_sleep = last_spin = -1;
                    token = SMBHSTSTS_HOST_BUSY;
                    busy_polls = scenario == 1 ? 2 : 0;
                    finish_flags = SMBHSTSTS_INTR;
                    if (scenario == 2) { finish_flags = SMBHSTSTS_DEV_ERR; }
                    if (scenario == 3) { finish_flags = SMBHSTSTS_BUS_ERR; }
                    if (scenario == 4) { finish_flags = SMBHSTSTS_FAILED; }
                    if (scenario == 5) { finish_flags = STATUS_ERROR_FLAGS | SMBHSTSTS_INTR; }
                    if (scenario == 6) { busy_polls = 100000; }
                    if (scenario == 7) { busy_polls = 1; token |= SMBHSTSTS_INTR; }
                    if (scenario == 8) { busy_polls = 1; token = 0; }
                    new status_flags;
                    new NTSTATUS:status = i801_wait_intr(status_flags, sizes[i]);
                    new initial = (10 + 9 * sizes[i]) * 10;
                    new short_us = 10;
                    new expected_first = initial + short_us;
                    if (mode == 1 && coarse) { expected_first = quantum + short_us; }
                    if (mode == 2 && coarse) { expected_first = combined ? quantum : 2 * quantum; }
                    if (first_poll_time != expected_first) { return 1; }
                    if (scenario == 6) {
                        if (status != STATUS_IO_TIMEOUT || wall < MAX_TIMEOUT * 1000) { return 2; }
                    } else {
                        if (status != STATUS_SUCCESS || status_flags != (finish_flags & STATUS_ERROR_FLAGS)) { return 3; }
                        if (polls != busy_polls + 1) { return 4; }
                    }
                    if (mode == 0 && (sleeps || spins != polls+1 || last_spin != short_us)) { return 5; }
                    if (mode == 1 && (sleeps != 1 || spins != polls || last_sleep != initial)) { return 6; }
                    if (mode == 2 && (spins || sleeps != polls + (combined ? 0 : 1))) { return 7; }
                    if (mode == 2 && polls == 1 && combined && last_sleep != initial+short_us) { return 8; }
                    if (mode == 2 && polls > 1 && last_sleep != short_us) { return 9; }
                }
            }
        }
    }
    return 12345;
}
"""
    with TemporaryDirectory() as temp:
        folder = Path(temp)
        # First compile the unmodified on-disk module against its real headers.
        subprocess.run([pawncc, source/'SmbusI801.p','-i'+str(source/'include'),
                        '-o'+str(folder/'real.amx'),*FLAGS],cwd=source,check=True)
        (folder/'pawnio.inc').write_text('// Host operations supplied in the fixture.\n')
        (folder/'sleepmode.inc').write_bytes((source/'sleepmode.inc').read_bytes())
        (folder/'test.p').write_text(macros+'\n'+stub+'\n#include "sleepmode.inc"\n'+wait+
                                     '\nnew combined = '+str(int(combined))+';\n'+cases)
        subprocess.run([pawncc,'test.p','-i'+str(folder),*FLAGS],cwd=folder,check=True)
        result = subprocess.run([pawnrun,'test.amx'],cwd=folder,check=True,capture_output=True,text=True)
        if not re.search(r'Return value:\s*12345\b',result.stdout):
            raise RuntimeError(result.stdout+result.stderr)
    print('162 simulated cases passed on '+('patched' if combined else 'original')+' module.')

if __name__ == '__main__':
    ap=argparse.ArgumentParser(description=__doc__)
    ap.add_argument('source',type=Path,help='PawnIO.Modules source tree')
    ap.add_argument('--original',action='store_true',help='test an unpatched baseline')
    ap.add_argument('--pawncc',default='pawncc')
    ap.add_argument('--pawnrun',default='pawnrun')
    args=ap.parse_args()
    run(args.source,args.pawncc,args.pawnrun,not args.original)
