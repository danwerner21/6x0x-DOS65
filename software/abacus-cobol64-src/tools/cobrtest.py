"""cobrtest.py - run the sample programs with dos65/cobr.com on the emulator.

    py -3 tools/cobrtest.py [-v]

Compiles tests/samples/*.COB with cobc.py (table top $B1FF) into a
temporary DOS/65 "disk", then runs COBR.COM under dos65sim.py:

1. BUILD-DATA1 (as BUILDD1) with five records typed in (and one answered
   N), then EXIT: DATA1.DAT must hold the five 40-byte records (200 bytes,
   so two DOS/65 records), padded with $1A.
2. LIST-DATA1 (as LISTD1): reads DATA1 back across the record boundary and
   prints every record on the list device.
3. ADDING with a key script: the totals it displays must be right.
4. Error paths: COBR without a name, a missing program, a C64 build
   (table top $CFFF) and builds for the old tops $B7FF and $B3FF, which must
   be refused without writing above the tables (the screen code at $B200 stays
   as COBR copied it there).
5. Relative files: RELW writes records 1-3 of REL1 in sequential access,
   then 300 and 5 in random access (100-byte records, so the file runs into
   a second extent and records straddle blocks).  RELR reads 2, 300, 5, an
   empty record (4: status 23) and one past the end (301: status 24), then
   the whole file in sequential access, which skips the empty records.
6. The debugger (COBR ADDING D): BREAK1 at line 3400, the options list,
   START-PROG with trace on until the breakpoint, single step (RETURN runs
   one statement, another key goes back to the menu), RESET-OPTIONS,
   TRACE-OFF, RESUME-PROG to the end of the program, EXIT back to DOS/65.
7. The FORM sample (milestone 5: positions, ERASE, the ACCEPT options, ON
   ESCAPE), compiled by cobc.py with COBC.COM, on a model of an ANSI
   terminal: the session first run on the PC6502, and ESC in the amount.
8. The same with COBRV.COM (the build for the PC6502's video card) on a
   model of the card and its BIOS driver, in 80 and in 40 columns.

-v prints the console transcripts.  Build dos65/ first (make there:
cobc.py compiles the samples with dos65/cobc.com).  Exit status 0 when everything passes.
"""
import os, re, shutil, sys, tempfile

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, HERE)
import cobc, cobcomp_ref, dos65sim         # noqa: E402
from cobctest import ansi_screen, VideoCard # noqa: E402

ROOT = os.path.join(HERE, '..')
COM = os.path.join(ROOT, 'dos65', 'cobr.com')
COMV = os.path.join(ROOT, 'dos65', 'cobrv.com')
VERBOSE = '-v' in sys.argv
failed = 0


def check(label, ok, detail=''):
    global failed
    print('   %-46s %s' % (label, 'ok' if ok else 'FAILED ' + detail))
    failed += not ok


def compile_to(disk, sample, name, top=cobc.DEFAULT_TOP):
    mem, msgs, ok = cobc.compile_file(os.path.join(ROOT, 'tests', 'samples', sample + '.COB'), top, 'DOS65')
    assert ok, msgs
    cobcomp_ref.save(mem, os.path.join(disk, name), top)


def run(disk, args, script='', com=None, cols=None):
    """com: COBR.COM by default; cols: run on a VideoCard of that width"""
    sim = dos65sim.Dos65(disk, script)
    if cols:
        sim.card = VideoCard(sim, cols)
    sim.load(com or COM, args)
    how = sim.run()
    if VERBOSE:
        print('   --- COBR %s' % ' '.join(args))
        print('\n'.join('   | ' + l for l in sim.console().split('\n')))
        if sim.lst:
            print('\n'.join('   L ' + l for l in ''.join(sim.lst).split('\r\n')))
        print('   --- %s' % how)
    return sim, how


def untouched_high(sim, com_path=COM):
    """$B200-$B7FF holds the screen code (segment HIGH of cobr.com, or of
    com_path, which COBR copies there at start-up) and nothing is written
    above it"""
    m = open(com_path[:-4] + '.map').read()
    sym = lambda n: int(re.search(n + r'\s+([0-9A-F]+)', m).group(1), 16)
    load, size = sym('__HIGH_LOAD__'), sym('__HIGH_SIZE__')
    com = open(com_path, 'rb').read()
    return (bytes(sim.mem[0xB200:0xB200 + size]) == com[load - 0x800:load - 0x800 + size]
            and not any(sim.mem[0xB800:0xD000]))


def main():
    if not (os.path.isfile(COM) and os.path.isfile(COMV)):
        print('build dos65/ first (cobr.com, cobrv.com)'); sys.exit(2)
    with tempfile.TemporaryDirectory() as disk:
        compile_to(disk, 'BUILD-DATA1', 'BUILDD1')
        compile_to(disk, 'LIST-DATA1', 'LISTD1')
        compile_to(disk, 'ADDING', 'ADDING')
        compile_to(disk, 'RELW', 'RELW')
        compile_to(disk, 'RELR', 'RELR')

        print('1. BUILD-DATA1 writes a sequential file')
        recs = [('JOHN SMITH', '1 MAIN STREET'), ('MARY JONES', '22 HIGH ROAD'), ('ANN LEE', '3 PARK LANE'),
                ('BOB DEAN', '4 MILL ROAD'), ('CAROL KING', '5 BRIDGE STREET')]   # 200 bytes: 2 DOS/65 records
        script = (''.join('%s|%s|Y|' % r for r in recs[:2]) + 'NOBODY|NOWHERE|N|'
                  + ''.join('%s|%s|Y|' % r for r in recs[2:]) + 'EXIT|')
        sim, how = run(disk, ['BUILDD1'], script)
        check('runs to the end and returns to DOS/65', how == 'returned' and '**END PROG' in sim.console())
        p = os.path.join(disk, 'DATA1.DAT')
        want = ''.join(a.ljust(20) + b.ljust(20) for a, b in recs).encode()
        data = open(p, 'rb').read() if os.path.isfile(p) else b''
        check('DATA1.DAT holds the 5 records + $1A padding', data == want + b'\x1a' * (256 - len(want)),
              repr(data[:90]))

        print('2. LIST-DATA1 reads it back to the printer')
        sim, how = run(disk, ['LISTD1'])
        lst = ''.join(sim.lst).replace('\r\n', '\n')
        check('all records on the list device, then end of file',
              lst == '\n' + ''.join(want[i:i + 40].decode() + '\n' for i in range(0, len(want), 40))
              and how == 'returned', repr(lst))

        print('3. ADDING')
        sim, how = run(disk, ['ADDING'], '12.50+7.25+3-SX9+1234567.89+T5E')
        con = sim.console()
        for text in ('12.50+', '7.25+', '3.00-', '16.75+S', 'INVALID ENTRY', '1,234,567.89+', '1,234,584.64+T'):
            check('shows %s' % text, text in con)
        check('E ends the program', con.rstrip().endswith('**END PROG') and how == 'returned')

        print('4. errors')
        sim, how = run(disk, [])
        check('no name: usage', 'USAGE' in sim.console() and how == 'returned')
        sim, how = run(disk, ['NOSUCH'])
        check('missing program: NO FILE NOSUCH.C1', 'NO FILE NOSUCH.C1' in sim.console() and how == 'returned')
        compile_to(disk, 'ADDING', 'C64ADD', 0xCFFF)
        sim, how = run(disk, ['C64ADD'])
        check('C64 build refused', 'NOT A PROGRAM' in sim.console() and how == 'returned')
        check("... screen code intact, nothing written above", untouched_high(sim))
        mem, msgs, ok = cobc.compile_file(os.path.join(ROOT, 'tests', 'samples', 'ADDING.COB'), 0xB7FF)
        cobcomp_ref.save(mem, os.path.join(disk, 'OLDADD'), 0xB7FF)
        sim, how = run(disk, ['OLDADD'])
        check('build for the old table top $B7FF refused', 'NOT A PROGRAM' in sim.console() and how == 'returned')
        check("... screen code intact, nothing written above", untouched_high(sim))
        big = os.path.join(disk, 'OLDBIG')                         # its tables reach below $B200
        cobcomp_ref.save(mem, big, 0xB7FF)
        c2 = open(big + '.C2', 'rb').read()
        open(big + '.C2', 'wb').write(bytes([0x00, 0xB0]) + bytes((c2[0] | c2[1] << 8) - 0xB000) + c2[2:])
        sim, how = run(disk, ['OLDBIG'])
        check('... also when its tables start below $B200', 'NOT A PROGRAM' in sim.console() and how == 'returned')
        check("... screen code intact, nothing written above", untouched_high(sim))
        mem, msgs, ok = cobc.compile_file(os.path.join(ROOT, 'tests', 'samples', 'ADDING.COB'), 0xB3FF)
        cobcomp_ref.save(mem, os.path.join(disk, 'B3ADD'), 0xB3FF)
        sim, how = run(disk, ['B3ADD'])
        check('build for the table top $B3FF refused', 'NOT A PROGRAM' in sim.console() and how == 'returned')
        check("... screen code intact, nothing written above", untouched_high(sim))

        print('5. relative files')
        sim, how = run(disk, ['RELW'])
        con = sim.console()
        check('RELW: every OPEN/WRITE/CLOSE status 00',
              how == 'returned' and 'INVALID' not in con and all(
                  t + ' 00' in con for t in ('OPEN', 'W1', 'W2', 'W3', 'CLOSE', 'W300', 'W5')), how + ' ' + con)
        p = os.path.join(disk, 'REL1.DAT')
        data = open(p, 'rb').read() if os.path.isfile(p) else b''
        rec = lambda n: data[(n - 1) * 100:n * 100]
        empty = bytes([0xFF]) + bytes(99)
        check('REL1.DAT: 235 blocks, past the first extent', len(data) == 235 * 128, str(len(data)))
        check('... records 1, 2, 3, 5, 300 hold their data',
              all(rec(n) == t.ljust(100).encode() for n, t in
                  ((1, 'ONE'), (2, 'TWO'), (3, 'THREE'), (5, 'FIVE'), (300, 'THREE HUNDRED'))))
        check('... records 4, 6 ... 299 are empty ($FF 00 ...)',
              all(rec(n) == empty for n in [4] + list(range(6, 300))))
        sim, how = run(disk, ['RELR'])
        con = sim.console()
        for label, text in (('2', 'R0002 00 TWO '), ('300 (second extent)', 'R0300 00 THREE HUNDRED '),
                            ('5', 'R0005 00 FIVE '), ('4, empty: INVALID KEY, 23', 'INVALID 0004R0004 23'),
                            ('301, past the end: INVALID KEY, 24', 'INVALID 0301R0301 24 -')):
            check('random read %s' % label, text in con, con)
        seq = 'S0001 00 ONE', 'S0002 00 TWO', 'S0003 00 THREE', 'S0005 00 FIVE', 'S0300 00 THREE HUNDRED'
        pos = [con.find(t) for t in seq]
        check('sequential read skips the empty records',
              -1 not in pos and pos == sorted(pos) and 'S0004' not in con and 'S0301' not in con, con)
        check('RELR ends normally', how == 'returned' and 'CLOSE 00' in con)

        print('6. the debugger')
        sim, how = run(disk, ['ADDING', 'D'], '6|003400|9|1|3|2|5X4|16|15|2|+E5|')
        con = sim.console()
        check('COBR PROG D starts the debugger menu', '**START DEBUG' in con and '6=BREAK1' in con)
        check('options list shows BREAK1=003400', 'BREAK1=003400' in con and 'BREAK2=NONE' in con)
        check('START-PROG traces each statement', 'T=002400 START .' in con and 'T=003300 ACCEPT-LOOP .' in con)
        check('... and stops at the breakpoint', 'B=003400' in con)
        check('single step: one statement, then a key', 'T=003400 ACCEPT-1-KEY KEY-IN' in con and 'SINGLE STEP ON' in con)
        lines = [l.rstrip() for l in con.splitlines()]
        k = lines.index('RESET-OPTIONS') if 'RESET-OPTIONS' in lines else -1    # the reply, not the menu text
        rest = lines[k:]
        check('RESUME-PROG after RESET/TRACE-OFF runs to the end',
              k > 0 and 'TRACE-OFF' in rest and '5.00+' in ' '.join(rest) and '**END PROG' in rest
              and not any(l.startswith('T=') for l in rest), repr(rest))
        check('EXIT DEBUG returns to DOS/65', con.rstrip().endswith('EXIT DEBUG') and how == 'returned', how)

        print('7. the FORM sample')
        compile_to(disk, 'FORM', 'FORM')
        form_runs = (('TEST|234|ERER|K', {5: '         NAME: TEST', 6: '       AMOUNT: 23423',
                                          10: 'ERER', 14: 'ERER      /23423/K', 20: ''}),
                     ('AB|1\x1b', {5: '         NAME: AB', 6: '       AMOUNT: 10123',
                                   10: '', 14: '', 20: 'ESCAPED AB'}))
        for keys, want in form_runs:
            sim, how = run(disk, ['FORM'], keys)
            rows, log = ansi_screen(''.join(sim.out))
            got = {r: rows[r - 1] for r in want}
            check('keys %r' % keys, how == 'returned' and got == want and 'ESC[J' in log, repr((how, got)))

        print('8. the FORM sample on the video card (COBRV.COM)')
        for cols in (80, 40):
            for keys, want in form_runs:
                sim, how = run(disk, ['FORM'], keys, COMV, cols)
                card = sim.card
                rows = card.rows()
                got = {r: rows[r - 1] for r in want}
                check('%d columns, keys %r' % (cols, keys),
                      how == 'returned' and got == want and not card.errors and card.cursor_ok()
                      and card.calls.get(38) == 1,
                      repr((how, got, card.errors, card.xy(), card.calls)))
        check('COBRV leaves nothing above its screen code', untouched_high(sim, COMV), '')
    print('FAILED' if failed else 'all checks passed')
    sys.exit(1 if failed else 0)


if __name__ == '__main__':
    main()
