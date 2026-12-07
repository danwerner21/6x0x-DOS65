"""cobctest.py - compile with dos65/cobc.com on the emulator and compare with
cobc.py --engine orig (the original C64 passes).

    py -3 tools/cobctest.py [-v]

Puts COBC.COM's overlays (dos65/*.ovl, of the same build) on a temporary
DOS/65 "disk" and runs COBC under dos65sim.py:

1. The samples in tests/samples (under their DOS/65 names): PROG.C1 and
   PROG.C2 must be byte-identical to what cobc.py makes from the same
   text, apart from the $1A padding of the last DOS/65 record, and the
   messages and the summary lines must be the same.
2. Source forms, each compared with cobc.py on the same text: ADDING
   without sequence numbers, in lower case, with tabs, CR LF and $1A
   padding; with CR-only line ends, no end on the last line and an
   86-column comment line; and numbered, with LF line ends and the lines
   in reverse order (so LN_STORE inserts each one before the last; the
   symbol table then has another order, but the program runs as ADDING).
3. Errors: a program with compiler errors gives the same listing as
   cobc.py; a line the tokeniser rejects is shown with its number; in
   both cases nothing is written.  No name, a missing source, a missing
   overlay, and an overlay from another build.  A source that names the
   computer C64 is refused like cobc.py refuses it (DOS65 is wanted).
4. The programs COBC compiled run with COBR.COM exactly as the ones
   cobc.py compiled: the same console output and the same data files.
5. Screen syntax (milestone 5): a program with positions, ERASE, the
   ACCEPT options and ON ESCAPE compiles, with the ESCAPE slots pointing at
   the period that ends the imperative statement; every bad form in another
   program gets **INVALID ENTRY and nothing is written.  An error after an
   ACCEPT ... ON ESCAPE lists that line as written (the listing and
   SKIP_STATEMENT skip ESCAPE's slot, as ERROR's).
6. Screen run time (milestone 5): COBR.COM runs such programs (compiled
   by COBC) on a model of an ANSI terminal: positions, ERASE, the field
   editor with PROMPT, UPDATE, AUTO-SKIP, BS and a full field (BEL), ESC
   with and without ON ESCAPE, ACCEPT-1-KEY, the C64's ACCEPT, and the
   limits of a position (0 and less is 1, over 255 is 255), and numeric
   fields (decimals, sign, numeric edited, text that is not a number: BEL
   and the field again, or with ESC the item unchanged).  COBRV.COM
   runs them on a model of the PC6502's video card and its BIOS driver,
   in 80 and in 40 columns: the same screens (a position past the screen
   is its last column), and the cursor (a colour cell) only where the
   BIOS has it.

7. The listing (COBC PROG L / P): every line with its messages under it,
   pages with a header and form feeds, the summary at the end; the same
   .C1/.C2 with or without it; P sends it to the list device.

-v prints the console transcripts.  Build dos65/ first (make there).  Exit
status 0 when everything passes.
"""
import os, re, shutil, sys, tempfile

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, HERE)
import cobc, cobcomp_ref, dos65sim         # noqa: E402

ROOT = os.path.join(HERE, '..')
DOS65 = os.path.join(ROOT, 'dos65')
SAMPLES = os.path.join(ROOT, 'tests', 'samples')
COBC = os.path.join(DOS65, 'cobc.com')
COBR = os.path.join(DOS65, 'cobr.com')
COBRV = os.path.join(DOS65, 'cobrv.com')
OVLS = ('COEDIT', 'COSYN', 'COSYNP')
NAMES = (('ADDING', 'ADDING'), ('BUILD-DATA1', 'BUILDD1'), ('LIST-DATA1', 'LISTD1'),
         ('RELW', 'RELW'), ('RELR', 'RELR'))
VERBOSE = '-v' in sys.argv
failed = 0


def check(label, ok, detail=''):
    global failed
    print('   %-50s %s' % (label, 'ok' if ok else 'FAILED ' + detail))
    failed += not ok


def run(com, disk, args, script='', cols=None):
    """cols: run on a VideoCard of that width (sim.card)"""
    sim = dos65sim.Dos65(disk, script)
    if cols:
        sim.card = VideoCard(sim, cols)
    sim.load(com, args)
    how = sim.run()
    if VERBOSE:
        print('   --- %s %s' % (os.path.basename(com).upper(), ' '.join(args)))
        print('\n'.join('   | ' + l for l in sim.console().split('\n')))
        print('   --- %s' % how)
    return sim, how


def compile_dos(disk, name):
    """COBC NAME -> (how it ended, console lines after the banner)"""
    sim, how = run(COBC, disk, [name])
    lines = [l.rstrip() for l in sim.console().split('\n')]
    return how, [l for l in lines[1:] if l]


def compile_host(src, outbase):
    """cobc.py on the PC with the original passes (its own default for these
    programs would be COBC.COM, the thing under test) -> (memory or None,
    messages, ok); saves when ok"""
    mem, msgs, ok = cobc.compile_file(src, engine='orig')
    if ok:
        cobcomp_ref.save(mem, outbase, cobc.DEFAULT_TOP)
    return mem, msgs, ok


def summary(name, mem):
    w = cobc.w
    end, tab = w(mem, cobc.PH_CODE_END), w(mem, cobc.PH_TAB_PTR)
    return ['%s.C1  $6500-$%04X' % (name, end - 1),
            '%s.C2  $%04X-$%04X  (%d BYTES FREE)' % (name, tab, cobc.DEFAULT_TOP, tab - end)]


def same_files(disk, name, ref):
    """the files COBC wrote == cobc.py's, padded with $1A to whole records"""
    for x in ('C1', 'C2'):
        p = os.path.join(disk, name + '.' + x)
        a = open(p, 'rb').read() if os.path.isfile(p) else b''
        b = open(ref + '.' + x, 'rb').read()
        if a != b + b'\x1a' * (-len(b) % 128):
            return False
    return True


def compare(disk, ref_dir, name, host_src, label):
    """compile NAME.COB on the disk with COBC and host_src with cobc.py"""
    ref = os.path.join(ref_dir, name)
    mem, msgs, ok = compile_host(host_src, ref)
    assert ok, msgs
    how, lines = compile_dos(disk, name)
    check('%s: same C1/C2 bytes' % label, same_files(disk, name, ref))
    check('%s: same messages and summary' % label,
          how == 'returned' and lines == [m for m in msgs] + summary(name, mem), repr(lines))


def write(path, data):
    with open(path, 'wb') as f:
        f.write(data)


def sample_lines(sample):
    raw = open(os.path.join(SAMPLES, sample + '.COB'), 'rb').read().decode('latin1')
    return [l for l in raw.replace('\r\n', '\n').split('\n') if l]


HEAD = '''        IDENTIFICATION DIVISION.
        PROGRAM-ID. %s.
        ENVIRONMENT DIVISION.
        CONFIGURATION SECTION.
        SOURCE-COMPUTER. DOS65.
        OBJECT-COMPUTER. DOS65.
        DATA DIVISION.
        WORKING-STORAGE SECTION.
        77  R PIC 99 VALUE 5.
        77  C PIC 999 VALUE 10.
        77  NAM PIC X(10).
        77  AMT PIC 9(5)V99.
        01  TAB.
            02 T PIC 99 OCCURS 3 TIMES.
        PROCEDURE DIVISION.
'''
FORM = '''        START-UP.
                DISPLAY (1, 1) ERASE.
                DISPLAY (R, 10) "NAME:" (R + 1, C - 2) "AMOUNT:".
                DISPLAY (R, C) NAM, T (2) (3, 4) ERASE.
                ACCEPT (R, 16) NAM WITH PROMPT UPDATE AUTO-SKIP.
                ACCEPT (R, 16) NAM ON ESCAPE GO TO DONE.
                ACCEPT NAM ESCAPE DISPLAY "ESC" STOP RUN.
                ACCEPT-1-KEY (24, 1) NAM.
                DISPLAY "A", "B".
        DONE.
                STOP RUN.
'''
BADFORM = '''        START-UP.
                DISPLAY (1, 1).
                DISPLAY (NAM, 1) "X".
                DISPLAY (AMT, 1) "X".
                DISPLAY (1, 1 + R) "X".
                DISPLAY (1) "X".
                DISPLAY (1, 2, 3) "X".
                ACCEPT (1, 1) NAM ON PROMPT.
                ACCEPT-1-KEY NAM WITH PROMPT.
                DISPLAY (1.5, 1) "X".
                DISPLAY (-1, 1) "X".
                DISPLAY "OK".
                STOP RUN.
'''

SCREEN_HEAD = '''        IDENTIFICATION DIVISION.
        PROGRAM-ID. %s.
        ENVIRONMENT DIVISION.
        CONFIGURATION SECTION.
        SOURCE-COMPUTER. DOS65.
        OBJECT-COMPUTER. DOS65.
        DATA DIVISION.
        WORKING-STORAGE SECTION.
        77  R PIC 99 VALUE 5.
        77  C PIC 999 VALUE 10.
        77  NAM PIC X(10) VALUE "OLD".
        77  AMT PIC 9(5) VALUE 123.
        77  K PIC X.
        01  TAB.
            02 T PIC 99 OCCURS 3 TIMES.
        77  D PIC S9(3)V99 VALUE 12.5.
        77  U PIC 999.
        77  E PIC ZZ,ZZ9.99.
        PROCEDURE DIVISION.
'''
# (name, procedure division, keys, {row: text}, terminal codes that must appear)
SCREEN_RUNS = [
    ('SCRA', '''        START-UP.
                DISPLAY (4, 3) "JUNK".
                DISPLAY (1, 1) ERASE.
                DISPLAY (R, 10) "NAME:" (R + 1, C - 2) "AMOUNT:".
                ACCEPT (R, 16) NAM WITH PROMPT.
                ACCEPT (R + 1, 16) AMT UPDATE ON ESCAPE GO TO ESCD.
                ACCEPT (10, 1) NAM PROMPT AUTO-SKIP.
                ACCEPT-1-KEY (12, 1) K.
                DISPLAY (14, 1) NAM "/" AMT "/" K.
                ACCEPT (15, 1) K.
                DISPLAY (0, 300) "X" (R - 9, 1) "Y".
                STOP RUN.
        ESCD.
                DISPLAY (20, 1) "ESCAPED " NAM.
                STOP RUN.
''', 'abc\bD|9|ABCDEFGHIJKAB|',
     {1: 'Y' + ' ' * 253 + 'X', 4: '', 5: '         NAME: ABD', 6: '       AMOUNT: 90123', 10: 'ABCDEFGHIJ',
      14: 'ABCDEFGHIJ/90123/K', 15: 'A', 20: ''},
     ['ESC[J', 'ESC[5;16H', 'ESC[6;8H', 'BEL', 'ESC[1;255H', 'ESC[1;1H']),
    ('SCRB', '''        START-UP.
                ACCEPT (3, 1) K ESCAPE DISPLAY (4, 1) "ESC1".
                DISPLAY (5, 1) "AFTER1 " K.
                ACCEPT (6, 1) K ESCAPE DISPLAY (7, 1) "ESC2".
                DISPLAY (8, 1) "AFTER2 " K.
                ACCEPT (9, 1) K.
                DISPLAY (10, 1) "[" K "]".
                ACCEPT (R + 7, 1) NAM PROMPT.
                DISPLAY (13, 1) "[" NAM "]" ERASE (13, 30) T (2) "*".
                ACCEPT (R + 1, 16) AMT ON ESCAPE GO TO ESCD.
                STOP RUN.
        ESCD.
                DISPLAY (20, 1) "ESCAPED " AMT.
                STOP RUN.
''', 'Q|R\x1bZ\x1bYZ|\b7\x1b',
     {4: '', 5: 'AFTER1 Q', 7: 'ESC2', 8: 'AFTER2 R', 10: '[Z]', 12: 'YZ',
      13: '[YZ        ]                 99*', 20: 'ESCAPED 00007'},
     ['ESC[13;1H', 'ESC[J', 'ESC[13;30H']),
    ('SCRV', '''        START-UP.
                DISPLAY (1, 1) ERASE.
                DISPLAY (3, 1) "AAAA" (4, 1) "DDDD".
                DISPLAY (20, 5) "BBBB" (23, 70) "CCCC".
                DISPLAY (3, 3) ERASE.
                ACCEPT (2, 1) NAM PROMPT.
                DISPLAY (5, 1) NAM.
                STOP RUN.
''', 'XY\b\bZ|',
     {2: 'Z', 3: 'AA', 4: '', 5: 'Z', 20: '', 23: ''},
     ['ESC[3;3H', 'ESC[J']),
    ('SCRN', '''        START-UP.
                DISPLAY (1, 1) ERASE.
                ACCEPT (2, 1) D UPDATE.
                ACCEPT (3, 1) D.
                ACCEPT (4, 1) U.
                ACCEPT (5, 1) U.
                ACCEPT (6, 1) E.
                ACCEPT (7, 1) U ON ESCAPE DISPLAY (8, 1) "ESC".
                ACCEPT (9, 1) U.
                DISPLAY (10, 1) U "/" E.
                MOVE D TO E.
                DISPLAY (11, 1) E.
                STOP RUN.
''', '|-7.25|1X|\b2|-5|\b\b5|1,234.5|Q\x1b|',
     {2: ' 012.50', 3: '-007.25', 4: '012', 5: '005', 6: ' 1,234.50', 7: '005', 8: 'ESC',
      9: '000', 10: '000/ 1,234.50', 11: '     7.25'},
     ['BEL']),
]
# what the video card shows differently: (name, columns) -> {row: text}
CARD_ROWS = {('SCRA', 80): {1: 'Y' + ' ' * 78 + 'X'}, ('SCRA', 40): {1: 'Y' + ' ' * 38 + 'X'}}


class VideoCard:
    """the PC6502's memory-mapped video card and its BIOS driver
    (6x0x-DOS65 6502PC_firmware/bios_video.asm), as far as COBRV.COM uses
    it, on a Dos65 simulator: the far call at $FFF0 (function in $32) and
    PEM's console output both go to it.  The cursor position is in the
    simulator's memory ($0647/$0648, 0-based) as on the PC6502; the cursor
    is a cell of colour CSR, and the colour under it is kept in .under, as
    the BIOS does.  A position off the screen, or a function COBRV should
    not call, is an error (.errors)."""
    CUR, CSR = 0x1E, 0xE1                   # the BIOS's print and cursor colours
    ROWS = 24

    def __init__(s, sim, cols=80):
        s.sim, s.m, s.cols = sim, sim.mem, cols
        s.m[0x064C] = 1 if cols == 80 else 0
        s.m[0x0649] = 1                     # SHOWCRSR
        s.ch = [[' '] * cols for _ in range(s.ROWS)]
        s.col = [[s.CUR] * cols for _ in range(s.ROWS)]
        s.under = s.CUR
        s.errors = []
        s.calls = {}
        s.set(0, 0)
        s.paint()
        sim.cpu.traps[0xFFF0] = s.far
        pem = sim.pem

        def pem_card(cpu):
            n = len(sim.out)
            pem(cpu)
            for c in ''.join(sim.out[n:]):
                s.wrvid(ord(c))
        sim.cpu.traps[dos65sim.PEM] = pem_card

    def xy(s):
        return s.m[0x0647], s.m[0x0648]

    def set(s, x, y):
        s.m[0x0647], s.m[0x0648] = x, y

    def cell(s):
        x, y = s.xy()
        if not (x < s.cols and y < s.ROWS):
            s.errors.append('cursor off the screen at %d,%d' % (x, y))
            return 0, 0
        return x, y

    def paint(s):                           # PAINTCURSOR, FPAINTCURSOR
        x, y = s.cell()
        s.under = s.col[y][x]
        s.col[y][x] = s.CSR

    def unpaint(s):
        x, y = s.cell()
        s.col[y][x] = s.under

    def scroll(s):
        s.ch = s.ch[1:] + [[' '] * s.cols]
        s.col = s.col[1:] + [[s.CUR] * s.cols]
        s.set(0, s.ROWS - 1)

    def wrvid(s, a):
        s.unpaint()
        x, y = s.xy()
        if a == 13:
            s.set(0, y)
        elif a == 10:
            s.set(x, y + 1)
            if y + 1 == s.ROWS:
                s.scroll()
        elif a == 8:                        # BS erases
            if x or y:
                x, y = (x - 1, y) if x else (s.cols - 1, y - 1)
            s.set(x, y)
            s.ch[y][x] = ' '; s.col[y][x] = s.CUR
        else:
            x, y = s.cell()
            s.ch[y][x] = chr(a); s.col[y][x] = s.CUR
            x, y = (0, y + 1) if x == s.cols - 1 else (x + 1, y)
            s.set(x, y)
            if y == s.ROWS:
                s.scroll()
        s.paint()

    def far(s, cpu):
        f = s.m[0x32]
        s.calls[f] = s.calls.get(f, 0) + 1
        if f == 19:
            s.wrvid(cpu.a)
        elif f == 37:
            s.set(cpu.x, cpu.y)
        elif f == 38:                       # CLEARSCREEN: .under is left as it was
            s.ch = [[' '] * s.cols for _ in range(s.ROWS)]
            s.col = [[s.CUR] * s.cols for _ in range(s.ROWS)]
            s.set(0, 0)
            s.col[0][0] = s.CSR
        elif f == 58:
            s.paint()
        elif f == 59:
            s.unpaint()
        else:
            s.errors.append('driver function %d' % f)

    def rows(s):
        return [''.join(l).rstrip() for l in s.ch]

    def cursor_ok(s):
        """the cursor colour is on the cursor's cell and nowhere else"""
        x, y = s.xy()
        csr = [(c, r) for r in range(s.ROWS) for c in range(s.cols) if s.col[r][c] == s.CSR]
        return csr == [(x, y)] and all(v in (s.CUR, s.CSR) for l in s.col for v in l)


def ansi_screen(out, nrows=24, ncols=300):
    """the screen an ANSI terminal shows for the output (no scrolling: lines
    past the last row stay on it) -> (rows, terminal codes and BELs)"""
    scr = [[' '] * ncols for _ in range(nrows)]
    r = c = i = 0
    log = []
    while i < len(out):
        ch = out[i]
        if ch == '\x1b':
            m = re.match(r'\x1b\[([0-9;]*)([A-Za-z])', out[i:])
            if m.group(2) == 'H':
                a, b = m.group(1).split(';')
                r, c = int(a) - 1, int(b) - 1
            elif m.group(2) == 'J':
                scr[r][c:] = [' '] * (ncols - c)
                for y in range(r + 1, nrows):
                    scr[y] = [' '] * ncols
            log.append('ESC[%s%s' % m.groups())
            i += m.end()
            continue
        if ch == '\r':
            c = 0
        elif ch == '\n':
            r = min(r + 1, nrows - 1)
        elif ch == '\b':
            c = max(c - 1, 0)
        elif ch == '\x07':
            log.append('BEL')
        elif r < nrows and c < ncols:
            scr[r][c] = ch
            c += 1
        i += 1
    return [''.join(l).rstrip() for l in scr], log


def main():
    for p in [COBC, COBR, COBRV] + [os.path.join(DOS65, o.lower() + '.ovl') for o in OVLS]:
        if not os.path.isfile(p):
            print('build dos65/ first: %s is missing' % os.path.basename(p)); sys.exit(2)
    with tempfile.TemporaryDirectory() as disk, tempfile.TemporaryDirectory() as ref_dir:
        for o in OVLS:
            shutil.copy(os.path.join(DOS65, o.lower() + '.ovl'), os.path.join(disk, o + '.OVL'))

        print('1. the samples')
        for sample, name in NAMES:
            shutil.copy(os.path.join(SAMPLES, sample + '.COB'), os.path.join(disk, name + '.COB'))
            compare(disk, ref_dir, name, os.path.join(SAMPLES, sample + '.COB'), name)

        print('2. source forms')
        src = sample_lines('ADDING')
        out = []
        for l in src:                            # A: no numbers, lower case, tabs
            body = l[6:]
            if body[:1] not in ('*', '/'):
                q = False; b = ''
                for ch in body:
                    if ch == '"':
                        q = not q
                    b += ch if q else ch.lower()
                body = b
            out.append('\t' + body[2:] if body.startswith('  ') else '      ' + body)
        text = ('\r\n'.join(out) + '\r\n').encode('latin1')
        write(os.path.join(disk, 'FORMA.COB'), text + b'\x1a' * 40)
        write(os.path.join(ref_dir, 'FORMA.COB'), text)
        compare(disk, ref_dir, 'FORMA', os.path.join(ref_dir, 'FORMA.COB'),
                'no numbers, lower case, tabs, CR LF, $1A')
        text = '\r'.join(['      * ' + 'X' * 80] + src).encode('latin1')      # B
        write(os.path.join(disk, 'FORMB.COB'), text)
        write(os.path.join(ref_dir, 'FORMB.COB'), text)
        compare(disk, ref_dir, 'FORMB', os.path.join(ref_dir, 'FORMB.COB'),
                'CR only, no last line end, 86 columns')
        text = ('\n'.join(reversed(src)) + '\n').encode('latin1')               # C
        write(os.path.join(disk, 'FORMC.COB'), text)
        write(os.path.join(ref_dir, 'FORMC.COB'), text)
        compare(disk, ref_dir, 'FORMC', os.path.join(ref_dir, 'FORMC.COB'),
                'numbered, LF, lines in reverse order')

        print('3. errors')
        bad = '\n'.join(sample_lines('RELW')).replace(
            'WRITE SEQ-REC INVALID KEY DISPLAY "INVALID 1".', 'WRITE SEQ-REC.').replace(
            'MOVE 300 TO', 'MOVE 300 TOO') + '\n'
        write(os.path.join(disk, 'BAD.COB'), bad.encode('latin1'))
        write(os.path.join(ref_dir, 'BAD.COB'), bad.encode('latin1'))
        mem, msgs, ok = compile_host(os.path.join(ref_dir, 'BAD.COB'), None)
        how, lines = compile_dos(disk, 'BAD')
        check('compiler errors: the listing of cobc.py',
              not ok and how == 'returned' and lines == msgs + ['NOT COMPILED'], repr(lines))
        check('... with two INVALID ENTRY', sum('INVALID ENTRY' in l for l in lines) == 2)
        check('... and nothing written', not any(os.path.isfile(os.path.join(disk, 'BAD.' + x)) for x in ('C1', 'C2')))
        tok = '\n'.join(sample_lines('ADDING'))
        lines_tok = tok.split('\n')
        i = next(k for k, l in enumerate(lines_tok) if l[6:].strip().startswith('PROCEDURE'))
        lines_tok.insert(i, '%06d 77  BADPIC PIC 9(3)X(.' % (int(lines_tok[i][:6]) - 1))
        tok = '\n'.join(lines_tok) + '\n'
        write(os.path.join(disk, 'TOK.COB'), tok.encode('latin1'))
        write(os.path.join(ref_dir, 'TOK.COB'), tok.encode('latin1'))
        mem, msgs, ok = compile_host(os.path.join(ref_dir, 'TOK.COB'), None)
        how, lines = compile_dos(disk, 'TOK')
        want = [re.sub(r' \(.*\)$', '', m) for m in msgs] + ['NOT COMPILED']     # cobtok adds a reason
        check('rejected line: shown with its number', not ok and how == 'returned' and lines == want,
              repr(lines) + ' ' + repr(want))
        check('... and nothing written', not any(os.path.isfile(os.path.join(disk, 'TOK.' + x)) for x in ('C1', 'C2')))
        c64 = '\n'.join(sample_lines('ADDING')).replace('COMPUTER.  DOS65.', 'COMPUTER.  C64.').replace(
            'COMPUTER. DOS65.', 'COMPUTER. C64.') + '\n'
        write(os.path.join(disk, 'C64NAME.COB'), c64.encode('latin1'))
        write(os.path.join(ref_dir, 'C64NAME.COB'), c64.encode('latin1'))
        mem, msgs, ok = compile_host(os.path.join(ref_dir, 'C64NAME.COB'), None)
        how, lines = compile_dos(disk, 'C64NAME')
        check('SOURCE-/OBJECT-COMPUTER C64 refused (DOS65 wanted)',
              not ok and how == 'returned' and lines == msgs + ['NOT COMPILED']
              and lines[-3:-1] == ['000500 SOURCE-COMPUTER.  C64.', '********INVALID ENTRY'], repr(lines))
        how, lines = compile_dos(disk, '')
        check('no name: usage', how == 'returned' and lines and lines[0].startswith('USAGE'), repr(lines))
        how, lines = compile_dos(disk, 'NOSUCH')
        check('missing source: NO FILE NOSUCH.COB', how == 'returned' and lines == ['NO FILE NOSUCH.COB'], repr(lines))
        p = os.path.join(disk, 'COSYN.OVL')
        good = open(p, 'rb').read()
        os.rename(p, p + '.KEEP')
        how, lines = compile_dos(disk, 'ADDING')
        check('missing overlay: NO FILE COSYN.OVL', how == 'returned' and lines[-1:] == ['NO FILE COSYN.OVL'], repr(lines))
        write(p, good[:-2] + bytes([good[-2] ^ 0xFF, good[-1]]))
        how, lines = compile_dos(disk, 'ADDING')
        check('overlay of another build refused',
              how == 'returned' and lines[-1:] == ['NOT FROM THIS BUILD OF COBC.COM: COSYN.OVL'], repr(lines))
        os.remove(p)
        os.rename(p + '.KEEP', p)

        print('4. run with COBR.COM')
        for name, script in (('ADDING', '12.50+7.25+3-SX9+1234567.89+T5E'), ('RELW', ''), ('RELR', '')):
            a, how_a = run(COBR, disk, [name], script)
            b, how_b = run(COBR, ref_dir, [name], script)
            check('%s: the same output as compiled by cobc.py' % name,
                  how_a == how_b == 'returned' and a.console() == b.console() and '**END PROG' in a.console(),
                  repr(a.console()[-200:]))
        a, how_a = run(COBR, disk, ['FORMC'], '12.50+7.25+3-SX9+1234567.89+T5E')
        b, how_b = run(COBR, ref_dir, ['ADDING'], '12.50+7.25+3-SX9+1234567.89+T5E')
        check('ADDING with its lines reversed runs as ADDING', how_a == how_b == 'returned' and a.console() == b.console())
        ra = open(os.path.join(disk, 'REL1.DAT'), 'rb').read()
        rb = open(os.path.join(ref_dir, 'REL1.DAT'), 'rb').read()
        check('RELW: the same REL1.DAT', ra == rb and len(ra) == 235 * 128)
        print('5. screen syntax')
        write(os.path.join(disk, 'FORM.COB'), (HEAD % 'FORM' + FORM).encode('latin1'))
        how, lines = compile_dos(disk, 'FORM')
        check('positions, ERASE, options, ON ESCAPE compile',
              how == 'returned' and lines[1:2] and lines[1].startswith('FORM.C1') and len(lines) == 3, repr(lines))
        c1 = open(os.path.join(disk, 'FORM.C1'), 'rb').read() if os.path.isfile(os.path.join(disk, 'FORM.C1')) else b'\0\0'
        base, img = c1[0] | c1[1] << 8, c1[2:]
        slots = [img[i + 1:i + 5] for i, x in enumerate(img) if x == 0x5D]
        check('... two ESCAPE slots, each at the period of its line',
              len(slots) == 2 and all(img[(t[2] | t[3] << 8) - base] == 0x11 for t in slots), repr(slots))
        write(os.path.join(disk, 'BADFORM.COB'), (HEAD % 'BADFORM' + BADFORM).encode('latin1'))
        how, lines = compile_dos(disk, 'BADFORM')
        bad = [l for l in BADFORM.split('\n') if l.strip() and 'OK' not in l and 'STOP' not in l
               and 'START-UP' not in l]
        check('%d bad forms: one **INVALID ENTRY each' % len(bad),
              how == 'returned' and sum('INVALID ENTRY' in l for l in lines) == len(bad)
              and lines[-1] == 'NOT COMPILED', repr(lines))
        check('... and nothing written', not os.path.isfile(os.path.join(disk, 'BADFORM.C1')))
        write(os.path.join(disk, 'ESCLIST.COB'), (SCREEN_HEAD % 'ESCLIST' + '''        START-UP.
                ACCEPT (R + 1, 16) AMT UPDATE ON ESCAPE GO TO ESCD.
                ACCEPT (5, 1) K ON ESCAPE GO TO ESCD BADWORD.
                GO TO 000170.
                STOP RUN.
        ESCD.
                STOP RUN.
''').encode('latin1'))
        how, lines = compile_dos(disk, 'ESCLIST')
        check('ON ESCAPE lines listed as written before an error',
              how == 'returned' and lines[-1] == 'NOT COMPILED'
              and any(l.endswith('AMT UPDATE ON ESCAPE GO TO ESCD.') for l in lines)
              and any(l.endswith('K ON ESCAPE GO TO ESCD BADWORD.') for l in lines)
              and sum('INVALID ENTRY' in l for l in lines) == 2, repr(lines))
        print('6. screen run time')
        for name, body, keys, want, want_log in SCREEN_RUNS:
            write(os.path.join(disk, name + '.COB'), (SCREEN_HEAD % name + body).encode('latin1'))
            how, lines = compile_dos(disk, name)
            check('%s: compiles' % name, how == 'returned' and len(lines) == 3, repr(lines))
            sim, how = run(COBR, disk, [name], keys)
            rows, log = ansi_screen(''.join(sim.out))
            got = {r: rows[r - 1] for r in want}
            check('%s: the screen' % name, how == 'returned' and got == want, repr((how, got)))
            check('%s: the terminal codes' % name, all(x in log for x in want_log), repr(log))
            for cols in (80, 40):
                sim, how = run(COBRV, disk, [name], keys, cols)
                card = sim.card
                rows = card.rows()
                w = {**want, **CARD_ROWS.get((name, cols), {})}
                got = {r: rows[r - 1] for r in w}
                check('%s: COBRV, %d columns' % (name, cols),
                      how == 'returned' and got == w and not card.errors and card.cursor_ok(),
                      repr((how, got, card.errors, card.xy())))
        print('7. the listing')
        add = os.path.join(ROOT, 'tests', 'samples', 'ADDING.COB')
        shutil.copy(add, os.path.join(disk, 'LADD.COB'))
        before = [open(os.path.join(disk, 'ADDING.' + x), 'rb').read() for x in ('C1', 'C2')]
        sim, how = run(COBC, disk, ['LADD', 'L'])
        after = [open(os.path.join(disk, 'LADD.' + x), 'rb').read() for x in ('C1', 'C2')]
        check('ADDING with L: the same C1/C2', how == 'returned' and before == after)
        lst = open(os.path.join(disk, 'LADD.LST'), 'rb').read().decode('latin1')
        src = [l.rstrip('\r') for l in open(add, 'rb').read().decode('latin1').split('\n') if l.strip()]
        body = lst.rstrip('\x1a')
        pages = body.split('\f')
        lines = [l for l in body.replace('\f', '').split('\r\n')]
        heads = [l for l in lines if l.startswith('COBOL 64 COMPILER FOR DOS/65   LADD.COB   PAGE ')]
        check('every source line listed, in order',
              [l for l in lines if l[:6].isdigit()] == [l.rstrip()[:80] for l in src], repr(lines[:3]))
        check('pages of 60 lines with a header, form feeds',
              len(heads) == 2 and len(pages) == 3 and pages[2] == ''
              and all(p.count('\r\n') <= 60 for p in pages), repr([p.count('\r\n') for p in pages]))
        check('ends with the summary', body.endswith('LADD.C1  $6500-$6A53\r\nLADD.C2  $AF87-$B1FF  (17715 BYTES FREE)\r\n\f'),
              repr(body[-120:]))
        write(os.path.join(disk, 'LBAD.COB'), (SCREEN_HEAD % 'LBAD' + '''        START-UP.
                ACCEPT (R + 1, 16) AMT UPDATE ON ESCAPE GO TO ESCD.
                MOVE 1 TOO K.
                GO TO 000170.
                STOP RUN.
        ESCD.
                STOP RUN.
''').encode('latin1'))
        sim, how = run(COBC, disk, ['LBAD', 'L'])
        lines = open(os.path.join(disk, 'LBAD.LST'), 'rb').read().decode('latin1').rstrip('\x1a\f').split('\r\n')
        i = [n for n, l in enumerate(lines) if 'MOVE 1 TOO K.' in l]
        j = [n for n, l in enumerate(lines) if 'GO TO 000170.' in l]
        check('errors under their lines', i and j and lines[i[0] + 1] == '********INVALID ENTRY'
              and lines[j[0] + 1] == '********INVALID ENTRY' and lines[-2] == 'NOT COMPILED'
              and sum('INVALID' in l for l in lines) == 2, repr(lines[-12:]))
        sim, how = run(COBC, disk, ['LBAD', 'P'])
        printed = ''.join(sim.lst)
        check('P: the same listing on the list device', printed.rstrip('\f') == '\r\n'.join(lines),
              repr(printed[-80:]))
        write(os.path.join(disk, 'LTOK.COB'), ((SCREEN_HEAD % 'LTOK').replace(
            '        PROCEDURE DIVISION.', '        77  BADPIC PIC 9(3)X(.\n        PROCEDURE DIVISION.') + '''        START-UP.
                STOP RUN.
''').encode('latin1'))
        sim, how = run(COBC, disk, ['LTOK', 'L'])
        lines = open(os.path.join(disk, 'LTOK.LST'), 'rb').read().decode('latin1').rstrip('\x1a\f').split('\r\n')
        k = [n for n, l in enumerate(lines) if 'BADPIC' in l]
        check("the tokeniser's message under its line", k and 'INVALID' in lines[k[0] + 1]
              and lines[-2] == 'NOT COMPILED', repr(lines[-8:]))
        pad = os.path.join(disk, 'PAD')             # overlays padded to 1 KB (XMODEM-1K)
        os.mkdir(pad)
        for o in OVLS:
            ob = open(os.path.join(DOS65, o.lower() + '.ovl'), 'rb').read()
            open(os.path.join(pad, o + '.OVL'), 'wb').write(ob + b'' * (-len(ob) % 1024))
        shutil.copy(os.path.join(disk, 'LBAD.COB'), pad)
        want = open(os.path.join(disk, 'LBAD.LST'), 'rb').read()
        sim, how = run(COBC, pad, ['LBAD', 'L'])
        check('overlays padded to 1 KB: the same listing', how == 'returned'
              and open(os.path.join(pad, 'LBAD.LST'), 'rb').read() == want, how)
    print('FAILED' if failed else 'all checks passed')
    sys.exit(1 if failed else 0)


if __name__ == '__main__':
    main()
