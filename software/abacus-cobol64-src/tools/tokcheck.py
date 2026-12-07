"""tokcheck.py - check cobtok.py against the original COEDIT tokeniser.

    py -3 tools/tokcheck.py [--fuzz N] [--seed S] [--big] [--top $B1FF]

1. tests/samples/*.COB (exported from orig/ with coedit_ref.py --export):
   cobtok and the original code (coedit_ref, 6502 emulator) must build
   byte-identical images and report the same lines as invalid.
2. The same samples against the programs in orig/: every re-tokenised line
   must have the same tokens as the line saved on the C64 (symbol references
   compared by name, operand slots ignored because COSYNP filled them in).
   The samples name the computer DOS65; checks 2 and 3 read them with C64,
   as the C64 saved them.
3. The cobtok images of the samples are compiled by the original COSYN and
   COSYNP (cobcomp_ref.py): no errors, and ADDING, which was saved compiled,
   must come out byte-identical to orig/C1ADDING.prg + C2ADDING.prg.
4. N random programs (default 200) built from valid and invalid pieces,
   compared byte for byte.  --big adds one program that runs out of memory.
5. The DOS/65 dialect (milestone 5): cobtok --dialect dos65 against the
   COEDIT of dos65/cobc.com (coedit_port.py), on the samples, on lines with
   the new syntax, and on N random programs that also use ", " and ESCAPE.
   Skipped when dos65/ is not built.  Its table top is cobc.com's ($B1FF).

--top runs everything with the table top moved (default $CFFF, the C64): the
original code is patched where ca65 -D TABLE_TOP=... changes it.  Check 3
then expects ADDING to equal the C64 file except for pointers into the
table, each moved by exactly the difference.

Exit status 0 when everything matches.
"""
import glob, os, random, re, sys, tempfile

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, HERE)
import cobsrc, cobtok, coedit_ref, coedit_port, cobcomp_ref   # noqa: E402

ROOT = os.path.join(HERE, '..')


def kinds(msgs):
    out = []
    for n, m in msgs:
        k = 'invalid' if m.startswith('**INVALID ENTRY') else 'memory' if m.startswith('**MEMORY') else m
        out.append((n, k))
    return out


def deviation(msgs):
    """cobtok rejects a few inputs the original mishandles (see cobtok DEVIATIONS)"""
    return any(('starts with (' in m or 'too long when tokenised' in m or 'control character' in m)
               for n, m in msgs)


TOP = cobsrc.TABLE_TOP


def compare(lines, label, verbose=True):
    """-> 'ok', 'skip' or a description of the first difference"""
    ref_img, ref_msgs = coedit_ref.tokenise_lines(lines, TOP)
    py_img, py_msgs = cobtok.tokenise_lines(lines, TOP)
    if deviation(py_msgs):
        return 'skip'
    d = ref_img.diff(py_img)
    if d is None and kinds(ref_msgs) != kinds(py_msgs):
        d = 'messages differ:\n  original %s\n  cobtok   %s' % (kinds(ref_msgs)[:8], kinds(py_msgs)[:8])
    if d and verbose:
        print('%s: %s' % (label, d))
    return d or 'ok'


def compare_port(lines, label, verbose=True):
    """check 5: cobtok --dialect dos65 against COBC.COM's COEDIT"""
    ref_img, ref_msgs = coedit_port.tokenise_lines(lines)
    py_img, py_msgs = cobtok.tokenise_lines(lines, ref_img.top, 'dos65')
    if deviation(py_msgs):
        return 'skip'
    d = ref_img.diff(py_img)
    if d is None and kinds(ref_msgs) != kinds(py_msgs):
        d = 'messages differ:\n  COBC.COM %s\n  cobtok   %s' % (kinds(ref_msgs)[:8], kinds(py_msgs)[:8])
    if d and verbose:
        print('%s: %s' % (label, d))
    return d or 'ok'


DOS65_LINES = [
    '    DISPLAY (1, 1) ERASE.', '    DISPLAY (R + 1, 10) NAM (R, 40) "X".', '    DISPLAY X, Y, Z.',
    '    ACCEPT (5, 10) X WITH PROMPT UPDATE AUTO-SKIP ON ESCAPE GO TO A.',
    '    ACCEPT (5,10) X.', '    MOVE A,B TO C.', '    MOVE A ,B TO C.', '    DISPLAY X ,  Y ,',
    '    DISPLAY X,', ' 77  A PIC ZZ,ZZ9, VALUE 1.', ' 77  A PIC 9, VALUE 1.', ' 77  A PIC IS 9 ,',
    '    DISPLAY ESCAPE.', ' ESCAPE.', '    IF A = 1, DISPLAY "Y", ELSE DISPLAY "N".',
    '    DISPLAY "A,B", 1.5, "C" ,"D".', '    DISPLAY (1, 1)', '    ADD 1, 2 TO A, B.',
    '    DISPLAY "A", "B",', '    DISPLAY "A",B.', '    DISPLAY "A"," B".', ' 77  A PIC X VALUE "Y", .',
]


def dos65_token(rng):
    r = rng.random()
    if r < 0.08:
        return 'ESCAPE'
    if r < 0.16:
        return rng.choice(['(5, 10)', '(R, C)', '(R + 1, 2)', '(1,2)', ', ', ' , ', ',', ',,', ', ,'])
    t = rand_token(rng)
    return t + ',' if rng.random() < 0.15 else t


# --- check 2: re-tokenised samples against the C64 files ---

SLOTS = {0x1A: 2, 0x1B: 4, 0x18: 4, 0x50: 4, 0x59: 4, 0x5B: 4}


def load_image(c1, c2):
    m = bytearray(0x10000)
    for p in (c1, c2):
        d = open(p, 'rb').read(); a = d[0] | d[1] << 8
        m[a:a + len(d) - 2] = d[2:]
    return m


def entry_name(m, e):
    off = m[e] & 15; n = m[e + off]
    return bytes(m[e + off + 1:e + off + 1 + n])


def line_tokens(m):
    """{line number: [tokens]} for the live lines of a program in memory m"""
    out = {}
    rec = m[0x6518] | m[0x6519] << 8
    while m[rec] != 3:
        num = bytes(m[rec + 1:rec + 4]).hex()
        p = rec + 6; toks = []
        if m[rec] == 1:
            end = m.index(b'\r', p)
            toks = [bytes(m[p:end + 1])]
        else:
            while m[p] >= 8:
                c = m[p]
                if c == 0x0A:
                    e = m[p + 1] | m[p + 2] << 8
                    toks.append(('ref', entry_name(m, e))); p += 3
                else:
                    toks.append(c); p += 1 + SLOTS.get(c, 0)
        out[num] = (m[rec], toks)
        rec = m[rec + 4] | m[rec + 5] << 8
    return out


def c64_sample(name):
    """a sample as the C64 saved it: SOURCE-/OBJECT-COMPUTER name C64"""
    lines = cobsrc.read_source(os.path.join(ROOT, 'tests', 'samples', name + '.COB'))
    return [(n, re.sub(r'(-COMPUTER\.\s+)DOS65\.', r'\1C64.', t)) for n, t in lines]


def roundtrip(name):
    lines = c64_sample(name)
    img, msgs = cobtok.tokenise_lines(lines, TOP)
    mine = bytearray(0x10000)
    mine[0x6500:0x6500 + len(img.c1)] = img.c1
    mine[img.tab_start:img.top + 1] = img.c2
    orig = load_image(os.path.join(ROOT, 'orig', 'C1%s.prg' % name), os.path.join(ROOT, 'orig', 'C2%s.prg' % name))
    a, b = line_tokens(orig), line_tokens(mine)
    bad = [k for k in a if a[k] != b.get(k)]
    if msgs or bad or set(a) != set(b):
        for k in bad[:3]:
            print('  line %s\n    C64:    %s\n    cobtok: %s' % (k, a[k], b.get(k)))
        return False
    return len(a)


def relocated(old, new, lo, hi, delta):
    """new == old except that 16-bit pointers into lo..hi moved by delta
    (a multiple of 256, so only high bytes change).  -> count or None"""
    if len(old) != len(new):
        return None
    n = 0
    for i in range(len(old)):
        if old[i] == new[i]:
            continue
        if i == 0 or not lo <= (old[i - 1] | old[i] << 8) <= hi:
            return None
        if (new[i] - old[i]) & 0xFF != (delta >> 8) & 0xFF:
            return None
        n += 1
    return n


# --- check 4: random programs ---

USER = ['A', 'B', 'X', 'Y1', 'ITEM-1', 'TOTAL', 'KEY-IN', 'P', 'PARA-1', 'PARA-2', 'CHR', 'DATA1',
        'A' * 30, 'B' * 31, 'BAD-', 'X-Y-Z', 'Q9', 'IS-IT', 'FILLER-2', 'lower', 'A$B', 'END-IT']
NUMBERS = ['0', '1', '12', '01', '02', '77', '7', '1.5', '.5', '123456789012345678',
           '1234567890123456789', '0.000001', '1.2.3', '5A', '99999', '00', '010']
STRINGS = ['"ABC"', '""', '"A""B"', '"HELLO WORLD"', '"ABC', '"AB"X', '" "', '"E"', '"x y"',
           '"' + 'L' * 60 + '"', '"AB".', '""""']
PICS = ['X', 'X(10)', '9(4)V99', 'S9(8)V99', 'A(5)', 'AAA', 'XX9', 'ZZ,ZZZ.99+', '$$$9.99',
        'X(0)', 'X(10000)', '9(19)', '9(18)', 'A9', '9' * 20, '9V9V9', 'SS9', '9S', '999CR',
        'B9', 'XB0/', '9B0/', '0', 'X(3)(4)', '9(2)', 'X(', 'X()', 'X(1A)', 'Q', '9V(1)9',
        'S9V9', 'AX', 'AB', 'A(2)(3)', 'X(9999)X(9999)X(9999)X(9999)X(9999)X(9999)X(9999)',
        '9.99', 'P9', 'X' * 30, 'X' * 31, '-9', '+ZZ9', '9(3)V9(2)', 'XXDB', '**9.99', 'A(1)',
        'X(65535)', 'X(0010)', 'X(00001)']
SPECIAL = ['+', '-', '(', ')', '.', '(1)', 'A(B)', 'A.B', '-1', '+X']


def rand_token(rng):
    r = rng.random()
    if r < 0.30:
        return rng.choice(cobtok.RESERVED_WORDS)[1]
    if r < 0.55:
        return rng.choice(USER)
    if r < 0.65:
        return rng.choice(NUMBERS)
    if r < 0.75:
        return rng.choice(STRINGS)
    if r < 0.85:
        return rng.choice(['PIC', 'PICTURE', 'PIC IS', 'PIC  IS']) + ' ' + rng.choice(PICS)
    return rng.choice(SPECIAL)


def rand_line(rng, token=None):
    token = token or rand_token
    r = rng.random()
    if r < 0.05:
        return (rng.choice('*/') + ''.join(rng.choice(' ABCxyz019.,"*') for _ in range(rng.randint(0, 73)))
                + ' ' * rng.randint(0, 5))
    if r < 0.08:
        return '-' + ' ' * rng.randint(0, 12) + rng.choice(STRINGS + ['ABC', '"END OF IT"', '"'])
    if r < 0.10:
        return rng.choice(['', ' ', 'X', '-', '  '])
    col = rng.choice([8, 8, 9, 10, 11, 12, 12, 12, 12, 12, 13, 14, 16, 20, 30])
    s = ' ' * (col - 7)
    for _ in range(rng.randint(1, 8)):
        t = token(rng)
        if len(s) + len(t) > 74:
            break
        s += t
        s += ' ' * rng.choice([0, 1, 1, 1, 1, 2, 3, 6, 17, 31]) if rng.random() < 0.9 else ''
    if rng.random() < 0.5:
        s = s.rstrip() + rng.choice(['.', ' .', ''])
    if rng.random() < 0.3:
        s += ' ' * rng.randint(1, 74)                     # trailing spaces
    return s[:74]


def rand_program(rng, n, token=None):
    lines = []; num = 0
    for _ in range(n):
        r = rng.random()
        if r < 0.05 and lines:
            num_used = rng.choice(lines)[0]                    # replace an existing line
        elif r < 0.08:
            num_used = rng.randint(1, max(1, num))             # insert between lines
        else:
            num += 100; num_used = num
        lines.append((num_used, rand_line(rng, token)))
    return lines


def big_program(rng):
    """enough distinct long literals and names to exhaust memory"""
    lines = []
    for i in range(1, 1200):
        lines.append((i * 10, '    MOVE "%s%05d" TO NAME-%05d.' % ('M' * 40, i, i)))
    return lines


def main():
    fuzz = int(sys.argv[sys.argv.index('--fuzz') + 1]) if '--fuzz' in sys.argv else 200
    seed = int(sys.argv[sys.argv.index('--seed') + 1]) if '--seed' in sys.argv else 1
    global TOP
    if '--top' in sys.argv:
        TOP = cobsrc.parse_top(sys.argv[sys.argv.index('--top') + 1])
    failed = 0
    print('table top $%04X' % TOP)

    print('1. samples: cobtok vs original COEDIT code')
    for path in sorted(glob.glob(os.path.join(ROOT, 'tests', 'samples', '*.COB'))):
        r = compare(cobsrc.read_source(path), os.path.basename(path))
        print('   %-16s %s' % (os.path.basename(path), 'identical' if r == 'ok' else r))
        failed += r != 'ok'

    print('2. samples: re-tokenised lines vs the C64 files in orig/')
    for name in ('ADDING', 'BUILD-DATA1', 'LIST-DATA1'):
        n = roundtrip(name)
        print('   %-16s %s' % (name, '%d lines match' % n if n else 'DIFFERENT'))
        failed += not n

    print('3. samples: cobtok image compiled by the original COSYN + COSYNP')
    with tempfile.TemporaryDirectory() as tmp:
        for name in ('ADDING', 'BUILD-DATA1', 'LIST-DATA1'):
            img, msgs = cobtok.tokenise_lines(c64_sample(name), TOP)
            base = os.path.join(tmp, name)
            img.write(base)
            mem, cmsgs, ended = cobcomp_ref.compile_image(base + '.C1', base + '.C2', TOP, 'C64')
            ok = ended == 'done' and mem[0x6503] == 2 and not msgs
            note = 'compiles without errors' if ok else 'compile failed (%s, status %d)' % (ended, mem[0x6503])
            if ok and name == 'ADDING':
                # ADDING was saved compiled and unedited: the whole result must match
                cobcomp_ref.save(mem, base + '_comp', TOP)
                files = [(open(base + '_comp' + x, 'rb').read(),
                          open(os.path.join(ROOT, 'orig', x[1:] + name + '.prg'), 'rb').read()) for x in ('.C1', '.C2')]
                if TOP == 0xCFFF:
                    same = all(a == b for a, b in files)
                    note += ', byte-identical to orig/C1ADDING + C2ADDING' if same else ', but DIFFERENT from orig/'
                else:
                    c2 = files[1][1]
                    lo = c2[0] | c2[1] << 8
                    moved = [relocated(b, a, lo, 0xCFFF, TOP - 0xCFFF) for a, b in files]
                    same = None not in moved
                    note += (', equal to orig/C1ADDING + C2ADDING with %d + %d table pointers moved by -$%04X'
                             % (moved[0], moved[1], 0xCFFF - TOP) if same else ', but DIFFERENT from orig/')
                ok = same
            print('   %-16s %s' % (name, note))
            failed += not ok

    print('4. random programs (seed %d)' % seed)
    rng = random.Random(seed)
    counts = {'ok': 0, 'skip': 0, 'fail': 0}
    for i in range(fuzz):
        prog = rand_program(rng, rng.randint(5, 60))
        r = compare(prog, 'program %d' % i)
        if r not in ('ok', 'skip'):
            counts['fail'] += 1
            if counts['fail'] <= 3:
                for n, t in prog:
                    print('     %06d%s' % (n, t))
        else:
            counts[r] += 1
    print('   %d identical, %d skipped (cobtok deviation), %d different' % (counts['ok'], counts['skip'], counts['fail']))
    failed += counts['fail']
    if '--big' in sys.argv:
        r = compare(big_program(rng), 'memory-full program')
        print('   memory-full program: %s' % ('identical' if r == 'ok' else r))
        failed += r != 'ok'

    print('5. DOS/65 dialect: cobtok --dialect dos65 vs COBC.COM (seed %d)' % seed)
    if not all(os.path.isfile(os.path.join(coedit_port.DOS65, f)) for f in ('cobc.com', 'coedit.ovl', 'cobc.lbl')):
        print('   skipped: build dos65/ first (cobc.com, coedit.ovl, cobc.lbl)')
    else:
        for path in sorted(glob.glob(os.path.join(ROOT, 'tests', 'samples', '*.COB'))):
            r = compare_port(cobsrc.read_source(path), os.path.basename(path))
            print('   %-16s %s' % (os.path.basename(path), 'identical' if r == 'ok' else r))
            failed += r != 'ok'
        r = compare_port([((i + 1) * 100, t) for i, t in enumerate(DOS65_LINES)], 'new syntax')
        print('   %-16s %s' % ('new syntax', 'identical' if r == 'ok' else r))
        failed += r != 'ok'
        rng = random.Random(seed)
        counts = {'ok': 0, 'skip': 0, 'fail': 0}
        for i in range(fuzz):
            prog = rand_program(rng, rng.randint(5, 60), dos65_token)
            r = compare_port(prog, 'program %d' % i)
            if r not in ('ok', 'skip'):
                counts['fail'] += 1
                if counts['fail'] <= 3:
                    for n, t in prog:
                        print('     %06d%s' % (n, t))
            else:
                counts[r] += 1
        print('   %d identical, %d skipped (cobtok deviation), %d different'
              % (counts['ok'], counts['skip'], counts['fail']))
        failed += counts['fail']
    print('FAILED' if failed else 'all checks passed')
    sys.exit(1 if failed else 0)


if __name__ == '__main__':
    main()
