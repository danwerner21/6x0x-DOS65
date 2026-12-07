"""cobc.py - host cross-compiler: COBOL text file -> compiled C1/C2 program.

    py -3 tools/cobc.py PROG.COB [-o OUTBASE] [--top $B1FF] [--computer DOS65]
                        [--engine cobc|orig] [--lst] [--list]

Runs the whole compile on the PC, in one of two ways:
  * cobc (the default for a DOS65 program at the default table top):
    dos65/cobc.com, with its overlays, runs on dos65sim.py, as on the
    PC6502.  Only it knows the screen syntax of milestone 5 (DISPLAY
    (row, col), ERASE, the ACCEPT options, ON ESCAPE).  Build dos65/ first.
  * orig (the default for any other top or computer): cobtok.py tokenises
    the text, as COEDIT would (byte-identical), and the ORIGINAL COSYN +
    COSYNP compile the image on the 6502 emulator (cobcomp_ref.py).  For a
    program without the screen syntax this gives the same bytes as cobc
    (tools/cobctest.py checks it).
The compiled program is saved the way the C64 saves it: OUTBASE.C1
($6500 .. PH_CODE_END-1) and OUTBASE.C2 (PH_TAB_PTR .. table top), each
with a 2-byte load address.

The table top defaults to $B1FF, the PC6502 layout (docs/PORTING.md 2.1;
COBR keeps $B200-$B7FF for its screen handling, milestone 5).
Use --top $CFFF for a program a C64 can load.  SOURCE-COMPUTER and
OBJECT-COMPUTER must say DOS65, as for COBC.COM, or C64 with --top $CFFF;
--computer chooses the name.  OUTBASE defaults to the
source path without its extension.  --lst writes COBC's printable listing
(COBC PROG L) to OUTBASE.LST, also when the program has errors (cobc engine
only).  --list prints the result with progdump.py.

Messages from the tokeniser and the compiler are printed.  Nothing is written when a line is
rejected by the tokeniser or the compiler reports errors.  Exit status: 0
compiled, 1 errors in the program, 2 usage.
"""
import os, shutil, sys, tempfile

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, HERE)
import cobsrc, cobtok, cobcomp_ref          # noqa: E402

DEFAULT_TOP = 0xB1FF                         # PC6502: COBR's screen code at $B200, DOS/65 at $B800

PH_STATUS = 0x6503
PH_CODE_END = 0x6504
PH_TAB_PTR = 0x6508
PH_ERRORS = 0x650F


def w(m, a): return m[a] | m[a + 1] << 8


def compile_file(src, top=DEFAULT_TOP, computer=None, engine=None, lst=None):
    """-> (memory after compiling or None, [message lines], ok).  computer:
    the name SOURCE-/OBJECT-COMPUTER must give (default: DOS65, C64 for $CFFF).
    engine: 'cobc' runs dos65/cobc.com (with its overlays) on dos65sim.py,
    'orig' tokenises with cobtok.py and compiles with the original COSYN +
    COSYNP (cobcomp_ref.py).  Default: 'cobc' for a DOS65 program at the
    default table top (only COBC.COM knows the screen syntax of milestone 5),
    else 'orig'.  A DOS65 program is tokenised in the DOS/65 dialect either way.
    lst: a path for COBC's listing (cobc engine only)."""
    if computer is None:
        computer = cobcomp_ref.default_computer(top)
    dialect = 'c64' if computer.upper() == 'C64' else 'dos65'
    if engine is None:
        engine = 'cobc' if dialect == 'dos65' and top == DEFAULT_TOP and computer.upper() == 'DOS65' else 'orig'
    if engine == 'cobc':
        if top != DEFAULT_TOP or computer.upper() != 'DOS65':
            raise ValueError('COBC.COM compiles for DOS65 at $%04X only' % DEFAULT_TOP)
        return compile_cobc(src, lst)
    if lst:
        raise ValueError('--lst needs the cobc engine (COBC.COM)')
    img, msgs = cobtok.tokenise_lines(cobsrc.read_source(src), top, dialect)
    out = ['%06d %s' % (n, m) for n, m in msgs]
    if msgs:
        return None, out, False
    mem, cmsgs, ended = cobcomp_ref.compile_image(img, computer=computer)
    out += [m for m in cmsgs if m.strip()]
    ok = ended == 'done' and mem[PH_STATUS] == 2 and mem[PH_ERRORS] == 0
    if ended != 'done':
        out.append('compiler stopped: %s' % ended)
    return mem, out, ok


DOS65 = os.path.join(HERE, '..', 'dos65')
OVERLAYS = ('COEDIT', 'COSYN', 'COSYNP')


def compile_cobc(src, lst=None):
    """compile_file with COBC.COM: the source goes on a temporary DOS/65 disk
    as PROG.COB, with the overlays of the same build; COBC.COM runs on
    dos65sim.py and the C1/C2 files it writes are loaded into the memory
    returned.  The messages are COBC's console lines between its banner and
    the summary (or NOT COMPILED).  lst: copy the listing PROG.LST there."""
    import dos65sim
    com = os.path.join(DOS65, 'cobc.com')
    need = [com] + [os.path.join(DOS65, o.lower() + '.ovl') for o in OVERLAYS]
    missing = [p for p in need if not os.path.isfile(p)]
    if missing:
        return None, ['%s missing: build dos65/ first (make there)' % os.path.normpath(missing[0])], False
    with tempfile.TemporaryDirectory() as disk:
        for o in OVERLAYS:
            shutil.copy(os.path.join(DOS65, o.lower() + '.ovl'), os.path.join(disk, o + '.OVL'))
        shutil.copy(src, os.path.join(disk, 'PROG.COB'))
        sim = dos65sim.Dos65(disk, '')
        sim.load(com, ['PROG', 'L'] if lst else ['PROG'])
        how = sim.run()
        if lst and os.path.isfile(os.path.join(disk, 'PROG.LST')):
            shutil.copy(os.path.join(disk, 'PROG.LST'), lst)
        lines = [l.rstrip() for l in sim.console().split('\n')[1:]]
        out = [l for l in lines if l and not l.startswith(('PROG.C1 ', 'PROG.C2 ')) and l != 'NOT COMPILED']
        files = [os.path.join(disk, 'PROG.' + x) for x in ('C1', 'C2')]
        if how != 'returned':
            out.append('compiler stopped: %s' % how)
        if how != 'returned' or not all(os.path.isfile(p) for p in files):
            return None, out, False
        mem = bytearray(0x10000)
        for p, end in zip(files, (0x10000, DEFAULT_TOP + 1)):
            d = open(p, 'rb').read()
            base = d[0] | d[1] << 8
            n = min(len(d) - 2, end - base)
            mem[base:base + n] = d[2:2 + n]
    ok = mem[PH_STATUS] == 2 and mem[PH_ERRORS] == 0
    return mem, out, ok


def main():
    args = sys.argv[1:]
    top = DEFAULT_TOP; base = None; listing = False; computer = None
    try:
        if '--top' in args:
            i = args.index('--top'); top = cobsrc.parse_top(args[i + 1]); del args[i:i + 2]
        if '--computer' in args:
            i = args.index('--computer'); computer = args[i + 1]; del args[i:i + 2]
        if '-o' in args:
            i = args.index('-o'); base = args[i + 1]; del args[i:i + 2]
        engine = None
        lst = '--lst' in args
        if lst:
            args.remove('--lst')
        if '--engine' in args:
            i = args.index('--engine'); engine = args[i + 1]; del args[i:i + 2]
            if engine not in ('cobc', 'orig'):
                raise ValueError('--engine is cobc or orig')
        if '--list' in args:
            args.remove('--list'); listing = True
        if len(args) != 1 or args[0].startswith('-'):
            raise ValueError('one source file expected')
    except (ValueError, IndexError) as e:
        print('cobc: %s' % e)
        print(__doc__.split('\n\n')[1])
        sys.exit(2)
    src = args[0]
    if base is None:
        base = os.path.splitext(src)[0]
    try:
        mem, msgs, ok = compile_file(src, top, computer, engine, base + '.LST' if lst else None)
    except ValueError as e:
        print('cobc: %s' % e)
        sys.exit(2)
    for m in msgs:
        print(m)
    if not ok:
        print('%s: not compiled' % src)
        sys.exit(1)
    cobcomp_ref.save(mem, base, top)
    code_end, tab_ptr = w(mem, PH_CODE_END), w(mem, PH_TAB_PTR)
    print('%s.C1  $6500-$%04X\n%s.C2  $%04X-$%04X   (%d bytes free)'
          % (base, code_end - 1, base, tab_ptr, top, tab_ptr - code_end))
    if listing:
        import subprocess
        subprocess.call([sys.executable, os.path.join(HERE, 'progdump.py'),
                         base + '.C1', base + '.C2', '--table'])


if __name__ == '__main__':
    main()
