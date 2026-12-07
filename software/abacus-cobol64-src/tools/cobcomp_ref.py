"""cobcomp_ref.py - compile a program image with the ORIGINAL COSYN + COSYNP.

Runs the C64 compiler passes on a 6502 emulator: the resident module is
loaded, LOAD_OVERLAY is replaced by a copy of orig/COSYN.prg or
orig/COSYNP.prg, and the chain RUN_COSYN -> COMPILE_NEXT -> RUN_COSYNP ->
JMP (AFTER_COMPILE) runs until it returns.  Messages printed by the
compiler are collected.

    py -3 tools/cobcomp_ref.py PROG.C1 PROG.C2 [OUTBASE] [--top $B7FF] [--computer DOS65]

Use it on cobtok.py output to show that the original compiler accepts the
image (PH_STATUS = 2).  OUTBASE.C1/.C2 receive the compiled program, laid
out as the C64 saves it (C1 up to PH_CODE_END-1, C2 from PH_TAB_PTR).

SOURCE-COMPUTER and OBJECT-COMPUTER must name the computer: C64 for the
original, DOS65 for COBC.COM (dos65/cobc.s), which this emulates by patching
the name check in COSYN.  The default follows the table top: C64 for $CFFF,
DOS65 for any other.
"""
import os, sys

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
from mos6502 import CPU                    # noqa: E402
import cobsrc, coedit_ref                  # noqa: E402

HERE = os.path.dirname(os.path.abspath(__file__))
ORIG = os.path.join(HERE, '..', 'orig')

RUN_COSYN = 0x18BE
LOAD_OVERLAY = 0x191E
AFTER_COMPILE = 0x18EF
MAIN_MENU = 0x17A4
PRINT_LINE = 0x1B0B
PRINT_OUTBUF = 0x1B17
OUTBUF = 0x0F2A
LINE_LEN = 0x0F8D
END_REC_TYPE = 0x1F5A
CUR_OVERLAY = 0x0EAF
DONE = 0xFFF8                              # AFTER_COMPILE target: stop here
NAME_LDA = 0x2436                          # COSYN: lda K_COMPUTER_NAME,y (operand)
NAME_CPY = 0x2442                          # COSYN: cpy #4 (operand: bytes compared)
NAME_AT = 0x0334                           # free C64 memory for another name


def default_computer(top):
    return 'C64' if top == 0xCFFF else 'DOS65'


class Stop(Exception):
    pass


def load_prg(mem, path):
    d = open(path, 'rb').read()
    base = d[0] | d[1] << 8
    mem[base:base + len(d) - 2] = d[2:]
    return base, len(d) - 2


def compile_image(c1_path, c2_path=None, top=cobsrc.TABLE_TOP, computer=None):
    """-> (memory after compiling, messages, how it ended).  c1_path may also
    be a cobsrc.Image (then c2_path is not used and top is the image's).
    COSYN and COSYNP find the table through the program header, so they need
    no change for another table top; only the resident module is patched.
    computer: the name SOURCE-/OBJECT-COMPUTER must give (default: by top)."""
    mem = bytearray(0x10000)
    load_prg(mem, os.path.join(ORIG, 'COBOL_64.prg'))
    if isinstance(c1_path, cobsrc.Image):
        img = c1_path; top = img.top
        mem[cobsrc.PROG:cobsrc.PROG + len(img.c1)] = img.c1
        mem[img.tab_start:img.top + 1] = img.c2
        mem[0x650E] = 1                              # PH_STATE as saved (see Image.write)
    else:
        load_prg(mem, c1_path)
        load_prg(mem, c2_path)
    if computer is None:
        computer = default_computer(top)
    computer = computer.upper()
    coedit_ref.set_top(mem, top, coedit_ref.TOP_BYTES[4:])
    mem[END_REC_TYPE] = 0x03
    mem[0x00] = 0x2F
    mem[CUR_OVERLAY] = 0
    mem[AFTER_COMPILE] = DONE & 0xFF
    mem[AFTER_COMPILE + 1] = DONE >> 8
    cpu = CPU(mem)
    msgs = []

    def overlay(c):
        p = c.rw(0xFB)
        name = bytes(mem[p + 1:p + 1 + mem[p]]).decode('latin1')
        load_prg(mem, os.path.join(ORIG, name + '.prg'))
        if name == 'COSYN' and computer != 'C64':      # as dos65/cobc.s builds it
            mem[NAME_AT:NAME_AT + 1 + len(computer)] = bytes([len(computer)]) + computer.encode('ascii')
            mem[NAME_LDA:NAME_LDA + 2] = bytes([NAME_AT & 0xFF, NAME_AT >> 8])
            mem[NAME_CPY] = 1 + len(computer)
        mem[0x28] = 0                                # RESULT = 0: loaded

    def out(c):
        # messages are printed as a fixed 74 bytes of a table where they
        # follow each other: the text ends at the next '**'
        m = bytes(mem[OUTBUF:OUTBUF + 80]).decode('latin1').split(chr(13))[0]
        lead = len(m) - len(m.lstrip('*'))
        msgs.append(m[:lead] + m[lead:].split('**')[0].rstrip())

    def print_line(c):
        p = c.rw(0xFB)
        mem[OUTBUF:OUTBUF + 80] = mem[p:p + 80]
        out(c)

    def stop(why):
        def f(c):
            raise Stop(why)
        return f

    cpu.traps[LOAD_OVERLAY] = overlay
    cpu.traps[PRINT_LINE] = print_line
    cpu.traps[PRINT_OUTBUF] = out
    cpu.traps[MAIN_MENU] = stop('main menu')
    cpu.traps[DONE] = stop('done')
    for k in range(0xFF81, 0xFFF6, 3):               # any other KERNAL call: report it
        cpu.traps.setdefault(k, stop('KERNAL $%04X' % k))
    try:
        cpu.call(RUN_COSYN)
        ended = 'returned'
    except Stop as e:
        ended = e.args[0]
    return mem, msgs, ended


def w(m, a): return m[a] | m[a + 1] << 8


def save(mem, base, top=cobsrc.TABLE_TOP):
    code_end, tab_ptr = w(mem, 0x6504), w(mem, 0x6508)
    with open(base + '.C1', 'wb') as f:
        f.write(b'\x00\x65' + mem[0x6500:code_end])
    with open(base + '.C2', 'wb') as f:
        f.write(bytes([tab_ptr & 0xFF, tab_ptr >> 8]) + mem[tab_ptr:top + 1])


def main():
    args = sys.argv[1:]
    top = cobsrc.TABLE_TOP
    if '--top' in args:
        i = args.index('--top'); top = cobsrc.parse_top(args[i + 1]); del args[i:i + 2]
    computer = None
    if '--computer' in args:
        i = args.index('--computer'); computer = args[i + 1]; del args[i:i + 2]
    mem, msgs, ended = compile_image(args[0], args[1], top, computer)
    for m in msgs:
        print('  ' + m)
    print('ended: %s   PH_STATUS %d   PH_ERRORS %d' % (ended, mem[0x6503], mem[0x650F]))
    if len(args) > 2:
        save(mem, args[2], top)


if __name__ == '__main__':
    main()
