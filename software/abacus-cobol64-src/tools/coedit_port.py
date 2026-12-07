"""coedit_port.py - run the DOS/65 COEDIT (dos65/cobc.com + coedit.ovl) on a 6502 emulator.

The reference for cobtok.py --dialect dos65, as coedit_ref.py is for the
C64 dialect: it loads COBC.COM's resident part at $0800 and COEDIT.OVL at
$20D8, calls ED_NEW_PROGRAM, then gives each source line to LN_STORE in
INBUF, the way cobc.s does.  The addresses come from dos65/cobc.lbl
(written by make with ld65 -Ln), so build dos65/ first.  The table top is
the one cobc.com was built with ($B1FF).

    py -3 tools/coedit_port.py PROG.COB [OUTBASE]
"""
import os, sys

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
from mos6502 import CPU                    # noqa: E402
import cobsrc                               # noqa: E402

HERE = os.path.dirname(os.path.abspath(__file__))
DOS65 = os.path.join(HERE, '..', 'dos65')
PH_TAB_START = 0x6506
CR = chr(13)


def labels(path=os.path.join(DOS65, 'cobc.lbl')):
    """ld65 -Ln file -> {name: address}; scoped names appear without their
    scope, so only names defined once are kept"""
    out, seen = {}, set()
    for l in open(path):
        p = l.split()
        if len(p) == 3 and p[0] == 'al':
            name = p[2].lstrip('.')
            if name in seen:
                out.pop(name, None)
            else:
                out[name] = int(p[1], 16)
            seen.add(name)
    return out


class PortTokeniser:
    """The COEDIT of COBC.COM, one line at a time."""

    def __init__(s, junk=b'"'):
        s.junk = junk
        s.sym = sym = labels()
        s.mem = bytearray(0x10000)
        com = open(os.path.join(DOS65, 'cobc.com'), 'rb').read()
        s.mem[0x0800:0x0800 + len(com)] = com
        ovl = open(os.path.join(DOS65, 'coedit.ovl'), 'rb').read()
        s.mem[0x20D8:0x20D8 + len(ovl)] = ovl
        s.mem[0x00] = 0x2F                    # as cobc.s sets it (PIC_PARSE reads $00)
        s.mem[sym['END_REC_TYPE']] = 0x03     # cobc.s start-up, as MAIN_INIT on the C64
        s.cpu = CPU(s.mem)
        s.messages = []
        s.cpu.traps[sym['PRINT_LINE']] = s._print_line
        s.cpu.traps[sym['PRINT_OUTBUF']] = s._print_outbuf
        s.cpu.call(sym['ED_NEW_PROGRAM'])
        s.top = s.mem[PH_TAB_START] | s.mem[PH_TAB_START + 1] << 8

    def _print_line(s, cpu):
        p = cpu.rw(0xFB)
        o = s.sym['OUTBUF']
        s.mem[o:o + 80] = s.mem[p:p + 80]
        s._print_outbuf(cpu)

    def _print_outbuf(s, cpu):
        o = s.sym['OUTBUF']
        text = bytes(s.mem[o:o + 80]).decode('latin1').split(CR)[0]
        s.messages.append((s.cur, text.rstrip()))

    def store(s, number, text):
        s.cur = number
        i = s.sym['INBUF']
        s.mem[i:i + 81] = cobsrc.inbuf(number, text, s.junk)
        s.cpu.sp = 0xFF
        s.cpu.call(s.sym['LN_STORE'])

    def image(s):
        return cobsrc.Image.from_memory(s.mem, s.top)


def tokenise_lines(lines):
    """lines: [(number, text 7-80)] -> (Image, messages)"""
    t = PortTokeniser()
    for n, txt in lines:
        t.store(n, txt)
    return t.image(), t.messages


def main():
    img, msgs = tokenise_lines(cobsrc.read_source(sys.argv[1]))
    for n, m in msgs:
        print('%06d %s' % (n, m))
    if len(sys.argv) > 2:
        img.write(sys.argv[2])
    print('C1 $6500-$%04X, C2 $%04X-$%04X' % (img.src_end, img.tab_start, img.top))


if __name__ == '__main__':
    main()
