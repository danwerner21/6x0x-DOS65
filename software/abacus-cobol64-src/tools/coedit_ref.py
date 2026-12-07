"""coedit_ref.py - run the ORIGINAL COEDIT tokeniser on a 6502 emulator.

This is the reference ("oracle") for cobtok.py: it loads orig/COBOL_64.prg and
orig/COEDIT.prg, calls ED_NEW_PROGRAM, then feeds every source line through
LN_STORE exactly the way ED_IMPORT_NEXT does (ASCII line number in columns
1-6, columns 7-80 of the text), and returns the resulting program image.

    py -3 tools/coedit_ref.py PROG.COB [OUTBASE]
    py -3 tools/coedit_ref.py --export C1NAME.prg C2NAME.prg OUT.COB

writes OUTBASE.C1 / OUTBASE.C2 (load-address prefixed, like the C64 files)
when OUTBASE is given, and prints any messages COEDIT printed.  --export
turns a saved program back into a text file with COEDIT's own de-tokeniser
(DT_LINE, as CRUNCH does), keeping the line numbers in columns 1-6.
"""
import os, sys

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
from mos6502 import CPU, CPUError          # noqa: E402
import cobsrc                               # noqa: E402

HERE = os.path.dirname(os.path.abspath(__file__))
ORIG = os.path.join(HERE, '..', 'orig')

ED_NEW_PROGRAM = 0x21CB
LN_STORE = 0x2554
PRINT_LINE = 0x1B0B
PRINT_OUTBUF = 0x1B17
INBUF = 0x0ED9
OUTBUF = 0x0F2A
END_REC_TYPE = 0x1F5A
LINE_HDR = 0x169D


# Bytes that hold the table top ($CFFF): what ca65 -D TABLE_TOP=... changes.
TOP_BYTES = [(0x2259, 0), (0x225A, 1),     # COEDIT ED_NEW_PROGRAM: sta TABLE_TOP
             (0x225C, 0), (0x2261, 1),     #                        PH_TAB_START = TABLE_TOP
             (0x1423, 0), (0x1427, 1)]     # resident C2 save: end address


def set_top(mem, top, where=TOP_BYTES):
    for a, hi in where:
        mem[a] = top >> 8 if hi else top & 0xFF


def load_prg(mem, path):
    d = open(path, 'rb').read()
    base = d[0] | d[1] << 8
    mem[base:base + len(d) - 2] = d[2:]


class RefTokeniser:
    """The real COEDIT code, one line at a time."""

    def __init__(s, junk=b'"', top=cobsrc.TABLE_TOP):
        s.junk = junk                         # INBUF after the CR: must not matter
        s.top = top
        s.mem = bytearray(0x10000)
        load_prg(s.mem, os.path.join(ORIG, 'COBOL_64.prg'))
        load_prg(s.mem, os.path.join(ORIG, 'COEDIT.prg'))
        set_top(s.mem, top)
        s.mem[END_REC_TYPE] = 0x03            # MAIN_INIT does this
        s.mem[0x00] = 0x2F                    # 6510 port direction register after reset;
                                              # PIC_PARSE reads it by mistake (lda $00)
        s.cpu = CPU(s.mem)
        s.messages = []
        s.cpu.traps[PRINT_LINE] = s._print_line
        s.cpu.traps[PRINT_OUTBUF] = s._print_outbuf
        s.cpu.call(ED_NEW_PROGRAM)

    def _print_line(s, cpu):
        p = cpu.rw(0xFB)
        s.mem[OUTBUF:OUTBUF + 80] = s.mem[p:p + 80]
        s._print_outbuf(cpu)

    def _print_outbuf(s, cpu):
        n = s.mem[0x0F8D]                      # LINE_LEN
        s.messages.append((s.cur, bytes(s.mem[OUTBUF:OUTBUF + n]).decode('latin1').rstrip()))

    def store(s, number, text):
        """number: int line number (0-999999); text: columns 7-80 (str)"""
        s.cur = number
        rec = cobsrc.inbuf(number, text, s.junk)
        s.mem[INBUF:INBUF + 81] = rec
        s.cpu.sp = 0xFF
        s.cpu.call(LN_STORE)
        return s.mem[LINE_HDR]

    def image(s):
        return cobsrc.Image.from_memory(s.mem, s.top)


DT_LINE = 0x53D3
CUR_OVERLAY = 0x0EAF


def export(c1_path, c2_path):
    """De-tokenise a saved program with COEDIT's own DT_LINE, the way CRUNCH
    does (records in link order, 106 bytes copied to LINE_HDR each).
    -> [(line number, text of columns 7-80)]"""
    mem = bytearray(0x10000)
    load_prg(mem, os.path.join(ORIG, 'COBOL_64.prg'))
    load_prg(mem, os.path.join(ORIG, 'COEDIT.prg'))
    load_prg(mem, c1_path)
    load_prg(mem, c2_path)
    mem[END_REC_TYPE] = 0x03
    mem[CUR_OVERLAY] = 0
    cpu = CPU(mem)
    got = []
    cpu.traps[PRINT_OUTBUF] = lambda c: got.append(bytes(mem[OUTBUF:OUTBUF + 80]))
    out = []
    rec = mem[0x6518] | mem[0x6519] << 8
    while mem[rec] != 3:
        mem[LINE_HDR:LINE_HDR + 0x6A] = mem[rec:rec + 0x6A]
        got.clear()
        cpu.sp = 0xFF
        cpu.call(DT_LINE)
        line = got[-1].decode('latin1')
        if mem[rec] == 1:                         # comment: DT_LINE copies past the CR;
            line = line.split('\r')[0]            # keep its trailing spaces
        else:
            line = line.rstrip()
        out.append((int(line[:6]), line[6:]))
        rec = mem[rec + 4] | mem[rec + 5] << 8
    return out


def tokenise_lines(lines, top=cobsrc.TABLE_TOP):
    """lines: [(number, text 7-80)] -> (Image, messages)"""
    t = RefTokeniser(top=top)
    for n, txt in lines:
        t.store(n, txt)
    return t.image(), t.messages


def main():
    if sys.argv[1] == '--export':                  # --export C1 C2 OUT.COB
        lines = export(sys.argv[2], sys.argv[3])
        with open(sys.argv[4], 'w', encoding='latin1', newline='\n') as f:
            for n, t in lines:
                f.write('%06d' % n + t + '\n')
        print('%d lines' % len(lines))
        return
    src = sys.argv[1]
    img, msgs = tokenise_lines(cobsrc.read_source(src))
    for n, m in msgs:
        print('%06d %s' % (n, m))
    if len(sys.argv) > 2:
        img.write(sys.argv[2])
    print('C1 $6500-$%04X  C2 $%04X-$%04X' % (img.src_end, img.tab_start, img.top))


if __name__ == '__main__':
    main()
