"""cobsrc.py - text-file front end and program image shared by cobtok.py and coedit_ref.py.

Source files are ordinary text files (LF or CR/LF) in COBOL reference format:

    columns 1-6   sequence number: used as the line number when every line
                  of the file has 6 digits there, ignored otherwise
    column  7     '*' or '/' comment, '-' continuation of a quoted literal
    columns 8-11  Area A
    columns 12-80 Area B

Lines are numbered 000100, 000200, ... when the file has no sequence numbers,
the same as the editor's CRIP import.  Tabs are expanded to 8-column stops,
lines are cut at column 80, and lower-case letters outside quoted literals are
converted to upper case (COBOL 64 only knows upper-case words).

Each line becomes what LN_STORE reads from INBUF: the ASCII line number in
columns 1-6, the text of columns 7-80, and a CR (see inbuf()).
"""

PROG = 0x6500
TABLE_TOP = 0xCFFF                 # C64; a DOS/65 build sets its own (PC6502: $B7FF)


def parse_top(text):
    """'$B7FF', '0xB7FF' or 'B7FF' -> int; must be the last byte of a page"""
    v = int(text.lstrip('$').replace('0x', ''), 16)
    if v & 0xFF != 0xFF or not 0x70FF <= v <= 0xFFFF:
        raise ValueError('table top must be $xxFF between $70FF and $FFFF: %s' % text)
    return v


def _upper_outside_quotes(s):
    out = []; q = False
    for ch in s:
        if ch == '"':
            q = not q
        out.append(ch if q else ch.upper())
    return ''.join(out)


def read_source(path, fold_case=True):
    """-> [(line number, text of columns 7-80)]"""
    raw = open(path, 'rb').read().decode('latin1')
    lines = raw.replace('\r\n', '\n').replace('\r', '\n').split('\n')
    if lines and lines[-1] == '':
        lines.pop()
    lines = [l.expandtabs(8)[:80] for l in lines]
    numbered = bool(lines) and all(len(l) >= 6 and l[:6].isdigit() for l in lines)
    out = []
    for i, l in enumerate(lines):
        n = int(l[:6]) if numbered else (i + 1) * 100
        body = l[6:] if len(l) > 6 else ''
        if fold_case and not (body[:1] in ('*', '/')):
            body = _upper_outside_quotes(body)
        out.append((n, body))
    return out


def inbuf(number, text, fill=b' '):
    """INBUF as a typed line leaves it ($0ED9, 81 bytes): 6 ASCII digits,
    the text of columns 7-80, CR.  The tokeniser never reads past the CR,
    so `fill` (the rest of the buffer) does not matter.  Trailing spaces
    only matter in a comment line, which is stored up to the CR."""
    t = text.encode('latin1') if isinstance(text, str) else bytes(text)
    b = ('%06d' % number).encode('ascii') + t[:74] + b'\r'
    return (b + fill * 81)[:81]


class Image:
    """C1 ($6500 .. PH_SRC_END) and C2 (PH_TAB_START .. top) of a program.
    top is the table top it was built for: $CFFF on the C64."""

    def __init__(s, c1, c2, top=TABLE_TOP):
        s.c1 = bytes(c1); s.c2 = bytes(c2); s.top = top

    @property
    def src_end(s): return PROG + len(s.c1) - 1

    @property
    def tab_start(s): return s.top + 1 - len(s.c2)

    @classmethod
    def from_memory(cls, mem, top=TABLE_TOP):
        src_end = mem[0x650C] | mem[0x650D] << 8
        tab_start = mem[0x6506] | mem[0x6507] << 8
        return cls(mem[PROG:src_end + 1], mem[tab_start:top + 1], top)

    def write(s, base):
        """base.C1 and base.C2, each with a 2-byte load address like a .prg.
        PH_STATE is written as 1 (saved), as the editor's SAVE does."""
        c1 = bytearray(s.c1)
        c1[0x650E - PROG] = 1
        with open(base + '.C1', 'wb') as f:
            f.write(bytes([PROG & 0xFF, PROG >> 8]) + c1)
        with open(base + '.C2', 'wb') as f:
            a = s.tab_start
            f.write(bytes([a & 0xFF, a >> 8]) + s.c2)

    def __eq__(s, o): return s.c1 == o.c1 and s.c2 == o.c2 and s.top == o.top

    def diff(s, o):
        """first difference as text, or None"""
        for name, x, y, base in (('C1', s.c1, o.c1, PROG), ('C2', s.c2, o.c2, None)):
            if x == y:
                continue
            if base is None:          # C2 grows downward: compare from the top
                x, y = x[::-1], y[::-1]
            for i in range(min(len(x), len(y))):
                if x[i] != y[i]:
                    a = PROG + i if base else s.top - i
                    return '%s differs at $%04X: %02X != %02X (lengths %d, %d)' % (name, a, x[i], y[i], len(x), len(y))
            return '%s lengths differ: %d != %d' % (name, len(x), len(y))
        return None
