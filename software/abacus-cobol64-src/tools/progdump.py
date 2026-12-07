"""progdump.py - decode a saved COBOL 64 program (C1<name> + C2<name>).

usage: py -3 progdump.py orig/C1ADDING.prg [orig/C2ADDING.prg] [--hex] [--table] [--slots] [--data]

C1 = $6500.. : program header + linked list of tokenised source lines
              (after compiling, COSYNP has patched addresses into them)
C2 = ..$CFFF : (or the build's TABLE_TOP, e.g. $B7FF) symbol / literal / picture table, grown downward

Prints the header, the symbol table (--table) and the source lines
de-tokenised back to COBOL text.  --hex adds the raw bytes of each line, --slots shows the operand slots,
--data the storage layout assigned by COSYN (addresses, FCBs, OCCURS).
See docs/PROGRAM_FORMAT.md for the format this script implements.
"""
import sys, os

def load(path):
    d = open(path, 'rb').read()
    return d[0] | d[1] << 8, d[2:]

class Mem:
    def __init__(s):
        s.m = bytearray(0x10000); s.valid = bytearray(0x10000)
    def put(s, base, data):
        s.m[base:base + len(data)] = data
        for i in range(base, base + len(data)): s.valid[i] = 1
    def b(s, a): return s.m[a & 0xFFFF]
    def w(s, a): return s.m[a] | s.m[a + 1] << 8

def tokens(c1base):
    """reserved word table from the resident module, if it is next to us"""
    here = os.path.dirname(os.path.abspath(__file__))
    for p in (os.path.join(here, '..', 'orig', 'COBOL_64.prg'),):
        if os.path.exists(p):
            base, d = load(p); a = 0x1B8D - base; t = {}
            while d[a] != 0xFF:
                n = d[a]; t.setdefault(d[a + 1], d[a + 2:a + 2 + n].decode('latin1')); a += 2 + n
            return t
    return {}

# Tokens followed by reserved operand bytes (filled in by COSYNP, FF FF = unresolved)
SLOTS = {0x1A: 2,                                    # GO     -> target line
         0x1B: 4, 0x18: 4,                           # IF, ELSE
         0x50: 4, 0x59: 4, 0x5B: 4}                  # (SIZE) ERROR, (AT) END, INVALID (KEY)
verbose = '--slots' in sys.argv

def pic_text(m, a, n):
    """picture characters: '(' is followed by a 2-byte binary repeat count, FF ends"""
    out = ''; i = 0
    while i < n:
        c = m.b(a + i)
        if c == 0xFF: break
        out += chr(c)
        if c == 0x28:
            out += '%d)' % m.w(a + i + 1); i += 3; continue
        i += 1
    return out

def entry_text(m, a):
    t = m.b(a); off = t & 0x0F; n = m.b(a + off)
    raw = m.m[a + off + 1:a + off + 1 + n]
    if t >> 4 >= 0xB and off in (3, 5):      # picture entry
        return pic_text(m, a + off + 1, n)
    return raw.decode('latin1')

def walk_table(m, start):
    a = start; ents = []
    while a < 0xFFFF and m.b(a) != 0xFF:
        t = m.b(a); off = t & 0x0F
        if off == 0: ents.append((a, t, None, 1)); a += 1; continue
        n = m.b(a + off); size = off + 1 + n
        ents.append((a, t, entry_text(m, a), size)); a += size
    return ents, a

KIND = {0x0: 'alnum literal', 0x1: 'numeric literal', 0x2: 'paragraph', 0x3: 'data-name',
        0x4: 'OCCURS item', 0x5: 'in OCCURS', 0x6: 'file', 0x7: 'FD record',
        0x8: 'INDEXED BY', 0x9: 'INDEX item', 0xA: 'PIC alphabetic', 0xB: 'PIC numeric',
        0xC: 'PIC edited', 0xD: 'PIC alnum', 0xE: 'PIC alnum edit'}


def pic_size(m, pic):
    """storage size of a PIC entry: a byte for B5/C5, a word otherwise"""
    return m.b(pic + 1) if m.b(pic) in (0xB5, 0xC5) else m.w(pic + 1)


def occurs_count(m, d):
    try: return int(bytes(m.m[d + 4:d + 8]).decode('latin1'))
    except ValueError: return 0


def dump_data(m, ents):
    """--data: storage layout assigned by COSYN, FCBs, OCCURS descriptors,
    and a check that the elementary WORKING-STORAGE items tile the data area."""
    tab_start = m.w(0x6506); code_end = m.w(0x6504); alloc = m.w(0x6510)
    byaddr = {a: (t, txt) for a, t, txt, sz in ents}

    def pic_of(info):
        return info if info >= tab_start and byaddr.get(info, (0,))[0] >> 4 >= 0xA else None

    print()
    print('data layout (code_end $%04X, alloc $%04X):' % (code_end, alloc))
    spans = []
    for a, t, txt, sz in sorted(ents, key=lambda e: m.w(e[0] + 1)):
        k = t >> 4
        if k not in (3, 4, 5, 6, 7, 8, 9) or (t & 15) != 5: continue
        adr, info = m.w(a + 1), m.w(a + 3)
        if k == 3 and adr == 0 and info == 0: continue          # not a data name
        if k in (3, 9):
            pic = pic_of(info)
            size = 6 if k == 9 else pic_size(m, pic) if pic else info
            what = ('PIC ' + byaddr[pic][1]) if pic else 'INDEX' if k == 9 else 'group'
            print('  $%04X  %5d  %-20s %s' % (adr, size, txt, what))
            if pic or k == 9: spans.append((adr, adr + size, txt))
        elif k == 4:
            d = adr; n = occurs_count(m, d); el = m.w(d + 8)
            print('  $%04X  %5d  %-20s OCCURS %d x %d, descriptor $%04X, outer $%04X'
                  % (m.w(d), n * el, txt, n, el, d, m.w(d + 2)))
            spans.append((m.w(d), m.w(d) + n * el, txt))
        elif k == 5:
            print('  cell $%04X   %-20s offset %d in element of descriptor $%04X'
                  % (adr, txt, m.w(adr), m.w(adr + 2)))
        elif k == 6:
            f = adr
            fid = bytes(m.m[f + 24:f + 24 + m.b(f + 23)]).decode('latin1')
            print('  FCB $%04X    %-20s dev %d lfn %d drive %d org %s access %d buf $%04X len %d'
                  ' id "%s" status-item $%04X key-item $%04X'
                  % (f, txt, m.b(f), m.b(f + 1), m.b(f + 11), chr(m.b(f + 10)) if m.b(f + 10) else '-',
                     m.b(f + 22), m.w(f + 2), m.w(f + 4), fid, m.w(f + 16), m.w(f + 18)))
        elif k == 7:
            pic = pic_of(info)
            print('  rec of FCB $%04X  %-20s %s' % (adr, txt, ('PIC ' + byaddr[pic][1]) if pic else 'group, %d bytes' % info))
        elif k == 8:
            print('  index cell $%04X  %-20s indexes descriptor $%04X' % (adr, txt, info))
    ws = sorted(x for x in spans if code_end <= x[0] < alloc)
    ok, pos = True, None
    for lo, hi, txt in ws:
        if pos is not None and lo != pos:
            ok = False
            print('  ! %s at $%04X: %s' % (txt, lo, 'overlap' if lo < pos else 'gap after $%04X' % pos))
        pos = max(pos or lo, hi)
    if ws:
        print('  elementary items $%04X-$%04X: %s' % (ws[0][0], pos - 1, 'contiguous' if ok else 'NOT contiguous'))

def main():
    sys.stdout.reconfigure(errors="backslashreplace")
    args = [x for x in sys.argv[1:] if not x.startswith('--')]
    hexo = '--hex' in sys.argv; tab = '--table' in sys.argv; data = '--data' in sys.argv
    c1 = args[0]
    c2 = args[1] if len(args) > 1 else c1.replace('C1', 'C2', 1) if os.path.basename(c1).startswith('C1') else None
    if c2 and os.path.basename(c2) != os.path.basename(c1) and not os.path.exists(c2):
        c2 = os.path.join(os.path.dirname(c1), 'C2' + os.path.basename(c1)[2:])
    m = Mem(); b1, d1 = load(c1); m.put(b1, d1)
    if c2 and os.path.exists(c2): b2, d2 = load(c2); m.put(b2, d2)
    else: b2 = None
    T = tokens(b1)
    print('C1 $%04X-$%04X  C2 %s' % (b1, b1 + len(d1) - 1, '$%04X-$%04X' % (b2, b2 + len(d2) - 1) if b2 else '-'))
    print('header: id %02X %02X %02X  status %d  code_end $%04X  tab_start $%04X  tab_ptr $%04X'
          % (m.b(0x6500), m.b(0x6501), m.b(0x6502), m.b(0x6503), m.w(0x6504), m.w(0x6506), m.w(0x6508)))
    print('        $650A=$%04X  src_end $%04X  state %d  $650F=%02X  $6510=$%04X  $6512=$%04X'
          % (m.w(0x650A), m.w(0x650C), m.b(0x650E), m.b(0x650F), m.w(0x6510), m.w(0x6512)))
    names = {}
    if b2:
        ents, end = walk_table(m, m.w(0x6506))
        for a, t, txt, sz in ents: names[a] = (t, txt)
        if tab:
            print('\nsymbol table ($%04X..$%04X, walk ended at $%04X):' % (b2, b2 + len(d2) - 1, end))
            for a, t, txt, sz in ents:
                raw = ' '.join('%02X' % m.b(a + i) for i in range(1, (t & 15)))
                print('  $%04X  %02X %-15s [%-14s] %s' % (a, t, KIND.get(t >> 4, '?'), raw, txt))
        if data: dump_data(m, ents)
    print('\nsource:')
    a = m.w(0x6514 + 4); seen = set()
    while a not in seen and m.valid[a]:
        seen.add(a); typ = m.b(a)
        if typ == 3: print('  (end record at $%04X)' % a); break
        ln = '%02X%02X%02X' % (m.b(a + 1), m.b(a + 2), m.b(a + 3)); nxt = m.w(a + 4)
        p = a + 6; out = []; rawb = []
        if typ == 1:                       # free text (comment) line, CR terminated
            s = ''
            while m.b(p) != 0x0D: s += chr(m.b(p)); p += 1
            p += 1
            out = [s]
        else:
            while True:
                c = m.b(p); rawb.append(c)
                if c < 0x08: break             # next physical record starts here
                if c == 0x0A:
                    r = m.w(p + 1); rawb += [m.b(p + 1), m.b(p + 2)]
                    out.append(names.get(r, (0, '<$%04X>' % r))[1] or '<$%04X>' % r); p += 3
                elif c == 0x08:
                    out.append('77'); p += 1
                elif c == 0x09:
                    out.append('01'); p += 1
                elif c == 0x10:                # paragraph-name definition marker
                    p += 1
                elif c == 0x11:
                    out.append('.'); p += 1
                elif 0xD0 <= c <= 0xDF:        # n extra blank columns
                    out.append(' ' * (c - 0xD0 - 1) if c > 0xD1 else ''); p += 1
                elif c in T:
                    out.append(T[c]); p += 1
                    ns = SLOTS.get(c, 0)
                    if ns:
                        v = [m.w(p + i) for i in range(0, ns, 2)]
                        if verbose:
                            out[-1] += '[' + ','.join('----' if x == 0xFFFF else '$%04X' % x for x in v) + ']'
                        p += ns
                elif 0x20 <= c < 0x7F:          # anything else: literal ASCII
                    out.append(chr(c)); p += 1
                else:
                    out.append('{%02X}' % c); p += 1
        txt = ' '.join(out)
        print('  $%04X %s %s' % (a, ln, txt))
        if hexo: print('         $%04X: %s' % (a, ' '.join('%02X' % m.b(i) for i in range(a, p))))
        a = nxt

main()
