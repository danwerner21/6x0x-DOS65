"""Tracing 6502 disassembler that emits ca65 source (built for Abacus COBOL-64).

usage: py -3 -I dis.py <file.prg> <out.s> [hints.py ...]

Hint files are python; each may define (later files extend earlier):
  ENTRIES  [addr]              extra code entry points
  DATA     [(s,e)]             force raw data (e exclusive)
  PSTR     [addr]              length-prefixed string at addr
  KEYTAB   [addr]              keyed dispatch table: {len,key...,addr.w}* , $FF
  WORDS    [(s,e)]             .word tables
  PSTR_FN  [addr]              routines whose ($FB) / X,Y pointer arg is a pstring
  KEYTAB_FN [addr]             routines whose ($FB) pointer arg is a KEYTAB
  LABELS   {addr:name}         names (in-file or external)
  COMMENTS {addr:text}         end-of-line comments
  BLOCK    {addr:text}         block comment above an address
  ZP       {addr:name}         zero page names
  NOPTR    [addr]              instruction addresses where an imm pair is NOT a pointer
  CONFIG   {addr:name}         an equate the including file / ca65 -D can override
  IMMSYM   {insn:expr}         expression for an instruction's immediate operand
  OPSYM    {insn:expr}         expression for an instruction's absolute operand
  DEFAULTS {name:expr}         .ifndef settings written at the top of the file
  PORT_REPLACE {insn:(n,[lines])}  --port only: n bytes of code replaced by these
                               lines (a hook of the same size; an .assert checks it)
"""
import re, sys, runpy

OPS = {}
tbl = """
00 brk imp;01 ora izx;05 ora zp;06 asl zp;08 php imp;09 ora imm;0a asl acc;0d ora abs;0e asl abs
10 bpl rel;11 ora izy;15 ora zpx;16 asl zpx;18 clc imp;19 ora aby;1d ora abx;1e asl abx
20 jsr abs;21 and izx;24 bit zp;25 and zp;26 rol zp;28 plp imp;29 and imm;2a rol acc;2c bit abs;2d and abs;2e rol abs
30 bmi rel;31 and izy;35 and zpx;36 rol zpx;38 sec imp;39 and aby;3d and abx;3e rol abx
40 rti imp;41 eor izx;45 eor zp;46 lsr zp;48 pha imp;49 eor imm;4a lsr acc;4c jmp abs;4d eor abs;4e lsr abs
50 bvc rel;51 eor izy;55 eor zpx;56 lsr zpx;58 cli imp;59 eor aby;5d eor abx;5e lsr abx
60 rts imp;61 adc izx;65 adc zp;66 ror zp;68 pla imp;69 adc imm;6a ror acc;6c jmp ind;6d adc abs;6e ror abs
70 bvs rel;71 adc izy;75 adc zpx;76 ror zpx;78 sei imp;79 adc aby;7d adc abx;7e ror abx
81 sta izx;84 sty zp;85 sta zp;86 stx zp;88 dey imp;8a txa imp;8c sty abs;8d sta abs;8e stx abs
90 bcc rel;91 sta izy;94 sty zpx;95 sta zpx;96 stx zpy;98 tya imp;99 sta aby;9a txs imp;9d sta abx
a0 ldy imm;a1 lda izx;a2 ldx imm;a4 ldy zp;a5 lda zp;a6 ldx zp;a8 tay imp;a9 lda imm;aa tax imp;ac ldy abs;ad lda abs;ae ldx abs
b0 bcs rel;b1 lda izy;b4 ldy zpx;b5 lda zpx;b6 ldx zpy;b8 clv imp;b9 lda aby;ba tsx imp;bc ldy abx;bd lda abx;be ldx aby
c0 cpy imm;c1 cmp izx;c4 cpy zp;c5 cmp zp;c6 dec zp;c8 iny imp;c9 cmp imm;ca dex imp;cc cpy abs;cd cmp abs;ce dec abs
d0 bne rel;d1 cmp izy;d5 cmp zpx;d6 dec zpx;d8 cld imp;d9 cmp aby;dd cmp abx;de dec abx
e0 cpx imm;e1 sbc izx;e4 cpx zp;e5 sbc zp;e6 inc zp;e8 inx imp;e9 sbc imm;ea nop imp;ec cpx abs;ed sbc abs;ee inc abs
f0 beq rel;f1 sbc izy;f5 sbc zpx;f6 inc zpx;f8 sed imp;f9 sbc aby;fd sbc abx;fe inc abx
"""
for item in tbl.replace('\n', ';').split(';'):
    item = item.strip()
    if item:
        c, m, md = item.split(); OPS[int(c, 16)] = (m, md)
SIZE = {'imp':1,'acc':1,'imm':2,'zp':2,'zpx':2,'zpy':2,'izx':2,'izy':2,'rel':2,'abs':3,'abx':3,'aby':3,'ind':3}

KERNAL = {0xFF81:'CINT',0xFF84:'IOINIT',0xFF87:'RAMTAS',0xFF8A:'RESTOR',0xFF8D:'VECTOR',0xFF90:'SETMSG',
 0xFF93:'SECOND',0xFF96:'TKSA',0xFF99:'MEMTOP',0xFF9C:'MEMBOT',0xFF9F:'SCNKEY',0xFFA2:'SETTMO',0xFFA5:'ACPTR',
 0xFFA8:'CIOUT',0xFFAB:'UNTLK',0xFFAE:'UNLSN',0xFFB1:'LISTEN',0xFFB4:'TALK',0xFFB7:'READST',0xFFBA:'SETLFS',
 0xFFBD:'SETNAM',0xFFC0:'OPEN',0xFFC3:'CLOSE',0xFFC6:'CHKIN',0xFFC9:'CHKOUT',0xFFCC:'CLRCHN',0xFFCF:'CHRIN',
 0xFFD2:'CHROUT',0xFFD5:'LOAD',0xFFD8:'SAVE',0xFFDB:'SETTIM',0xFFDE:'RDTIM',0xFFE1:'STOP',0xFFE4:'GETIN',
 0xFFE7:'CLALL',0xFFEA:'UDTIM',0xFFED:'SCREEN',0xFFF0:'PLOT',0xFFF3:'IOBASE'}


class Dis:
    def __init__(s, path, hints):
        raw = open(path, 'rb').read()
        s.path = path
        s.base = raw[0] | raw[1] << 8
        s.b = raw[2:]
        s.end = s.base + len(s.b)
        H = {}
        for h in hints:
            for k, v in runpy.run_path(h).items():
                if k.isupper():
                    if isinstance(v, dict): H.setdefault(k, {}).update(v)
                    elif isinstance(v, list): H.setdefault(k, []).extend(v)
        s.H = H
        s.kind = {}        # c=insn start o=operand d=data p=pstring w=word k=keytab
        s.ptrs = {}        # insn addr -> (addr, 'lo'|'hi') immediate that forms a pointer
        s.conflicts = []
        s.foreign = set(H.get('FOREIGN', []))
        s.ext = {a: n for a, n in H.get('LABELS', {}).items() if not (s.base <= a < s.end)}
        s.ext.update(H.get('EQU', {}))

    def inr(s, a): return s.base <= a < s.end
    def byte(s, a): return s.b[a - s.base]
    def word(s, a): return s.byte(a) | s.byte(a + 1) << 8

    def claim(s, a, k):
        if s.inr(a) and a not in s.kind: s.kind[a] = k; return True
        return False

    def mark_pstr(s, a):
        if not s.inr(a) or s.kind.get(a) == 'c': return
        n = s.byte(a)
        if not s.inr(a + n): return
        for i in range(n + 1):
            if s.kind.get(a + i) in ('c', 'o'): return
        for i in range(n + 1): s.kind[a + i] = 'p'
        s.pstr_at.add(a)

    def mark_crstr(s, a):
        if not s.inr(a) or s.kind.get(a) in ('c', 'o') or a in s.cr_at: return
        x = a
        while s.inr(x) and s.byte(x) != 0x0D and x - a < 255:
            if s.kind.get(x) in ('c', 'o'): return
            x += 1
        if not s.inr(x) or s.byte(x) != 0x0D: return
        for i in range(a, x + 1): s.kind[i] = 'r'
        s.cr_at.add(a)

    def mark_keytab(s, a, newent):
        x = a
        while s.inr(x) and s.byte(x) != 0xFF:
            n = s.byte(x)
            for i in range(n + 3): s.kind[x + i] = 'k'
            s.keyent.add(x)
            newent.append(s.word(x + 1 + n))
            x += n + 3
        if s.inr(x): s.kind[x] = 'k'; s.keyend.add(x)

    def run(s):
        H = s.H
        s.cr_at = set(); s.pstr_at = set(); s.keyent = set(); s.keyend = set(); s.wordtab = set()
        for a0, a1 in H.get('DATA', []):
            for a in range(a0, a1): s.kind[a] = 'd'
        for a0, a1 in H.get('WORDS', []):
            for a in range(a0, a1): s.kind[a] = 'w'
            for a in range(a0, a1, 2): s.wordtab.add(a)
        for a in H.get('PSTR', []): s.mark_pstr(a)
        for a in H.get('CRSTR', []): s.mark_crstr(a)
        for a0, a1 in H.get('CRSTR_RANGE', []):
            x = a0
            while x < a1:
                if 0x20 <= s.byte(x) < 0x60 and x not in s.kind:
                    s.mark_crstr(x)
                    while x < a1 and s.byte(x) != 0x0D: x += 1
                x += 1
        s.tokent = set()
        for a in H.get('TOKTAB', []):
            x = a
            while s.byte(x) != 0xFF:
                n = s.byte(x)
                for i in range(n + 2): s.kind[x + i] = 'T'
                s.tokent.add(x); x += n + 2
            s.kind[x] = 'T'; s.tokent.add(x)
        entries = ([] if H.get('NOBASE') else [s.base]) + list(H.get('ENTRIES', []))
        for a0, a1 in H.get('CODEPTR', []):
            for a in range(a0, a1): s.kind[a] = 'w'
            for a in range(a0, a1, 2):
                s.wordtab.add(a)
                if s.inr(s.word(a)): entries.append(s.word(a))
        for a in H.get('KEYTAB', []): s.mark_keytab(a, entries)
        cr_fn = set(H.get('CRSTR_FN', [])); pstr_fn = set(H.get('PSTR_FN', [])); key_fn = set(H.get('KEYTAB_FN', []))
        noptr = set(H.get('NOPTR', [])); vectors = set(H.get('VECTORS', []))
        tried = set(H.get('NOTCODE', []))
        while entries:
            tried |= set(entries)
            s.trace(entries)
            # pointer argument recognition over all decoded code
            new = []
            code = sorted(a for a, k in s.kind.items() if k == 'c')
            for i, a in enumerate(code):
                seq = code[i:i + 5]
                if len(seq) < 2: continue
                p = s.match_ptr(seq, noptr)
                if not p: continue
                addr, lo_i, hi_i, nxt = p
                if s.byte(lo_i) == 0xA9 and s.store_target(code[i + 1]) in vectors and s.kind.get(addr) != 'c':
                    new.append(addr)
                s.ptrs[lo_i] = (addr, 'lo'); s.ptrs[hi_i] = (addr, 'hi')
                if nxt is not None and s.byte(nxt) == 0x20:
                    fn = s.word(nxt + 1)
                    if fn in pstr_fn: s.mark_pstr(addr)
                    elif fn in cr_fn: s.mark_crstr(addr)
                    elif fn in key_fn and s.inr(addr) and addr not in s.keyent: s.mark_keytab(addr, new)
            entries = [e for e in new if s.kind.get(e) != 'c' and e not in tried]

    def match_ptr(s, seq, noptr):
        """lda #lo/sta Z/lda #hi/sta Z+1 ; or ldx #lo/ldy #hi ; returns (addr, lo_insn, hi_insn, following insn)"""
        a = seq[0]
        if a in noptr: return None
        o = s.byte(a)
        if o in (0xA9, 0xA2, 0xA0) and len(seq) >= 2:
            # register pair X=lo,Y=hi
            if o == 0xA2 and s.byte(seq[1]) == 0xA0:
                addr = s.byte(a + 1) | s.byte(seq[1] + 1) << 8
                if s.inr(addr) or addr in s.ext:
                    return addr, a, seq[1], seq[2] if len(seq) > 2 else None
            if o == 0xA9 and len(seq) >= 4 and s.byte(seq[2]) == 0xA9:
                st1, st2 = seq[1], seq[3]
                t1 = s.store_target(st1); t2 = s.store_target(st2)
                if t1 is not None and t2 == t1 + 1:
                    addr = s.byte(a + 1) | s.byte(seq[2] + 1) << 8
                    if s.inr(addr) or addr in s.ext:
                        return addr, a, seq[2], seq[4] if len(seq) > 4 else None
        return None

    def store_target(s, a):
        o = s.byte(a)
        if o == 0x85: return s.byte(a + 1)
        if o == 0x8D: return s.word(a + 1)
        return None

    def trace(s, work):
        work = list(work)
        while work:
            a = work.pop()
            while s.inr(a):
                k = s.kind.get(a)
                if k == 'c': break
                if k is not None:
                    s.conflicts.append((a, 'into ' + k)); break
                o = s.byte(a)
                if o not in OPS:
                    s.conflicts.append((a, 'bad opcode')); break
                mn, md = OPS[o]; n = SIZE[md]
                if not s.inr(a + n - 1) or any(s.kind.get(a + i) for i in range(1, n)):
                    s.conflicts.append((a, 'overlap')); break
                s.kind[a] = 'c'
                for i in range(1, n): s.kind[a + i] = 'o'
                if md == 'rel':
                    work.append(a + 2 + ((s.byte(a + 1) ^ 0x80) - 0x80))
                elif mn in ('jsr', 'jmp') and md == 'abs' and a not in s.foreign:
                    work.append(s.word(a + 1))
                if mn in ('rts', 'rti', 'brk', 'jmp'): break
                a += n

    # ---------------- emission ----------------
    def emit(s, out):
        H = s.H
        L = dict(H.get('LABELS', {}))
        ZP = dict(H.get('ZP', {}))
        EXT = dict(KERNAL)
        for k, v in L.items():
            if not s.inr(k): EXT[k] = v
        EXT.update(H.get('EQU', {}))
        CFG = H.get('CONFIG', {})     # addr -> name: equate that ca65 -D can override
        EXT.update(CFG)
        IMM = H.get('IMMSYM', {})     # insn addr -> expression for its immediate operand
        OPSY = H.get('OPSYM', {})      # insn addr -> expression for its absolute operand
        DEF = H.get('DEFAULTS', {})   # name -> expression: a setting the including file may override
        PREP = H.get('PORT_REPLACE', {}) if getattr(s, 'port', False) else {}   # --port only:
        # insn addr -> (bytes replaced, [lines]): a hook of the same size, checked with .assert
        s.extrange = H.get('EXTRANGE', [])
        used = {}
        labels = {}
        refs = set()
        a = s.base
        while a < s.end:
            if s.kind.get(a) == 'c':
                mn, md = OPS[s.byte(a)]; n = SIZE[md]
                if md == 'rel': refs.add(a + 2 + ((s.byte(a + 1) ^ 0x80) - 0x80))
                elif md in ('abs', 'abx', 'aby', 'ind') and a not in s.foreign: refs.add(s.word(a + 1))
                a += n
            else: a += 1
        for a in s.wordtab: refs.add(s.word(a))
        for a in s.keyent: refs.add(s.word(a + 1 + s.byte(a)))
        for (p, _) in s.ptrs.values(): refs.add(p)
        refs |= set(H.get('ENTRIES', [])) | s.pstr_at | s.cr_at | set(H.get('KEYTAB', []))
        refs |= {a for a in s.keyent if (a - 1) in s.keyend or s.kind.get(a - 1) != 'k'}

        def autoname(t):
            k = s.kind.get(t)
            if k == 'c': return 'L%04X' % t
            if k == 'p': return 'S%04X' % t
            if k == 'k': return 'K%04X' % t
            if k == 'r': return 'M%04X' % t
            return 'D%04X' % t

        def anchor(t):
            """address of the line that contains t"""
            x = t
            while s.kind.get(x) == 'o': x -= 1
            if s.kind.get(x) == 'p' and x not in s.pstr_at:
                y = x
                while y > s.base and y not in s.pstr_at and s.kind.get(y) == 'p': y -= 1
                if y in s.pstr_at: return y
            if s.kind.get(x) == 'r' and x not in s.cr_at and False:
                y = x
                while y not in s.cr_at and s.kind.get(y) == 'r': y -= 1
                if y in s.cr_at: return y
            if s.kind.get(x) == 'w' and x not in s.wordtab and (x - 1) in s.wordtab:
                return x - 1                # high byte of a .word: label+1
            if s.kind.get(x) == 'k' and x not in s.keyent and x not in s.keyend:
                y = x
                while y not in s.keyent and y > s.base: y -= 1
                return y
            return x

        for t in refs:
            if s.inr(t):
                x = anchor(t)
                labels.setdefault(x, L.get(x, autoname(x)))
        for t, nm in L.items():
            if s.inr(t): labels[t] = nm

        def sym(t, zp=False):
            if s.inr(t):
                x = anchor(t)
                if x not in labels: labels[x] = L.get(x, autoname(x))
                return labels[x] if x == t else '%s+%d' % (labels[x], t - x)
            if zp and t in ZP: used[t] = ZP[t]; return ZP[t]
            if t in EXT and not (zp and t >= 0x100):
                used[t] = EXT[t]; return EXT[t]
            if not zp and any(r0 <= t < r1 for r0, r1 in s.extrange):
                for d in range(1, 48):
                    if (t - d) in EXT:
                        used[t - d] = EXT[t - d]; return '%s+%d' % (EXT[t - d], d)
            return ('$%02X' % t) if zp or t < 0x100 else ('$%04X' % t)

        C = H.get('COMMENTS', {}); B = H.get('BLOCK', {})
        lines = []

        def put(text, a, extra=''):
            cm = C.get(a, '')
            lines.append('%-40s; %04X%s%s' % (text, a, extra, ('  ' + cm) if cm else ''))

        a = s.base
        # pre-pass so labels referenced by sym() during emission exist: run emission twice
        for pass_ in (0, 1):
            lines = []
            a = s.base
            while a < s.end:
                k = s.kind.get(a)
                if a in B:
                    lines.append('')
                    for ln in B[a].split('\n'): lines.append(('; ' + ln) if ln else ';')
                if a in labels:
                    if a not in B and k == 'c' and lines and lines[-1].strip(): lines.append('')
                    lines.append('%s:' % labels[a])
                if k == 'c' and a in PREP:
                    n, texts = PREP[a]
                    assert not any(x in labels for x in range(a + 1, a + n)), 'PORT_REPLACE $%04X covers a label' % a
                    for t in texts:
                        lines.append('%-40s; %04X  DOS/65 port' % (t, a))
                    lines.append('        .assert * = $%04X, error, "port hook at $%04X has the wrong size"' % (a + n, a))
                    a += n
                    continue
                if k == 'c':
                    mn, md = OPS[s.byte(a)]; n = SIZE[md]
                    v = s.byte(a + 1) if n == 2 else (s.word(a + 1) if n == 3 else None)
                    if md == 'imp': ops = ''
                    elif md == 'acc': ops = 'a'
                    elif md == 'imm':
                        if a in IMM:
                            ops = '#' + IMM[a]
                            used.update({t: nm for t, nm in CFG.items() if nm in IMM[a]})
                            names = set(re.findall(r'[A-Za-z_]\w*', IMM[a]))
                            used.update({t: nm for t, nm in EXT.items() if nm in names and not s.inr(t)})
                        elif a in s.ptrs:
                            p, half = s.ptrs[a]
                            ops = ('#<' if half == 'lo' else '#>') + (sym(p) if '+' not in sym(p) else '(%s)' % sym(p))
                        else: ops = '#$%02X' % v
                    elif md == 'zp': ops = sym(v, True)
                    elif md == 'zpx': ops = sym(v, True) + ',x'
                    elif md == 'zpy': ops = sym(v, True) + ',y'
                    elif md == 'izx': ops = '(%s,x)' % sym(v, True)
                    elif md == 'izy': ops = '(%s),y' % sym(v, True)
                    elif md == 'rel': ops = sym(a + 2 + ((v ^ 0x80) - 0x80))
                    else:
                        if v < 0x100 and md == 'ind': sy = ZP.get(v) or '$%02X' % v
                        elif v < 0x100: sy = 'a:' + (ZP.get(v) or '$%02X' % v); used.update({v: ZP[v]} if v in ZP else {})
                        elif a in s.foreign: sy = '$%04X' % v
                        elif a in OPSY: sy = OPSY[a]
                        else: sy = sym(v)
                        ops = {'abs': sy, 'abx': sy + ',x', 'aby': sy + ',y', 'ind': '(%s)' % sy}[md]
                    hexs = ' '.join('%02X' % s.byte(a + i) for i in range(n))
                    put(('        %-4s %s' % (mn, ops)).rstrip(), a, '  ' + hexs)
                    a += n
                elif k == 'w':
                    put('        .word %s' % sym(s.word(a)), a); a += 2
                elif k == 'p' and a in s.pstr_at:
                    n = s.byte(a)
                    put('        .byte %d,%s' % (n, s.text(a + 1, n)) if n else '        .byte 0', a)
                    a += n + 1
                elif k == 'T' and a in s.tokent:
                    n = s.byte(a)
                    if n == 0xFF: put('        .byte $FF', a, '  end of table'); a += 1
                    else: put('        .byte %2d,$%02X,%s' % (n, s.byte(a + 1), s.text(a + 2, n)), a); a += n + 2
                elif k == 'r':
                    x = a
                    while s.byte(x) != 0x0D and (x + 1) not in labels: x += 1
                    put('        .byte %s' % s.text(a, x - a + 1), a)
                    a = x + 1
                elif k == 'k' and a in s.keyent:
                    n = s.byte(a)
                    put('        .byte %d,%s' % (n, s.text(a + 1, n)), a)
                    lines.append('        .word %s' % sym(s.word(a + 1 + n)))
                    a += n + 3
                else:
                    run = [a]; x = a + 1
                    while (x < s.end and s.kind.get(x) == k and k not in ('p', 'k', 'w', 'r', 'T') and x not in labels
                           and x not in B and len(run) < 16):
                        run.append(x); x += 1
                    if k in ('p', 'k', 'r', 'T'): x = a + 1
                    data = bytes(s.byte(y) for y in run)
                    if len(data) >= 4 and all(0x20 <= d < 0x5b and d != 0x22 for d in data):
                        put('        .byte ' + s.text(a, len(data)), a)
                    else:
                        put('        .byte ' + ','.join('$%02X' % d for d in data), a)
                    a = x
        s.labels = labels
        inc = H.get('INCLUDE')
        if inc:
            incsyms = set(runpy.run_path(inc[1]).get('LABELS', {}).keys())
            used = {k: v for k, v in used.items() if k not in incsyms}
        hdr = ['; ' + '-' * 70, '; %s' % s.path.replace('\\', '/').split('/')[-1],
               '; load address $%04X, length $%04X' % (s.base, len(s.b)), '; ' + '-' * 70, '',
               '        .setcpu "6502"', '']
        for t in sorted(used):
            if t in CFG: continue
            if getattr(s, "port", False) and (0x0100 <= t < 0x20D8 or t >= 0xFF00): continue   # the port's resident defines these
            hdr.append('%-20s= $%0*X' % (used[t], 2 if t < 0x100 else 4, t))
        for t in sorted(used):
            if t not in CFG: continue
            hdr += ['', '; build setting: override with ca65 -D %s=...' % used[t],
                    '.ifndef %s' % used[t], '%-20s= $%04X' % (used[t], t), '.endif']
        for name, expr in DEF.items():
            hdr += ['', '; build setting: the including file may define %s first' % name,
                    '.ifndef %s' % name, '%-20s= %s' % (name, expr), '.endif']
        if inc: hdr += ['', '        .include "%s"' % inc[0]]
        if getattr(s, "port", False):
            hdr += ['', '; DOS/65 port build: resident and KERNAL symbols come from the', '; including file (dos65/cobr.s for CORD, dos65/cobc.s for the compiler).',
                    '        .org $%04X' % s.base, '']
        else:
            hdr += ['', '        .segment "LOADADDR"', '        .word $%04X' % s.base,
                    '        .segment "CODE"', '        .org $%04X' % s.base, '']
        open(out, 'w').write('\n'.join(hdr + lines) + '\n')
        cnt = {}
        for a in range(s.base, s.end): cnt[s.kind.get(a, '-')] = cnt.get(s.kind.get(a, '-'), 0) + 1
        print('bytes by kind:', cnt)
        print('conflicts:', ', '.join('%04X %s' % c for c in s.conflicts[:30]))

    def text(s, a, n):
        parts = []; cur = ''
        for i in range(n):
            d = s.byte(a + i)
            if 0x20 <= d < 0x7f and d != 0x22: cur += chr(d)
            else:
                if cur: parts.append('"%s"' % cur); cur = ''
                parts.append('$%02X' % d)
        if cur: parts.append('"%s"' % cur)
        return ','.join(parts)


if __name__ == '__main__':
    args = sys.argv[1:]
    exp = None
    port = '--port' in args
    if port: args.remove('--port')
    if '--export' in args:
        i = args.index('--export'); exp = args[i + 1]; del args[i:i + 2]
    d = Dis(args[0], args[2:])
    d.port = port
    d.run()
    d.emit(args[1])
    if exp:
        names = {a: n for a, n in d.labels.items()}
        NL = chr(10)
        with open(exp + '.py', 'w') as f:
            f.write('# generated: labels exported from %s' % args[0] + NL + 'LABELS = {' + NL)
            for a in sorted(names): f.write('    0x%04X: %r,' % (a, names[a]) + NL)
            f.write('}' + NL)
        with open(exp + '.inc', 'w') as f:
            f.write('; generated: symbols exported from %s' % args[1] + NL)
            for a in sorted(names): f.write('%-20s= $%04X' % (names[a], a) + NL)
