"""resneed.py - which parts of the resident module (src/cobol64.s) a module needs.

    py -3 tools/resneed.py src/cord.s [--replace NAME,NAME,...] [-v]

Splits cobol64.s into items (a label and the lines up to the next label),
finds the resident symbols the module uses (its NAME = $xxxx equates in the
resident range), and follows references from the code items it reaches.
Names given with --replace are not followed: they are the routines a port
re-implements.  Prints each needed item with its address, size and kind.
"""
import os, re, sys

HERE = os.path.dirname(os.path.abspath(__file__))
SRC = os.path.join(HERE, '..', 'src')
RES_LO, RES_HI = 0x0801, 0x20D8

LINE = re.compile(r'^(\s+)(\S+)\s*(.*?)\s*;\s*([0-9A-F]{4})\b')


def items(path):
    """[(label, addr, end, kind, refs)] in source order"""
    out = []
    cur = None
    names = set()
    text = open(path).read().split('\n')
    for l in text:
        m = re.match(r'^([A-Za-z_]\w*):', l)
        if m:
            names.add(m.group(1))
    for l in text:
        m = re.match(r'^([A-Za-z_]\w*):', l)
        if m:
            cur = [m.group(1), None, None, None, set()]
            out.append(cur)
            continue
        m = LINE.match(l)
        if not m or cur is None:
            continue
        op, args, addr = m.group(2), m.group(3), int(m.group(4), 16)
        if cur[1] is None:
            cur[1] = addr
        hexs = l.split(';', 1)[1].split()[1:] if ';' in l else []
        if op == '.byte' or op == '.word':
            size = len(bytes(args.encode('latin1'))) if False else None
            kind = 'data'
        else:
            kind = 'code'
        cur[3] = cur[3] or kind
        if cur[3] != kind:
            cur[3] = 'mixed'
        cur.append(op) if len(cur) == 5 else cur.__setitem__(5, op)
        for w in re.findall(r'[A-Za-z_]\w*', args):
            if w in names:
                cur[4].add(w)
    # sizes from the next item's address
    addrs = [i[1] for i in out]
    for k, it in enumerate(out):
        nxt = next((a for a in addrs[k + 1:] if a is not None), RES_HI)
        it[2] = nxt
    return out


def used_by(module):
    s = set()
    for l in open(module):
        m = re.match(r'^([A-Za-z_]\w*)\s*=\s*\$([0-9A-F]{4})\s*$', l)
        if m and RES_LO <= int(m.group(2), 16) < RES_HI:
            s.add(m.group(1))
    return s


def main():
    args = sys.argv[1:]
    repl = set()
    if '--replace' in args:
        i = args.index('--replace'); repl = set(args[i + 1].split(',')); del args[i:i + 2]
    verbose = '-v' in args
    its = items(os.path.join(SRC, 'cobol64.s'))
    by = {i[0]: i for i in its}
    # a name that is not an item start (e.g. an equate) maps to the item containing it
    need = set()
    work = [n for n in used_by(args[0]) if n in by]
    missing = [n for n in used_by(args[0]) if n not in by]
    why = {n: args[0] for n in work}
    while work:
        n = work.pop()
        if n in need:
            continue
        need.add(n)
        if n in repl:
            continue
        k = its.index(by[n])
        nxt = its[k + 1] if k + 1 < len(its) else None
        last = by[n][5] if len(by[n]) > 5 else None
        if nxt and by[n][3] in ('code', 'mixed') and last not in ('rts', 'jmp', 'brk', 'rti'):
            why.setdefault(nxt[0], n + ' (falls through)'); work.append(nxt[0])
        if nxt and by[n][3] == 'data' and nxt[3] == 'data':
            why.setdefault(nxt[0], n + ' (data run)'); work.append(nxt[0])
        for r in by[n][4]:
            if r not in need:
                why.setdefault(r, n)
                work.append(r)
    tot = {'code': 0, 'data': 0, 'mixed': 0, None: 0}
    for it in its:
        if it[0] in need and it[1] is not None:
            size = it[2] - it[1]
            k = 'repl' if it[0] in repl else it[3]
            tot[k] = tot.get(k, 0) + size
            if verbose:
                print('%-22s $%04X %5d %-5s <- %s' % (it[0], it[1], size, k, why.get(it[0])))
    print('needed: ' + ', '.join('%s %d' % (k, v) for k, v in tot.items() if v))
    if missing:
        print('not item labels:', ', '.join(sorted(missing)))


if __name__ == '__main__':
    main()
