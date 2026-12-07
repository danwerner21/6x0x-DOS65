"""reach.py - list the code reachable from an entry point in a generated .s file
and every memory location it references.

usage: py -3 tools/reach.py src/coedit.s LN_STORE [STOP_LABEL ...]

Follows jsr/jmp/branches and fall-through inside the file (indirect jumps
and jump tables are followed through `.word` lines that directly follow a
label which is itself referenced).  STOP labels are not entered (use them
to cut off error printers etc.).  Output: the routines (labels) reached,
then the referenced symbols grouped as zero page / resident / own data,
each with the instructions that use them (r = read, w = write, x = call).
"""
import re, sys
from collections import defaultdict

LINE = re.compile(r'^\s+(\w{3})\s*([^;]*?)\s*;\s*([0-9A-F]{4})')
LAB = re.compile(r'^(\w+):')
WORD = re.compile(r'^\s+\.word\s+(\w+)')
BR = {'bcc', 'bcs', 'beq', 'bne', 'bmi', 'bpl', 'bvc', 'bvs'}
WRITES = {'sta', 'stx', 'sty', 'inc', 'dec', 'asl', 'lsr', 'rol', 'ror'}


def load(path):
    lines = open(path, encoding='utf-8').read().splitlines()
    labels = {}            # label -> index
    for i, l in enumerate(lines):
        m = LAB.match(l)
        if m:
            labels[m.group(1)] = i
    return lines, labels


def main():
    path, entry, *stops = sys.argv[1:]
    lines, labels = load(path)
    seen, work = set(), [labels[entry]]
    refs = defaultdict(set)
    reached = []
    calls = set()
    while work:
        i = work.pop()
        while i < len(lines):
            l = lines[i]
            m = LAB.match(l)
            if m:
                if m.group(1) in stops and i not in (labels[entry],):
                    break
                if i in seen:
                    break
                seen.add(i)
                reached.append(m.group(1))
                i += 1
                continue
            seen.add(i)
            w = WORD.match(l)
            if w:          # jump table
                if w.group(1) in labels:
                    work.append(labels[w.group(1)])
                i += 1
                continue
            m = LINE.match(l)
            if not m:
                if l.strip().startswith('.byte'):
                    break
                i += 1
                continue
            op, arg, addr = m.group(1), m.group(2), m.group(3)
            tgt = re.sub(r'^[#(<>]*|[),]*[xy]?\)?$|,[xy]$', '', arg).strip('()')
            base = re.split(r'[+\-]', tgt)[0] if tgt else ''
            if op in BR:
                if base in labels:
                    work.append(labels[base])
            elif op == 'jsr':
                if base in labels:
                    work.append(labels[base])
                    calls.add(base)
                else:
                    refs[tgt].add('x')
            elif op == 'jmp':
                if arg.startswith('('):
                    refs[tgt].add('j')
                    break
                if base in labels:
                    work.append(labels[base])
                else:
                    refs[tgt].add('x')
                break
            elif op in ('rts', 'rti', 'brk'):
                break
            elif arg and not arg.startswith('#$') and base and not base.isdigit():
                if arg.startswith('#'):
                    refs[tgt].add('&')         # address taken
                    j = labels.get(base)
                    if j is not None:          # address of a jump table
                        j += 1
                        while j < len(lines) and (WORD.match(lines[j]) or not lines[j].strip()):
                            w = WORD.match(lines[j])
                            if w and w.group(1) in labels:
                                work.append(labels[w.group(1)])
                            j += 1
                else:
                    refs[tgt].add('w' if op in WRITES else 'r')
            i += 1
    print('routines/labels reached (%d):' % len(reached))
    print('  ' + ' '.join(sorted(reached)))
    print('\nsubroutines called inside this file:')
    print('  ' + ' '.join(sorted(calls)))
    own = {k for k in refs if re.split(r'[+\-]', k)[0] in labels}
    print('\nreferences outside this file:')
    for k in sorted(set(refs) - own):
        print('  %-24s %s' % (k, ''.join(sorted(refs[k]))))
    print('\nreferences to this file\'s own data:')
    for k in sorted(own):
        print('  %-24s %s' % (k, ''.join(sorted(refs[k]))))


if __name__ == '__main__':
    main()
