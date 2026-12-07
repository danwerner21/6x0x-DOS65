"""dos65sim.py - run a DOS/65 .COM program on the 6502 emulator.

    py -3 tools/dos65sim.py [--disk DIR] [--input TEXT|@FILE] [--trace] PROG.COM [ARGS...]

Just enough of DOS/65 for COBR.COM: the program is loaded at $0800 and called
the way CCM does it (JSR $0800, back to CCM on RTS), with the command-line
arguments parsed into the default FCB at $0107 and the tail in $0128.  PEM
($0103) is simulated: console and list output, console input from a script,
and sequential files kept in a folder of the PC (DIR, default: the current
folder).  Drive A: or the current drive is DIR itself, B: to P: are
subfolders DIR/B ... DIR/P.

Console input comes from --input: lines separated by '|' (or by newlines in
@FILE).  Line input (PEM 10) takes one line; single-key input (PEM 6) takes
one character, '\\r' at the end of a line.  When the script is used up the
run stops with "input exhausted".

Records are 128 bytes; a file whose length is not a multiple of 128 reads
as if its last record were padded with $1A, as DOS/65 copying tools leave
it.  Extents are 128 records (FCB byte 12, record count in byte 15, next
record in byte 32), as DOS/65 has them: open and make take the extent in
the FCB, reading or writing past record 127 moves on to the next extent,
and writing a record past the end of the file (which would leave a gap) is
reported as a simulator error.  An extent made empty exists until the run
ends.
"""
import os, sys

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, HERE)
from mos6502 import CPU, CPUError          # noqa: E402

PEM = 0x0103
BOOT = 0x0100
DFLFCB = 0x0107
DFLBUF = 0x0128
TEA = 0x0800


class Stop(Exception):
    pass


def fcb_name(text):
    """'B:ADDING.C1' -> (drive, 8-byte name, 3-byte type)"""
    t = text.upper()
    drive = 0
    if len(t) > 1 and t[1] == ':':
        drive = ord(t[0]) - 64; t = t[2:]
    name, _, typ = t.partition('.')
    return drive, (name[:8].ljust(8)).encode('latin1'), (typ[:3].ljust(3)).encode('latin1')


class Dos65:
    def __init__(s, disk='.', script=''):
        s.disk = disk
        s.mem = bytearray(0x10000)
        s.cpu = CPU(s.mem)
        s.out = []                   # console output, as text
        s.lst = []                   # list device output
        s.input = list(script)       # remaining console input
        s.dma = DFLBUF
        s.calls = 0
        s.made = {}                  # path -> highest extent made (may be empty)
        s.cpu.traps[PEM] = s.pem
        s.cpu.traps[BOOT] = s.boot

    # ---------------------------------------------------------- files
    def path(s, fcb):
        m = s.mem
        drive = m[fcb]
        name = bytes(m[fcb + 1:fcb + 9]).decode('latin1').rstrip()
        typ = bytes(m[fcb + 9:fcb + 12]).decode('latin1').rstrip()
        d = s.disk if drive in (0, 1) else os.path.join(s.disk, chr(64 + drive))
        want = (name + ('.' + typ if typ else '')).upper()
        if os.path.isdir(d):
            for f in os.listdir(d):
                if f.upper() == want:
                    return os.path.join(d, f)
        return os.path.join(d, want)

    def recno(s, fcb):
        return s.mem[fcb + 12] * 128 + s.mem[fcb + 32]

    def setrec(s, fcb, n):
        s.mem[fcb + 12] = n // 128; s.mem[fcb + 32] = n % 128

    def nrecs(s, p):
        return (os.path.getsize(p) + 127) // 128

    def extent(s, fcb, p):
        """is extent FCB[12] of file p there?  Sets its record count in FCB[15]."""
        ex = s.mem[fcb + 12]
        if not os.path.isfile(p):
            return False
        n = s.nrecs(p)
        if ex and n <= ex * 128 and s.made.get(p, 0) < ex:
            return False
        s.mem[fcb + 15] = max(0, min(128, n - ex * 128))
        return True

    # ---------------------------------------------------------- PEM
    def boot(s, cpu):
        raise Stop('warm boot')

    def pem(s, cpu):
        s.calls += 1
        fn, a, ay = cpu.x, cpu.a, cpu.a | cpu.y << 8
        m = s.mem
        r = 0
        if fn == 2:
            s.out.append(chr(a))
        elif fn == 5:
            s.lst.append(chr(a))
        elif fn == 6:
            if not s.input:
                raise Stop('input exhausted')
            c = s.input.pop(0)
            r = 13 if c == '|' else ord(c)
        elif fn == 9:
            while m[ay] != ord('$'):
                s.out.append(chr(m[ay])); ay += 1
        elif fn == 10:
            if not s.input:
                raise Stop('input exhausted')
            line = []
            while s.input and s.input[0] != '|':
                line.append(s.input.pop(0))
            if s.input:
                s.input.pop(0)
            text = ''.join(line)[:m[ay]]
            m[ay + 1] = len(text)
            m[ay + 2:ay + 2 + len(text)] = text.encode('latin1')
            s.out.append(text + '\r')             # PEM echoes the line and a CR
        elif fn == 15:                            # open
            r = 0 if s.extent(ay, s.path(ay)) else 0xFF
        elif fn == 16:                            # close
            r = 0 if os.path.isfile(s.path(ay)) else 0xFF
        elif fn == 19:                            # delete
            p = s.path(ay)
            if os.path.isfile(p):
                os.remove(p); r = 0
            else:
                r = 0xFF
        elif fn == 20:                            # read next record
            p = s.path(ay); n = s.recno(ay)
            data = open(p, 'rb').read()
            if m[ay + 32] > 127:
                raise Stop('read at next record %d' % m[ay + 32])
            if n * 128 >= len(data):
                r = 1
            else:
                rec = data[n * 128:n * 128 + 128]
                m[s.dma:s.dma + 128] = rec + b'\x1a' * (128 - len(rec))
                s.setrec(ay, n + 1)
        elif fn == 21:                            # write next record
            p = s.path(ay); n = s.recno(ay)
            if m[ay + 32] > 127:
                raise Stop('write at next record %d' % m[ay + 32])
            if n > s.nrecs(p):
                raise Stop('write of record %d leaves a gap (file has %d)' % (n, s.nrecs(p)))
            with open(p, 'r+b') as f:
                f.seek(n * 128); f.write(bytes(m[s.dma:s.dma + 128]))
            s.setrec(ay, n + 1)
            m[ay + 15] = max(0, min(128, s.nrecs(p) - m[ay + 12] * 128))
        elif fn == 22:                            # make
            p = s.path(ay); ex = m[ay + 12]
            if ex == 0:
                os.makedirs(os.path.dirname(p) or '.', exist_ok=True)
                open(p, 'wb').close()
                s.made.pop(p, None)
            elif not os.path.isfile(p) or s.extent(ay, p):
                r = 0xFF                          # no extent 0, or already there
            else:
                s.made[p] = max(s.made.get(p, 0), ex)
            if r == 0:
                m[ay + 15] = 0; m[ay + 32] = 0
        elif fn == 26:
            s.dma = ay
        else:
            raise Stop('PEM function %d not simulated' % fn)
        cpu.a = r & 0xFF

    # ---------------------------------------------------------- run
    def load(s, com, args):
        d = open(com, 'rb').read()
        s.mem[TEA:TEA + len(d)] = d
        s.mem[0x0100:0x0106] = bytes([0x4C, 0x00, 0x01, 0x4C, 0x03, 0x01])
        fcbs = [fcb_name(x) for x in args[:2]] + [(0, b' ' * 8, b' ' * 3)] * 2
        m = s.mem
        m[DFLFCB:DFLFCB + 33] = bytes(33)
        for i, (drv, name, typ) in enumerate(fcbs[:2]):
            o = DFLFCB + 16 * i
            m[o] = drv; m[o + 1:o + 9] = name; m[o + 9:o + 12] = typ
        tail = (' ' + ' '.join(args)).upper().encode('latin1') if args else b''
        m[DFLBUF] = len(tail); m[DFLBUF + 1:DFLBUF + 1 + len(tail)] = tail
        m[DFLBUF + 1 + len(tail)] = 0

    def run(s, limit=500_000_000):
        s.cpu.sp = 0xF0                           # CCM's stack
        try:
            s.cpu.call(TEA, limit)
            return 'returned'
        except Stop as e:
            return e.args[0]
        except CPUError as e:
            return 'CPU: %s' % e

    def console(s):
        """the console output as a terminal shows it (CR = back to column 0)"""
        lines = ['']; col = 0
        for ch in ''.join(s.out):
            if ch == '\r':
                col = 0
            elif ch == '\n':
                lines.append(''); col = 0
            else:
                l = lines[-1]
                lines[-1] = l[:col].ljust(col) + ch + l[col + 1:]
                col += 1
        return '\n'.join(lines)


def main():
    args = sys.argv[1:]
    disk = '.'; script = ''
    if '--disk' in args:
        i = args.index('--disk'); disk = args[i + 1]; del args[i:i + 2]
    if '--input' in args:
        i = args.index('--input'); script = args[i + 1]; del args[i:i + 2]
        if script.startswith('@'):
            script = open(script[1:]).read().replace('\r\n', '\n').replace('\n', '|')
    if not args:
        print(__doc__.split('\n\n')[1]); sys.exit(2)
    sim = Dos65(disk, script)
    sim.load(args[0], args[1:])
    how = sim.run()
    sys.stdout.write(sim.console())
    if sim.lst:
        print('--- list device ---')
        sys.stdout.write(''.join(sim.lst).replace('\r\n', '\n'))
    print('--- %s (%d PEM calls)' % (how, sim.calls))


if __name__ == '__main__':
    main()
