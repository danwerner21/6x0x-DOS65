"""mos6502.py - a small NMOS 6502 core for running the original COBOL 64 code.

Documented opcodes only (an undocumented one raises), decimal mode for ADC/SBC
as on the NMOS 6502.  Used by coedit_ref.py to run the real COEDIT tokeniser,
so the Python tokeniser can be checked against it byte for byte.

    cpu = CPU(mem)                    # mem: bytearray(0x10000)
    cpu.traps[0xFFD2] = handler       # called instead of executing at that address;
                                      # the handler returns and the core does an RTS
    cpu.call(0x2554)                  # JSR to the routine and run until it returns
"""


class CPUError(Exception):
    pass


class CPU:
    def __init__(s, mem):
        s.m = mem
        s.a = s.x = s.y = 0
        s.sp = 0xFF
        s.pc = 0
        s.c = s.z = s.i = s.d = s.v = s.n = 0
        s.traps = {}
        s.steps = 0

    # --- memory ---
    def rd(s, a): return s.m[a & 0xFFFF]
    def wr(s, a, v): s.m[a & 0xFFFF] = v & 0xFF
    def rw(s, a): return s.m[a & 0xFFFF] | s.m[(a + 1) & 0xFFFF] << 8

    def push(s, v): s.m[0x100 + s.sp] = v & 0xFF; s.sp = (s.sp - 1) & 0xFF
    def pull(s): s.sp = (s.sp + 1) & 0xFF; return s.m[0x100 + s.sp]

    def p(s):
        return (s.n << 7 | s.v << 6 | 0x20 | 0x10 | s.d << 3 | s.i << 2 | s.z << 1 | s.c)

    def setp(s, v):
        s.n = v >> 7 & 1; s.v = v >> 6 & 1; s.d = v >> 3 & 1
        s.i = v >> 2 & 1; s.z = v >> 1 & 1; s.c = v & 1

    def nz(s, v):
        v &= 0xFF; s.n = v >> 7; s.z = int(v == 0); return v

    # --- run ---
    def call(s, addr, limit=50_000_000):
        """JSR addr and run until the matching RTS."""
        sentinel = 0xFFFF                    # return address+1 = $0000 is never executed
        s.push(sentinel >> 8); s.push(sentinel & 0xFF)
        depth = s.sp
        s.pc = addr
        n = 0
        while True:
            if s.pc == 0x0000 and s.sp == (depth + 2) & 0xFF:
                return
            if s.pc in s.traps:
                s.traps[s.pc](s)
                lo = s.pull(); hi = s.pull(); s.pc = ((hi << 8 | lo) + 1) & 0xFFFF
                continue
            s.step()
            n += 1
            if n > limit:
                raise CPUError('runaway at $%04X' % s.pc)

    # --- addressing ---
    def fetch(s):
        v = s.m[s.pc]; s.pc = (s.pc + 1) & 0xFFFF; return v

    def fetchw(s):
        v = s.rw(s.pc); s.pc = (s.pc + 2) & 0xFFFF; return v

    def ea(s, mode):
        if mode == 'zp': return s.fetch()
        if mode == 'zpx': return (s.fetch() + s.x) & 0xFF
        if mode == 'zpy': return (s.fetch() + s.y) & 0xFF
        if mode == 'abs': return s.fetchw()
        if mode == 'abx': return (s.fetchw() + s.x) & 0xFFFF
        if mode == 'aby': return (s.fetchw() + s.y) & 0xFFFF
        if mode == 'izx':
            z = (s.fetch() + s.x) & 0xFF
            return s.m[z] | s.m[(z + 1) & 0xFF] << 8
        if mode == 'izy':
            z = s.fetch()
            return ((s.m[z] | s.m[(z + 1) & 0xFF] << 8) + s.y) & 0xFFFF
        raise CPUError(mode)

    def operand(s, mode):
        if mode == 'imm': return s.fetch()
        return s.rd(s.ea(mode))

    # --- ALU ---
    def adc(s, v):
        if s.d:
            lo = (s.a & 0x0F) + (v & 0x0F) + s.c
            hi = (s.a >> 4) + (v >> 4)
            if lo > 9: lo += 6; hi += 1
            bin_ = s.a + v + s.c
            s.z = int(bin_ & 0xFF == 0)
            s.n = (hi << 4) >> 7 & 1
            s.v = int(((s.a ^ v) & 0x80) == 0 and ((s.a ^ (hi << 4)) & 0x80) != 0)
            if hi > 9: hi += 6
            s.c = int(hi > 15)
            s.a = ((hi << 4) | (lo & 0x0F)) & 0xFF
        else:
            r = s.a + v + s.c
            s.v = int(((s.a ^ r) & (v ^ r) & 0x80) != 0)
            s.c = int(r > 0xFF)
            s.a = s.nz(r)

    def sbc(s, v):
        if s.d:
            b = 1 - s.c
            r = s.a - v - b
            lo = (s.a & 0x0F) - (v & 0x0F) - b
            hi = (s.a >> 4) - (v >> 4)
            if lo < 0: lo -= 6; hi -= 1
            if hi < 0: hi -= 6
            s.v = int(((s.a ^ v) & (s.a ^ r) & 0x80) != 0)
            s.c = int(r >= 0)
            s.nz(r)
            s.a = ((hi << 4) | (lo & 0x0F)) & 0xFF
        else:
            r = s.a - v - (1 - s.c)
            s.v = int(((s.a ^ v) & (s.a ^ r) & 0x80) != 0)
            s.c = int(r >= 0)
            s.a = s.nz(r)

    def cmp(s, r, v):
        t = r - v
        s.c = int(t >= 0); s.nz(t)

    def branch(s, cond):
        off = s.fetch()
        if cond:
            s.pc = (s.pc + (off - 256 if off & 0x80 else off)) & 0xFFFF

    def rmw(s, mode, f):
        if mode == 'acc':
            s.a = f(s.a)
        else:
            a = s.ea(mode); s.wr(a, f(s.rd(a)))

    # shift helpers return the new value and set flags
    def _asl(s, v): s.c = v >> 7; return s.nz(v << 1)
    def _lsr(s, v): s.c = v & 1; return s.nz(v >> 1)
    def _rol(s, v): r = (v << 1) | s.c; s.c = v >> 7; return s.nz(r)
    def _ror(s, v): r = (v >> 1) | (s.c << 7); s.c = v & 1; return s.nz(r)
    def _inc(s, v): return s.nz(v + 1)
    def _dec(s, v): return s.nz(v - 1)

    def step(s):
        at = s.pc
        op = s.fetch()
        e = OPS.get(op)
        if e is None:
            raise CPUError('opcode $%02X at $%04X' % (op, at))
        name, mode = e
        if name == 'LDA': s.a = s.nz(s.operand(mode))
        elif name == 'LDX': s.x = s.nz(s.operand(mode))
        elif name == 'LDY': s.y = s.nz(s.operand(mode))
        elif name == 'STA': s.wr(s.ea(mode), s.a)
        elif name == 'STX': s.wr(s.ea(mode), s.x)
        elif name == 'STY': s.wr(s.ea(mode), s.y)
        elif name == 'ADC': s.adc(s.operand(mode))
        elif name == 'SBC': s.sbc(s.operand(mode))
        elif name == 'AND': s.a = s.nz(s.a & s.operand(mode))
        elif name == 'ORA': s.a = s.nz(s.a | s.operand(mode))
        elif name == 'EOR': s.a = s.nz(s.a ^ s.operand(mode))
        elif name == 'CMP': s.cmp(s.a, s.operand(mode))
        elif name == 'CPX': s.cmp(s.x, s.operand(mode))
        elif name == 'CPY': s.cmp(s.y, s.operand(mode))
        elif name == 'BIT':
            v = s.operand(mode); s.z = int(s.a & v == 0); s.n = v >> 7; s.v = v >> 6 & 1
        elif name == 'ASL': s.rmw(mode, s._asl)
        elif name == 'LSR': s.rmw(mode, s._lsr)
        elif name == 'ROL': s.rmw(mode, s._rol)
        elif name == 'ROR': s.rmw(mode, s._ror)
        elif name == 'INC': s.rmw(mode, s._inc)
        elif name == 'DEC': s.rmw(mode, s._dec)
        elif name == 'INX': s.x = s.nz(s.x + 1)
        elif name == 'INY': s.y = s.nz(s.y + 1)
        elif name == 'DEX': s.x = s.nz(s.x - 1)
        elif name == 'DEY': s.y = s.nz(s.y - 1)
        elif name == 'TAX': s.x = s.nz(s.a)
        elif name == 'TAY': s.y = s.nz(s.a)
        elif name == 'TXA': s.a = s.nz(s.x)
        elif name == 'TYA': s.a = s.nz(s.y)
        elif name == 'TSX': s.x = s.nz(s.sp)
        elif name == 'TXS': s.sp = s.x
        elif name == 'PHA': s.push(s.a)
        elif name == 'PLA': s.a = s.nz(s.pull())
        elif name == 'PHP': s.push(s.p())
        elif name == 'PLP': s.setp(s.pull())
        elif name == 'CLC': s.c = 0
        elif name == 'SEC': s.c = 1
        elif name == 'CLD': s.d = 0
        elif name == 'SED': s.d = 1
        elif name == 'CLI': s.i = 0
        elif name == 'SEI': s.i = 1
        elif name == 'CLV': s.v = 0
        elif name == 'BPL': s.branch(not s.n)
        elif name == 'BMI': s.branch(s.n)
        elif name == 'BVC': s.branch(not s.v)
        elif name == 'BVS': s.branch(s.v)
        elif name == 'BCC': s.branch(not s.c)
        elif name == 'BCS': s.branch(s.c)
        elif name == 'BNE': s.branch(not s.z)
        elif name == 'BEQ': s.branch(s.z)
        elif name == 'JMP':
            if mode == 'abs': s.pc = s.fetchw()
            else:                                  # (ind), with the NMOS page-wrap bug
                a = s.fetchw()
                s.pc = s.m[a] | s.m[(a & 0xFF00) | ((a + 1) & 0xFF)] << 8
        elif name == 'JSR':
            t = s.fetchw(); r = (s.pc - 1) & 0xFFFF
            s.push(r >> 8); s.push(r & 0xFF); s.pc = t
        elif name == 'RTS':
            lo = s.pull(); hi = s.pull(); s.pc = ((hi << 8 | lo) + 1) & 0xFFFF
        elif name == 'RTI':
            s.setp(s.pull()); lo = s.pull(); hi = s.pull(); s.pc = hi << 8 | lo
        elif name == 'NOP': pass
        elif name == 'BRK':
            raise CPUError('BRK at $%04X' % at)
        else:
            raise CPUError(name)


def _build():
    t = {}
    def add(name, pairs):
        for op, mode in pairs: t[op] = (name, mode)
    alu = {'ORA': 0x00, 'AND': 0x20, 'EOR': 0x40, 'ADC': 0x60, 'STA': 0x80, 'LDA': 0xA0, 'CMP': 0xC0, 'SBC': 0xE0}
    for name, base in alu.items():
        modes = [(1, 'izx'), (5, 'zp'), (9, 'imm'), (0xD, 'abs'), (0x11, 'izy'), (0x15, 'zpx'), (0x19, 'aby'), (0x1D, 'abx')]
        add(name, [(base + o, m) for o, m in modes if not (name == 'STA' and m == 'imm')])
    for name, base in {'ASL': 0x00, 'ROL': 0x20, 'LSR': 0x40, 'ROR': 0x60}.items():
        add(name, [(base + 0x06, 'zp'), (base + 0x0A, 'acc'), (base + 0x0E, 'abs'), (base + 0x16, 'zpx'), (base + 0x1E, 'abx')])
    add('DEC', [(0xC6, 'zp'), (0xCE, 'abs'), (0xD6, 'zpx'), (0xDE, 'abx')])
    add('INC', [(0xE6, 'zp'), (0xEE, 'abs'), (0xF6, 'zpx'), (0xFE, 'abx')])
    add('LDX', [(0xA2, 'imm'), (0xA6, 'zp'), (0xAE, 'abs'), (0xB6, 'zpy'), (0xBE, 'aby')])
    add('LDY', [(0xA0, 'imm'), (0xA4, 'zp'), (0xAC, 'abs'), (0xB4, 'zpx'), (0xBC, 'abx')])
    add('STX', [(0x86, 'zp'), (0x8E, 'abs'), (0x96, 'zpy')])
    add('STY', [(0x84, 'zp'), (0x8C, 'abs'), (0x94, 'zpx')])
    add('CPX', [(0xE0, 'imm'), (0xE4, 'zp'), (0xEC, 'abs')])
    add('CPY', [(0xC0, 'imm'), (0xC4, 'zp'), (0xCC, 'abs')])
    add('BIT', [(0x24, 'zp'), (0x2C, 'abs')])
    for op, name in {0x10: 'BPL', 0x30: 'BMI', 0x50: 'BVC', 0x70: 'BVS', 0x90: 'BCC', 0xB0: 'BCS',
                     0xD0: 'BNE', 0xF0: 'BEQ'}.items():
        t[op] = (name, 'rel')
    for op, name in {0x00: 'BRK', 0x08: 'PHP', 0x18: 'CLC', 0x28: 'PLP', 0x38: 'SEC', 0x40: 'RTI',
                     0x48: 'PHA', 0x58: 'CLI', 0x60: 'RTS', 0x68: 'PLA', 0x78: 'SEI', 0x88: 'DEY',
                     0x8A: 'TXA', 0x98: 'TYA', 0x9A: 'TXS', 0xA8: 'TAY', 0xAA: 'TAX', 0xB8: 'CLV',
                     0xBA: 'TSX', 0xC8: 'INY', 0xCA: 'DEX', 0xD8: 'CLD', 0xE8: 'INX', 0xEA: 'NOP',
                     0xF8: 'SED'}.items():
        t[op] = (name, 'imp')
    t[0x4C] = ('JMP', 'abs'); t[0x6C] = ('JMP', 'ind'); t[0x20] = ('JSR', 'abs')
    return t


OPS = _build()
