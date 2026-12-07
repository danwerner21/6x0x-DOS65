"""cobtok.py - COBOL 64 tokeniser: COBOL text file -> C1/C2 program image.

A host-side re-implementation of the COEDIT tokeniser and line store
(LN_STORE, TK_*, SYM_*, PIC_PARSE).  For valid input it produces images
byte-identical to what the original editor builds; tools/tokcheck.py checks
that against the original code running in an emulator (coedit_ref.py).

    py -3 tools/cobtok.py PROG.COB [-o OUTBASE] [--top $B1FF] [--dialect dos65] [--list]

writes OUTBASE.C1 and OUTBASE.C2 (default: next to the source).  These are the
source-only program a CRIP import would leave in memory: a C64 can GET it,
then COSYN/COSYNP compile it.  --list prints the image with progdump.py.
--top sets the table top for a DOS/65 build (default $CFFF, the C64).

--dialect dos65 tokenises as COBC.COM does (milestone 5): ", " is a
separator like a space (except in a picture string), and ESCAPE is a
reserved word (token $5D) with a 4-byte slot, for ON ESCAPE.  The default,
c64, is the original COEDIT.

Every routine below names the 6502 routine it follows.  Behaviour that
matters for the byte output is kept, including quirks.  The few places
where the original goes wrong are rejected with an error instead (see
DEVIATIONS).  docs/TOKENISER.md describes the algorithm.

DEVIATIONS from the original (all for input the original mishandles):
  * a picture string that starts with '(' (the original updates a count
    through a stale pointer, possibly at $0000);
  * a line whose token stream would be longer than 100 bytes (the original
    overruns LINE_BODY into LINE_BODY_LEN);
  * control characters in the source (the original treats CR as end of
    line, and NUL in a picture string makes PIC_PARSE scan past its buffer).
"""
import os, sys

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import cobsrc                       # noqa: E402

# --- program layout (PROGRAM_FORMAT.md section 2/3) ---
PH_STATUS = 0x6503
PH_TAB_START = 0x6506
PH_SRC_END = 0x650C
PH_STATE = 0x650E
PH_ERRORS = 0x650F
PH_FIRST_REC = 0x6514
END_RECORD = 0x651A
TABLE_TOP = 0xCFFF
LINE_BODY_MAX = 100                 # LINE_BODY $16A3..$1706

CR = 0x0D
SP = 0x20
QUOTE = 0x22

# token values the tokeniser itself tests (RW_* in the resident module)
T_IF, T_ELSE, T_GO, T_ERROR, T_END, T_INVALID = 0x1B, 0x18, 0x1A, 0x50, 0x59, 0x5B
T_IS, T_PIC, T_FILE, T_FILE_A = 0x44, 0x42, 0x70, 0xFD
T_ESCAPE = 0x5D                     # DOS/65 dialect only
COMMA = 0x2C
DIALECTS = ('c64', 'dos65')

# RESERVED_WORDS ($1B8D) in table order; TK_FIND_RESERVED takes the first match.
RESERVED_WORDS = [
    (0x12, 'ACCEPT'), (0x26, 'ACCEPT-1-KEY'), (0x6C, 'ACCESS'), (0x13, 'ADD'), (0x55, 'ADVANCING'),
    (0x56, 'AFTER'), (0x4B, 'ALPHABETIC'), (0x76, 'ARE'), (0x69, 'ASSIGN'), (0x57, 'AT'),
    (0xF0, 'AUTHOR'), (0x58, 'BEFORE'), (0x53, 'BY'), (0x15, 'CLOSE'), (0x67, 'COMMA'),
    (0xF8, 'CONFIGURATION'), (0x64, 'CURRENCY'), (0xFE, 'DATA'), (0xF5, 'DATE-WRITTEN'),
    (0x2C, 'DEBUG-BREAK'), (0x2E, 'DEBUG-TRACE-OFF'), (0x2F, 'DEBUG-TRACE-ON'),
    (0x66, 'DECIMAL-POINT'), (0x52, 'DEPENDING'), (0x16, 'DISPLAY'), (0x17, 'DIVIDE'),
    (0x62, 'DIVISION'), (0x18, 'ELSE'), (0x59, 'END'), (0xF7, 'ENVIRONMENT'), (0x48, 'EQUAL'),
    (0x50, 'ERROR'), (0x19, 'EXIT'), (0xE2, 'FD'), (0x70, 'FILE'), (0xFD, 'FILE'),
    (0xFC, 'FILE-CONTROL'), (0x79, 'FILLER'), (0x14, 'FILTER-NUMERIC'), (0x4D, 'FROM'),
    (0x1A, 'GO'), (0x2C, 'DEBUG-BREAK'), (0x2E, 'DEBUG-TRACE-OFF'), (0x2F, 'DEBUG-TRACE-ON'),
    (0x4C, 'GIVING'), (0x47, 'GREATER'), (0xF1, 'IDENTIFICATION'), (0x1B, 'IF'), (0x7E, 'INDEX'),
    (0x7C, 'INDEXED'), (0x5A, 'INPUT'), (0xFB, 'INPUT-OUTPUT'), (0xF4, 'INSTALLATION'),
    (0x54, 'INTO'), (0x5B, 'INVALID'), (0x44, 'IS'), (0x5C, 'I-O'), (0x2A, 'KEY'), (0x74, 'LABEL'),
    (0x49, 'LESS'), (0x5E, 'LINE'), (0x5F, 'LINES'), (0x6D, 'MODE'), (0x1D, 'MOVE'),
    (0x1E, 'MULTIPLY'), (0x1C, 'NEXT'), (0x43, 'NOT'), (0x45, 'NUMERIC'),
    (0xF9, 'OBJECT-COMPUTER'), (0x7A, 'OCCURS'), (0x73, 'OF'), (0x78, 'OMITTED'), (0x4E, 'ON'),
    (0x1F, 'OPEN'), (0x6A, 'ORGANIZATION'), (0x60, 'OUTPUT'), (0x20, 'PERFORM'), (0x42, 'PIC'),
    (0x42, 'PICTURE'), (0xE1, 'PROCEDURE'), (0xF3, 'PROGRAM-ID'), (0x6F, 'RANDOM'), (0x21, 'READ'),
    (0x61, 'RECORD'), (0x75, 'RECORDS'), (0x6E, 'RELATIVE'), (0x51, 'ROUNDED'), (0x7F, 'RUN'),
    (0x63, 'SECTION'), (0xF6, 'SECURITY'), (0x68, 'SELECT'), (0x4A, 'SENTENCE'),
    (0x6B, 'SEQUENTIAL'), (0x27, 'SET'), (0x65, 'SIGN'), (0x4F, 'SIZE'), (0xF2, 'SOURCE-COMPUTER'),
    (0xFA, 'SPECIAL-NAMES'), (0x77, 'STANDARD'), (0x71, 'STATUS'), (0x22, 'STOP'),
    (0x23, 'SUBTRACT'), (0x46, 'THAN'), (0x80, 'THROUGH'), (0x40, 'THRU'), (0x7B, 'TIMES'),
    (0x41, 'TO'), (0x7D, 'USAGE'), (0x72, 'VALUE'), (0xE0, 'WORKING-STORAGE'), (0x24, 'WRITE'),
]
RESERVED = {}
for _t, _w in RESERVED_WORDS:
    RESERVED.setdefault(_w.encode('latin1'), _t)
# the DOS/65 dialect adds these at the end of the table (tools/mkres.py EXTRA_WORDS)
RESERVED_DOS65 = dict(RESERVED)
RESERVED_DOS65.setdefault(b'ESCAPE', T_ESCAPE)

# PIC_PARSE symbol table ($4161): 28 entries {char, 16-bit count}.  The
# classification passes count the picture against slices of it.  The $00
# entries never match a real character (they are unused placeholders).
PIC_CHARS = b'V\x00' b'09B/Z*+-,.$' b'A\x00' b'AX9' b'9\x00SV' b'AX9B0/'
K_A_ONLY, K_NUMERIC, K_ALNUM, K_ALNUM_EDIT = 13, 18, 15, 22     # first entry of each test


class TokenError(Exception):
    pass


class Word:
    """TK_SCAN results (NAME_LEN/NAME_TEXT, TK_CLASS..TK_LIT_LEN, TK_AREA_A)"""
    __slots__ = ('cls', 'name', 'area_a', 'col', 'spaces', 'lit_flag', 'lit_len',
                 'int_digits', 'frac_digits', 'complete')

    def __init__(s):
        s.cls = 0; s.name = bytearray(); s.area_a = 0; s.col = 0; s.spaces = 0
        s.lit_flag = 0; s.lit_len = 0; s.int_digits = 0; s.frac_digits = 0; s.complete = 0


class Tokeniser:
    def __init__(s, top=TABLE_TOP, dialect='c64'):
        assert dialect in DIALECTS, dialect
        s.top = top                      # table top: $CFFF on the C64
        s.dos65 = dialect == 'dos65'
        s.reserved = RESERVED_DOS65 if s.dos65 else RESERVED
        s.mem = bytearray(0x10000)
        s.messages = []                  # (line number, text)
        s.pic_last = None                # D4153: count updated by a following '(n)'
        s.new_program()

    # ------------------------------------------------------------------
    def w(s, a): return s.mem[a] | s.mem[a + 1] << 8

    def setw(s, a, v): s.mem[a] = v & 0xFF; s.mem[a + 1] = v >> 8 & 0xFF

    def new_program(s):
        """ED_NEW_PROGRAM"""
        m = s.mem
        m[PH_ERRORS] = 0; m[PH_STATUS] = 0; m[PH_STATE] = 1
        m[PH_FIRST_REC:PH_FIRST_REC + 6] = bytes([4, 0, 0, 0, END_RECORD & 0xFF, END_RECORD >> 8])
        m[END_RECORD:END_RECORD + 6] = bytes([3, 0xFF, 0, 0, END_RECORD & 0xFF, END_RECORD >> 8])
        s.setw(PH_SRC_END, END_RECORD + 6)
        m[s.top] = 0xFF
        s.setw(PH_TAB_START, s.top)

    def image(s):
        return cobsrc.Image.from_memory(s.mem, s.top)

    def error(s, text):
        s.messages.append((s.line_number, text))

    # ------------------------------------------------------------------
    # LN_STORE and the line list
    # ------------------------------------------------------------------
    def store(s, number, text):
        """LN_STORE: tokenise one line and link it into the program.
        Returns the record type: 2 tokens, 1 comment, 6 error (not stored)."""
        s.line_number = number
        if s.mem[PH_ERRORS] == 1:
            s.error('**MEMORY SIZE EXCEEDED')
            return 6
        raw = text.encode('latin1')[:74] if isinstance(text, str) else bytes(text[:74])
        if any(c < 0x20 for c in raw):
            s.error('**INVALID ENTRY (control character)')
            return 6
        # INBUF as the keyboard leaves it: number, text, CR (TOKENISER.md).
        s.buf = ('%06d' % number).encode('ascii') + raw + b'\r'
        s.line_num = bytes((int(d1) << 4 | int(d2)) & 0xFF
                           for d1, d2 in zip(*[iter('%06d' % number)] * 2))
        s.hdr = 2
        s.mem[PH_STATE] = 2
        s.mem[PH_STATUS] = 0
        try:
            s.tokenise_line()
        except TokenError as e:
            s.error('**INVALID ENTRY' + (' (%s)' % e.args[0] if e.args and e.args[0] else ''))
            s.hdr = 6
        if s.hdr == 6:
            return 6
        s.link_in()
        return s.hdr

    def link_in(s):
        """LN_LINK_IN / LN_FIND / LN_MARK_DELETED / LN_APPEND"""
        m = s.mem
        pred = PH_FIRST_REC + 4                       # link field pointing at the position
        rec = s.w(pred)
        while True:
            num = bytes(m[rec + 1:rec + 4])
            if s.line_num == num:                     # replace an existing line
                s.mark_deleted(rec)
                link = s.w(rec + 4)
                break
            if s.line_num < num:
                link = s.w(pred)
                break
            pred = rec + 4
            rec = s.w(pred)
        # LN_APPEND
        at = s.w(PH_SRC_END)
        s.setw(pred, at)
        body = bytes(s.body)
        rec = bytes([s.hdr]) + s.line_num + bytes([link & 0xFF, link >> 8]) + body
        m[at:at + len(rec)] = rec
        end = at + len(rec)
        s.setw(PH_SRC_END, end)
        m[end] = 3                                    # END_REC_TYPE
        if end + 200 >= s.w(PH_TAB_START):
            m[PH_ERRORS] = 1
            s.error('**MEMORY SIZE EXCEEDED')

    def mark_deleted(s, rec):
        """LN_MARK_DELETED: type 07; a paragraph it defined stops existing"""
        m = s.mem
        m[rec] = 7
        if m[rec + 6] == 0x10:
            entry = s.w(rec + 8)
            if entry != s.para_entry:
                m[entry] = 0x35

    # ------------------------------------------------------------------
    # TK_LINE_START / TK_NEXT_WORD: the word loop
    # ------------------------------------------------------------------
    def tokenise_line(s):
        s.para_entry = 0                              # TK_PARA_ENTRY
        s.not_first = 0                               # TK_NOT_FIRST
        s.body = bytearray()                          # LINE_BODY
        s.pic_next = 0                                # TK_PIC_NEXT
        s.column = 7                                  # TK_COLUMN
        while True:
            wd = s.scan_word()
            c = wd.cls
            if c == 0:                                # TK_C0_EOL
                if s.pic_next == 1:
                    raise TokenError('PIC without a picture string')
                return
            if c == 1:                                # TK_C1_ERROR
                raise TokenError('')
            if c == 3:                                # TK_C3_COMMENT
                s.hdr = 1
                end = s.buf.index(b'\r', 6)
                s.body = bytearray(s.buf[6:end + 1])
                return
            handler = {2: s.c2_number, 4: s.c4_string, 5: s.c5_picture,
                       6: s.c6_period, 7: s.c7_special, 8: s.c8_word}[c]
            handler(wd)
            if len(s.body) > LINE_BODY_MAX:
                raise TokenError('line too long when tokenised')

    # --- emitting ---
    def indent(s, wd):
        """$38B9: $Dn bytes for n extra spaces before a word in Area B"""
        if wd.col <= 12 or wd.spaces <= 1:
            return
        n = wd.spaces
        while n > 15:
            s.body.append(0xDF); n -= 15
        s.body.append(0xD0 + n)

    def emit_byte(s, wd, b, cls):
        """TK_EMIT_BYTE: cls is TK_CLASS (the token for reserved words)"""
        s.indent(wd)
        s.body.append(b)
        if cls != T_IS:
            s.pic_next = 0
        if cls == T_PIC:
            s.pic_next = 1
        elif cls in (T_IF, T_ELSE, T_ERROR, T_END, T_INVALID) or (s.dos65 and cls == T_ESCAPE):
            s.body += b'\xFF' * 4                     # operand slot, filled by COSYNP
        elif cls == T_GO:
            s.body += b'\xFF' * 2

    def emit_ref(s, wd, entry):
        """TK_EMIT_REF: $0A <entry>"""
        s.indent(wd)
        s.body += bytes([0x0A, entry & 0xFF, entry >> 8])

    # --- the class handlers ---
    def c2_number(s, wd):
        """TK_C2_NUMBER"""
        if wd.area_a == 1:
            if len(wd.name) == 2 and s.not_first != 1:
                if wd.name == b'77':
                    s.not_first = 1; return s.emit_byte(wd, 0x08, 2)
                if wd.name == b'01':
                    s.not_first = 1; return s.emit_byte(wd, 0x09, 2)
            raise TokenError('number in Area A')
        e = s.sym_find(wd.name, 2)
        if e is None:
            e = s.sym_add(bytes([0x13, wd.int_digits, wd.frac_digits]), wd.name)
        s.emit_ref(wd, e)
        s.pic_next = 0

    def c4_string(s, wd):
        """TK_C4_STRING"""
        if wd.area_a == 1:
            raise TokenError('literal in Area A')
        s.not_first = 1
        e = s.sym_find(wd.name, 4, wd.lit_flag)
        if e is None:
            e = s.sym_add(bytes([0x03, wd.lit_flag, wd.lit_len & 0xFF]), wd.name)
        s.emit_ref(wd, e)
        s.pic_next = 0

    def c5_picture(s, wd):
        """TK_C5_PICTURE: the picture entry was prepared by pic_parse"""
        e = s.sym_find(wd.name, 5)
        if e is None:
            e = s.sym_add(s.pic_header, wd.name)
        s.emit_ref(wd, e)
        s.pic_next = 0

    def c6_period(s, wd):
        """TK_C6_PERIOD"""
        if wd.area_a == 1 and s.not_first != 1:
            raise TokenError('period first in Area A')
        s.emit_byte(wd, 0x11, 6)

    def c7_special(s, wd):
        """TK_C7_SPECIAL: + - ( ) as themselves"""
        if wd.area_a == 1:
            raise TokenError('%s in Area A' % chr(wd.name[0]))
        s.emit_byte(wd, wd.name[0], 7)

    def c8_word(s, wd):
        """TK_C8_WORD"""
        tok = s.reserved.get(bytes(wd.name))
        if tok is not None:
            if wd.area_a == 1:
                if tok == T_FILE:
                    tok = T_FILE_A
                elif tok & 0xE0 != 0xE0:
                    raise TokenError('%s in Area A' % wd.name.decode('latin1'))
                if s.not_first == 1:
                    raise TokenError('%s must come first' % wd.name.decode('latin1'))
                s.not_first = 1
            elif tok & 0xE0 == 0xE0:
                raise TokenError('%s must start in Area A' % wd.name.decode('latin1'))
            return s.emit_byte(wd, tok, tok)
        # user-defined word
        if wd.area_a == 1 and s.not_first == 1:
            raise TokenError('%s in Area A' % wd.name.decode('latin1'))
        s.not_first = 1
        src_end = s.w(PH_SRC_END)
        e = s.sym_find(wd.name, 8)
        if e is not None:
            if wd.area_a == 1:                        # (re)defines a paragraph
                s.mem[e] = 0x25
                s.para_entry = e
                s.setw(e + 1, src_end)
                s.para_marker()
        else:
            hdr = bytes([0x35, 0, 0, 0, 0])
            if wd.area_a == 1:
                hdr = bytes([0x25, src_end & 0xFF, src_end >> 8, 0, 0])
                s.para_marker()
            e = s.sym_add(hdr, wd.name)
        s.emit_ref(wd, e)
        s.pic_next = 0

    def para_marker(s):
        """LINE_BODY[0] = $10, LINE_BODY_LEN += 1.  The body is always empty
        here: anything before an Area A word is also in Area A, and every
        Area A token either sets TK_NOT_FIRST or is an error."""
        assert not s.body
        s.body.append(0x10)

    # ------------------------------------------------------------------
    # symbol table
    # ------------------------------------------------------------------
    def sym_find(s, name, cls, lit_flag=None):
        """SYM_FIND: linear search by text from PH_TAB_START; literals must
        also have the same continuation flag.  -> entry address or None"""
        m = s.mem; p = s.w(PH_TAB_START); n = len(name)
        while m[p] != 0xFF:
            off = m[p] & 0x0F
            ln = m[p + off]
            if ln == n and m[p + off + 1:p + off + 1 + n] == name:
                if cls != 4 or m[p + 1] == lit_flag:
                    return p
            p += off + 1 + ln
        return None

    def sym_add(s, header, name):
        """SYM_ADD: header bytes up to the length offset (type & 15), then
        length and text, allocated downward below PH_TAB_START"""
        off = header[0] & 0x0F
        hdr = (bytes(header) + bytes(off))[:off]
        entry = hdr + bytes([len(name) & 0xFF]) + bytes(name)
        size = (len(name) + 1 + off) & 0xFF
        at = (s.w(PH_TAB_START) - size) & 0xFFFF
        s.setw(PH_TAB_START, at)
        s.mem[at:at + size] = entry[:size]
        return at

    # ------------------------------------------------------------------
    # TK_SCAN_WORD / TK_SCAN: one word of INBUF
    # ------------------------------------------------------------------
    def ch(s, col):
        return s.buf[col - 1]

    def scan_word(s):
        wd = Word()
        col = s.scan(wd, s.column)
        s.column = col
        if wd.complete == 1:
            if s.pic_next == 1 and wd.name != b'IS':
                s.pic_parse(wd)
            else:
                s.classify(wd)
        return wd

    def sep_comma(s, col):
        """DOS/65 dialect (cobc.s IS_SEP_COMMA): a comma followed by a space
        or the CR, not in a picture string"""
        return (s.dos65 and s.pic_next != 1 and s.ch(col) == COMMA
                and s.ch(col + 1) in (SP, CR))

    def scan(s, wd, col):
        """TK_SCAN -> new column; sets wd"""
        ch = s.ch
        if col == 81:
            wd.cls = 0; return col
        if col == 7:
            c = ch(7)
            if c in (0x2F, 0x2A):                     # / *  comment
                wd.cls = 3; return col
            if c == CR:
                wd.cls = 0; return col
            if c == 0x2D:                             # -  continued literal
                while True:
                    col += 1; wd.spaces += 1
                    if ch(col) == SP:
                        if col == 80:
                            wd.cls = 1; return col
                        continue
                    break
                if ch(col) == QUOTE and 12 <= col < 80:
                    wd.lit_flag = 2; wd.col = col
                    return s.scan_string(wd, col)
                wd.cls = 1; return col
            if c != SP:
                wd.cls = 1; return col
            col += 1
        while True:                                   # skip spaces
            c = ch(col)
            if c == SP or s.sep_comma(col):           # (cobc.s TK_SKIP_COMMA)
                col += 1; wd.spaces += 1
                if col == 81:
                    wd.cls = 0; return col
                continue
            if c == CR:
                wd.cls = 0; return col
            break
        if 8 <= col <= 11:
            wd.area_a = 1
        wd.col = col
        if c == QUOTE:
            wd.lit_flag = 0
            return s.scan_string(wd, col)
        if s.pic_next != 1 and c in (0x2B, 0x2D, 0x28, 0x29):   # + - ( )
            wd.name.append(c); wd.cls = 7
            return col + 1
        if c == 0x2E and (col == 80 or ch(col + 1) in (SP, CR)):  # period
            wd.name.append(c); wd.cls = 6
            return col + 1
        while True:                                   # a word
            wd.name.append(ch(col)); col += 1
            if col == 81:
                break
            c = ch(col)
            if c in (SP, CR):
                break
            if s.pic_next != 1 and c in (0x28, 0x29):
                break
            if s.sep_comma(col):                      # (cobc.s TK_WORD_COMMA)
                break
            if c == 0x2E and (col == 80 or ch(col + 1) in (SP, CR)):
                break
        wd.complete = 1
        return col

    def scan_string(s, wd, col):
        """$2BFC: quoted literal starting at col (the quote)"""
        ch = s.ch
        wd.cls = 4
        while True:
            wd.name.append(ch(col))
            if col == 80:                             # unterminated at column 80
                return col + 1
            col += 1
            c = ch(col)
            if c == QUOTE:
                if col == 80:
                    if wd.lit_len == 0:
                        wd.lit_len += 1
                    break
                col += 1
                c2 = ch(col)
                if c2 == QUOTE:                       # "" -> one quote
                    wd.lit_len += 1
                    continue
                if c2 in (SP, 0x2E, CR) or s.sep_comma(col):   # (cobc.s TK_STRING_COMMA)
                    col -= 1
                    break
                wd.cls = 1
                return col
            if c == CR:                               # pad with spaces to column 80
                while True:
                    wd.name.append(SP); wd.lit_len += 1
                    if col == 80:
                        return col + 1
                    col += 1
            wd.lit_len += 1
        wd.name.append(ch(col))                       # closing quote
        wd.lit_flag += 1
        return col + 1

    # ------------------------------------------------------------------
    # TK_CLASSIFY: user word (8), numeric literal (2) or error (1)
    # ------------------------------------------------------------------
    @staticmethod
    def classify(wd):
        name = wd.name; n = len(name)
        if n > 30:
            wd.cls = 1; return
        if 0x41 <= name[0] <= 0x5A:
            for c in name[1:]:
                if not (0x41 <= c <= 0x5A or 0x30 <= c <= 0x39 or c == 0x2D):
                    wd.cls = 1; return
            wd.cls = 1 if name[-1] == 0x2D else 8
            return
        i = 0
        while name[i] != 0x2E:                        # integer digits
            wd.int_digits += 1
            if not 0x30 <= name[i] <= 0x39:
                wd.cls = 1; return
            i += 1
            if i == n:
                break
        else:
            i += 1
            while i < n:                              # fraction digits
                wd.frac_digits += 1
                if not 0x30 <= name[i] <= 0x39:
                    wd.cls = 1; return
                i += 1
        wd.cls = 2 if wd.int_digits + wd.frac_digits <= 18 else 1

    # ------------------------------------------------------------------
    # PIC_PARSE: the word after PIC [IS]
    # ------------------------------------------------------------------
    def pic_parse(s, wd):
        name = bytes(wd.name); n = len(name)
        if n == 0 or n > 30:
            wd.cls = 1; return
        # copy, replacing (n) by '(' + 16-bit n
        pic = bytearray(); i = 0
        while i < n:
            c = name[i]; pic.append(c)
            if c == 0x28:
                i += 1
                if i == n:
                    wd.cls = 1; return
                digits = bytearray()
                while name[i] != 0x29:
                    digits.append(name[i])
                    if len(digits) > 4:
                        wd.cls = 1; return
                    i += 1
                    if i == n:
                        wd.cls = 1; return
                if not digits or not all(0x30 <= d <= 0x39 for d in digits):
                    wd.cls = 1; return
                v = int(digits)
                if v == 0:
                    wd.cls = 1; return
                pic += bytes([v & 0xFF, v >> 8])
            i += 1
        pic.append(0xFF)
        if pic[0] == 0x28:
            raise TokenError('picture string starts with (')
        wd.cls = 5
        hdr = s.pic_classify(pic)
        if hdr is None:
            wd.cls = 1; return
        s.pic_header = hdr
        # NAME_LEN = PIC_LEN, NAME_TEXT[0..29] = PIC_TEXT
        text = bytearray(pic[:30])
        if len(pic) > 30:
            text.append(0)                            # NAME_TEXT[30], cleared
        wd.name = text

    def pic_count(s, pic, cnt, first, n, start=0, stop_at_point=False):
        """$46B8: count the picture characters against PIC_CHARS[first:first+n].
        -> 1 (all counted), 0 (a character not in the table), or n (stopped at
        V or '.' with stop_at_point).  '(k)' adds k-1 to the last character."""
        prev = 0x2F                                   # TMP2A <- $00 (see DEVIATIONS)
        i = start
        while True:
            c = pic[i]
            if c == 0xFF:
                return 1
            two = bytes(pic[i:i + 2])
            if two in (b'CR', b'DB'):
                cnt[two] = cnt[two] + 1 & 0xFFFF
                s.pic_last = two; prev += 1; i += 2
                continue
            if c == 0x28:
                if prev == 0:
                    s.pic_paren_error = 1
                    return 0
                prev = 0
                k = pic[i + 1] | pic[i + 2] << 8
                cnt[s.pic_last] = cnt[s.pic_last] + k - 1 & 0xFFFF
                i += 3
                continue
            if c in (0x2E, 0x56) and stop_at_point:
                return n
            for k in range(first, first + n):
                if k >= len(PIC_CHARS):
                    raise TokenError('picture table overrun')
                if PIC_CHARS[k] == c:
                    break
            else:
                return 0
            i += 1; prev += 1
            cnt[k] = cnt[k] + 1 & 0xFFFF
            s.pic_last = k

    def pic_test(s, pic, first, n):
        """reset the counts, count, and fail if CR or DB was seen ($4906)"""
        cnt = {k: 0 for k in range(len(PIC_CHARS))}
        cnt[b'CR'] = cnt[b'DB'] = 0
        r = s.pic_count(pic, cnt, first, n)
        if cnt[b'CR'] + cnt[b'DB'] & 0xFFFF:
            r = 0
        return r, cnt

    def pic_classify(s, pic):
        """-> entry header (type, attributes) or None for an invalid picture"""
        s.pic_paren_error = 0                         # D413C
        r, cnt = s.pic_test(pic, K_A_ONLY, 2)
        if r:                                         # A only -> $A4
            if cnt[13] == 0:
                return None
            size = cnt[13] + cnt[14] & 0xFFFF
            return bytes([0xA4, size & 0xFF, size >> 8, 0])
        if s.pic_paren_error == 1:
            return None
        r, cnt = s.pic_test(pic, K_NUMERIC, 4)
        if r:                                         # 9 S V -> $B5
            if cnt[19]:
                return None                           # (P scaling: needs a $00 char)
            nines = cnt[18]
            if nines == 0 or nines > 18:
                return None
            signed = 0
            if cnt[20] > 1 or (cnt[20] == 1 and pic[0] != 0x53):
                return None
            if cnt[20] == 1:
                signed = 1
            if cnt[21] > 1:
                return None
            int_d, frac_d = nines, 0
            if cnt[21] == 1:                          # count the 9s before and after V
                c2 = {k: 0 for k in range(len(PIC_CHARS))}
                c2[b'CR'] = c2[b'DB'] = 0
                stop = s.pic_index(pic, 0x56)
                s.pic_count(pic, c2, K_NUMERIC, 13, stop_at_point=True)
                int_d = c2[18] & 0xFF
                c3 = {k: 0 for k in range(len(PIC_CHARS))}
                c3[b'CR'] = c3[b'DB'] = 0
                s.pic_count(pic, c3, K_NUMERIC, 13, start=stop + 1, stop_at_point=True)
                frac_d = c3[18] & 0xFF
            return bytes([0xB5, nines & 0xFF, int_d, frac_d, signed])
        r, cnt = s.pic_test(pic, K_ALNUM, 3)
        if r:                                         # A X 9 -> $D3
            size = cnt[15] + cnt[16] + cnt[17] & 0xFFFF
            if size == cnt[15] or size == cnt[17]:
                return None
            return bytes([0xD3, size & 0xFF, size >> 8])
        r, cnt = s.pic_test(pic, K_ALNUM_EDIT, 6)
        if r and (cnt[22] or cnt[23]):                # A X 9 B 0 / -> $E3
            size = sum(cnt[k] for k in range(22, 28)) & 0xFFFF
            return bytes([0xE3, size & 0xFF, size >> 8])
        return bytes([0xC5, 0, 0, 0, 0])             # numeric edited: COSYN checks it

    @staticmethod
    def pic_index(pic, c):
        """position of the V that stopped the integer pass"""
        i = 0
        while pic[i] != c:
            i += 3 if pic[i] == 0x28 else 1
        return i


def tokenise_lines(lines, top=TABLE_TOP, dialect='c64'):
    """[(number, text 7-80)] -> (Image, messages)"""
    t = Tokeniser(top, dialect)
    for n, txt in lines:
        t.store(n, txt)
    return t.image(), t.messages


def main():
    args = [a for a in sys.argv[1:] if not a.startswith('-')]
    out = None
    top = TABLE_TOP
    if '--top' in sys.argv:
        v = sys.argv[sys.argv.index('--top') + 1]
        top = cobsrc.parse_top(v)
        args.remove(v)
    if '-o' in sys.argv:
        out = sys.argv[sys.argv.index('-o') + 1]
        args.remove(out)
    dialect = 'c64'
    if '--dialect' in sys.argv:
        dialect = sys.argv[sys.argv.index('--dialect') + 1]
        args.remove(dialect)
    if not args:
        print(__doc__.split('\n\n')[1]); sys.exit(2)
    src = args[0]
    if out is None:
        out = os.path.splitext(src)[0]
    img, msgs = tokenise_lines(cobsrc.read_source(src), top, dialect)
    for n, m in msgs:
        print('%06d %s' % (n, m))
    img.write(out)
    print('%s.C1  $6500-$%04X\n%s.C2  $%04X-$%04X' % (out, img.src_end, out, img.tab_start, img.top))
    if '--list' in sys.argv:
        import subprocess
        subprocess.call([sys.executable, os.path.join(os.path.dirname(os.path.abspath(__file__)), 'progdump.py'),
                         out + '.C1', out + '.C2', '--table', '--hex'])
    sys.exit(1 if msgs else 0)


if __name__ == '__main__':
    main()
