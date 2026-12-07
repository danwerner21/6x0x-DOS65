# Names and comments for the COBOL 64 resident module ($0803-$20D7)
# Shared zero page / program-header names are in n_common.py

LABELS = {
    # --- entry vectors -------------------------------------------------
    0x0803: 'COLD_START',
    0x0807: 'EXIT_TO_BASIC',
    # --- arithmetic helpers ---------------------------------------------
    0x080A: 'BCD_TO_BIN',
    0x08F9: 'BCD_POW2_TAB',
    0x0AA6: 'MUL16',
    # --- device-independent I/O layer ------------------------------------
    0x0B35: 'IOB', 0x0B36: 'IOB_LFN', 0x0B37: 'IOB_BUF', 0x0B38: 'IOB_BUF_HI',
    0x0B39: 'IOB_LEN', 0x0B3A: 'IOB_LEN_HI', 0x0B3B: 'IOB_NAME', 0x0B3C: 'IOB_NAME_HI',
    0x0B3D: 'IOB_REC', 0x0B3E: 'IOB_REC_HI', 0x0B3F: 'IOB_MODE', 0x0B40: 'IOB_DRIVE',
    0x0B41: 'IO_INITED',
    0x0B42: 'DOS_ERR_LIMIT',
    0x0B44: 'IO_ERR_A', 0x0B45: 'IO_ERR_WHERE', 0x0B46: 'IO_ERR_ST',
    0x0B47: 'DOS_STATUS_TXT',
    0x0B8D: 'PRINT_LINE_RAM',
    0x0B97: 'DOS_INIT_CMD',
    0x0B9A: 'CMDCH_OPEN',
    0x0B9E: 'IO_SETUP',
    0x0BBB: 'IO_OPEN',
    0x0BCC: 'IO_OPEN_DISK',
    0x0BDB: 'IO_OPEN_NAMELEN',
    0x0BF4: 'IO_OPEN_NODISK',
    0x0C01: 'IO_OPEN_DO',
    0x0C12: 'IO_READ',
    0x0C20: 'IO_READ_SEQ',
    0x0C30: 'IO_READ_LOOP',
    0x0C40: 'IO_READ_CHAR',
    0x0C59: 'IO_READ_EOF',
    0x0C60: 'IO_READ_REL',
    0x0C66: 'IO_WRITE_REL',
    0x0C6D: 'IO_WRITE',
    0x0C86: 'IO_WRITE_SEQ',
    0x0C9A: 'IO_WRITE_LOOP',
    0x0CB3: 'IO_ERROR',
    0x0CCA: 'DOS_READ_STATUS',
    0x0CD6: 'DOS_READ_STATUS_LP',
    0x0CE2: 'IO_ERROR_DISK',
    0x0CE5: 'IO_FAIL',
    0x0CEA: 'IO_INIT_ONCE',
    0x0D0F: 'IO_CLOSE',
    0x0D1F: 'IO_COUNT',
    0x0D40: 'IO_DONE',
    0x0D63: 'IO_OK',
    0x0D68: 'IO_DOS_ERROR',
    0x0D7A: 'IO_GETKEY',
    0x0D8D: 'IO_GETKEY_WAIT',
    0x0D9B: 'DOS_POSITION',
    0x0DCB: 'OPEN_CMDCH_SA',
    0x0DCE: 'OPEN_CMDCH',
    0x0DF2: 'OPEN_CMDCH_X',
    # --- overlay / program management -----------------------------------
    0x0DF3: 'ENSURE_EDITOR',
    0x0E1D: 'ASK_FILENAME',
    0x0E39: 'ASK_FILENAME_BAD',
    0x0E9C: 'EDIT_DIRTY',
    0x0EAF: 'CUR_OVERLAY',
    0x0EB0: 'DEBUG_MODE',
    0x0E9D: 'LINE_HIST',         # compiler: ring of the last 8 line-record pointers
    0x0EAD: 'LINE_HIST_IDX',     # compiler: ring index (mod 8)
    0x0EAE: 'LINE_HIST_CNT',     # compiler: lines to list before an error
    0x0EB1: 'CMP_FLAG1',         # compiler state (COSYNP)
    0x0EB2: 'CMP_FLAG2',         # compiler state (COSYNP)
    0x0EB3: 'CMP_ABORT',         # compiler: 1 = stop this pass (fatal error)
    0x0EB4: 'CMP_FLAG4',         # compiler state (COSYNP)
    0x11DD: 'ERR_COUNT',         # compiler: errors reported (stops at 50)
    0x0EB5: 'FCB_KBD',
    0x0EC1: 'FCB_SCREEN',
    0x0EC5: 'FCB_SCREEN_LEN',
    0x0ECD: 'FCB_PRINTER',
    0x0ED9: 'INBUF',
    0x0F2A: 'OUTBUF',
    0x0F7A: 'WORK_0F7A',
    0x0F7B: 'NUMBUF',
    0x0F8D: 'LINE_LEN',
    0x0F8E: 'LINE_LEN_HI',
    # single-character literal pool (compiler-generated)
    0x0F91: 'K_EQUAL', 0x0F92: 'K_SPACE', 0x0F93: 'K_SLASH', 0x0F94: 'K_STAR',
    0x0F95: 'K_SEMI', 0x0F96: 'K_PLUS', 0x0F97: 'K_MINUS', 0x0F98: 'K_LESS',
    0x0F99: 'K_GREATER', 0x0F9A: 'K_LPAREN', 0x0F9B: 'K_RPAREN', 0x0F9C: 'K_PERIOD',
    0x0F9D: 'K_P', 0x0F9E: 'K_QUOTE', 0x0F9F: 'K_W', 0x0FA0: 'K_R', 0x0FA1: 'K_S',
    0x0FA2: 'K_ZERO', 0x0FA3: 'K_FIVE', 0x0FA4: 'K_NINE', 0x0FA5: 'K_CR',
    0x0FA6: 'K_FF', 0x0FA7: 'K_COMMA', 0x0FA8: 'K_A', 0x0FA9: 'K_Z',
    0x0FAA: 'K_SEVEN', 0x0FAB: 'K_SEVEN2', 0x0FAC: 'K_ZERO2', 0x0FAD: 'K_ONE',
    0x0FAE: 'K_01',
    # messages
    0x0FB2: 'MSG_TITLE', 0x0FD5: 'MSG_COPYRIGHT', 0x0FFA: 'MSG_MENU1', 0x1046: 'MSG_MENU2',
    0x105E: 'MSG_END_PROG', 0x1069: 'MSG_INVALID', 0x1079: 'MSG_NO_FILE',
    0x108B: 'MSG_COMPLETED', 0x1097: 'MSG_START_DEBUG', 0x10A5: 'MSG_START_PROG',
    0x10B0: 'MSG_START_RUN', 0x10C1: 'MSG_START_EDIT', 0x10D4: 'MSG_MEM_EXCEEDED',
    0x10ED: 'MSG_ENTER_NAME', 0x1109: 'MSG_START_SAVE', 0x1116: 'MSG_START_GET',
    0x1122: 'MSG_RETURN_ABORT', 0x113D: 'MSG_ANYKEY_CONT', 0x115B: 'MSG_START_NEW',
    0x116C: 'MSG_DISK_ERROR', 0x1179: 'MSG_START_CRUNCH', 0x1188: 'MSG_NEW_SAVE_REQ',
    0x11A4: 'MSG_RETURN_SAVE', 0x11BD: 'MSG_ANYKEY',
    # file-name construction
    0x11D7: 'IMPORT_ACTIVE',
    0x11DB: 'FN_PREFIX',
    0x11DE: 'FN_LEN',
    0x11DF: 'FN_TEXT',
    0x11F2: 'DOSNAME_LEN',
    0x11F3: 'DOSNAME',
    0x1206: 'PFX_C1', 0x1208: 'PFX_C2', 0x120A: 'PFX_CS',
    0x120E: 'OVL_COEDIT', 0x1215: 'OVL_COSYN', 0x121B: 'OVL_COSYNP', 0x1222: 'OVL_CORD',
    0x1227: 'MENU_TABLE',
    0x1258: 'PARSE_QUOTED',
    # menu commands
    0x12ED: 'CMD_EDIT',
    0x1306: 'CMD_NEWPROG',
    0x1323: 'GO_EDITOR',
    0x133D: 'EDIT_RETURN',
    0x1340: 'EDIT_RETVEC',
    0x1342: 'ASK_SAVE_FIRST',
    0x1380: 'CMD_SAVE',
    0x1396: 'SAY_NO_FILE',
    0x1462: 'CMD_GET',
    0x14C0: 'BUILD_DOSNAME',
    0x1503: 'SCRATCH_FILE',
    0x150B: 'SEND_SCRATCH',
    0x155D: 'CMD_CRUNCH',
    0x1593: 'BUILD_SEQ_FCB',
    0x163A: 'DISK_LOAD',
    0x1646: 'DISK_SAVE',
    0x1652: 'DISK_RESULT',
    0x1659: 'DISK_FAIL',
    0x165E: 'SHOW_DOS_STATUS',
    0x1679: 'DISK_SETUP',
    0x1684: 'DISK_SETNAM',
    0x1698: 'WORK_1698',         # 5 scratch bytes used by the overlays (COSYN: PIC analysis)
    0x169D: 'LINE_HDR',          # 6-byte header of the current line record
    0x169E: 'LINE_NUM',          #   +1 3-byte BCD line number
    0x16A1: 'LINE_LINK',         #   +4 link to next record
    0x16A3: 'LINE_BODY',         # tokeniser: body of the line being built
    0x1707: 'LINE_BODY_LEN',     # tokeniser: bytes in LINE_BODY so far
    0x170E: 'USER_ABORT',
    0x170F: 'K_WORD_0',          # constant word $0000 (overlays: "no pointer")
    0x1711: 'K_WORD_1',          # constant word $0001
    0x1713: 'K_WORD_9999',       # constant word $270F
    0x1718: 'SCAN_PTR',          # overlays: INBUF position after the last scanned word / matched keyword entry
    0x171A: 'LIB_FLAG_171A',
    0x171B: 'FATAL_KBD', 0x171C: 'FATAL_SCREEN',
    0x171E: 'IO_RESET',
    0x1747: 'MAIN_INIT',
    0x17A4: 'MAIN_MENU',
    0x17B2: 'MENU_PROMPT',
    0x17E6: 'DISPATCH',
    0x17E9: 'KEY_LOOKUP',
    0x1830: 'KEY_FOUND',
    0x1841: 'KEY_NEXT',
    0x1858: 'KEY_NOT_FOUND',
    0x1868: 'M_EDIT', 0x186B: 'M_RUN', 0x1873: 'M_DEBUG', 0x187B: 'M_IMPORT',
    0x1881: 'M_GET', 0x1887: 'M_NEWPROG', 0x188A: 'M_CRUNCH', 0x1890: 'M_PRINT_ON',
    0x1896: 'M_PRINT_OFF', 0x189C: 'M_SAVE', 0x18A2: 'M_NEWNAME',
    0x18BE: 'RUN_COSYN',
    0x18DF: 'COMPILE_NEXT',
    0x18EB: 'COMPILE_DONE',
    0x18EF: 'AFTER_COMPILE',
    0x18FD: 'RUN_COSYNP',
    0x191E: 'LOAD_OVERLAY',
    0x1933: 'DISK_ERROR',
    0x1942: 'CMD_IMPORT',
    0x1963: 'CMD_RUN',
    0x199F: 'RUN_AFTER_COMPILE',
    0x19BA: 'START_CORD',
    0x19E3: 'SEQ_FCB',
    0x19E7: 'SEQ_FCB_MODE', 0x19E9: 'SEQ_FCB_NAME', 0x19ED: 'SEQ_FCB_TYPE',
    0x19FB: 'SEQ_FCB_NAMEBUF',
    0x1A14: 'RJUST_DIGITS',
    0x1A5D: 'PACK_BCD3',
    0x1A61: 'PACK_BCD',
    0x1AAC: 'UNPACK_BCD3',
    0x1B0B: 'PRINT_LINE',
    0x1B17: 'PRINT_OUTBUF',
    0x1B49: 'INPUT_LINE',
    0x1B83: 'FATAL_INPUT',
    0x1B84: 'FATAL_OUTPUT',
    0x1B8D: 'RESERVED_WORDS',
    0x1F5A: 'END_REC_TYPE',      # constant 03 (set by MAIN_INIT): written after the last record
    0x1FAE: 'CHECK_6_DIGITS',
    0x1F5D: 'TK_ENTRY',          # symbol-table entry being built by the tokeniser
    0x1FAD: 'TK_AREA_A',         # 1 = current word starts in Area A (columns 8-11)
    0x1FE5: 'TK_COLUMN',         # tokeniser scan column (starts at 7)
    0x1FE6: 'NAME_LEN',
    0x1FE7: 'NAME_TEXT',
    0x1FE8: 'NAME_TEXT1',
    0x2037: 'TK_CLASS',          # class of the word just scanned (0..8, see COEDIT TK_CLASS_TABLE)
    0x2039: 'TK_WORD_COL',       # column where the current word starts
    0x203A: 'TK_EOL',            # 1 = scanner reached column 81 / CR
    0x203B: 'TK_INT_DIGITS',     # numeric literal: digits before the point
    0x203C: 'TK_FRAC_DIGITS',    # numeric literal: digits after the point
    0x203D: 'TK_LIT_FLAG',       # alphanumeric literal: 2 = continued (col-7 '-')
    0x203E: 'TK_LIT_LEN',        # alphanumeric literal: content length
    0x203F: 'TK_PIC_NEXT',       # 1 = previous word was PIC: next word is a picture string
    0x2041: 'PRINTER_ON',
    0x2042: 'CMD_PRINT_ON',
    0x204D: 'PRINTER_OPEN',
    0x205C: 'FATAL_PRINTER',
    0x205D: 'CMD_PRINT_OFF',
    0x2077: 'DISK_ERR_MENU',
    0x207D: 'EDIT_COMPILE',
    0x208F: 'EDIT_COMPILE_BACK',
    0x20AE: 'ASK_ABORT',
}

BLOCK = {
0x0803: """======================================================================
 COBOL 64  v2.5   (C)1984 K.A. Alexander / Abacus Software
 Resident module: loaded at $0803 (LOAD"COBOL 64",8,1 : SYS 2051)

 Memory map
   $0803-$20D7  this module (menu, I/O layer, overlay loader, helpers)
   $20D8-$64xx  overlay area: COEDIT | COSYN | COSYNP | CORD
   $6500-...    compiled program: header + code     (saved as C1<name>)
   ...-$CFFF    program tables, built downward       (saved as C2<name>)

 Conventions used throughout (this code is itself compiler-generated):
   PTR1 ($FB/$FC), PTR2 ($FD/$FE)  pointer arguments
   RESULT ($28)                    0 = success, non-zero = failure
   X/Y = lo/hi of a 12-byte FCB    for all IO_xxx calls; C=1 on error
   "lda #n / cmp v / beq a / bcs b / bcc c" is the generated form of
   a three-way IF; many bcs/bcc pairs therefore branch to the same place.
======================================================================""",
0x0807: "Leave to BASIC through the BASIC main-loop vector (IMAIN at $0302).",
0x080A: """----------------------------------------------------------------------
 BCD_TO_BIN: convert a 6-digit packed BCD number to 16-bit binary.
   in : (PTR1) -> 3 bytes packed BCD, most significant first
   out: PTR2 ($FD lo / $FE hi) = binary value (0..65535)
 Successive subtraction of BCD powers of two (32768 .. 1) from a copy in
 $62-$64, setting one result bit for each subtraction that fits.
 PORT: pure 6502 (uses SED/CLD) - no change needed.
----------------------------------------------------------------------""",
0x08F9: "BCD powers of two: 032768,016384,008192 (3 bytes) then 4096..64 (2 bytes)",
0x0AA6: """----------------------------------------------------------------------
 MUL16: PTR2 = PTR1 * PTR2 (16-bit, by repeated addition of the larger
 operand, looping on the smaller one). Result also in $62/$63.
----------------------------------------------------------------------""",
0x0B35: """----------------------------------------------------------------------
 IOB: working copy of the FCB being processed (filled by IO_SETUP).
 FCB layout (12 bytes) - used by every caller of the IO_xxx layer:
   +0  device type 0=keyboard 3=screen 4=printer 8=disk
   +1  logical file number (KERNAL LFN)
   +2  buffer address (lo/hi)
   +4  byte count (lo/hi) - transfer stops at 0, or at CR for non-disk
   +6  pointer to file name, terminated by a '"' character
   +8  relative-file record number (lo/hi)
   +10 mode: 'L' ($4C) = relative (REL) file, needs DOS_POSITION
   +11 drive number 8..11 (disk files use the LFN as secondary address)
----------------------------------------------------------------------""",
0x0B42: 'DOS error codes >= "20" are treated as errors',
0x0B44: "Error context saved by IO_ERROR: A, failing step (X), READST",
0x0B47: "Text read back from the 1541 command channel (e.g. '62,FILE NOT FOUND')",
0x0B8D: """PRINT_LINE then switch the BASIC ROM out (6510 port bit 0) so that the
compiled program area can extend under $A000-$BFFF.
PORT: drop the bank switch - DOS/65 TPA is flat RAM.""",
0x0B97: '"I/O" - sent when opening a drive command channel (DOS reads it as I = initialize)',
0x0B9A: "One flag per drive 8..11: command channel already open",
0x0B9E: """----------------------------------------------------------------------
 IO_SETUP: copy the FCB at X/Y into IOB, make sure the KERNAL I/O
 system has been initialised once, and that drive 8's command channel
 (LFN 16, SA 15) is open.
 PORT: everything below this point down to DOS_POSITION is the
       Commodore-specific layer. Re-implement IO_OPEN/READ/WRITE/CLOSE/
       GETKEY with the same FCB interface on top of DOS/65 PEM calls and
       the overlays will not need to change.
----------------------------------------------------------------------""",
0x0BBB: """----------------------------------------------------------------------
 IO_OPEN (X/Y = FCB): SETNAM/SETLFS/OPEN.  Disk files use the name at
 FCB+6 (scanned up to the closing '"'); other devices open without a
 name. C=1 on failure (see IO_ERROR).
----------------------------------------------------------------------""",
0x0C12: """----------------------------------------------------------------------
 IO_READ (X/Y = FCB): read into the FCB buffer until the count runs out
 (disk) or a CR is read (keyboard/screen).  REL files are positioned to
 the FCB record number first.  EOF (READST<>0) -> IO_ERROR with X=6.
----------------------------------------------------------------------""",
0x0C6D: """----------------------------------------------------------------------
 IO_WRITE (X/Y = FCB): write the FCB buffer (count bytes, or up to and
 including CR for non-disk devices).  REL files are positioned first.
----------------------------------------------------------------------""",
0x0CB3: """----------------------------------------------------------------------
 IO_ERROR: A = value at failure, X = failing step:
   1 open  2 read  3 chkout  4 write  5 close  6 end of file  7 load/save
 Saves context, reads the drive status text for disk devices, CLRCHN,
 and returns C=1.
----------------------------------------------------------------------""",
0x0CCA: "Read the drive status line (into DOS_STATUS_TXT) through the command channel",
0x0CEA: "First call only: IOINIT, enable KERNAL control messages, forget command channels",
0x0D0F: "IO_CLOSE (X/Y = FCB)",
0x0D1F: """IO_COUNT: A = character just transferred. Returns Z=1 when the transfer
is complete: count exhausted, or CR seen on a non-disk device.""",
0x0D40: """IO_DONE: for disk devices read the drive status; status "00".."19" is
success.  Returns C=0 on success, C=1 on error.""",
0x0D76: "status \"4x\" - unrecoverable: BRK",
0x0D7A: """----------------------------------------------------------------------
 IO_GETKEY (X/Y = FCB): wait for one keystroke (GETIN) and store it at
 the start of the FCB buffer.
----------------------------------------------------------------------""",
0x0D9B: """DOS_POSITION: send "P" + chr(96+LFN) + record lo + record hi + chr(1)
to the command channel (1541 relative-file record positioning).
PORT: becomes a random-access seek (DOS/65 random record).""",
0x0DCB: """OPEN_CMDCH: open the command channel of drive X (LFN = X+8, SA 15)
once, sending DOS_INIT_CMD as the open string.""",
0x0DF3: """----------------------------------------------------------------------
 ENSURE_EDITOR: load COEDIT into the overlay area unless it is already
 there (CUR_OVERLAY = 'E').  RESULT=0 on success.
----------------------------------------------------------------------""",
0x0E1D: """----------------------------------------------------------------------
 ASK_FILENAME: prompt "ENTER FILE NAME IN QUOTES", read a line and copy
 the quoted text to FN_LEN/FN_TEXT.  RESULT=1 if the input is invalid.
----------------------------------------------------------------------""",
0x0E9C: "Set to 0 when the program is changed",
0x0EAF: """Which overlay is in memory: 'E' COEDIT, 'S' COSYN, 'P' COSYNP,
'D' CORD, 0 = none / being loaded""",
0x0EB0: "0 = RUN, 1 = DEBUG",
0x0EB5: """----------------------------------------------------------------------
 The three standard FCBs:  keyboard (dev 0, LFN 2) -> INBUF,
 screen (dev 3, LFN 3) and printer (dev 4, LFN 4) <- OUTBUF.  Line
 length 81.  (Bytes beyond the first five are don't-care.)
----------------------------------------------------------------------""",
0x0ED9: "81-byte input line buffer (keyboard).  Initial contents are leftovers.",
0x0F2A: "80-byte output line buffer (screen/printer)",
0x0F91: "Single-character literal pool, generated by the compiler that built COBOL 64",
0x0FB2: "Messages: fixed text terminated by CR, printed by PRINT_LINE",
0x11D7: """File-name work area.  DOSNAME = FN_PREFIX (2 chars) + FN_TEXT, e.g.
"C1PAYROLL" / "C2PAYROLL" (saved program) or "CSPAYROLL" (source text).""",
0x1206: "Prefixes: C1 = code part, C2 = table part, CS = sequential source text",
0x120E: "Overlay file names (length-prefixed)",
0x1227: """----------------------------------------------------------------------
 Main-menu keyword table for KEY_LOOKUP: {len, text, handler}..., $FF
 "CRIP" is undocumented - it imports source from a CS<name> SEQ file.
----------------------------------------------------------------------""",
0x1258: """----------------------------------------------------------------------
 PARSE_QUOTED: scan INBUF (80 chars), skip leading blanks, then copy
 characters up to the next blank or CR into NAME_TEXT; NAME_LEN = count.
 (ASK_FILENAME then checks for and strips the quotes.)
----------------------------------------------------------------------""",
0x12ED: "Menu 1 = EDIT",
0x1306: "Menu 6 = NEW-PROG/EDIT: ask for a name, mark program as new",
0x1323: """Load COEDIT and enter it at $226C.  COEDIT returns by JMP (EDIT_RETVEC),
which is set to EDIT_RETURN here.""",
0x1342: """ASK_SAVE_FIRST: the program changed since the last save -
"WARNING:NEW SAVE REQUIRED / ENTER RETURN KEY TO SAVE OR ANY OTHER KEY..." """,
0x1380: """----------------------------------------------------------------------
 CMD_SAVE (menu 4): scratch and save two files:
   C1<name> = $6500 .. end of code   (PH_CODE_END if compiled,
                                      else end of source PH_SRC_END)
   C2<name> = table area ... $CFFF
----------------------------------------------------------------------""",
0x1462: "CMD_GET (menu 5): load C1<name> then C2<name> (both absolute LOADs)",
0x14C0: "BUILD_DOSNAME: DOSNAME = FN_PREFIX + FN_TEXT, DOSNAME_LEN = FN_LEN+2",
0x1503: "SCRATCH_FILE: send \"S\"+chr(8)+\":\"+DOSNAME to the drive 8 command channel",
0x155D: "Menu 7 = CRUNCH: handled by COEDIT ($3CA1 swap-disk prompt, then $20DF)",
0x1593: """BUILD_SEQ_FCB: copy a 49-byte FCB template from (PTR1) to SEQ_FCB and
build its file name as  DOSNAME,<type>,<mode>"  (e.g. CSPROG,S,R").
RESULT ($28) supplies the mode when the type is 'S'.""",
0x163A: "DISK_LOAD: LOAD DOSNAME from drive 8 to its stored address (SA 1)",
0x1646: "DISK_SAVE: SAVE (PTR1) .. PTR2-1 as DOSNAME on drive 8",
0x165E: "Show the drive status line",
0x1679: "DISK_SETUP: SETLFS 16,8,1 and SETNAM DOSNAME",
0x169D: """----------------------------------------------------------------------
 LINE_HDR: work copy of the 6-byte header of the current source line
 record  {type, BCD line number (3), link (2)}.  Record types:
   01 comment/free text (body = raw text + CR)   02 tokenised line
   03 end of program   04 list head (at $6514)   07 deleted line
 The tokeniser builds a new line body in LINE_BODY; CORD keeps the header
 of the line it is executing here (LINE_LINK = where to go next).
 (Initial contents are leftovers.)
----------------------------------------------------------------------""",
0x170E: "Set to 1 when the user answers ASK_ABORT with RETURN",
0x171E: """----------------------------------------------------------------------
 IO_RESET: CLALL, then reopen keyboard and screen (and the printer if
 PRINT-ON is active).  Failure here is fatal (BRK).
----------------------------------------------------------------------""",
0x1747: """======================================================================
 MAIN_INIT - program entry
======================================================================""",
0x17A4: """----------------------------------------------------------------------
 MAIN_MENU: reset I/O, show the menu, read a line and dispatch on the
 first word through MENU_TABLE.
----------------------------------------------------------------------""",
0x17E9: """----------------------------------------------------------------------
 KEY_LOOKUP: find the first word of INBUF in a keyword table.
   in : (PTR1) -> table {len, text..., handler.w}... $FF
   out: RESULT=0 and PTR2 ($FD) = handler address   -> caller does
        JMP (PTR2);   RESULT=1 + "**INVALID ENTRY" if not found.
 Used by the main menu, the editor and the debugger.
----------------------------------------------------------------------""",
0x1868: "Menu handlers",
0x18BE: """----------------------------------------------------------------------
 Compiler chain.  RUN_COSYN loads COSYN (pass 1) and enters it at $20D8.
 When a pass finishes it calls COMPILE_NEXT: after COSYNP (pass 2) has
 run, or if the program is already compiled, continue at AFTER_COMPILE
 (set by the caller); otherwise load COSYNP and enter it.
----------------------------------------------------------------------""",
0x191E: """----------------------------------------------------------------------
 LOAD_OVERLAY: (PTR1) -> length-prefixed file name.  Loads it into the
 overlay area; RESULT=0 on success.  The caller sets CUR_OVERLAY.
----------------------------------------------------------------------""",
0x1942: """CMD_IMPORT ("CRIP"): ask for a name, load COEDIT, prompt for a disk
swap, then COEDIT reads source text from the SEQ file CS<name>.""",
0x1963: """----------------------------------------------------------------------
 CMD_RUN (menu 2/3): compile if necessary (COSYN -> COSYNP), offer to
 save, then load CORD (run-time / debugger) and enter it at $20D8.
----------------------------------------------------------------------""",
0x19E3: "49-byte FCB built by BUILD_SEQ_FCB (contents shown are leftovers)",
0x1A14: """RJUST_DIGITS: write 5 '0's at (PTR2) and copy RESULT ($28) characters
from (PTR1) right-justified into them.""",
0x1A5D: """PACK_BCD3: pack 6 ASCII digits at (PTR1) into 3 BCD bytes at (PTR2)""",
0x1AAC: """UNPACK_BCD3: unpack 3 BCD bytes at (PTR1) into 6 ASCII digits at (PTR2)""",
0x1B0B: """----------------------------------------------------------------------
 PRINT_LINE: copy 80 bytes from (PTR1) to OUTBUF and print it on the
 bottom screen line (and on the printer when PRINT-ON is active).
 PRINT_OUTBUF: same, without the copy.
 PORT: replace PLOT with a CR/LF - DOS/65 console is a scrolling terminal.
----------------------------------------------------------------------""",
0x1B49: """INPUT_LINE: read a line from the keyboard into INBUF, echo a blank
line, and copy the input to the printer when PRINT-ON is active.""",
0x1B8D: """----------------------------------------------------------------------
 COBOL reserved words: {len, token, text}..., $FF  (alphabetical).
 The token byte is what COSYN stores in place of the word.
----------------------------------------------------------------------""",
0x1F5A: """Tokeniser work area (used by COEDIT, COSYN, COSYNP, CORD); the initial
contents are leftovers.  TK_ENTRY ($51 bytes, cleared per word, ends with
TK_AREA_A) receives a symbol-table entry while it is being built,
NAME_LEN/NAME_TEXT the word being scanned.  END_REC_TYPE is the constant 03
that the line inserter writes after the last record in memory.""",
0x1FAE: """CHECK_6_DIGITS: RESULT = 0 if the 6 bytes at (PTR1) are all '0'-'9',
else non-zero.  Used to test whether columns 1-6 of INBUF hold a line number.""",
0x1FE6: "Result of PARSE_QUOTED",
0x2041: "1 while PRINT-ON is active",
0x207D: """EDIT_COMPILE: entered from COEDIT - compile the program and, when done,
reload COEDIT and continue it at $228A.""",
0x20AE: """ASK_ABORT: show the drive status and "ENTER RETURN KEY TO ABORT OR ANY
OTHER KEY TO CONTINUE"; RETURN sets USER_ABORT.""",
}

COMMENTS = {
    0x0803: 'entry point (SYS 2051)',
    0x0D76: 'BRK: fatal drive error',
    0x0B90: '6510 port: BASIC ROM off',
    0x0CF5: 'KERNAL IOINIT',
    0x0CFA: 'control messages on',
    0x0DA6: '"P" record-position command',
    0x0B9E: 'PTR to caller FCB',
    0x1510: '"S" (scratch)',
    0x151A: '":"',
    0x1684: 'LFN 16, device 8, SA 1 (LOAD to stored address)',
    0x1649: 'start address is in PTR1 ($FB)',
    0x1761: 'PH_STATE := 0 (no program)',
    0x17E6: 'JMP (PTR2) - handler from KEY_LOOKUP',
    0x18D6: "CUR_OVERLAY = 'S'",
    0x1915: "CUR_OVERLAY = 'P'",
    0x19DA: "CUR_OVERLAY = 'D'",
    0x18DC: 'enter COSYN',
    0x191B: 'enter COSYNP',
    0x19E0: 'enter CORD',
    0x133A: 'enter COEDIT (edit entry)',
    0x158C: 'COEDIT: swap-disk prompt',
    0x158F: 'COEDIT: CRUNCH entry',
    0x195C: 'COEDIT: swap-disk prompt',
    0x195F: 'COEDIT: import entry',
    0x20A7: 'COEDIT: continue after compile',
    0x1B1C: 'cursor to row 24, column 0',
    0x13DA: 'from $6500',
    0x1422: 'to $CFFF (end address +1 = $D000)',
}

# Top of the table area (C2). $CFFF on the C64; a DOS/65 build moves it below
# the OS (PC6502: ca65 -D TABLE_TOP=$B7FF).  Used by the C2 save.
CONFIG = {0xCFFF: 'TABLE_TOP'}
IMMSYM = {0x1422: '<TABLE_TOP', 0x1426: '>TABLE_TOP'}

# Buffer pointers inside the device FCBs (FCB+2): FCB_KBD -> INBUF,
# FCB_SCREEN and FCB_PRINTER -> OUTBUF.  As .word so a port that moves the
# buffers keeps them right.
WORDS = [(0x0EB7, 0x0EB9), (0x0EC3, 0x0EC5), (0x0ECF, 0x0ED1)]
