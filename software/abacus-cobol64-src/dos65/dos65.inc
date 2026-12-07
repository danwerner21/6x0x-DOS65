; ----------------------------------------------------------------------
; dos65.inc - DOS/65 (PC6502) equates shared by cobr.s and cobc.s
; ----------------------------------------------------------------------

; DOS/65 page one
PEM             = $0103                 ; X = function, A/Y = value/address
DFLFCB          = $0107                 ; first command-line name, parsed by CCM
DFLBUF          = $0128                 ; default buffer (128 bytes)

; PEM functions
P_CONOUT        = 2
P_LIST          = 5
P_GETKEY        = 6                     ; console input without echo
P_READLN        = 10                    ; buffered line input
P_OPEN          = 15
P_CLOSE         = 16
P_DELETE        = 19
P_READ          = 20                    ; read next record: A=0 ok, else end of file
P_WRITE         = 21
P_MAKE          = 22
P_SETDMA        = 26

; zero page: the same cells as on the C64
RESULT          = $28
TMP29           = $29
TMP2A           = $2A
W62             = $62
W63             = $63
W64             = $64
PTR1            = $FB
PTR1H           = $FC
PTR2            = $FD
PTR2H           = $FE
; zero page used only here (free in COBOL 64 and DOS/65)
SLOTP           = $6A                   ; current file slot
SLOTPH          = $6B

CR              = $0D
LF              = $0A
EOFCH           = $1A                   ; pads the last record of a file
