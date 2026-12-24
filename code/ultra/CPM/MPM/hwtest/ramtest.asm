;**************************************************************
;*
;*  RAMTEST.COM - POLON 7880 RAM test of every byte MP/M II uses
;*  in the bank area: 0000H-BFFFH of RAM segments 8..15 (segment 8
;*  from 0100H, CP/M's page zero is kept).
;*
;*  Run it under CP/M 2.2 only (it refuses to run under MP/M).
;*
;*  Pass 1 writes (L xor H xor 11H * segment) into every byte of
;*  every segment, then reads all segments back; pass 2 does the same
;*  with the complement.  Filling all segments before checking any
;*  shows a segment that shows through in another one (A16-A18).
;*  Takes about 40 s; interrupts stay off.
;*
;**************************************************************

        cpu     8080
        page    0

        include "../../../common/definitions.asm"

BDOS    equ     0005H
CR      equ     0DH
LF      equ     0AH
RUNADR  equ     0D000H          ; where the test runs (common area)
STACK   equ     0DBF0H
SEGLO   equ     8
SEGHI   equ     15
LATCH_SYS equ   88H

        org     0100H

        LXI     SP, 0100H
        MVI     C, 12           ; version: H = 0 CP/M, H = 1 MP/M
        CALL    BDOS
        MOV     A, H
        ORA     A
        JZ      ISCPM
        LXI     D, MSG_MPM
        MVI     C, 9
        CALL    BDOS
        JMP     0000H
MSG_MPM:
        DB      "RAMTEST takes over the machine: run it under CP/M 2.2, not MP/M$"
ISCPM:  LXI     H, BLOB         ; move the test to RUNADR
        LXI     D, RUNADR
        LXI     B, BLOBEND - BLOB
MOVE:   MOV     A, M
        STAX    D
        INX     H
        INX     D
        DCX     B
        MOV     A, B
        ORA     C
        JNZ     MOVE
        JMP     MAIN

BLOB:
        phase   RUNADR

MAIN:   LXI     SP, STACK
        LXI     D, MSG_HELLO
        CALL    PRINT
        DI
        XRA     A
        STA     PMASK
        CALL    PASS
        MVI     A, 0FFH
        STA     PMASK
        CALL    PASS
        MVI     A, LATCH_SYS
        OUT     PORT_74273

        LXI     D, MSG_ERRS
        CALL    PRINT
        LHLD    ERRS
        CALL    PDEC
        LDA     ERRS+2
        ORA     A
        JZ      REP1
        LXI     D, MSG_MANY
        CALL    PRINT
REP1:   LHLD    ERRS
        MOV     A, H
        ORA     L
        JZ      REPEND
        LXI     D, MSG_FIRST
        CALL    PRINT
        LDA     E_SEG
        MOV     L, A
        MVI     H, 0
        CALL    PDEC
        LXI     D, MSG_AT
        CALL    PRINT
        LHLD    E_ADR
        CALL    PHEX16
        LXI     D, MSG_EXP
        CALL    PRINT
        LDA     E_EXP
        CALL    PHEX8
        LXI     D, MSG_GOT
        CALL    PRINT
        LDA     E_GOT
        CALL    PHEX8
        LXI     D, MSG_BITS
        CALL    PRINT
        LDA     BITS
        CALL    PHEX8
        LXI     D, MSG_SEGS
        CALL    PRINT
        LDA     SEGS
        CALL    PHEX8
        LXI     D, MSG_SEGS2
        CALL    PRINT
REPEND: LXI     D, MSG_END
        CALL    PRINT
        JMP     0000H

; one pass: fill segments 8..15, then check them
PASS:   MVI     C, SEGLO
PFILL:  CALL    SEGSET                  ; HL = start, E = key
PF1:    MOV     A, L
        XRA     H
        XRA     E
        MOV     M, A
        INX     H
        MOV     A, H
        CPI     0C0H
        JNZ     PF1
        INR     C
        MOV     A, C
        CPI     SEGHI + 1
        JNZ     PFILL
        MVI     C, SEGLO
PCHK:   CALL    SEGSET
PC1:    MOV     A, L
        XRA     H
        XRA     E
        CMP     M
        CNZ     ERR
        INX     H
        MOV     A, H
        CPI     0C0H
        JNZ     PC1
        INR     C
        MOV     A, C
        CPI     SEGHI + 1
        JNZ     PCHK
        MVI     A, LATCH_SYS
        OUT     PORT_74273
        MVI     E, '.'
        MVI     C, 2
        JMP     BDOS

; C = segment: map it at 0000-BFFF, HL = first address, E = key
SEGSET: MOV     A, C
        ORI     80H
        OUT     PORT_74273
        MOV     A, C
        RLC
        RLC
        RLC
        RLC
        ORA     C
        MOV     E, A
        LDA     PMASK
        XRA     E
        MOV     E, A
        LXI     H, 0000H
        MOV     A, C
        CPI     LATCH_SYS & 0FH
        RNZ
        INR     H                       ; segment 8: from 0100H
        RET

; mismatch: A = expected, M = read, C = segment
ERR:    PUSH    D
        PUSH    H
        MOV     D, A
        MOV     A, M
        XRA     D                       ; bits that differ
        MOV     E, A
        LDA     BITS
        ORA     E
        STA     BITS
        PUSH    B                       ; segments with errors
        MOV     B, C
        MVI     A, 1
ERRS1:  MOV     E, A
        MOV     A, B
        SUI     SEGLO
        MOV     B, A
        MOV     A, E
        JZ      ERRS3
ERRS2:  RLC
        DCR     B
        JNZ     ERRS2
ERRS3:  MOV     E, A
        LDA     SEGS
        ORA     E
        STA     SEGS
        POP     B
        LHLD    ERRS
        MOV     A, H
        ORA     L                       ; Z: the first error
        INX     H
        SHLD    ERRS
        JZ      ERRFST
        MOV     A, H                    ; count wrapped?
        ORA     L
        JNZ     ERRNF
        MVI     A, 1
        STA     ERRS+2
        JMP     ERRNF
ERRFST: POP     H
        PUSH    H
        SHLD    E_ADR
        MOV     A, C
        STA     E_SEG
        MOV     A, D
        STA     E_EXP
        MOV     A, M
        STA     E_GOT
ERRNF:  POP     H
        POP     D
        RET

;--------------------------------------------------------------
; output (latch must be 88H)
PRINT:  MVI     C, 9
        JMP     BDOS

PCHAR:  PUSH    H
        PUSH    D
        PUSH    B
        MOV     E, A
        MVI     C, 2
        CALL    BDOS
        POP     B
        POP     D
        POP     H
        RET

PHEX16: MOV     A, H
        CALL    PHEX8
        MOV     A, L
PHEX8:  PUSH    PSW
        RRC
        RRC
        RRC
        RRC
        CALL    PHEX4
        POP     PSW
PHEX4:  ANI     0FH
        ADI     90H
        DAA
        ACI     40H
        DAA
        JMP     PCHAR

PDEC:   PUSH    H
        MVI     B, 0
        LXI     D, 10000
        CALL    PDIG
        LXI     D, 1000
        CALL    PDIG
        LXI     D, 100
        CALL    PDIG
        LXI     D, 10
        CALL    PDIG
        MOV     A, L
        ADI     '0'
        CALL    PCHAR
        POP     H
        RET
PDIG:   MVI     C, '0'
PDIG1:  MOV     A, L
        SUB     E
        MOV     L, A
        MOV     A, H
        SBB     D
        MOV     H, A
        JC      PDIG2
        INR     C
        JMP     PDIG1
PDIG2:  DAD     D
        MOV     A, C
        CPI     '0'
        JNZ     PDIG3
        MOV     A, B
        ORA     A
        RZ
        MOV     A, C
PDIG3:  INR     B
        JMP     PCHAR

;--------------------------------------------------------------
MSG_HELLO:
        DB      CR, LF, "POLON 7880 RAM test, segments 8-15, 0000-BFFF, 2 passes, about 40 s", CR, LF, "$"
MSG_ERRS:
        DB      CR, LF, "Bad bytes: $"
MSG_MANY:
        DB      " (more than 65535)$"
MSG_FIRST:
        DB      CR, LF, "  first: segment $"
MSG_AT: DB      " at $"
MSG_EXP:
        DB      "H expected $"
MSG_GOT:
        DB      "H read $"
MSG_BITS:
        DB      "H", CR, LF, "  data bits ever wrong: $"
MSG_SEGS:
        DB      "H, segments with errors (bit 0 = segment 8): $"
MSG_SEGS2:
        DB      "H$"
MSG_END:
        DB      CR, LF, "$"

PMASK:  DB      0
ERRS:   DW      0
        DB      0               ; overflow
E_SEG:  DB      0
E_ADR:  DW      0
E_EXP:  DB      0
E_GOT:  DB      0
BITS:   DB      0
SEGS:   DB      0

        if      $ > STACK - 64
        error   "test code too large"
        endif

        dephase
BLOBEND:

        end
