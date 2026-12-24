;**************************************************************
;*
;*  PORTTEST.COM - do reads from I/O ports go wrong when an
;*  interrupt comes?  An ordinary program: under MP/M II the 64 Hz
;*  tick interrupts it all the time; under CP/M 2.2 (no interrupts)
;*  it is the control.  It programs nothing.
;*
;*      PORTTEST     about 1 minute per source
;*      PORTTEST n   n minutes per source (1..9)
;*
;*  Sources, each read over and over and compared with its first
;*  value (unrolled: 8 IN's per loop, each followed by CMP/CNZ):
;*      40H  SCN2681 MR2A (channel A mode register 2)
;*      59H  8259 mask register (OCW1)
;*      37H  CF card status
;*      RAM  a constant byte (control)
;*
;*  It also shows one read of most of 40H..4FH: on this board the
;*  2681 is selected for 40H..47H only (IC4.B decodes A3).
;*
;**************************************************************

        cpu     8080
        page    0

BDOS    equ     0005H
CR      equ     0DH
LF      equ     0AH

        org     0100H

        LXI     SP, STACK
        MVI     A, 1                    ; minutes from the command tail
        STA     MINS
        LDA     0080H
        ORA     A
        JZ      NOARG
        LDA     0082H
        SUI     '1'
        CPI     9
        JNC     NOARG
        INR     A
        STA     MINS
NOARG:  MVI     C, 12
        CALL    BDOS
        MOV     A, H
        LXI     D, MSG_CPM
        ORA     A
        JZ      SHOWOS
        LXI     D, MSG_MPM
SHOWOS: CALL    PRINT

        ; one read of the 40H..4FH ports that are safe to read (not
        ; 42H/4AH, reserved, nor 43H/4BH, which would take a character)
        LXI     D, MSG_RAW
        CALL    PRINT
        LXI     H, RAWTAB
RAW1:   MOV     A, M
        ORA     A
        JZ      RAW2
        STA     RAWIN + 1
        CALL    PHEX8
        MVI     A, '='
        CALL    PCHAR
RAWIN:  IN      0
        CALL    PHEX8
        MVI     A, ' '
        CALL    PCHAR
        INX     H
        JMP     RAW1
RAWTAB: DB      40H, 41H, 44H, 45H, 46H, 47H, 48H, 49H, 4CH, 4DH, 4EH, 4FH, 0
RAW2:

        MVI     A, 40H
        LXI     D, MSG_P40
        CALL    PORTRUN
        MVI     A, 59H
        LXI     D, MSG_P59
        CALL    PORTRUN
        MVI     A, 37H
        LXI     D, MSG_P37
        CALL    PORTRUN
        LXI     D, MSG_RAM
        CALL    RAMRUN
        LXI     D, MSG_END
        CALL    PRINT
        JMP     0000H

; A = port, DE = title
PORTRUN:
        PUSH    PSW
        CALL    PRINT
        POP     PSW
        LXI     H, PLOOP                ; patch the 8 IN's
        MVI     C, 8
PR1:    INX     H
        MOV     M, A
        INX     H
        INX     H                       ; CMP B
        INX     H                       ; CNZ a16
        INX     H
        INX     H
        DCR     C
        JNZ     PR1
        STA     PREF + 1
        CALL    PREF                    ; reference value: the second read
        CALL    PREF                    ; (the first may differ, e.g. MR1A)
        STA     REFV
        MOV     B, A
        CALL    CLEAR
PRUN:   LXI     D, 0                    ; 65536 loops, about 7 s
PLOOP:
        rept    8
        IN      0
        CMP     B
        CNZ     ERR
        endm
        DCX     D
        MOV     A, D
        ORA     E
        JNZ     PLOOP
        CALL    NEXTRUN
        JNZ     PRUN
        JMP     REPORT

PREF:   IN      0                       ; port patched by PORTRUN
        RET

; DE = title
RAMRUN: CALL    PRINT
        LXI     H, RAMV
        MOV     A, M
        STA     REFV
        MOV     B, A
        CALL    CLEAR
RRUN:   LXI     D, 0
RLOOP:
        rept    8
        MOV     A, M
        CMP     B
        CNZ     ERR
        endm
        DCX     D
        MOV     A, D
        ORA     E
        JNZ     RLOOP
        CALL    NEXTRUN
        JNZ     RRUN
        JMP     REPORT

; counters for a run of MINS minutes (about 8 x 7 s per minute)
CLEAR:  LXI     H, 0
        SHLD    ERRS
        XRA     A
        STA     FIRST
        LDA     MINS
        ADD     A
        ADD     A
        ADD     A
        STA     RUNS
        LXI     H, RAMV
        RET
; Z when the run is over
NEXTRUN:
        LDA     RUNS
        DCR     A
        STA     RUNS
        RET

; A = value read (B = expected)
ERR:    PUSH    H
        LHLD    ERRS
        INX     H
        SHLD    ERRS
        POP     H
        PUSH    PSW
        LDA     FIRST
        ORA     A
        JNZ     ERR1
        POP     PSW
        STA     FIRSTV
        PUSH    PSW
        MVI     A, 1
        STA     FIRST
ERR1:   POP     PSW
        RET

REPORT: LXI     D, MSG_REF
        CALL    PRINT
        LDA     REFV
        CALL    PHEX8
        LXI     D, MSG_ERRS
        CALL    PRINT
        LHLD    ERRS
        CALL    PDEC
        LDA     FIRST
        ORA     A
        RZ
        LXI     D, MSG_FIRST
        CALL    PRINT
        LDA     FIRSTV
        CALL    PHEX8
        LXI     D, MSG_H
        JMP     PRINT

;--------------------------------------------------------------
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
MSG_CPM:
        DB      CR, LF, "PORTTEST under CP/M (no interrupts: control)$"
MSG_MPM:
        DB      CR, LF, "PORTTEST under MP/M (64 Hz tick interrupts)$"
MSG_RAW:
        DB      CR, LF, "IN 40H..4FH: $"
MSG_P40:
        DB      CR, LF, "40H 2681 MR2A:  $"
MSG_P59:
        DB      CR, LF, "59H 8259 mask:  $"
MSG_P37:
        DB      CR, LF, "37H CF status:  $"
MSG_RAM:
        DB      CR, LF, "RAM (control):  $"
MSG_REF:
        DB      "value $"
MSG_ERRS:
        DB      "H, wrong reads $"
MSG_FIRST:
        DB      ", first wrong value $"
MSG_H:  DB      "H$"
MSG_END:
        DB      CR, LF, "$"

MINS:   DB      1
RUNS:   DB      0
REFV:   DB      0
ERRS:   DW      0
FIRST:  DB      0
FIRSTV: DB      0
RAMV:   DB      0A5H

        ds      64
STACK:
        end
