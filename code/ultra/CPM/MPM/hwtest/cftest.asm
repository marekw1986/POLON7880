;**************************************************************
;*
;*  CFTEST.COM - POLON 7880 CF card read test (read only)
;*
;*  Run it under CP/M 2.2 only.  Reads LBA 0..NSEC-1 into a reference
;*  copy (CP/M style: status polled before every byte, interrupts
;*  off), then reads them again ROUNDS times in each of three ways
;*  and compares every byte with the reference:
;*
;*    1. burst (MP/M XIOS style: one DRQ check, then 512 IN's),
;*       RTC interrupts at 64 Hz through the 8259 (IR3)
;*    2. burst, interrupts off
;*    3. polled before every byte (CP/M BIOS style), interrupts on
;*
;*  For each it prints the bad sectors and bytes, and the first bad
;*  byte (LBA, offset, expected, read).
;*
;**************************************************************

        cpu     8080
        page    0

        include "../../../common/definitions.asm"

BDOS    equ     0005H
CR      equ     0DH
LF      equ     0AH
NSEC    equ     32
ROUNDS  equ     48
REF     equ     2000H           ; NSEC * 512 bytes of reference data
BUF     equ     REF + NSEC * 512

        org     0100H

        LXI     SP, STACK
        MVI     C, 12           ; refuse to run under MP/M
        CALL    BDOS
        MOV     A, H
        ORA     A
        JZ      ISCPM
        LXI     D, MSG_MPM
        CALL    PRINT
        JMP     0000H
ISCPM:  LXI     D, MSG_HELLO
        CALL    PRINT
        DI
        ; 8259: vectors at VECTAB, level, interval 4, auto EOI, only IR3
        MVI     A, (VECTAB & 0E0H) | 1FH
        OUT     PIC_8259_LOW
        MVI     A, VECTAB >> 8
        OUT     PIC_8259_HIGH
        MVI     A, 02H
        OUT     PIC_8259_HIGH
        MVI     A, 0F7H
        OUT     PIC_8259_HIGH
        ; RTC: running, 1/64 s period, interrupt mode
        IN      RTC_CTRLF_REG
        ANI     0BH
        JZ      RTCRUN
        IN      RTC_CTRLF_REG
        ANI     04H
        OUT     RTC_CTRLF_REG
RTCRUN: MVI     A, 02H
        OUT     RTC_CTRLE_REG
        CALL    RTCACK

        ; reference copy, polled, interrupts off
        LXI     H, 0
        SHLD    LBA
        LXI     D, REF
REF1:   PUSH    D
        CALL    SETLBA
        POP     D
        CALL    RDPOLL
        ORA     A
        JNZ     REFERR
        LHLD    LBA
        INX     H
        SHLD    LBA
        MOV     A, L
        CPI     NSEC
        JNZ     REF1
        ; and a second polled pass to check the reference itself
        LXI     D, MSG_M0
        MVI     A, 0
        CALL    RUN

        LXI     D, MSG_M1
        MVI     A, 1
        CALL    RUN
        LXI     D, MSG_M2
        MVI     A, 2
        CALL    RUN
        LXI     D, MSG_M3
        MVI     A, 3
        CALL    RUN

        DI
        MVI     A, 0FFH
        OUT     PIC_8259_HIGH
        MVI     A, 01H                  ; CE: STD.P masked
        OUT     RTC_CTRLE_REG
        CALL    RTCACK
        LXI     D, MSG_TICKS
        CALL    PRINT
        LHLD    TICKS
        CALL    PDEC
        LXI     D, MSG_END
        CALL    PRINT
        JMP     0000H

REFERR: LXI     D, MSG_REFERR
        CALL    PRINT
        JMP     0000H

; A = mode (0: polled DI, 1: burst EI, 2: burst DI, 3: polled EI),
; DE = title.  ROUNDS x NSEC sectors, compared with REF.
RUN:    STA     MODE
        PUSH    D
        DI
        CALL    PRINT
        POP     D
        LXI     H, 0
        SHLD    BADSEC
        SHLD    BADBYT
        SHLD    CMDERR
        XRA     A
        STA     FIRST
        MVI     A, ROUNDS
        STA     ROUND
        LDA     MODE
        ANI     01H
        JZ      RUN1
        EI
RUN1:   LXI     H, 0
        SHLD    LBA
RUN2:   CALL    SETLBA
        LXI     D, BUF
        LDA     MODE
        CPI     1
        JZ      RUNB
        CPI     2
        JZ      RUNB
        CALL    RDPOLL
        JMP     RUNC
RUNB:   CALL    RDBURST
RUNC:   ORA     A
        JZ      RUNCMP
        LHLD    CMDERR
        INX     H
        SHLD    CMDERR
        JMP     RUNNXT
RUNCMP: CALL    COMPARE
RUNNXT: LHLD    LBA
        INX     H
        SHLD    LBA
        MOV     A, L
        CPI     NSEC
        JNZ     RUN2
        LDA     ROUND
        DCR     A
        STA     ROUND
        JNZ     RUN1
        DI
        ; report
        LXI     D, MSG_BADS
        CALL    PRINT
        LHLD    BADSEC
        CALL    PDEC
        LXI     D, MSG_BADB
        CALL    PRINT
        LHLD    BADBYT
        CALL    PDEC
        LXI     D, MSG_CMDE
        CALL    PRINT
        LHLD    CMDERR
        CALL    PDEC
        LDA     FIRST
        ORA     A
        RZ
        LXI     D, MSG_FIRST
        CALL    PRINT
        LDA     F_LBA
        MOV     L, A
        MVI     H, 0
        CALL    PDEC
        LXI     D, MSG_OFF
        CALL    PRINT
        LHLD    F_OFF
        CALL    PHEX16
        LXI     D, MSG_EXP
        CALL    PRINT
        LDA     F_EXP
        CALL    PHEX8
        LXI     D, MSG_GOT
        CALL    PRINT
        LDA     F_GOT
        CALL    PHEX8
        LXI     D, MSG_H
        JMP     PRINT

; compare BUF with REF + LBA * 512
COMPARE:
        LHLD    LBA
        DAD     H                       ; * 2 -> high byte = LBA * 2
        MOV     D, L
        MVI     E, 0
        LXI     H, REF
        DAD     D                       ; HL -> reference sector
        LXI     D, BUF
        LXI     B, 512
        XRA     A
        STA     SECBAD
CMP1:   LDAX    D
        CMP     M
        CNZ     MISMATCH
        INX     H
        INX     D
        DCX     B
        MOV     A, B
        ORA     C
        JNZ     CMP1
        LDA     SECBAD
        ORA     A
        RZ
        LHLD    BADSEC
        INX     H
        SHLD    BADSEC
        RET

; DE -> bad byte in BUF, HL -> reference byte
MISMATCH:
        PUSH    H
        MVI     A, 1
        STA     SECBAD
        LHLD    BADBYT
        INX     H
        SHLD    BADBYT
        POP     H
        LDA     FIRST
        ORA     A
        RNZ
        MVI     A, 1
        STA     FIRST
        LDA     LBA
        STA     F_LBA
        MOV     A, M
        STA     F_EXP
        LDAX    D
        STA     F_GOT
        PUSH    H
        LXI     H, -BUF
        DAD     D
        SHLD    F_OFF
        POP     H
        RET

; program the LBA registers with LBA (16 bit) and one sector
SETLBA: CALL    CFWAIT
        LDA     LBA
        OUT     CFREG3
        LDA     LBA+1
        OUT     CFREG4
        XRA     A
        OUT     CFREG5
        MVI     A, 0E0H
        OUT     CFREG6
        MVI     A, 01H
        OUT     CFREG2
        RET

CFWAIT: IN      CFREG7
        ANI     80H
        JNZ     CFWAIT
        RET

; read one sector to DE, as the CP/M BIOS does. A = 0 ok
RDPOLL: CALL    CFWAIT
        MVI     A, 20H
        OUT     CFREG7
RDP1:   CALL    CFWAIT
        IN      CFREG7
        ANI     08H
        JZ      RDP2
        IN      CFREG0
        STAX    D
        INX     D
        JMP     RDP1
RDP2:   IN      CFREG7
        ANI     01H
        RET

; read one sector to DE, as the MP/M XIOS does. A = 0 ok
RDBURST:
        CALL    CFWAIT
        MVI     A, 20H
        OUT     CFREG7
        XTHL
        XTHL
        CALL    CFWAIT
        IN      CFREG7
        ANI     09H
        CPI     08H
        JNZ     RDBERR
        XCHG
        LXI     B, 0
RDB1:   IN      CFREG0
        MOV     M, A
        INX     H
        DCR     B
        JNZ     RDB1
        DCR     C
        MOV     A, C
        CPI     0FEH
        JNZ     RDB1
        XCHG
        XTHL
        XTHL
        CALL    CFWAIT
        IN      CFREG7
        ANI     01H
        RET
RDBERR: MVI     A, 1
        RET

RTCACK: IN      RTC_CTRLD_REG
        ANI     01H
        OUT     RTC_CTRLD_REG
        RET

IR3H:   PUSH    PSW
        PUSH    H
        CALL    RTCACK
        LHLD    TICKS
        INX     H
        SHLD    TICKS
        POP     H
        POP     PSW
        EI
        RET
OTHERH: EI
        RET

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
MSG_MPM:
        DB      "CFTEST takes over the machine: run it under CP/M 2.2, not MP/M$"
MSG_HELLO:
        DB      CR, LF, "POLON 7880 CF read test, LBA 0-31, 48 rounds per mode$"
MSG_REFERR:
        DB      CR, LF, "CF error while reading the reference copy", CR, LF, "$"
MSG_M0: DB      CR, LF, "0 polled, interrupts off (reference check):$"
MSG_M1: DB      CR, LF, "1 burst,  interrupts on:  $"
MSG_M2: DB      CR, LF, "2 burst,  interrupts off: $"
MSG_M3: DB      CR, LF, "3 polled, interrupts on:  $"
MSG_BADS:
        DB      " bad sectors $"
MSG_BADB:
        DB      ", bad bytes $"
MSG_CMDE:
        DB      ", CF errors $"
MSG_FIRST:
        DB      CR, LF, "    first: LBA $"
MSG_OFF:
        DB      " offset $"
MSG_EXP:
        DB      "H expected $"
MSG_GOT:
        DB      "H read $"
MSG_H:  DB      "H$"
MSG_TICKS:
        DB      CR, LF, "RTC ticks: $"
MSG_END:
        DB      CR, LF, "$"

MODE:   DB      0
ROUND:  DB      0
LBA:    DW      0
BADSEC: DW      0
BADBYT: DW      0
CMDERR: DW      0
SECBAD: DB      0
FIRST:  DB      0
F_LBA:  DB      0
F_OFF:  DW      0
F_EXP:  DB      0
F_GOT:  DB      0
TICKS:  DW      0

        align   32
VECTAB: JMP     OTHERH          ; IR0
        NOP
        JMP     OTHERH          ; IR1
        NOP
        JMP     OTHERH          ; IR2
        NOP
        JMP     IR3H            ; IR3: RTC
        NOP
        JMP     OTHERH          ; IR4
        NOP
        JMP     OTHERH          ; IR5
        NOP
        JMP     OTHERH          ; IR6
        NOP
        JMP     OTHERH          ; IR7
        NOP

        ds      128
STACK:

        if      $ > REF
        error   "test code too large"
        endif

        end
