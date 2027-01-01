;**************************************************************
;*
;*  MMUTEST.COM - POLON 7880 hardware test for what MP/M II uses
;*  and CP/M 2.2 does not: frequent MMU latch writes and interrupts.
;*
;*  Run it under CP/M 2.2 only (it refuses to run under MP/M, where
;*  D000H holds XDOS):       MMUTEST     latch test with RTC interrupts
;*                           MMUTEST N   latch test only (no interrupts)
;*                           MMUTEST T   RTC IRQ FLAG timing, polled
;*
;*  1. Writes a pattern into RAM segments 9..15 (the MP/M user banks)
;*     at 0040H, 4000H, 8000H and BF00H.
;*  2. For about 40 seconds switches between the segments as fast as it
;*     can (latch 89H..8FH, common area kept at segment 8) and checks
;*     after every switch that the right segment is there.
;*  3. Meanwhile (unless N) the M6242B interrupts at 64 Hz through the
;*     8259 (IR3), as under MP/M.  Every 8259 vector and RST 7 (0038H,
;*     what the CPU executes if it reads FFH during an interrupt
;*     acknowledge) has its own counter.
;*
;*  The test code runs at D000H (common memory, below the BDOS), so it
;*  can switch the bank area away under itself.
;*
;**************************************************************

        cpu     8080
        page    0

        include "../../../common/definitions.asm"

BDOS    equ     0005H
CR      equ     0DH
LF      equ     0AH
RUNADR  equ     0D000H          ; where the test runs (common area)
STACK   equ     0DBF0H          ; below the BDOS at DE06H; the CCP is reloaded on exit
PASSES  equ     256
SEGLO   equ     9               ; first and last segment tested
SEGHI   equ     15
LATCH_SYS equ   88H             ; CP/M's mapping: segment 8 everywhere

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
        DB      "MMUTEST takes over the machine: run it under CP/M 2.2, not MP/M$"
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
        ; command tail: "N" = no interrupts
        XRA     A
        STA     NOINT
        LXI     H, 0080H
        MOV     B, M                    ; tail length
TAIL:   MOV     A, B
        ORA     A
        JZ      TAILDONE
        INX     H
        DCR     B
        MOV     A, M
        CPI     'T'
        JZ      TIMING
        CPI     'N'
        JNZ     TAIL
        STA     NOINT
TAILDONE:
        LXI     D, MSG_HELLO
        CALL    PRINT
        DI

        ; patterns and the RST 7 trap in segments 9..15, trap in 8 too
        CALL    TRAP0038                ; segment 8 (latch is 88H)
        MVI     C, SEGLO
FILLSEG:
        MOV     A, C
        ORI     80H
        OUT     PORT_74273
        CALL    TRAP0038
        MVI     B, 0                    ; block 0..3
FILLBLK:
        CALL    BLKADR                  ; HL -> block, E = key
        MVI     D, 0                    ; i
FILLI:  MOV     A, D                    ; pattern: segment in the high
        ANI     0FH                     ; nibble, (i ^ block * 4) & 0FH
        XRA     E                       ; in the low one
        MOV     M, A
        INX     H
        INR     D
        MOV     A, D
        CPI     64
        JNZ     FILLI
        INR     B
        MOV     A, B
        CPI     4
        JNZ     FILLBLK
        INR     C
        MOV     A, C
        CPI     SEGHI + 1
        JNZ     FILLSEG
        MVI     A, LATCH_SYS
        OUT     PORT_74273

        LDA     NOINT
        ORA     A
        JNZ     NOINTS
        ; 8259: vectors at VECTAB, level, interval 4, auto EOI, only IR3
        MVI     A, (VECTAB & 0E0H) | 1FH
        OUT     PIC_8259_LOW
        MVI     A, VECTAB >> 8
        OUT     PIC_8259_HIGH
        MVI     A, 02H
        OUT     PIC_8259_HIGH
        MVI     A, 0F7H
        OUT     PIC_8259_HIGH
        CALL    RTCSTART
NOINTS: CALL    RTCSEC
        STA     SEC0

        LDA     NOINT
        ORA     A
        JNZ     RUN
        EI
RUN:    LXI     H, PASSES
        SHLD    PASSN
PASS:
        ; fast part: 256 rounds of switching to every segment and
        ; checking one byte (block 1, i = 0)
        MVI     B, 0
QROUND: MVI     C, SEGLO
QSEG:   MOV     A, C
        ORI     80H
        OUT     PORT_74273
        LDA     4000H
        MOV     D, A
        MOV     A, C
        RLC
        RLC
        RLC
        RLC
        ORI     04H                     ; key of block 1, i = 0
        CMP     D
        CNZ     QERR
        INR     C
        MOV     A, C
        CPI     SEGHI + 1
        JNZ     QSEG
        DCR     B
        JNZ     QROUND

        ; full check of all blocks in every segment
        MVI     C, SEGLO
VSEG:   MOV     A, C
        ORI     80H
        OUT     PORT_74273
        MVI     B, 0
VBLK:   CALL    BLKADR
        MVI     D, 0
VI:     MOV     A, D
        ANI     0FH
        XRA     E
        CMP     M
        CNZ     VERR
        INX     H
        INR     D
        MOV     A, D
        CPI     64
        JNZ     VI
        INR     B
        MOV     A, B
        CPI     4
        JNZ     VBLK
        INR     C
        MOV     A, C
        CPI     SEGHI + 1
        JNZ     VSEG

        MVI     A, LATCH_SYS
        OUT     PORT_74273
        LDA     PASSN
        ANI     0FH
        JNZ     NODOT
        MVI     E, '.'
        MVI     C, 2
        CALL    BDOS
NODOT:  LHLD    PASSN
        DCX     H
        SHLD    PASSN
        MOV     A, H
        ORA     L
        JNZ     PASS

        ; done: interrupts off, RTC STD.P masked, 8259 masked
        DI
        MVI     A, LATCH_SYS
        OUT     PORT_74273
        CALL    RTCSEC
        STA     SEC1
        LDA     NOINT
        ORA     A
        JNZ     REPORT
        MVI     A, 0FFH
        OUT     PIC_8259_HIGH
        MVI     A, 01H                  ; CE: STD.P masked
        OUT     RTC_CTRLE_REG
        CALL    RTCACK

REPORT: LXI     D, MSG_ERRS
        CALL    PRINT
        LHLD    ERRS
        CALL    PDEC
        MOV     A, H
        ORA     L
        JZ      REP2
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
        LXI     D, MSG_LATCH
        CALL    PRINT
        LDA     E_SEG
        ORI     80H
        CALL    PHEX8
        LDA     E_GOT                   ; whose pattern is it?
        RRC
        RRC
        RRC
        RRC
        ANI     0FH
        STA     E_OWN
        LXI     D, MSG_OWN
        CALL    PRINT
        LDA     E_OWN
        MOV     L, A
        MVI     H, 0
        CALL    PDEC
        LXI     D, MSG_OWN2
        CALL    PRINT
REP2:   LDA     NOINT
        ORA     A
        JNZ     REPEND
        LXI     D, MSG_TICKS
        CALL    PRINT
        LHLD    TICKS
        CALL    PDEC
        LXI     D, MSG_IN
        CALL    PRINT
        LDA     SEC0
        MOV     B, A
        LDA     SEC1
        SUB     B
        JNC     SECOK
        ADI     60
SECOK:  MOV     L, A
        MVI     H, 0
        CALL    PDEC
        LXI     D, MSG_SECS
        CALL    PRINT
        LXI     D, MSG_NOFLAG
        CALL    PRINT
        LHLD    NOFLAG
        CALL    PDEC
        LXI     D, MSG_STUCK
        CALL    PRINT
        LHLD    STUCK
        CALL    PDEC
        LXI     D, MSG_OTHER
        CALL    PRINT
        LHLD    OTHERS
        CALL    PDEC
        LXI     D, MSG_SPUR
        CALL    PRINT
        LHLD    SPURS
        CALL    PDEC
        LXI     D, MSG_RST7
        CALL    PRINT
        LHLD    RST7S
        CALL    PDEC
REPEND: LXI     D, MSG_END
        CALL    PRINT
        JMP     0000H

;--------------------------------------------------------------
; MMUTEST T: interrupts off, poll the RTC IRQ FLAG, clear it as the XIOS
; does and record the time until it is set again, NTIME times
NTIME   equ     128
TTAB    equ     0DA00H                  ; NTIME words
TIMING: DI
        LXI     D, MSG_T
        CALL    PRINT
        MVI     A, 0FFH                 ; 8259: nothing
        OUT     PIC_8259_HIGH
        CALL    RTCSTART
        CALL    WAITF                   ; sync to a first flag
        LXI     H, TTAB
        MVI     B, NTIME
TIM1:   PUSH    H
        CALL    WAITF
        XCHG
        POP     H
        MOV     M, E
        INX     H
        MOV     M, D
        INX     H
        DCR     B
        JNZ     TIM1
        MVI     A, 01H                  ; CE: STD.P masked
        OUT     RTC_CTRLE_REG
        CALL    RTCACK
        LXI     H, TTAB
        MVI     B, NTIME
TIM2:   MOV     A, B
        ANI     07H
        JNZ     TIM3
        PUSH    H
        PUSH    B
        LXI     D, MSG_END
        CALL    PRINT
        POP     B
        POP     H
TIM3:   MOV     E, M
        INX     H
        MOV     D, M
        INX     H
        PUSH    H
        PUSH    B
        XCHG
        CALL    PDEC
        MVI     A, ' '
        CALL    PCHAR
        POP     B
        POP     H
        DCR     B
        JNZ     TIM2
        LXI     D, MSG_END
        CALL    PRINT
        JMP     0000H

; wait for the IRQ FLAG, then clear it: HL = loops (64 cycles each)
WAITF:  LXI     H, 0
WF1:    IN      RTC_CTRLD_REG           ; 10
        ANI     04H                     ;  7
        JNZ     WF2                     ; 10
        INX     H                       ;  5
        MOV     A, H                    ;  5
        CPI     40H                     ;  7  give up after 0.5 s
        JNC     WF2                     ; 10
        JMP     WF1                     ; 10
WF2:    JMP     RTCACK

; RTC running, 1/64 s period, interrupt mode, flag cleared
RTCSTART:
        IN      RTC_CTRLF_REG
        ANI     0BH
        JZ      RTCS1
        IN      RTC_CTRLF_REG
        ANI     04H
        OUT     RTC_CTRLF_REG
RTCS1:  MVI     A, 02H
        OUT     RTC_CTRLE_REG
        JMP     RTCACK

; JMP RST7H at 0038H of the segment now in the bank area
TRAP0038:
        MVI     A, 0C3H
        STA     0038H
        LXI     H, RST7H
        SHLD    0039H
        RET

; B = block 0..3, C = segment: HL -> block, E = pattern key
BLKADR: MOV     A, B
        ADD     A
        MOV     E, A
        MVI     D, 0
        LXI     H, BLKTAB
        DAD     D
        MOV     A, M
        INX     H
        MOV     H, M
        MOV     L, A
        MOV     A, C
        RLC
        RLC
        RLC
        RLC
        MOV     E, A
        MOV     A, B
        RLC
        RLC
        ORA     E
        MOV     E, A
        RET
BLKTAB: DW      0040H, 4000H, 8000H, 0BF00H

; mismatch in the fast part: C = segment, D = byte read
QERR:   PUSH    H
        PUSH    PSW
        LXI     H, 4000H
        SHLD    E_TMPADR
        POP     PSW                     ; A = expected
        MOV     E, A
        JMP     ERRCOM
; mismatch in the full check: HL -> byte, A = expected
VERR:   PUSH    H
        SHLD    E_TMPADR
        PUSH    D
        MOV     E, A                    ; E = expected
        MOV     D, M                    ; D = read
        CALL    ERRREC
        POP     D
        POP     H
        RET
ERRCOM: CALL    ERRREC
        POP     H
        RET
; E = expected, D = read, C = segment, E_TMPADR = address
ERRREC: LHLD    ERRS
        MOV     A, H
        ORA     L
        INX     H
        SHLD    ERRS
        RNZ                             ; keep the first one only
        MOV     A, C
        STA     E_SEG
        MOV     A, E
        STA     E_EXP
        MOV     A, D
        STA     E_GOT
        LHLD    E_TMPADR
        SHLD    E_ADR
        RET

; A = RTC seconds (0..59)
RTCSEC: IN      RTC_10_SEC_REG
        ANI     07H
        MOV     B, A
        ADD     A                       ; x 10
        ADD     A
        ADD     B
        ADD     A
        MOV     B, A
        IN      RTC_1_SEC_REG
        ANI     0FH
        ADD     B
        RET

RTCACK: IN      RTC_CTRLD_REG
        ANI     01H
        OUT     RTC_CTRLD_REG
        RET

;--------------------------------------------------------------
; interrupt handlers (latch may be any test value: all in common)
IR3H:   PUSH    PSW
        PUSH    H
        IN      RTC_CTRLD_REG           ; IRQ FLAG set on entry?
        ANI     04H
        JNZ     IR3F1
        LHLD    NOFLAG
        INX     H
        SHLD    NOFLAG
IR3F1:  CALL    RTCACK
        IN      RTC_CTRLD_REG           ; and cleared by the ack?
        ANI     04H
        JZ      IR3F2
        LHLD    STUCK
        INX     H
        SHLD    STUCK
IR3F2:  LHLD    TICKS
        INX     H
        SHLD    TICKS
        POP     H
        POP     PSW
        EI
        RET
OTHERH: PUSH    H
        LHLD    OTHERS
        INX     H
        SHLD    OTHERS
        POP     H
        EI
        RET
SPURH:  PUSH    H
        LHLD    SPURS
        INX     H
        SHLD    SPURS
        POP     H
        EI
        RET
RST7H:  PUSH    H
        LHLD    RST7S
        INX     H
        SHLD    RST7S
        POP     H
        EI
        RET

;--------------------------------------------------------------
; output (latch must be 88H: BDOS is reached through 0005H)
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

; HL in decimal, no leading zeros
PDEC:   PUSH    H
        MVI     B, 0                    ; digits printed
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
PDIG1:  MOV     A, L                    ; HL -= DE while no borrow
        SUB     E
        MOV     L, A
        MOV     A, H
        SBB     D
        MOV     H, A
        JC      PDIG2
        INR     C
        JMP     PDIG1
PDIG2:  DAD     D                       ; undo the last subtraction
        MOV     A, C
        CPI     '0'
        JNZ     PDIG3
        MOV     A, B
        ORA     A
        RZ                              ; leading zero
        MOV     A, C
PDIG3:  INR     B
        JMP     PCHAR

;--------------------------------------------------------------
MSG_HELLO:
        DB      CR, LF, "POLON 7880 MMU/interrupt test, about 40 s", CR, LF, "$"
MSG_ERRS:
        DB      CR, LF, "Wrong segment seen: $"
MSG_FIRST:
        DB      CR, LF, "  first: segment $"
MSG_AT: DB      " at $"
MSG_EXP:
        DB      "H expected $"
MSG_GOT:
        DB      "H read $"
MSG_LATCH:
        DB      "H (latch written $"
MSG_OWN:
        DB      "H; the byte is segment $"
MSG_OWN2:
        DB      "'s pattern)$"
MSG_TICKS:
        DB      CR, LF, "RTC ticks (IR3): $"
MSG_IN: DB      " in $"
MSG_SECS:
        DB      " s (64 per second expected)$"
MSG_NOFLAG:
        DB      CR, LF, "  of them with the RTC IRQ FLAG not set: $"
MSG_STUCK:
        DB      CR, LF, "  IRQ FLAG still set right after clearing it: $"
MSG_OTHER:
        DB      CR, LF, "Other 8259 vectors (IR0-2, IR4-6): $"
MSG_SPUR:
        DB      CR, LF, "IR7 (spurious): $"
MSG_RST7:
        DB      CR, LF, "RST 7 at 0038H (FFH read on INTA): $"
MSG_T:  DB      CR, LF, "RTC IRQ FLAG intervals, in 31.25 us units (1/64 s = 500):$"
MSG_END:
        DB      CR, LF, "$"

NOINT:  DB      0
SEC0:   DB      0
SEC1:   DB      0
PASSN:  DW      0
ERRS:   DW      0
E_SEG:  DB      0
E_ADR:  DW      0
E_EXP:  DB      0
E_GOT:  DB      0
E_OWN:  DB      0
E_TMPADR: DW    0
TICKS:  DW      0
OTHERS: DW      0
SPURS:  DW      0
RST7S:  DW      0
NOFLAG: DW      0
STUCK:  DW      0

; 8259 vector table: interval 4, 32-byte aligned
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
        JMP     SPURH           ; IR7 (also the spurious vector)
        NOP

        if      $ > TTAB
        error   "test code too large"
        endif
        if      TTAB + 2 * NTIME > STACK - 64
        error   "test code too large"
        endif

        dephase
BLOBEND:

        end
