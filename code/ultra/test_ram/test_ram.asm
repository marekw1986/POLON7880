; RAM and write pulse test for the POLON 7880 ultra. Runs from the EPROM.
;
; The program keeps everything in CPU registers. It has no variables, no
; CALL and no stack, so it goes on and reports errors however bad the RAM
; is. SP is used as a counter (RAM test) or is what is tested (STACK).
; It does not touch the CF card. Interrupts stay off.
;
; Terminal: DUART channel A, 9600 8N1, as in the boot loader. An endless
; loop runs these tests, each ending with a line of results:
;
;  RAM   C000H-FFFFH of RAM segment 8, where the boot loader and CP/M live
;        (the rest is behind the EPROM here). Every byte is written, checked,
;        inverted, checked at once and checked again at the end of the pass.
;  STACK PUSH PSW, a short wait, POP PSW, as OUT_CHAR in the boot loader does,
;        at the stack address the boot loader uses.
;  IOWR  writes and reads back MR2B in the 2681 (channel B is not used).
;        No RAM is involved: only the I/O write pulse, the bus and the 2681.
;
; "errors" is the number of bad checks (hex; one lost write in the RAM test
; can fail two checks; STACK and IOWR stop counting at FF), "bits" the data bits that were ever
; wrong (01 = D0 ... 80 = D7). The first DETAILS errors of each test are
; printed one by one, with a reason:
;
;  LOST WRITE  the old value is still there: the write did not happen
;  BAD READ    a second read gives the right value: the write was good
;  WRONG DATA  something else was stored

        INCLUDE "../common/definitions.asm"

CR          EQU     0DH
DETAILS     EQU     8                   ;errors printed one by one per test
RAM_START   EQU     0C000H              ;the test ends at FFFFH
STACK_TOP   EQU     0FFD9H              ;PUSH PSW puts A at FFD8H, as OUT_CHAR
LOOPS       EQU     4096                ;checks in STACK and IOWR

; ------------------------------------------------------------- output macros

; Waits until the transmitter is empty. Changes A.
TXWAIT  MACRO
WAIT:   IN      SCC2681_SRA
        ANI     TxEMT_MASK
        JZ      WAIT
        ENDM

; Prints a string. Changes A.
PRINT   MACRO   TEXT
PIDX    SET     0
        REPT    STRLEN(TEXT)
        TXWAIT
        MVI     A, CHARFROMSTR(TEXT, PIDX)
        OUT     SCC2681_THRA
PIDX    SET     PIDX+1
        ENDM
        ENDM

PRINTCR MACRO
        TXWAIT
        MVI     A, CR
        OUT     SCC2681_THRA
        ENDM

; Sends the low half of A as a hex digit
NIBBLE  MACRO
        ANI     0FH
        ADI     90H
        DAA
        ACI     40H
        DAA
        OUT     SCC2681_THRA
        ENDM

; Prints a register in hex. Changes A.
PRHEX   MACRO   REG
        TXWAIT
        MOV     A, REG
        RRC
        RRC
        RRC
        RRC
        NIBBLE
        TXWAIT
        MOV     A, REG
        NIBBLE
        ENDM

; End of a test: errors in HL, bits in E
SUMMARY MACRO
        PRINT   " errors "
        PRHEX   H
        PRHEX   L
        PRINT   " bits "
        PRHEX   E
        MOV     A, H
        ORA     L
        JZ      GOOD
        PRINT   " FAIL"
        JMP     DONE
GOOD:   PRINT   " OK"
DONE:   PRINTCR
        ENDM

; ------------------------------------------------------------------ RAM test
; HL = address, SP = errors, D = details left, E = wrong bits
; B = value read, C = value of a second read

; A = test value for address HL
VALUE   MACRO   VAL
        MOV     A, L
        XRA     H
        XRI     VAL
        ENDM

; Checks (HL) for pattern VAL. OLD is the pattern it had before the last write.
CHECK   MACRO   VAL, OLD
        MOV     B, M
        VALUE   VAL
        CMP     B
        JZ      OK
        MOV     C, M                    ;second read, at once
        XRA     B
        ORA     E
        MOV     E, A
        INX     SP
        MOV     A, D
        ORA     A
        JZ      OK
        DCR     D
        PRINT   "  at "
        PRHEX   H
        PRHEX   L
        PRINT   " read "
        PRHEX   B
        PRINT   " again "
        PRHEX   C
        PRINT   " wanted "
        TXWAIT
        VALUE   VAL
        RRC
        RRC
        RRC
        RRC
        NIBBLE
        TXWAIT
        VALUE   VAL
        NIBBLE
        VALUE   VAL
        CMP     C
        JZ      BADRD
        VALUE   OLD
        CMP     B
        JZ      LOST
        PRINT   " WRONG DATA"
        JMP     EOL
BADRD:  PRINT   " BAD READ"
        JMP     EOL
LOST:   PRINT   " LOST WRITE"
EOL:    PRINTCR
OK:
        ENDM

; VAL = pattern, INV = its complement, OLD = pattern left by the test before
RAMTEST MACRO   VAL, INV, OLD
        LXI     SP, 0
        LXI     D, DETAILS*256
        LXI     H, RAM_START
FILL:   VALUE   VAL
        MOV     M, A
        INX     H
        MOV     A, H
        ORA     A
        JNZ     FILL
        LXI     H, RAM_START
INVERT: CHECK   VAL, OLD
        VALUE   INV
        MOV     M, A
        CHECK   INV, VAL
        INX     H
        MOV     A, H
        ORA     A
        JNZ     INVERT
        LXI     H, RAM_START
VERIFY: CHECK   INV, VAL
        INX     H
        MOV     A, H
        ORA     A
        JNZ     VERIFY
        LXI     H, 0
        DAD     SP
        PRINT   "RAM  "
        SUMMARY
        ENDM

; ------------------------------------------------------- STACK and IOWR tests
; BC = loop counter; the test value is B xor C, so it changes every time
; D = details left, E = wrong bits, H = value read
; L = errors, stops at FFH

STKWR   MACRO                           ;write A
        LXI     SP, STACK_TOP
        PUSH    PSW
        REPT    64                      ;about 0.13 ms
        NOP
        ENDM
        ENDM
STKRD   MACRO                           ;read to A
        LXI     SP, STACK_TOP-2
        POP     PSW
        ENDM
IOWR    MACRO
        OUT     SCC2681_MR2B
        ENDM
IORD    MACRO
        IN      SCC2681_MR2B
        ENDM

; PUT and GET are the macros that write A and read it back
WRTEST  MACRO   TITLE, PUT, GET
        LXI     B, 0
        LXI     D, DETAILS*256
        LXI     H, 0
LOOP:   MOV     A, B
        XRA     C
        PUT
        GET
        MOV     H, A
        XRA     B
        XRA     C
        JZ      OK
        ORA     E
        MOV     E, A
        INR     L
        JNZ     COUNTED
        DCR     L
COUNTED: MOV    A, D
        ORA     A
        JZ      OK
        DCR     D
        GET                             ;second read, at once
        XRA     B
        XRA     C
        JZ      BADRD
        DCX     B                       ;the value written before
        MOV     A, B
        XRA     C
        INX     B
        CMP     H
        JZ      LOST
        DETAIL
        PRINT   " WRONG DATA"
        JMP     EOL
BADRD:  DETAIL
        PRINT   " BAD READ"
        JMP     EOL
LOST:   DETAIL
        PRINT   " LOST WRITE"
EOL:    PRINTCR
OK:     INX     B
        MOV     A, B
        CPI     LOOPS/256
        JNZ     LOOP
        MVI     H, 0
        PRINT   TITLE
        SUMMARY
        ENDM

; Prints the value read (H) and the value written (B xor C)
DETAIL  MACRO
        PRINT   "  read "
        PRHEX   H
        PRINT   " wanted "
        TXWAIT
        MOV     A, B
        XRA     C
        RRC
        RRC
        RRC
        RRC
        NIBBLE
        TXWAIT
        MOV     A, B
        XRA     C
        NIBBLE
        ENDM

        ORG     0000H
        DI
        MVI     A, 80H                  ;EPROM at 0000H-BFFFH, RAM above
        OUT     PORT_74273

        ; Twice, in case a write is lost
        REPT    2
        MVI     A, 20H                  ;reset receiver
        OUT     SCC2681_CRA
        MVI     A, 30H                  ;reset transmitter
        OUT     SCC2681_CRA
        MVI     A, 10H                  ;reset MR pointer
        OUT     SCC2681_CRA
        MVI     A, 13H                  ;8 bits, no parity
        OUT     SCC2681_MR1A
        MVI     A, 07H                  ;1 stop bit
        OUT     SCC2681_MR2A
        MVI     A, 80H                  ;baud rate set 2
        OUT     SCC2681_ACR
        MVI     A, 0BBH                 ;9600
        OUT     SCC2681_CSRA
        MVI     A, 05H                  ;enable TX and RX
        OUT     SCC2681_CRA
        ENDM

        PRINTCR
        PRINT   "POLON 7880 RAM test"
        PRINTCR

        ; Fill the RAM with what the first test expects as the old pattern
        ; (three times, in case writes are lost), so that a lost write is
        ; not taken for wrong data in the first pass
        REPT    3
        LXI     H, RAM_START
PRIME:  VALUE   0AAH
        MOV     M, A
        INX     H
        MOV     A, H
        ORA     A
        JNZ     PRIME
        ENDM

MAIN:   MVI     A, 80H                  ;in case the latch has changed
        OUT     PORT_74273
        RAMTEST 000H, 0FFH, 0AAH
        RAMTEST 055H, 0AAH, 0FFH

        WRTEST  "STACK", STKWR, STKRD

        MVI     A, 10H                  ;MR pointer of channel B to MR1B...
        OUT     SCC2681_CRB
        IN      SCC2681_MR1B            ;...and on to MR2B
        WRTEST  "IOWR ", IOWR, IORD
        PRINTCR
        JMP     MAIN

        END
