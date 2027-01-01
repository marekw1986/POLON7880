;**************************************************************
;*
;*  MP/M II EPROM loader for the POLON 7880 (8080)
;*
;*  The boot loader copies this from the EPROM (ROM_MPMBOOT) to
;*  common RAM (MPMBOOT_ADDR) and jumps to it, with interrupts off
;*  and the console set up.  It does the work of MPMLDR.COM without
;*  a disk: EPROM segment 1 holds MP/M as it is in memory when it
;*  starts (see ../../common/definitions.asm and ../mkrom.py).
;*
;*  0000H-BFFFH shows either the EPROM or the RAM, so
;*    1. this code, in common RAM, copies the image page by page
;*       through BUF to the same addresses in RAM segment 8;
;*    2. STAGE2, in RAM below the system, moves 0000H-3FFFH to its
;*       place at C000H-FFFFH (over stage 1), checks the sum of
;*       the whole system and starts XDOS, as MPMLDR does.
;*
;**************************************************************

        cpu     8080
        page    0

        include "../../common/definitions.asm"

CR      equ     0DH
LF      equ     0AH

SYSDAT          equ     0FF00H          ; MP/M system data page
SD_XDOS         equ     SYSDAT + 11     ; page of XDOS, where MP/M starts
MEMSEG0         equ     SYSDAT + 16     ; first page of the system

BUF             equ     MPMBOOT_ADDR + ROM_MPMBOOT_SIZE

        org     MPMBOOT_ADDR

        JMP     STAGE1

STAGE1: MVI     A, MMU_ROM1
        OUT     PORT_74273
        LXI     H, ROM_MPM_HDR          ; 'MPM'?
        MOV     A, M
        CPI     'M'
        JNZ     NOIMAGE
        INX     H
        MOV     A, M
        CPI     'P'
        JNZ     NOIMAGE
        INX     H
        MOV     A, M
        CPI     'M'
        JNZ     NOIMAGE
        INX     H
        MOV     D, M                    ; first page of the system
        INX     H
        MOV     C, M                    ; checksum
        INX     H
        MOV     B, M
        PUSH    B
        MVI     E, 0C0H                 ; banked part: up to BFFFH
        CALL    COPYPAGES
        MVI     D, 00H                  ; common part, to 0000H-3FFFH for now
        MVI     E, 40H
        CALL    COPYPAGES
        MVI     A, MMU_RAM
        OUT     PORT_74273
        LXI     H, STAGE2_IMG
        LXI     D, STAGE2
        LXI     B, STAGE2_END - STAGE2
ST2CPY: MOV     A, M
        STAX    D
        INX     H
        INX     D
        DCX     B
        MOV     A, B
        ORA     C
        JNZ     ST2CPY
        POP     B                       ; BC = checksum
        JMP     STAGE2

NOIMAGE:
        LXI     H, MSG_NOIMAGE
NOIMG1: MOV     A, M
        ORA     A
NOIMG2: JZ      NOIMG2
        MOV     C, A
NOIMG3: IN      SCC2681_SRA
        ANI     TxEMT_MASK
        JZ      NOIMG3
        MOV     A, C
        OUT     SCC2681_THRA
        INX     H
        JMP     NOIMG1

MSG_NOIMAGE:
        DB      "ERROR: no MP/M in EPROM", CR, LF, 0

; Copy pages D..E-1 from EPROM segment 1 to RAM segment 8
COPYPAGES:
        PUSH    D
        MVI     A, MMU_ROM1
        OUT     PORT_74273
        MOV     H, D
        MVI     L, 0
        LXI     D, BUF
        CALL    COPY256
        POP     D
        PUSH    D
        MVI     A, MMU_RAM
        OUT     PORT_74273
        MVI     E, 0
        LXI     H, BUF
        CALL    COPY256
        POP     D
        INR     D
        MOV     A, D
        CMP     E
        JNZ     COPYPAGES
        RET

; Copy 256 bytes HL -> DE
COPY256:
        MVI     B, 64
CP256L: rept    4
        MOV     A, M
        STAX    D
        INX     H
        INX     D
        endm
        DCR     B
        JNZ     CP256L
        RET

;--------------------------------------------------------------
; Runs in RAM at ROM_MPM_HDR, below the system.  BC = checksum
;--------------------------------------------------------------
STAGE2_IMG:
        phase   ROM_MPM_HDR
STAGE2: LXI     SP, ROM_MPM_LOW         ; the system starts here at the earliest
        LXI     H, 0000H
        LXI     D, 0C000H
MOVE:   rept    4
        MOV     A, M
        STAX    D
        INX     H
        INX     D
        endm
        MOV     A, D
        ORA     E
        JNZ     MOVE                    ; until DE wraps to 0000H

        ; 16-bit sum of all bytes from the first page of the system to FFFFH
        LDA     MEMSEG0
        MOV     H, A
        MVI     L, 0
        LXI     D, 0
SUM:    MOV     A, M
        ADD     E
        MOV     E, A
        JNC     SUM1
        INR     D
SUM1:   INR     L
        JNZ     SUM
        INR     H
        JNZ     SUM
        MOV     A, E
        CMP     C
        JNZ     BADSUM
        MOV     A, D
        CMP     B
        JNZ     BADSUM
        LDA     SD_XDOS
        MOV     H, A
        MVI     L, 0
        PCHL

BADSUM: LXI     H, MSG_BADSUM
BADSU1: MOV     A, M
        ORA     A
BADSU2: JZ      BADSU2
        MOV     C, A
BADSU3: IN      SCC2681_SRA
        ANI     TxEMT_MASK
        JZ      BADSU3
        MOV     A, C
        OUT     SCC2681_THRA
        INX     H
        JMP     BADSU1

MSG_BADSUM:
        DB      "MP/M checksum error. Image corrupt, halted.", CR, LF, 0
STAGE2_END:
        dephase

        if      $ > BUF
        error   "MP/M loader larger than ROM_MPMBOOT_SIZE"
        endif
        if      STAGE2_END > ROM_MPM_LOW - 32
        error   "MP/M loader: no room for the stack of stage 2"
        endif

        end
