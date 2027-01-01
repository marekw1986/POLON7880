;**************************************************************
;*
;*  MP/M II loader BIOS (LDRBIOS) for the POLON 7880 (8080)
;*
;*  Overlaid on DRI's MPMLDR.COM at 1700H.  MPMLDR runs under the
;*  CP/M 2.2 of this board and reads MPM.SYS from the CF card; this
;*  BIOS only needs console output and disk reads.
;*
;*  MP/M normally starts from the EPROM (mpmboot_8080.asm), without
;*  MPMLDR.  This is for trying a new MPM.SYS from the card.
;*
;*  On the first SELDSK it
;*    - makes the CP/M BIOS write back a deferred (dirty) CF block,
;*      by reading two different blocks through it: MPM.SYS will soon
;*      overwrite that BIOS and its buffer;
;*    - reads the MBR to find the partitions.
;*
;*  The disk format is that of the CP/M BIOS (see bnkxios_8080.asm).
;*
;**************************************************************

        cpu     8080
        page    0

        include "../../common/definitions.asm"

CR      equ     0DH
LF      equ     0AH
NDISKS  equ     4
DSM_VAL equ     4095
TXMASK  equ     TxEMT_MASK              ; as the CP/M BIOS: wait for TxEMT

        org     1700H

        JMP     BOOT
        JMP     WBOOT
        JMP     CONST
        JMP     CONIN
        JMP     CONOUT
        JMP     LIST
        JMP     PUNCH
        JMP     READER
        JMP     HOME
        JMP     SELDSK
        JMP     SETTRK
        JMP     SETSEC
        JMP     SETDMA
        JMP     READ
        JMP     WRITE
        JMP     LISTST
        JMP     SECTRAN

BOOT:
WBOOT:
LIST:
PUNCH:  RET

CONST:
LISTST: XRA     A
        RET

READER: MVI     A, 1AH
        RET

CONIN:  IN      SCC2681_SRA
        ANI     RxRDY_MASK
        JZ      CONIN
        IN      SCC2681_RHRA
        ANI     7FH
        RET

CONOUT: IN      SCC2681_SRA
        ANI     TXMASK
        JZ      CONOUT
        MOV     A, C
        OUT     SCC2681_THRA
        RET

HOME:   LXI     B, 0
SETTRK: MOV     L, C
        MOV     H, B
        SHLD    SEKTRK
        RET

SETSEC: MOV     L, C
        MOV     H, B
        SHLD    SEKSEC
        RET

SETDMA: MOV     L, C
        MOV     H, B
        SHLD    DMAADR
        RET

SECTRAN:
        MOV     H, B
        MOV     L, C
        RET

WRITE:  MVI     A, 1                    ; the loader never writes
        RET

SELDSK: LDA     INITOK
        ORA     A
        JNZ     SELDSK1
        PUSH    B
        CALL    LDRINIT
        POP     B
SELDSK1:
        LXI     H, 0
        MOV     A, C
        CPI     NDISKS
        RNC
        STA     SEKDSK
        CALL    PARTPTR
        MOV     A, M
        INX     H
        ORA     M
        INX     H
        ORA     M
        INX     H
        ORA     M
        LXI     H, 0
        RZ
        LXI     H, DPH                  ; one DPH: only one drive is used
        RET

READ:   CALL    PARTPTR
        XCHG                            ; DE -> partition start LBA
        LHLD    SEKTRK                  ; LBA = partition start + track
        LDAX    D
        ADD     L
        STA     LBA
        INX     D
        LDAX    D
        ADC     H
        STA     LBA + 1
        INX     D
        LDAX    D
        ACI     0
        STA     LBA + 2
        INX     D
        LDAX    D
        ACI     0
        STA     LBA + 3

        LDA     BUFVAL                  ; block already in BLKDAT?
        ORA     A
        JZ      READ_CF
        LXI     H, LBA
        LXI     D, BUFLBA
        MVI     B, 4
READ_CMP:
        LDAX    D
        CMP     M
        JNZ     READ_CF
        INX     H
        INX     D
        DCR     B
        JNZ     READ_CMP
        JMP     READ_COPY
READ_CF:
        XRA     A
        STA     BUFVAL
        LXI     H, LBA
        CALL    CFRDBLK
        ORA     A
        JNZ     READ_ERR
        LHLD    LBA
        SHLD    BUFLBA
        LHLD    LBA + 2
        SHLD    BUFLBA + 2
        MVI     A, 1
        STA     BUFVAL
READ_COPY:
        LDA     SEKSEC
        ANI     3
        RRC                             ; A = (sector & 3) * 128 / 256 ...
        MOV     L, A
        ANI     80H
        MOV     E, A                    ; ... low byte of the offset
        MOV     A, L
        ANI     01H
        MOV     D, A                    ; ... high byte
        LXI     H, BLKDAT
        DAD     D                       ; HL -> sector in BLKDAT
        XCHG
        LHLD    DMAADR
        XCHG                            ; DE -> DMA buffer
        MVI     B, 128
READ_MOVE:
        MOV     A, M
        STAX    D
        INX     H
        INX     D
        DCR     B
        JNZ     READ_MOVE
        XRA     A
        RET
READ_ERR:
        MVI     A, 1
        RET

PARTPTR:
        LDA     SEKDSK
        ADD     A
        ADD     A
        MOV     E, A
        MVI     D, 0
        LXI     H, PARTADDR
        DAD     D
        RET

;--------------------------------------------------------------
LDRINIT:
        MVI     A, 1
        STA     INITOK
        XRA     A
        STA     BUFVAL

        ; flush the CP/M BIOS deferred write: two reads of different
        ; blocks through it (the second one at the latest evicts a dirty
        ; buffer).  Only if a CP/M BIOS is there (JMP at 0000H).
        LDA     0000H
        CPI     0C3H
        JNZ     LDRINIT_MBR
        MVI     C, 0
        MVI     E, 18H                  ; SELDSK (offsets from WBOOT entry)
        CALL    CPMBIOS
        LXI     B, SCRATCH
        MVI     E, 21H                  ; SETDMA
        CALL    CPMBIOS
        LXI     B, 0
        MVI     E, 1EH                  ; SETSEC
        CALL    CPMBIOS
        LXI     B, 0
        MVI     E, 1BH                  ; SETTRK
        CALL    CPMBIOS
        MVI     E, 24H                  ; READ
        CALL    CPMBIOS
        LXI     B, 1
        MVI     E, 1BH                  ; SETTRK
        CALL    CPMBIOS
        MVI     E, 24H                  ; READ
        CALL    CPMBIOS

LDRINIT_MBR:
        LXI     H, PARTADDR
        MVI     B, 16
LDRINIT_CLR:
        MVI     M, 0
        INX     H
        DCR     B
        JNZ     LDRINIT_CLR
        LXI     H, ZEROLBA
        CALL    CFRDBLK
        ORA     A
        JNZ     LDRINIT_BAD
        LDA     BLKDAT + 510
        CPI     55H
        JNZ     LDRINIT_BAD
        LDA     BLKDAT + 511
        CPI     0AAH
        JNZ     LDRINIT_BAD
        LXI     H, BLKDAT + 446 + 8     ; first partition, start LBA
        LXI     D, PARTADDR
        MVI     B, 4
LDRINIT1:
        MVI     C, 4
LDRINIT2:
        MOV     A, M
        STAX    D
        INX     H
        INX     D
        DCR     C
        JNZ     LDRINIT2
        PUSH    D
        LXI     D, 12                   ; to the next partition entry
        DAD     D
        POP     D
        DCR     B
        JNZ     LDRINIT1
        RET
LDRINIT_BAD:
        LXI     H, MSG_NOMBR
LDRINIT_MSG:
        MOV     A, M
        ORA     A
        RZ
        MOV     C, A
        CALL    CONOUT
        INX     H
        JMP     LDRINIT_MSG

; call the CP/M BIOS entry at WBOOT + E with BC
CPMBIOS:
        LHLD    0001H
        MVI     D, 0
        DAD     D
        PCHL

        include "cf_mpm.asm"

MSG_NOMBR:
        DB      CR, LF, "LDRBIOS: no partition table on the CF card", CR, LF, 0

ZEROLBA:        DB      0, 0, 0, 0
INITOK:         DB      0
BUFVAL:         DB      0

DPH:    DW      0, 0, 0, 0, DIRBUF, DPBLK, 0, ALV

DPBLK:  DW      4                       ; SPT
        DB      4                       ; BSH
        DB      15                      ; BLM
        DB      0                       ; EXM
        DW      DSM_VAL                 ; DSM
        DW      511                     ; DRM
        DB      0FFH                    ; AL0
        DB      00H                     ; AL1
        DW      0                       ; CKS: none (LDRBDOS has no 8000H flag)
        DW      0                       ; OFF

LDRBIOS_END:                            ; uninitialised data below: not in the file
SEKDSK:         DS      1
SEKTRK:         DS      2
SEKSEC:         DS      2
DMAADR:         DS      2
LBA:            DS      4
BUFLBA:         DS      4
PARTADDR:       DS      16
DIRBUF:         DS      128
SCRATCH:        DS      128
ALV:            DS      (DSM_VAL / 8) + 2
BLKDAT:         DS      512
LDRBIOS_TOP:

        if      LDRBIOS_TOP > 4000H
        error   "LDRBIOS too big"
        endif

        end
