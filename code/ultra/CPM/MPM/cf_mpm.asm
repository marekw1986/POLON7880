;**************************************************************
;*
;*  CF card (ATA PIO, LBA, 8-bit data port) block driver
;*  shared by the MP/M II XIOS and LDRBIOS (8080 code).
;*
;*  The including file must define BLKDAT (512-byte buffer).
;*
;*  CFRDBLK  - HL -> 4-byte LBA (little endian); reads 512 bytes
;*             into BLKDAT.            Returns A=0 ok, A=1 error.
;*  CFWRBLK  - HL -> 4-byte LBA; writes BLKDAT to the card.
;*             Returns A=0 ok, A=1 error.
;*  Both destroy A, B, C, DE, HL.
;*
;**************************************************************

; wait until the card is not busy
CFWAIT:
        IN      CFREG7
        ANI     80H
        JNZ     CFWAIT
        RET

; HL -> LBA: program LBA registers and a sector count of one
CFSETLBA:
        CALL    CFWAIT
        MOV     A, M
        OUT     CFREG3                  ; LBA 7..0
        INX     H
        MOV     A, M
        OUT     CFREG4                  ; LBA 15..8
        INX     H
        MOV     A, M
        OUT     CFREG5                  ; LBA 23..16
        INX     H
        MOV     A, M
        ANI     0FH                     ; LBA 27..24
        ORI     0E0H                    ; LBA mode, master
        OUT     CFREG6
        MVI     A, 01H
        OUT     CFREG2                  ; one sector
        RET

; issue command A, then wait for the card to finish/ask for data.
; Returns Z when the card asks for data (DRQ) without error, NZ otherwise
CFCMD:
        PUSH    PSW
        CALL    CFWAIT
        POP     PSW
        OUT     CFREG7
        XTHL                            ; > 400 ns before reading status
        XTHL
        CALL    CFWAIT
        IN      CFREG7
        ANI     09H                     ; ERR | DRQ
        CPI     08H                     ; DRQ and no error?
        RET

CFRDBLK:
        CALL    CFSETLBA
        MVI     A, 20H                  ; READ SECTOR(S)
        CALL    CFCMD
        JNZ     CFERR
        LXI     H, BLKDAT
        LXI     B, 0                    ; B = C = 0: 2 x 256 bytes
CFRD1:  IN      CFREG0
        MOV     M, A
        INX     H
        DCR     B
        JNZ     CFRD1
        DCR     C
        MOV     A, C
        CPI     0FEH
        JNZ     CFRD1
        JMP     CFDONE

CFWRBLK:
        CALL    CFSETLBA
        MVI     A, 30H                  ; WRITE SECTOR(S)
        CALL    CFCMD
        JNZ     CFERR
        LXI     H, BLKDAT
        LXI     B, 0
CFWR1:  MOV     A, M
        OUT     CFREG0
        INX     H
        DCR     B
        JNZ     CFWR1
        DCR     C
        MOV     A, C
        CPI     0FEH
        JNZ     CFWR1
CFDONE: XTHL
        XTHL
        CALL    CFWAIT
        IN      CFREG7
        ANI     01H                     ; ERR bit -> A = 0 ok / 1 error
        RET
CFERR:  MVI     A, 01H
        RET
