; CF card routines of the boot loader (8-bit PIO, LBA).
;
; No wait here is endless. Routines that can fail return A = 0 (Z set) if
; OK, or one of these codes (Z clear), which CFPRERR prints:
CFE_BUSY        EQU     1               ;timeout: BSY stuck at 1 or DRDY at 0
CFE_NODATA      EQU     2               ;timeout: no data request (DRQ)
CFE_CARD        EQU     3               ;the card set ERR
CFE_EXTRA       EQU     4               ;DRQ still 1 after the last byte

CFTMOUT         EQU     3               ;timeout in units of about 2 s

CFINIT:
		XRA A
		STA	CFLBA3
		STA	CFLBA2
		STA	CFLBA1
		STA	CFLBA0
        LXI D, LOAD_BASE                ;for CFPRERR: nothing read yet
        MVI A, 04H
        OUT CFREG7
        CALL CFWAITR
        RNZ
        MVI A, 0E0H		                ;LBA3=0, MASTER, MODE=LBA
        OUT	CFREG6
        MVI A, 01H		                ;8-BIT TRANSFERS
        OUT CFREG1
        MVI A, 0EFH		                ;SET FEATURE COMMAND
        OUT CFREG7
        CALL CFWAITR
        RNZ
        ; fall through

; Checks the ERR bit of the last status read
CFCHERR:
        LDA CFSTAT
        ANI 01H
        RZ
        MVI A, CFE_CARD
        ORA A
        RET

; Waits until the card is ready for a command (BSY = 0, DRDY = 1).
; Leaves the last status in CFSTAT. Changes BC and HL, keeps DE.
CFWAITR:
        LXI B, 0
        MVI L, CFTMOUT
CFWAITR_LOOP:
        IN CFREG7
        MOV H, A
        ANI 0C0H
        CPI 40H
        JZ CFWAIT_OK
        DCX B
        MOV A, B
        ORA C
        JNZ CFWAITR_LOOP
        DCR L
        JNZ CFWAITR_LOOP
        MVI L, CFE_BUSY
        JMP CFWAIT_END

; Waits until the card has data (BSY = 0, DRQ = 1) or reports an error.
; Leaves the last status in CFSTAT. Changes BC and HL, keeps DE.
CFWAITD:
        LXI B, 0
        MVI L, CFTMOUT
CFWAITD_LOOP:
        IN CFREG7
        MOV H, A
        ANI 80H
        JNZ CFWAITD_NEXT                ;the other bits mean nothing if BSY = 1
        MOV A, H
        ANI 01H
        JNZ CFWAITD_ERR
        MOV A, H
        ANI 08H
        JNZ CFWAIT_OK
CFWAITD_NEXT:
        DCX B
        MOV A, B
        ORA C
        JNZ CFWAITD_LOOP
        DCR L
        JNZ CFWAITD_LOOP
        MVI L, CFE_BUSY
        MOV A, H
        ANI 80H
        JNZ CFWAIT_END
        MVI L, CFE_NODATA
        JMP CFWAIT_END
CFWAITD_ERR:
        MVI L, CFE_CARD
        JMP CFWAIT_END
CFWAIT_OK:
        MVI L, 0
CFWAIT_END:
        MOV A, H
        STA CFSTAT
        MOV A, L
        ORA A
        RET

; Reads A sectors to DE, never more than that, whatever the card says.
; On return DE points after the last byte stored.
CFREAD:
        STA CFSECT
CFREAD_SECTOR:
        LXI B, 512
CFREAD_BYTE:
        IN CFREG7
        ANI 89H                         ;BSY, DRQ, ERR
        CPI 08H
        JZ CFREAD_GET                   ;just DRQ: take the byte
        PUSH B
        CALL CFWAITD
        POP B
        RNZ
CFREAD_GET:
        IN CFREG0                       ;READ DATA BYTE
        STAX D
        INX D
        DCX B
        MOV A, B
        ORA C
        JNZ CFREAD_BYTE
        LDA CFSECT
        DCR A
        STA CFSECT
        JNZ CFREAD_SECTOR
        CALL CFWAITR
        RNZ
        LDA CFSTAT
        ANI 08H
        JZ CFCHERR
        MVI A, CFE_EXTRA
        ORA A
        RET

; Prints the reason for error code A, the card's status and error registers
; and the number of bytes read (DE - LOAD_BASE)
CFPRERR:
        PUSH D
        PUSH PSW
        CALL NEWLINE
        CALL IPUTS
        DB 'CF error: '
        DB 00H
        POP PSW
        CPI CFE_BUSY
        JZ CFPRERR_BUSY
        CPI CFE_NODATA
        JZ CFPRERR_NODATA
        CPI CFE_CARD
        JZ CFPRERR_CARD
        CALL IPUTS
        DB 'data request stuck'
        DB 00H
        JMP CFPRERR_REGS
CFPRERR_BUSY:
        CALL IPUTS
        DB 'timeout, busy or not ready'
        DB 00H
        JMP CFPRERR_REGS
CFPRERR_NODATA:
        CALL IPUTS
        DB 'timeout, no data'
        DB 00H
        JMP CFPRERR_REGS
CFPRERR_CARD:
        CALL IPUTS
        DB 'reported by card'
        DB 00H
CFPRERR_REGS:
        CALL IPUTS
        DB ', status 0x'
        DB 00H
        LDA CFSTAT
        CALL HEXDUMP_A
        CALL IPUTS
        DB ', error 0x'
        DB 00H
        IN CFREG1
        CALL HEXDUMP_A
        CALL IPUTS
        DB ', bytes read 0x'
        DB 00H
        POP D
        MOV A, D
        SUI LOAD_BASE/256               ;the low byte of LOAD_BASE is 0
        CALL HEXDUMP_A
        MOV A, E
        CALL HEXDUMP_A
        JMP NEWLINE

CFGETMBR:
		LXI	D, LOAD_BASE
		CALL CFWAITR
		RNZ
		XRA A
		OUT CFREG3						;LBA 0
		OUT CFREG4						;LBA 1
		OUT CFREG5						;LBA 2
		MVI A, 0E0H                     ;MODE LBA, MASTER DEV
        OUT CFREG6
        MVI A, 01H
        OUT	CFREG2						;READ ONE SECTOR
		MVI A, 20H						;READ SECTOR COMMAND
		OUT	CFREG7
		MVI A, 1
		JMP CFREAD

CFINFO:	
        LXI	D, LOAD_BASE
        CALL CFWAITR
        RNZ
        MVI	A, 0ECH	                    ;DRIVE ID COMMAND
        OUT	CFREG7
        MVI A, 1
        CALL CFREAD
        RNZ
        LXI D, LOAD_BASE+54
        MVI B, 20
        CALL SWPSTR
        LXI D, LOAD_BASE+54
        MVI B, 40
        CALL PRNSTR
        CALL NEWLINE
        XRA A
        RET        

PRN_PARTITION_TABLE:
        ;Print partition info
        ;Print partition 1 addres first
        MVI A, 1
        CALL PRN_IND_DIGIT
        LXI D, STARTADDRSTR
        MVI B, 6
        CALL PRNSTR
        CALL PRN_ZERO_EX
        LXI D, LOAD_BASE+446+8+3
		CALL HEXDUMP32BITVAL_PLUS_SPACE
        ;Print size then
        LXI D, SIZESTR
        MVI B, 6
        CALL PRNSTR
        CALL PRN_ZERO_EX
        LXI D, LOAD_BASE+446+12+3
        CALL HEXDUMP32BITVAL
        CALL NEWLINE
        ;Print partition 2 addres first    
        MVI A, 2;
        CALL PRN_IND_DIGIT
        LXI D, STARTADDRSTR
        MVI B, 6
        CALL PRNSTR
        CALL PRN_ZERO_EX
        LXI D, LOAD_BASE+462+8+3
		CALL HEXDUMP32BITVAL_PLUS_SPACE
		;Print size then
        LXI D, SIZESTR
        MVI B, 6
        CALL PRNSTR
        CALL PRN_ZERO_EX
		LXI D, LOAD_BASE+462+12+3
		CALL HEXDUMP32BITVAL
		CALL NEWLINE
        ;Print partition 3 addres first
        MVI A, 3;
        CALL PRN_IND_DIGIT
        LXI D, STARTADDRSTR
        MVI B, 6
        CALL PRNSTR
        CALL PRN_ZERO_EX
        LXI D, LOAD_BASE+478+8+3
        CALL HEXDUMP32BITVAL_PLUS_SPACE
		;Print size then
        LXI D, SIZESTR
        MVI B, 6
        CALL PRNSTR
        CALL PRN_ZERO_EX
		LXI D, LOAD_BASE+478+12+3
		CALL HEXDUMP32BITVAL
		CALL NEWLINE
        ;Print partition 4 addres first
        MVI A, 4;
        CALL PRN_IND_DIGIT
        LXI D, STARTADDRSTR
        MVI B, 6
        CALL PRNSTR
        CALL PRN_ZERO_EX
        LXI D, LOAD_BASE+494+8+3
        CALL HEXDUMP32BITVAL_PLUS_SPACE
		;Print size then
        LXI D, SIZESTR
        MVI B, 6
        CALL PRNSTR
        CALL PRN_ZERO_EX
		LXI D, LOAD_BASE+494+12+3
		CALL HEXDUMP32BITVAL
		CALL NEWLINE
		RET

; Reads the first sector of partition 1 (MBR at LOAD_BASE) to LOAD_BASE
READ_PARTITION1:
		LXI	D, LOAD_BASE
		CALL CFWAITR
		RNZ
		LXI D, LOAD_BASE+446+8
		LDAX D
		OUT CFREG3						;LBA 0
		INX D
		LDAX D
		OUT CFREG4						;LBA 1
		INX D
		LDAX D
		OUT CFREG5						;LBA 2
		INX D
		LDAX D
		ANI 0FH							;FILTER OUT LBA BITS
		ORI 0E0H						;MODE LBA, MASTER DEV
		OUT CFREG6						;LBA 3
		MVI A, 1						;READ ONE SECTOR
		OUT	CFREG2						
		MVI A, 20H						;READ SECTOR COMMAND
		OUT	CFREG7
		LXI	D, LOAD_BASE
		MVI A, 1
		JMP CFREAD


STARTADDRSTR:
		DB	 'Addr: '
		DB	 CR
SIZESTR:
		DB	 'Size: '
		DB	 CR
