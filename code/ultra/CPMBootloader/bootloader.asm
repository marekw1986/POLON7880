IR_VECTORS_RAM EQU 0FFE0H
STACK          EQU IR_VECTORS_RAM-1

		INCL "../common/definitions.asm"

        ORG  0000H
START:  
        MVI  A, 80H
        OUT  PORT_74273
        LXI  H,STACK                   ;*** COLD START ***
		SPHL
        MVI  A,0FFH
        JMP  INIT
;

		INCL "../common/cf.asm"
		;INCL "keyboard.asm"
		INCL "../common/utils.asm"
		INCL "../common/hexdump.asm"

        ;Set SYSTICK, RTCTICK and KBDDATA to 0x00
INIT:   LXI  H, 0000H
        SHLD SYSTICK
        LXI  H, 0000H
        SHLD RTCTICK
        XRA A
        STA  KBDDATA
        
        ; Reset receiver
        MVI A, 20H
        OUT SCC2681_CRA
        ; Reset transmitter
        MVI A, 30H
        OUT SCC2681_CRA
        ; Reset MR pointer
        MVI A, 10H
        OUT SCC2681_CRA

        ; MR1A: 8-bit, no parity
        MVI A, 13H
        OUT SCC2681_MR1A
        ; MR2A: 1 stop, no CTS
        MVI A, 07H
        OUT SCC2681_MR1A

        ; ACR: BRG set 2
        MVI A, 80H
        OUT SCC2681_ACR

        ; CSRA: 0xBB (9600) for RX and TX
        MVI A, 0BBH
        OUT SCC2681_CSRA

        ; Enable TX and RX
        MVI A, 05H
        OUT SCC2681_CRA
        
        ;Initialize 8259
        MVI  A, 0FFH					;ICW1 - LSB of IR0_VECT = 0xE0, level triggered, 4 byte intervals, one 8259, ICW4 needed
        OUT  PIC_8259_LOW				;ICW1 is written to the low port of 8259
        MVI  A, 0FFH					;ICW2, MSB of IR0_VECT
        OUT	 PIC_8259_HIGH				;ICW2 is written to the high port of 8259
        MVI  A, 02H						;ICW4 - NOT special full nested mode, not buffored, master, automatic EOI, 8080 processor
        OUT  PIC_8259_HIGH				;ICW4 is written to the high port of 8259        
        MVI  A, 0FFH					;OCW1 All interrupts disabled
        OUT  PIC_8259_HIGH				;OCW1 is written to the high port of 8259
        MVI  A, 80H						;OCW2 - Rotation of priorities, no explicit EOI
        OUT  PIC_8259_LOW				;OCW2 is written to the low port of 8259
;        MVI  A, 4BH				    ;OCW3 - ESMM SMM RESET SPECIAL MASK, NO POLL COMMAND, RR_RIS_READ_IS_REG
;        OUT  PIC_8259_LOW				;OCW3 is written to the low port of 8259

        ;Initialize M6442B RTC
;        MVI  A, 04H                     ;30 AJD = 0, IRQ FLAG = 1 (required), BUSY = 0(?), HOLD = 0
;        OUT  RTC_CTRLD_REG
;        MVI  A, 06H                     ;Innterrupt mode, STD.P enabled, 1 s.
;        OUT  RTC_CTRLE_REG
;        MVI  A, 04H                     ;TEST = 0, 24h mode, STOP = 0, RESET = 0
;        OUT  RTC_CTRLF_REG
        		
        LXI B, 32                       ;BYTES TO TRANSFER
        LXI D, IR_VECTORS_ROM           ;SOURCE
        LXI H, IR_VECTORS_RAM           ;DESTINATION
        CALL MEMCOPY

        ; Printed before the delay: if this shows, then CPU, EPROM, RAM and UART work
        CALL NEWLINE
        CALL IPUTS
        DB 'POLON 7880 boot loader'
        DB 00H
        CALL NEWLINE

        ; Wait before initializing CF card (about 3 s)
		MVI C, 255
		CALL DELAY
        MVI C, 255
		CALL DELAY
		MVI C, 255
		CALL DELAY
		MVI C, 255
		CALL DELAY
        
		CALL IPUTS
		DB 'CF CARD: '
		DB 00H
		CALL CFINIT
		JNZ CF_FAILED
        CALL CFINFO
        JNZ CF_FAILED
        CALL IPUTS
        DB 'Received MBR: '
        DB 00H
        CALL CFGETMBR
        JNZ CF_FAILED
        ; HEXDUMP MBR - START
        ;LXI D, LOAD_BASE
        ;MVI B, 128
        ;CALL HEXDUMP
        ;LXI D, LOAD_BASE+128
        ;MVI B, 128
        ;CALL HEXDUMP
        ;LXI D, LOAD_BASE+256
        ;MVI B, 128
        ;CALL HEXDUMP
        ;LXI D, LOAD_BASE+384
        ;MVI B, 128
        ;CALL HEXDUMP
        ;CALL NEWLINE
        ; HEXDUMP MBR - END
        ; Check if MBR is proper
        LXI D, LOAD_BASE+510
        LDAX D
        CPI 55H
        JNZ LOG_FAULTY_MBR
        INX D
        LDAX D
        CPI 0AAH
        JNZ LOG_FAULTY_MBR
        JMP LOG_PARTITION_TABLE
; Common end for all CF errors: A = error code, DE = end of the data read
CF_FAILED:
		CALL CFPRERR
		CALL IPUTS
		DB 'Boot stopped. Reset.'
		DB 00H
		CALL NEWLINE
		JMP $
LOG_FAULTY_MBR:
		CALL IPUTS
		DB 'ERROR: faulty MBR'
		DB 00H
		CALL NEWLINE
        JMP $
LOG_PARTITION_TABLE:
		CALL IPUTS
		DB 'Partition table'
		DB 00H
        CALL NEWLINE
        CALL PRN_PARTITION_TABLE
        CALL NEWLINE
        ; Check if partition 1 is present
        LXI D, LOAD_BASE+446+8		; Address of first partition
        CALL ISZERO32BIT
        JNZ CHECK_PARTITION1_SIZE
        CALL IPUTS
		DB 'ERROR: partition 1 missing'
		DB 00H
        CALL NEWLINE
        JMP $
CHECK_PARTITION1_SIZE:
		; Partition 1 must hold a full 8 MB drive: 16384 (4000H) sectors
		LXI D, LOAD_BASE+446+13		; First partition size, bits 8-15
		LDAX D
		CPI 40H
		JNC CHECK_OLD_FORMAT
		INX D
		LDAX D						; bits 16-23
		ORA A
		JNZ CHECK_OLD_FORMAT
		INX D
		LDAX D						; bits 24-31
		ORA A
		JNZ CHECK_OLD_FORMAT
		CALL IPUTS
		DB 'ERROR: partition 1 < 8MB'
		DB 00H
		CALL NEWLINE
		JMP $

CHECK_OLD_FORMAT:
		; Cards made for the system on CF start with the CCP (a JMP), where
		; the directory is now. Writing to such a card would destroy it.
		CALL READ_PARTITION1
		JNZ CF_FAILED
		LDA LOAD_BASE
		CPI 0C3H
		JNZ CHOOSE_SYSTEM
		CALL IPUTS
		DB 'ERROR: old card format (CP/M on card)'
		DB 00H
		CALL NEWLINE
		JMP $

MENU_SECONDS	EQU 5					; time to choose, 1-9
MENU_POLLS		EQU 40157				; polls of 51 clocks in a second at 2.048 MHz

CHOOSE_SYSTEM:
		; Forget what came in before the question, such as noise from a reset.
		; The 2681 holds at most 4 characters.
		MVI C, 4
MENU_DRAIN:
		IN SCC2681_SRA
		ANI RxRDY_MASK
		JZ MENU_PRINT
		IN SCC2681_RHRA
		DCR C
		JNZ MENU_DRAIN
MENU_PRINT:
		CALL IPUTS
		DB 'Choose system:'
		DB 00H
		CALL NEWLINE
		CALL IPUTS
		DB '1. MP/M (default)'
		DB 00H
		CALL NEWLINE
		CALL IPUTS
		DB '2. CP/M'
		DB 00H
		CALL NEWLINE
		CALL IPUTS
		DB 'Starting MP/M in'
		DB 00H
		MVI C, MENU_SECONDS
MENU_SECOND:
		MVI A, 20H
		CALL OUT_CHAR
		MOV A, C
		ADI 30H
		CALL OUT_CHAR
		LXI D, MENU_POLLS
MENU_POLL:
		IN SCC2681_SRA
		ANI RxRDY_MASK
		JNZ MENU_KEY
MENU_NEXT:
		DCX D
		MOV A, D
		ORA E
		JNZ MENU_POLL
		DCR C
		JNZ MENU_SECOND
		JMP BOOT_MPM
MENU_KEY:
		IN SCC2681_RHRA
		ANI 7FH
		CPI 31H							; '1'
		JZ BOOT_MPM
		CPI 32H							; '2'
		JZ BOOT_CPM
		JMP MENU_NEXT					; any other key: keep counting

BOOT_MPM:
		CALL NEWLINE
		CALL IPUTS
		DB 'Loading MP/M'
		DB 00H
		CALL NEWLINE
		; The MP/M loader has to switch the EPROM off below C000H, so it runs
		; in RAM. It starts with a JMP.
		LXI B, ROM_MPMBOOT_SIZE         ;BYTES TO TRANSFER
		LXI D, ROM_MPMBOOT              ;SOURCE
		LXI H, MPMBOOT_ADDR             ;DESTINATION
		CALL MEMCOPY
		LDA MPMBOOT_ADDR
		CPI 0C3H
		JZ MPMBOOT_ADDR
		CALL IPUTS
		DB 'ERROR: no MP/M in EPROM'
		DB 00H
		CALL NEWLINE
		JMP $

BOOT_CPM:
		CALL NEWLINE
		CALL IPUTS
		DB 'Loading CP/M'
		DB 00H
		CALL NEWLINE
		LXI B, ROM_IMAGE_SIZE           ;BYTES TO TRANSFER
		LXI D, ROM_IMAGE                ;SOURCE
		LXI H, LOAD_BASE                ;DESTINATION
		CALL MEMCOPY
		LDA BIOS_ADDR                   ; The BIOS starts with a JMP. Its CRC
		CPI 0C3H                        ; check can only run if it is there.
		JZ JUMP_TO_CPM
		CALL IPUTS
		DB 'ERROR: no CP/M in EPROM'
		DB 00H
		CALL NEWLINE
		JMP $
JUMP_TO_CPM:
		IN SCC2681_SRA					; the BIOS resets the transmitter:
		ANI TxEMT_MASK					; let the last character out first
		JZ JUMP_TO_CPM
		JMP BIOS_ADDR

		;INCL "fonts1.asm"
		;INCL "ps2_scancodes.asm"
        
;Interrupt vectors defined in rom
IR_VECTORS_ROM:
IR0_VECT_ROM:
		JMP KBD_ISR
        NOP
        ;EI
        ;RET
        ;NOP
        ;NOP        
IR1_VECT_ROM:
		;JMP UART_TX_ISR
        ;NOP
        EI
        RET
        NOP
        NOP
IR2_VECT_ROM:
		;JMP UART_RX_ISR
        ;NOP
        EI
        RET
        NOP
        NOP
IR3_VECT_ROM:
		JMP RTC_ISR
        NOP
IR4_VECT_ROM:
        EI	
        RET
        NOP
        NOP
IR5_VECT_ROM:
        EI	
        RET
        NOP
        NOP
IR6_VECT_ROM:
        EI	
        RET
        NOP
        NOP
IR7_VECT_ROM:
        EI	
        RET
        NOP
        NOP

;Interrupt routines
UART_RX_ISR:
		PUSH PSW						;Save condition bits and accumulator
        PUSH H
        PUSH D
        POP D
        POP H        
		POP PSW							;Restore machine status
        EI                              ;Re-enable interrupts
		RET								;Return to interrupted program

UART_TX_ISR:
		PUSH PSW						;Save condition bits and accumulator
        PUSH H
        PUSH D
        POP D
        POP H        
		POP PSW							;Restore machine status
        EI                              ;Re-enable interrupts
		RET								;Return to interrupted program

KBD_ISR:
		PUSH PSW						;Save condition bits and accumulator
        PUSH H
        PUSH D
        ;IN KBD_STATUS                  ;NO NEED TO TEST, INTERRUPT MODE!
        ;ANI 01H                         ;Check if output buffer full
        ;JZ KBD_ISR_RET                  ;Output buffer empty, end ISR
        IN KBD_DATA                     ;Get keyboard data
        STA KBDDATA                     ;Save received code
KBD_ISR_RET:        
        POP D
        POP H        
		POP PSW							;Restore machine status
        EI                              ;Re-enable interrupts
		RET								;Return to interrupted program
		
RTC_ISR:
		PUSH PSW						;Save condition bits and accumulator
        PUSH H
        PUSH D
        XRA A                      ;Clear the RTC interrupt flag to change state of the line
        OUT RTC_CTRLD_REG
        LHLD RTCTICK                    ;Load RTCTICK variable to HL
        INX H                           ;Increment HL
        SHLD RTCTICK                    ;Save HL in RTCTICK variable        
        POP D
        POP H        
		POP PSW							;Restore machine status
        EI                              ;Re-enable interrupts
		RET								;Return to interrupted program

;       ORG  1366H
;       ORG  1F00H
		ORG	 0FBDFH
SYSTEM_VARIABLES:
BLKDAT: DS   512                        ;BUFFER FOR SECTOR TRANSFER
BLKENDL DS   0                          ;BUFFER ENDS
CFLBA3	DS	 1
CFLBA2	DS	 1
CFLBA1	DS	 1
CFLBA0	DS	 1                          
SYSTICK DS   2                          ;Systick timer
RTCTICK DS   2							;RTC tick timer/uptime
KBDDATA DS   1                          ;Keyboard last received code
KBDKRFL DS	 1							;Keyboard key release flag
KBDSFFL DS	 1							;Keyboard Shift flag
KBDOLD	DS	 1							;Keyboard old data
KBDNEW	DS	 1							;Keyboard new data
STKLMT: DS   1                          ;TOP LIMIT FOR STACK

; Used while the CP/M image (D600H-F7FFH) is loaded; it ends below all of
; these variables.
		ORG	 0FE00H
CFSTAT: DS   1                          ;Last CF status read
CFSECT: DS   1                          ;Sectors left to read

CR      EQU  0DH
LF      EQU  0AH

        END
