IR_VECTORS_RAM EQU 0FFE0H
STACK          EQU IR_VECTORS_RAM-1

		INCL "../common/definitions.asm"

        ORG  0000H
START:  LXI  H,STACK                   ;*** COLD START ***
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
        ;Initialize 8253
		MVI  A, 30H                     ;TIMER0 - systick
		OUT  CONTR_W_8253               ;Timer 0, write LSB then MSB, mode 0, binary 
		XRA A                     ;LSB, interrupt every 20ms
		OUT  COUNT_REG_0_8253
		MVI  A, 0A0H                    ;MSB, interrupt every 20ms (0xF0 for 30 ms)
		OUT  COUNT_REG_0_8253	
		MVI  A, 0B6H                    ;TIMER2 - baudrate generator for 8251
		OUT CONTR_W_8253                ;Timer 2, write LSB then MSB, mode 3, binary
		MVI  A, 0DH                     ;LSB
		OUT  COUNT_REG_2_8253
		XRA A                     ;MSB
		OUT  COUNT_REG_2_8253          
        ;Initialize 8251
        XRA A
        OUT  UART_8251_CTRL
        XRA A
        OUT  UART_8251_CTRL
        XRA A
        OUT  UART_8251_CTRL
        MVI  A, 40H						;Initiate UART reset
        OUT  UART_8251_CTRL
        MVI	 A, 4EH						;Mode: 8 data, 1 stop, x16
        OUT	 UART_8251_CTRL
        MVI	 A, 37H
        OUT	 UART_8251_CTRL
        ;Initialize 8259
        MVI  A, 0FFH					;ICW1 - LSB of IR0_VECT = 0xE0, level triggered, 4 byte intervals, one 8259, ICW4 needed
        OUT  PIC_8259_LOW				;ICW1 is written to the low port of 8259
        MVI  A, 0FFH					;ICW2, MSB of IR0_VECT
        OUT	 PIC_8259_HIGH				;ICW2 is written to the high port of 8259
        MVI  A, 02H						;ICW4 - NOT special full nested mode, not buffored, master, automatic EOI, 8080 processor
        OUT  PIC_8259_HIGH				;ICW4 is written to the high port of 8259        
        MVI  A, 0EFH					;OCW1 active TIMER; RTC, KBD and UART interrupts disabled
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

        ; Wait before initializing CF card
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
		ORA A								; Check if CF_WAIT during initialization timeouted
		JZ GET_CFINFO
		CALL IPUTS
		DB 'missing'
		DB 00H
		CALL NEWLINE
		JMP $
GET_CFINFO:
        CALL CFINFO
        CALL IPUTS
        DB 'Received MBR: '
        DB 00H
        CALL CFGETMBR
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
		JNC BOOT_CPM
		INX D
		LDAX D						; bits 16-23
		ORA A
		JNZ BOOT_CPM
		INX D
		LDAX D						; bits 24-31
		ORA A
		JNZ BOOT_CPM
		CALL IPUTS
		DB 'ERROR: partition 1 < 8MB'
		DB 00H
		CALL NEWLINE
		JMP $
        
BOOT_CPM:
		DI
		; Cards made for the system on CF start with the CCP (a JMP), where
		; the directory is now. Writing to such a card would destroy it.
        CALL READ_PARTITION1
        ORA A
        JZ CHECK_OLD_FORMAT
        CALL IPUTS
        DB 'ERROR: cannot read partition 1'
        DB 00H
        CALL NEWLINE
        JMP $
CHECK_OLD_FORMAT:
        LDA LOAD_BASE
        CPI 0C3H
        JNZ COPY_CPM
        CALL IPUTS
        DB 'ERROR: old card format (CP/M on card)'
        DB 00H
        CALL NEWLINE
        JMP $
COPY_CPM:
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
        CALL NEWLINE
        CALL IPUTS
        DB 'Load successfull.'
        DB 00H
        CALL NEWLINE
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
		JMP TIMER_ISR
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

TIMER_ISR:
		PUSH PSW						;Save condition bits and accumulator
        PUSH H
        PUSH D
        LHLD SYSTICK                    ;Load SYSTICK variable to HL
        INX H                           ;Increment HL
        SHLD SYSTICK                    ;Save HL in SYSTICK variable
 	 	XRA A                     ;Reload. LSB, interrupt every 20ms
  		OUT  COUNT_REG_0_8253
  		MVI  A, 0A0H                    ;Reload. MSB, interrupt every 20ms (0xF0 for 30 ms)
  		OUT  COUNT_REG_0_8253                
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

CR      EQU  0DH
LF      EQU  0AH

        END
