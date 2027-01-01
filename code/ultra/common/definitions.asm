PORT_74273   		EQU		0E0H

;UART_8251_DATA    	EQU     40H
;UART_8251_CTRL		EQU		41H

;COUNT_REG_0_8253 	EQU 	48H
;COUNT_REG_1_8253 	EQU 	49H
;COUNT_REG_2_8253 	EQU 	4AH
;CONTR_W_8253 		EQU 	4BH


; SCN2681 DUART: CS_3 (60H-7FH) on the IO board since the December 2026
; revision; all 16 registers at 60H-6FH, mirrored at 70H-7FH. The first
; boards decoded it for 40H-47H only (registers 0-7).
SCC2681_MR1A        EQU     60H
SCC2681_MR2A        EQU     60H
SCC2681_SRA         EQU     61H
SCC2681_BRG_EXT     EQU     62H
SCC2681_RHRA        EQU     63H
SCC2681_IPCR        EQU     64H
SCC2681_ISR         EQU     65H
SCC2681_CTU         EQU     66H
SCC2681_CTL         EQU     67H
SCC2681_MR1B        EQU     68H
SCC2681_MR2B        EQU     68H
SCC2681_SRB         EQU     69H
SCC2681_1_16_TST    EQU     6AH
SCC2681_RHRB        EQU     6BH
SCC2681_SCRPAD      EQU     6CH
SCC2681_IP          EQU     6DH
SCC2681_START_CNT   EQU     6EH
SCC2681_STOP_CNT    EQU     6FH
SCC2681_CSRA        EQU     61H
SCC2681_CRA         EQU     62H
SCC2681_THRA        EQU     63H
SCC2681_ACR         EQU     64H
SCC2681_IMR         EQU     65H
SCC2681_CRUR        EQU     66H
SCC2681_CTLR        EQU     67H
SCC2681_CSRB        EQU     69H
SCC2681_CRB         EQU     6AH
SCC2681_THRB        EQU     6BH
SCC2681_OPCR        EQU     6DH
SCC2681_SETOP       EQU     6EH
SCC2681_RSTOP       EQU     6FH

PIC_8259_LOW		EQU		58H
PIC_8259_HIGH		EQU		59H

KBD_DATA            EQU     50H
KBD_STATUS          EQU     51H
KBD_CMD             EQU     51H

RTC_1_SEC_REG		EQU		00H
RTC_10_SEC_REG		EQU		01H
RTC_1_MIN_REG		EQU		02H
RTC_10_MIN_REG		EQU		03H
RTC_1_HOUR_REG		EQU		04H
RTC_10_HOUR_REG		EQU		05H
RTC_1_DAY_REG		EQU		06H
RTC_10_DAY_REG		EQU		07H
RTC_1_MON_REG		EQU		08H
RTC_10_MON_REG		EQU		09H
RTC_1_YEAR_REG		EQU		0AH
RTC_10_YEAR_REG		EQU		0BH
RTC_WEEK_REG		EQU		0CH
RTC_CTRLD_REG		EQU		0DH
RTC_CTRLE_REG		EQU		0EH
RTC_CTRLF_REG		EQU		0FH

;8253 config
SEL_COUNTER_0 		EQU 	00H
SEL_COUNTER_1 		EQU 	40H
SEL_COUNTER_2 		EQU 	80H
COUNTER_LATCHING 	EQU 	00H 
RL_MSB_ONLY      	EQU 	20H
RL_LSB_ONLY      	EQU 	10H
RL_LSB_THEN_MSB  	EQU 	30H
MODE_0 				EQU 	00H
MODE_1 				EQU 	02H
MODE_2 				EQU 	04H
MODE_3 				EQU 	06H
MODE_4 				EQU 	08H
MODE_5 				EQU 	0AH
BCD 				EQU 	01H
BIN 				EQU 	00H

TxRDY_MASK   		EQU 	04H
TxEMT_MASK          EQU     08H
RxRDY_MASK			EQU		01H	

; CF REGS
CFBASE              EQU     030H
CFREG0              EQU     CFBASE+0	;DATA PORT
CFREG1              EQU     CFBASE+1	;READ: ERROR CODE, WRITE: FEATURE
CFREG2              EQU     CFBASE+2	;NUMBER OF SECTORS TO TRANSFER
CFREG3              EQU     CFBASE+3	;SECTOR ADDRESS LBA 0 [0:7]
CFREG4              EQU     CFBASE+4	;SECTOR ADDRESS LBA 1 [8:15]
CFREG5              EQU     CFBASE+5	;SECTOR ADDRESS LBA 2 [16:23]
CFREG6              EQU     CFBASE+6	;SECTOR ADDRESS LBA 3 [24:27 (LSB)]
CFREG7              EQU     CFBASE+7	;READ: STATUS, WRITE: COMMAND

; DMA 8257 configuration
DMA_BASE			EQU		20H
DMA_CH0_ADDR		EQU		DMA_BASE+0
DMA_CH0_TC			EQU		DMA_BASE+1
DMA_CH1_ADDR		EQU		DMA_BASE+2
DMA_CH1_TC			EQU		DMA_BASE+3
DMA_CH2_ADDR		EQU		DMA_BASE+4
DMA_CH2_TC			EQU		DMA_BASE+5
DMA_CH3_ADDR		EQU		DMA_BASE+6
DMA_CH3_TC			EQU		DMA_BASE+7
DMA_MODE			EQU		DMA_BASE+8
DMA_STATUS			EQU		DMA_BASE+8

SCREEN_MAX_Y		EQU		24
SCREEN_MAX_X		EQU		10

; CP/M load address: the CCP. Must match CCP in CPM/bios.asm and the origins
; in CPM/Makefile.
LOAD_BASE			EQU		0D600H
BIOS_ADDR           EQU     LOAD_BASE+1600H

; MMU latch (PORT_74273): bits 0-3 = A16-A19 for 0000H-BFFFH, bits 4-7 for
; C000H-FFFFH. Segments 0-7 are the EPROM, 8-15 the RAM. All three values keep
; C000H-FFFFH in RAM segment 8.
MMU_ROM0            EQU     80H         ; 0000H-BFFFH = EPROM segment 0
MMU_ROM1            EQU     81H         ; 0000H-BFFFH = EPROM segment 1
MMU_RAM             EQU     88H         ; 0000H-BFFFH = RAM segment 8

; EPROM layout, used by the boot loader, the CP/M BIOS, the MP/M loader and
; CPM/mkrom.py, which builds the image (CPM/eprom.bin).
; Segment 0: the boot loader at 0000H, then
ROM_IMAGE           EQU     1000H       ; CP/M (CPM/cpm22.bin)
ROM_IMAGE_SIZE      EQU     2200H       ; up to SYSTEM_VARIABLES
ROM_MPMBOOT         EQU     3200H       ; MP/M loader (CPM/MPM/mpmboot_8080.asm)
ROM_MPMBOOT_SIZE    EQU     0400H
; Segment 1: MP/M as it is in memory when it starts; 0000H-3FFFH holds
; C000H-FFFFH, the rest is at its own address. MP/M must begin at ROM_MPM_LOW
; or higher: ROM_MPM_HDR is the header, and the RAM there is used for loading.
ROM_MPM_HDR         EQU     4000H       ; DB 'MPM', first page; DW checksum
ROM_MPM_LOW         EQU     4200H

MPMBOOT_ADDR        EQU     0C000H      ; where the MP/M loader runs
