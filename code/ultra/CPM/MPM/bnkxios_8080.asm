;**************************************************************
;*
;*  MP/M II banked XIOS (BNKXIOS) for the POLON 7880 (8080)
;*
;*  Assembled twice with the AS macro assembler (asl), at RELOC=0000H
;*  and RELOC=0100H; tools/mkspr.py turns the two images into
;*  BNKXIOS.SPR (page relocatable).  Only whole addresses and the high byte of
;*  addresses (ADDR >> 8) may depend on the origin.
;*
;*  Memory (74x273 latch at port E0H + 74x157, see the CPU board):
;*    latch bits 3..0 = A19..A16 for logical 0000H..BFFFH (bank area),
;*    latch bits 7..4 = A19..A16 for logical C000H..FFFFH (common area).
;*    A19 = 1 selects the 512K RAM, so 64K segment s (8..15) is RAM.
;*    The common area stays at segment 8, so latch = 88H + bank:
;*      bank 0 (88H): MP/M system bank, physical 80000H..8BFFFH
;*      bank n (88H + n, n = 1..NBANKS): user TPA, segment 8 + n
;*    The split at C000H is fixed by the hardware: COMMON must be C0H.
;*
;*  Interrupts: 8259 in 8080 CALL mode, auto EOI, level triggered; the
;*  vector table is in the common part of this XIOS.  One source is
;*  used, as the system tick and one-second flag:
;*    TICKSRC = 0: M6242B RTC, STD.P at 1/64 s on IR3 (TICKS = 64)
;*    TICKSRC = 1: SCN2681 counter/timer on IR2 (TICKS Hz)
;*  Consoles: SCN2681 channel A (console 0) and, with NCONS = 2,
;*  channel B (console 1), polled through XDOS function 131.
;*  Disks A:..D: are the four primary MBR partitions of the CF card,
;*  in the same format as the CP/M 2.2 BIOS (8 MB, 512-byte blocks
;*  as tracks of four 128-byte sectors, no reserved tracks).
;*
;**************************************************************

        cpu     8080
        page    0

        include "../../common/definitions.asm"

CR      equ     0DH
LF      equ     0AH

;--------------------------------------------------------------
; Build parameters (override with asl -D name=value)
;--------------------------------------------------------------
        ifndef  RELOC
RELOC   equ     0000H           ; assembly origin (0000H / 0100H)
        endif
        ifndef  NCONS
NCONS   equ     1               ; consoles: 1 = DUART A, 2 = DUART A + B
        endif
        ifndef  TICKSRC
TICKSRC equ     0               ; 0 = RTC on IR3, 1 = DUART timer on IR2
        endif
        ifndef  TICKS
TICKS   equ     64              ; system ticks per second
        endif
        ifndef  NBANKS
NBANKS  equ     7               ; user banks (memory segments 1..7)
        endif
        ifndef  COMMON
COMMON  equ     0C0H            ; common memory base page
        endif
        ifndef  BAUDB
BAUDB   equ     9600            ; DUART channel B baud rate (NCONS = 2)
        endif

        if      (NCONS < 1) || (NCONS > 2)
        error   "NCONS must be 1 or 2"
        endif
        if      COMMON <> 0C0H
        error   "COMMON must be C0H: the MMU splits the memory at C000H"
        endif
        if      (NBANKS < 1) || (NBANKS > 7)
        error   "NBANKS must be 1..7"
        endif
        if      (TICKSRC = 0) && (TICKS <> 64)
        error   "the RTC tick is 1/64 s: TICKS must be 64"
        endif
        if      (TICKSRC <> 0) && (TICKSRC <> 1)
        error   "TICKSRC must be 0 (RTC) or 1 (DUART timer)"
        endif

BANK0   equ     88H             ; latch: common = segment 8, bank 0 = segment 8

; DUART counter/timer in timer mode, clock X1/16 = 230400 Hz: the
; counter ready bit is set once per square wave period (2 x preload)
DUART_X1        equ     3686400
CT_PRELOAD      equ     DUART_X1 / 16 / 2 / TICKS
        if      TICKSRC = 1
        if      (CT_PRELOAD < 2) || (CT_PRELOAD > 0FFFFH)
        error   "DUART timer preload out of range: check TICKS"
        endif
        endif

; DUART channel B baud rate code (ACR bit 7 = 1: baud rate set 2)
        if      NCONS > 1
        switch  BAUDB
        case    1200
CSRB_CODE       equ     66H
        case    2400
CSRB_CODE       equ     88H
        case    4800
CSRB_CODE       equ     99H
        case    9600
CSRB_CODE       equ     0BBH
        case    19200
CSRB_CODE       equ     0CCH
        elsecase
        error   "BAUDB must be 1200, 2400, 4800, 9600 or 19200"
        endcase
        endif

TXMASK  equ     TxEMT_MASK      ; as the CP/M BIOS: wait for TxEMT

; 8259
PIC_ICW1        equ     1FH     ; + vector A7..A5: level, interval 4, single, ICW4
PIC_ICW4        equ     02H     ; 8080 mode, auto EOI
        if      TICKSRC = 0
TICK_IR         equ     3
        else
TICK_IR         equ     2
        endif
PIC_MASK        equ     0FFH & ~(1 << TICK_IR)

; M6242B control registers
RTC_CD_HOLD     equ     01H
RTC_CD_IRQ      equ     04H
RTC_CE_64HZ     equ     02H     ; t1 t0 = 00 (1/64 s), interrupt mode, unmasked
RTC_CF_RUNBITS  equ     0BH     ; TEST | STOP | RESET
RTC_CF_24H      equ     04H

; SCN2681
DUART_ACR_TIMER equ     0F0H    ; BRG set 2, C/T = timer, clock X1/16
DUART_IMR_CT    equ     08H     ; counter ready interrupt
DUART_ISR_CT    equ     08H

; XDOS functions and poll device numbers
XD_POLL         equ     131
XD_FLAGSET      equ     133
PLCO0           equ     0               ; console 0 output ready
PLCI0           equ     1               ; console 0 input ready
PLCO1           equ     2               ; console 1 output ready
PLCI1           equ     3               ; console 1 input ready
NPOLL           equ     2 * NCONS

; disks
NDISKS          equ     4
DSM_VAL         equ     4095            ; whole 8 MB, as in the CP/M 2.2 BIOS
ALVSIZ          equ     (DSM_VAL / 8) + 2

;**************************************************************
;*  BIOS / XIOS jump table (copied by GENSYS to the XIOSJMP TBL page)
;**************************************************************
        org     RELOC

        JMP     COMMONBASE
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
        JMP     SELMEMORY
        JMP     POLLDEVICE
        JMP     STARTCLOCK
        JMP     STOPCLOCK
        JMP     EXITREGION
        JMP     MAXCONSOLE
        JMP     SYSTEMINIT
        DB      0, 0, 0                 ; IDLE: none, XDOS idles by dispatching

;**************************************************************
;*
;*  B A N K E D   P A R T  (system bank 0 only)
;*
;*  The disk entry points are called by the banked BDOS with bank 0
;*  switched in.  Data moves to/from the caller's DMA buffer through
;*  XFER in common memory.
;*
;**************************************************************

HOME:   LXI     B, 0
SETTRK: MOV     L, C
        MOV     H, B
        SHLD    SEKTRK
        RET

SETSEC: MOV     L, C
        MOV     H, B
        SHLD    SEKSEC
        RET

SECTRAN:
        MOV     H, B                    ; no skew
        MOV     L, C
        RET

SETDMA: MOV     A, B
        ANA     C
        INR     A
        JZ      SETDMA_FLUSH            ; BC = FFFFH: flush buffers
        MOV     L, C
        MOV     H, B
        SHLD    DMAADR
        RET
SETDMA_FLUSH:
        CALL    FLUSH
        ORA     A
        RZ
        POP     H                       ; error: drop our return address
        MVI     A, 1                    ; and return the error code
        RET

; C = drive.  Returns HL = DPH, or 0000H for a missing drive.
SELDSK: LXI     H, 0
        MOV     A, C
        CPI     NDISKS
        RNC
        STA     SEKDSK
        CALL    PARTPTR                 ; HL -> partition start LBA
        MOV     A, M
        INX     H
        ORA     M
        INX     H
        ORA     M
        INX     H
        ORA     M
        LXI     H, 0
        RZ                              ; no such partition
        LDA     SEKDSK
        MOV     L, A
        DAD     H
        DAD     H
        DAD     H
        DAD     H
        LXI     D, DPBASE
        DAD     D
        RET

READ:   CALL    SEKLBA
        CALL    GETBLK
        ORA     A
        JNZ     RWERR
        CALL    SECOFF                  ; HL -> sector in BLKDAT
        XCHG
        LHLD    DMAADR
        XCHG                            ; DE -> user DMA
        CALL    XFER                    ; BLKDAT -> user DMA
        XRA     A
        RET
RWERR:  MVI     A, 1
        RET

; C = 0 deferred, 1 immediate (directory), 2 deferred first sector of
; a new block, 3 immediate first sector of a new block
WRITE:  MOV     A, C
        STA     WRTYPE
        CALL    SEKLBA
        LDA     WRTYPE
        CPI     2
        JNC     WR_NEW
WR_OLD: CALL    GETBLK                  ; pre-read the 512-byte block
        ORA     A
        JNZ     RWERR
WR_COPY:
        CALL    SECOFF
        XCHG                            ; DE -> sector in BLKDAT
        LHLD    DMAADR
        CALL    XFER                    ; user DMA -> BLKDAT
        MVI     A, 1
        STA     DIRTY
        LDA     WRTYPE
        ANI     1
        RZ                              ; deferred: done (A = 0)
        CALL    FLUSH                   ; immediate: write it now
        ORA     A
        RZ
        JMP     RWERR
; C = 2/3: the write allocated a new 2K block. Only its first record
; proves that nothing of the block is on the card yet (CP/M 2.2's BDOS 40
; zero-fills the block, then writes its record with C = 2), so any other
; record takes the normal pre-read path.
WR_NEW: LDA     SEKSEC
        ANI     3
        JNZ     WR_OLD                  ; not the first record of a CF block
        LDA     SEKTRK
        SUI     DPB_OFF & 0FFH
        ANI     BLS_CF - 1
        JNZ     WR_OLD                  ; not the first CF block of a 2K block
        CALL    BUFHIT                  ; block already buffered?
        JZ      WR_COPY
        CALL    FLUSH                   ; write back the old block
        ORA     A
        JNZ     RWERR
        LXI     H, BLKDAT               ; a new block holds no data yet:
        LXI     B, 512                  ; no pre-read
WR_FILL:
        MVI     M, 0E5H
        INX     H
        DCX     B
        MOV     A, B
        ORA     C
        JNZ     WR_FILL
        CALL    SETBUF
        JMP     WR_COPY

; HL -> PARTADDR[SEKDSK]
PARTPTR:
        LDA     SEKDSK
        ADD     A
        ADD     A
        MOV     E, A
        MVI     D, 0
        LXI     H, PARTADDR
        DAD     D
        RET

; LBA = partition start + track
SEKLBA: CALL    PARTPTR
        XCHG                            ; DE -> partition start LBA
        LHLD    SEKTRK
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
        RET

; HL -> 128-byte sector (SEKSEC & 3) inside BLKDAT, BC = 128
SECOFF: LDA     SEKSEC
        ANI     3
        RRC                             ; bit 0 -> bit 7, bit 1 -> bit 0
        MOV     L, A
        ANI     80H
        MOV     E, A                    ; offset low byte: (sector & 1) * 128
        MOV     A, L
        ANI     01H
        MOV     D, A                    ; offset high byte: sector >> 1
        LXI     H, BLKDAT
        DAD     D
        LXI     B, 128
        RET

; Z if BLKDAT holds block LBA
BUFHIT: LDA     BUFVAL
        ORA     A
        JZ      BUFHIT_NO
        LXI     H, LBA
        LXI     D, BUFLBA
        MVI     B, 4
BUFHIT1:
        LDAX    D
        CMP     M
        RNZ
        INX     H
        INX     D
        DCR     B
        JNZ     BUFHIT1
        RET                             ; Z
BUFHIT_NO:
        INR     A                       ; NZ
        RET

; BLKDAT now holds block LBA
SETBUF: LHLD    LBA
        SHLD    BUFLBA
        LHLD    LBA + 2
        SHLD    BUFLBA + 2
        MVI     A, 1
        STA     BUFVAL
        RET

; make BLKDAT hold block LBA.  A = 0 ok, 1 error
GETBLK: CALL    BUFHIT
        MVI     A, 0
        RZ
        CALL    FLUSH
        ORA     A
        RNZ
        STA     BUFVAL                  ; A = 0: buffer invalid while reading
        LXI     H, LBA
        CALL    CFRDBLK
        ORA     A
        RNZ
        CALL    SETBUF
        XRA     A
        RET

; write back a dirty buffer.  A = 0 ok, 1 error (buffer stays dirty)
FLUSH:  LDA     BUFVAL
        ORA     A
        RZ
        LDA     DIRTY
        ORA     A
        RZ
        LXI     H, BUFLBA
        CALL    CFWRBLK
        ORA     A
        RNZ
        STA     DIRTY
        RET

; read the MBR, take the start LBAs of the four primary partitions.
; A partition under 16384 sectors (8 MB) counts as missing: the BDOS
; would write past its end.
; A = 0 ok, 1 no valid MBR (no drives then)
READMBR:
        LXI     H, PARTADDR
        MVI     B, 16
READMBR0:
        MVI     M, 0
        INX     H
        DCR     B
        JNZ     READMBR0
        LXI     H, ZEROLBA
        CALL    CFRDBLK
        ORA     A
        JNZ     READMBR_BAD
        LDA     BLKDAT + 510
        CPI     55H
        JNZ     READMBR_BAD
        LDA     BLKDAT + 511
        CPI     0AAH
        JNZ     READMBR_BAD
        LXI     H, BLKDAT + 446 + 8     ; first partition, start LBA
        LXI     D, PARTADDR
        MVI     B, 4
READMBR1:
        MVI     C, 4
READMBR2:
        MOV     A, M
        STAX    D
        INX     H
        INX     D
        DCR     C
        JNZ     READMBR2
        INX     H                       ; HL -> size, bits 8-15
        MOV     A, M
        INX     H
        CPI     40H                     ; 4000H sectors = 8 MB
        JNC     READMBR3
        MOV     A, M
        INX     H
        ORA     M
        DCX     H
        JNZ     READMBR3
        PUSH    H                       ; too small: clear the start LBA
        LXI     H, -4
        DAD     D
        MVI     M, 0
        INX     H
        MVI     M, 0
        INX     H
        MVI     M, 0
        INX     H
        MVI     M, 0
        POP     H
READMBR3:
        PUSH    D
        LXI     D, 10                   ; to the next partition entry
        DAD     D
        POP     D
        DCR     B
        JNZ     READMBR1
        XRA     A
        RET
READMBR_BAD:
        MVI     A, 1
        RET

        include "cf_mpm.asm"

; banked data
ZEROLBA:        DB      0, 0, 0, 0
PARTADDR:       DS      16              ; partition start LBAs, A..D
SEKDSK:         DB      0
SEKTRK:         DW      0
SEKSEC:         DW      0
DMAADR:         DW      0080H
WRTYPE:         DB      0
LBA:            DS      4               ; block wanted
BUFLBA:         DS      4               ; block in BLKDAT
BUFVAL:         DB      0               ; BLKDAT valid
DIRTY:          DB      0               ; BLKDAT modified, not written

; allocation vectors (used by the banked BDOS only)
ALV0:           DS      ALVSIZ
ALV1:           DS      ALVSIZ
ALV2:           DS      ALVSIZ
ALV3:           DS      ALVSIZ

;**************************************************************
;*
;*  C O M M O N   P A R T  (must end up at or above COMMON*256;
;*  GENSYS checks it)
;*
;**************************************************************

COMMONBASE:
        JMP     COLDSTART
SWTUSER:        JMP     $-$             ; filled in by GENSYS
SWTSYS:         JMP     $-$
PDISP:          JMP     $-$
XDOS:           JMP     $-$
SYSDAT:         DW      $-$

COLDSTART:
WBOOT:  MVI     C, 0                    ; terminate process
        JMP     XDOS

;--------------------------------------------------------------
; Character I/O.  D = console number.
;--------------------------------------------------------------
CONST:  MOV     A, D
        ORA     A
        JZ      PTSTI0
        if      NCONS > 1
        DCR     A
        JZ      PTSTI1
        endif
NOTRDY: XRA     A
        RET

CONIN:  MOV     A, D
        ORA     A
        JZ      CONIN0
        if      NCONS > 1
        DCR     A
        JZ      CONIN1
        endif
        MVI     A, 1AH                  ; no such console: EOF
        RET
CONIN0: MVI     C, XD_POLL
        MVI     E, PLCI0
        CALL    XDOS                    ; wait for a character
        IN      SCC2681_RHRA
        ANI     7FH
        RET
        if      NCONS > 1
CONIN1: MVI     C, XD_POLL
        MVI     E, PLCI1
        CALL    XDOS
        IN      SCC2681_RHRB
        ANI     7FH
        RET
        endif

CONOUT: MOV     A, D
        ORA     A
        JZ      CONOUT0
        if      NCONS > 1
        DCR     A
        JZ      CONOUT1
        endif
        RET
CONOUT0:
        IN      SCC2681_SRA
        ANI     TXMASK
        JNZ     CONOUT0S
        PUSH    B
        MVI     C, XD_POLL
        MVI     E, PLCO0
        CALL    XDOS                    ; wait until the transmitter is free
        POP     B
        JMP     CONOUT0
CONOUT0S:
        MOV     A, C
        OUT     SCC2681_THRA
        RET
        if      NCONS > 1
CONOUT1:
        IN      SCC2681_SRB
        ANI     TXMASK
        JNZ     CONOUT1S
        PUSH    B
        MVI     C, XD_POLL
        MVI     E, PLCO1
        CALL    XDOS
        POP     B
        JMP     CONOUT1
CONOUT1S:
        MOV     A, C
        OUT     SCC2681_THRB
        RET
        endif

LIST:
PUNCH:  RET
READER: MVI     A, 1AH
        RET
LISTST: XRA     A
        RET

;--------------------------------------------------------------
; POLLDEVICE: C = device.  A = 0FFH ready, 00H not ready.
; Called from the dispatcher: must not enable interrupts.
;--------------------------------------------------------------
POLLDEVICE:
        MOV     A, C
        CPI     NPOLL
        JNC     NOTRDY
        ORA     A
        JZ      PTSTO0
        DCR     A
        JZ      PTSTI0
        if      NCONS > 1
        DCR     A
        JZ      PTSTO1
        JMP     PTSTI1
        endif
PTSTO0: IN      SCC2681_SRA
        ANI     TXMASK
        JMP     READY
PTSTI0: IN      SCC2681_SRA
        ANI     RxRDY_MASK
        JMP     READY
        if      NCONS > 1
PTSTO1: IN      SCC2681_SRB
        ANI     TXMASK
        JMP     READY
PTSTI1: IN      SCC2681_SRB
        ANI     RxRDY_MASK
        endif
READY:  RZ
        MVI     A, 0FFH
        RET

;--------------------------------------------------------------
; SELMEMORY: BC -> memory descriptor (base, size, attrib, bank).
; Called with interrupts disabled; must not enable them.
;--------------------------------------------------------------
SELMEMORY:
        LXI     H, 3
        DAD     B
        MOV     A, M                    ; bank
SELBANK:                                ; A = bank number; keeps BC, DE, HL
        ANI     07H
        ORI     BANK0                   ; segment 8 + bank, common at 8
        OUT     PORT_74273
        RET

STARTCLOCK:
        MVI     A, 0FFH
        STA     TICKN
        RET

STOPCLOCK:
        XRA     A
        STA     TICKN
        RET

; enable interrupts unless an interrupt handler is running
EXITREGION:
        LDA     PREEMP
        ORA     A
        RNZ
        EI
        RET

MAXCONSOLE:
        MVI     A, NCONS
        RET

;--------------------------------------------------------------
; Move C bytes (1..255; always 128 here) HL -> DE with the calling
; process's bank selected (one side is the user's DMA buffer, the
; other BLKDAT, in common).
;--------------------------------------------------------------
XFER:   PUSH    H
        PUSH    D
        PUSH    B
        CALL    SWTUSER
        POP     B
        POP     D
        POP     H
XFER1:  MOV     A, M
        STAX    D
        INX     H
        INX     D
        DCR     C
        JNZ     XFER1
        JMP     SWTSYS

;--------------------------------------------------------------
; SYSTEMINIT: called once, interrupts disabled, bank 0 selected.
;   C  = debugger restart number
;   DE = debugger entry point
;   HL = BIOS direct jump table address
;--------------------------------------------------------------
SYSTEMINIT:
        SHLD    SI_HL
        XCHG
        SHLD    SI_DE
        MOV     A, C
        STA     SI_RST

        ; base page of every user bank: JMP to the BIOS at 0000H and the
        ; debugger restart
        MVI     B, 1
SI_BANK:
        MOV     A, B
        CALL    SELBANK
        MVI     A, 0C3H
        STA     0000H
        LHLD    SI_HL
        SHLD    0001H
        LDA     SI_RST
        ANI     07H
        JZ      SI_NORST
        ADD     A
        ADD     A
        ADD     A
        MOV     L, A
        MVI     H, 0
        MVI     M, 0C3H
        INX     H
        XCHG
        LHLD    SI_DE
        XCHG
        MOV     M, E
        INX     H
        MOV     M, D
SI_NORST:
        INR     B
        MOV     A, B
        CPI     NBANKS + 1
        JC      SI_BANK
        XRA     A
        CALL    SELBANK

        if      NCONS > 1
        CALL    INITDUARTB
        endif

        ; disks
        XRA     A
        STA     BUFVAL
        STA     DIRTY
        CALL    READMBR
        ORA     A
        JZ      SI_MBROK
        LXI     H, MSG_NOMBR
        CALL    PUTS0
SI_MBROK:

        ; 8259: vectors in common memory (MP/M's system data page now
        ; covers FFE0H, where the boot loader put them), only the tick
        ; source unmasked
        MVI     A, (VECTAB & 0E0H) | PIC_ICW1
        OUT     PIC_8259_LOW
        MVI     A, VECTAB >> 8
        OUT     PIC_8259_HIGH           ; ICW2
        MVI     A, PIC_ICW4
        OUT     PIC_8259_HIGH
        MVI     A, PIC_MASK
        OUT     PIC_8259_HIGH           ; OCW1

        ; tick source: start it, then check that it ticks (about 1.5 s
        ; at most; one tick is 1/TICKS s)
        CALL    TICKSTART
        LXI     D, 0
SI_TICKW:
        CALL    TICKSEEN
        JNZ     SI_TICKOK
        DCX     D
        MOV     A, D
        ORA     E
        JNZ     SI_TICKW
        LXI     H, MSG_NOTICK
        CALL    PUTS0
SI_TICKOK:
        CALL    TICKACK

        LXI     H, MSG_SIGNON
        JMP     PUTS0                   ; MP/M enables interrupts on return

; polled string output on console 0 (used before MP/M runs only)
PUTS0:  MOV     A, M
        ORA     A
        RZ
        MOV     C, A
PUTS0W: IN      SCC2681_SRA
        ANI     TXMASK
        JZ      PUTS0W
        MOV     A, C
        OUT     SCC2681_THRA
        INX     H
        JMP     PUTS0

        if      NCONS > 1
; DUART channel B: 8N1, BAUDB, as the CP/M BIOS sets up channel A
; (ACR, shared by both channels, already selects baud rate set 2)
INITDUARTB:
        MVI     A, 20H                  ; reset receiver
        OUT     SCC2681_CRB
        MVI     A, 30H                  ; reset transmitter
        OUT     SCC2681_CRB
        MVI     A, 10H                  ; reset MR pointer
        OUT     SCC2681_CRB
        MVI     A, 13H                  ; MR1B: 8 bits, no parity
        OUT     SCC2681_MR1B
        MVI     A, 07H                  ; MR2B: 1 stop bit, no CTS
        OUT     SCC2681_MR2B
        MVI     A, CSRB_CODE
        OUT     SCC2681_CSRB
        MVI     A, 05H                  ; enable Tx and Rx
        OUT     SCC2681_CRB
        RET
        endif

;--------------------------------------------------------------
; Tick source.  TICKSTART starts it, TICKSEEN returns NZ when a tick
; is pending, TICKACK clears the pending tick (and the interrupt).
; TICKACK destroys A only.
;--------------------------------------------------------------
        if      TICKSRC = 0
TICKSTART:
        ; the 1/64 s signal needs a running clock: clear TEST, STOP and
        ; RESET (they are only left set by an unfinished time setting)
        IN      RTC_CTRLF_REG
        ANI     RTC_CF_RUNBITS
        JZ      TICKST1
        IN      RTC_CTRLF_REG
        ANI     RTC_CF_24H
        OUT     RTC_CTRLF_REG
TICKST1:
        MVI     A, RTC_CE_64HZ
        OUT     RTC_CTRLE_REG
        JMP     TICKACK
TICKSEEN:
        IN      RTC_CTRLD_REG
        ANI     RTC_CD_IRQ
        RET
TICKACK:
        IN      RTC_CTRLD_REG           ; IRQ FLAG = 0 ends STD.P; keep
        ANI     RTC_CD_HOLD             ; HOLD as a program may have set it
        OUT     RTC_CTRLD_REG
        RET
        else
TICKSTART:
        MVI     A, CT_PRELOAD >> 8
        OUT     SCC2681_CRUR            ; counter/timer upper
        MVI     A, CT_PRELOAD & 0FFH
        OUT     SCC2681_CTLR            ; counter/timer lower
        MVI     A, DUART_ACR_TIMER
        OUT     SCC2681_ACR
        MVI     A, DUART_IMR_CT
        OUT     SCC2681_IMR
        IN      SCC2681_START_CNT
        JMP     TICKACK
TICKSEEN:
        IN      SCC2681_ISR
        ANI     DUART_ISR_CT
        RET
TICKACK:
        IN      SCC2681_STOP_CNT        ; timer mode: clears ISR[3] only
        RET
        endif

;--------------------------------------------------------------
; Tick interrupt: flag #1 every tick while a process is delayed,
; flag #2 once a second, then force a dispatch.  Uses no more of the
; interrupted stack than the interrupt itself plus PSW.
;--------------------------------------------------------------
TICKINT:
        SHLD    SVDHL
        POP     H
        SHLD    SVDRET                  ; interrupted PC
        PUSH    PSW
        LXI     H, 0
        DAD     SP
        SHLD    SVDSP
        LXI     SP, INTSTK
        PUSH    D
        PUSH    B
        CALL    TICKACK                 ; drop the request (level triggered)
        MVI     A, 0FFH
        STA     PREEMP
        LDA     TICKN
        ORA     A
        JZ      TICKINT1
        MVI     C, XD_FLAGSET
        MVI     E, 1
        CALL    XDOS
TICKINT1:
        LXI     H, CNTSEC
        DCR     M
        JNZ     TICKINT2
        MVI     M, TICKS
        MVI     C, XD_FLAGSET
        MVI     E, 2
        CALL    XDOS
TICKINT2:
        XRA     A
        STA     PREEMP
        POP     B
        POP     D
        LHLD    SVDSP
        SPHL
        POP     PSW
        LHLD    SVDRET
        PUSH    H                       ; return to the interrupted code
        LHLD    PDISP + 1
        PUSH    H                       ; ... through the dispatcher
        LHLD    SVDHL
        RET                             ; interrupts are enabled by PDISP

; any other (masked or spurious) 8259 request
BADINT: EI
        RET

;--------------------------------------------------------------
; common data
;--------------------------------------------------------------
MSG_SIGNON:
        DB      CR, LF, "POLON 7880 MP/M II XIOS", CR, LF, 0
MSG_NOMBR:
        DB      CR, LF, "XIOS: no partition table on the CF card", CR, LF, 0
MSG_NOTICK:
        if      TICKSRC = 0
        DB      CR, LF, "XIOS: no tick from the RTC (STD.P, IR3)", CR, LF, 0
        else
        DB      CR, LF, "XIOS: no tick from the DUART timer", CR, LF, 0
        endif

TICKN:  DB      0                       ; a process is on the delay list
PREEMP: DB      0                       ; interrupt handler running
CNTSEC: DB      TICKS                   ; ticks until the next second
SVDHL:  DW      0
SVDRET: DW      0
SVDSP:  DW      0
SI_HL:  DW      0
SI_DE:  DW      0
SI_RST: DB      0

; interrupt stack (the XDOS flag set call runs on it)
        DS      64
INTSTK:

; 8259 vector table: interval 4, 32-byte aligned (the 8259 CALLs
; VECTAB + 4 * IR)
        align   32
VECTAB:
IRN     set     0
        rept    8
        if      IRN = TICK_IR
        JMP     TICKINT
        else
        JMP     BADINT
        endif
        NOP
IRN     set     IRN + 1
        endm

; disk parameter headers and block (must be in common memory)
DPBASE: DW      0, 0, 0, 0, DIRBUF, DPBLK, 0, ALV0
        DW      0, 0, 0, 0, DIRBUF, DPBLK, 0, ALV1
        DW      0, 0, 0, 0, DIRBUF, DPBLK, 0, ALV2
        DW      0, 0, 0, 0, DIRBUF, DPBLK, 0, ALV3

DPB_OFF equ     0                       ; reserved tracks: none
BLS_CF  equ     2048 / 512              ; CF blocks (tracks) per 2K block

DPBLK:  DW      4                       ; SPT: 4 x 128 bytes per 512-byte block
        DB      4                       ; BSH  (BLS = 2048)
        DB      15                      ; BLM
        DB      0                       ; EXM
        DW      DSM_VAL                 ; DSM
        DW      511                     ; DRM
        DB      0FFH                    ; AL0
        DB      00H                     ; AL1
        DW      8000H                   ; CKS: permanent drive, no checking
        DW      DPB_OFF                 ; OFF: reserved tracks

DIRBUF: DS      128                     ; directory buffer
BLKDAT: DS      512                     ; CF block buffer

; p2bin only writes bytes up to the last one assembled: end with an
; assembled byte so that DIRBUF and BLKDAT are part of the module size
; (GENSYS places the next module directly above this one).
XIOS_END:
        DB      0

        end
