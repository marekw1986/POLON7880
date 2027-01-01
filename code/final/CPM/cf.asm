; ---------------------------------------------------------------------------
; cf_8080.asm - CompactFlash driver for 8080 CP/M BIOS
;
; Changes vs original:
;
; NEW VARIABLE:
;   DEFERREDWR DS 1  - dirty-buffer flag. Set to 1 when BLKDAT has been
;   modified by a deferred (C=0) write but not yet physically written to
;   the CF card. Must also be initialised to 0 in CFVAR_INIT in bios.asm.
;
; CFRSECT_WITH_CACHE_PERFORM:
;   Flushes a pending deferred write (CFFLUSHDEFFERED) before evicting
;   BLKDAT for a new LBA.
;   Without this, a dirty buffer would be silently overwritten by the
;   incoming read, losing the deferred write permanently.
;
; NEW - CFSWAPLBA:
;   Atomically swaps CFLBAx <-> PCFLBAx. Required by the flush-before-
;   evict logic: we must write using the OLD (dirty block's) LBA while
;   CFLBAx currently holds the NEW (wanted) LBA.
;
; NEW - CFFLUSHDEFFERED:
;   The only flush: writes BLKDAT to the dirty block's LBA (PCFLBAx).
;   Called by CFRSECT_WITH_CACHE on a cache miss, by BIOS_WBOOT_PROC before
;   reloading CCP, and by BIOS_WRITE before BLKDAT is reused for a new block.
;   Returns A=0 on success or if nothing needed flushing.
;   Returns A<>0 on write failure; DEFERREDWR is left set on failure so
;   the dirty block is not silently treated as safely committed.
; ---------------------------------------------------------------------------

; ---------------------------------------------------------------------------
; Variables - these live in the data area alongside BLKDAT, CFLBAx etc.
; Add DEFERREDWR to the existing variable block in your data section.
; ---------------------------------------------------------------------------
; PARTADDR    DS   16
; BLKDAT      DS   512
; BLKENDL     DS   1
; CFVAL       DS   1
; CFLBA3      DS   1
; CFLBA2      DS   1
; CFLBA1      DS   1
; CFLBA0      DS   1
; PCFLBA3     DS   1
; PCFLBA2     DS   1
; PCFLBA1     DS   1
; PCFLBA0     DS   1
DEFERREDWR  DS   1          ; NEW: 1 = BLKDAT is dirty, physical write pending

; ---------------------------------------------------------------------------
; CFWAIT - wait until CF card is not busy
; ---------------------------------------------------------------------------
CFWAIT:
        IN CFREG7
        ANI 80H                         ;MASK OUT BUSY FLAG
        JNZ CFWAIT
        RET

; ---------------------------------------------------------------------------
; CFCHERR - check CF error register
; Returns A=0 if no error, A=error code otherwise
; ---------------------------------------------------------------------------
CFCHERR:
        IN CFREG7
        ANI 01H                         ;MASK OUT ERROR BIT
        JZ CFNERR
        IN CFREG1
        RET
CFNERR:
        XRA A
        RET

; ---------------------------------------------------------------------------
; CFREAD - read bytes from CF data register into memory at DE
; Reads until DRQ deasserts
; ---------------------------------------------------------------------------
CFREAD:
        CALL CFWAIT
        IN CFREG7
        ANI 08H                         ;FILTER OUT DRQ
        JZ CFREADE
        IN CFREG0                       ;READ DATA BYTE
        STAX D
        INX D
        JMP CFREAD
CFREADE:
        RET

; ---------------------------------------------------------------------------
; CFWRITE - write bytes from memory at DE to CF data register
; Writes until DRQ deasserts
; ---------------------------------------------------------------------------
CFWRITE:
        CALL CFWAIT
        IN CFREG7
        ANI 08H                         ;FILTER OUT DRQ
        JZ CFWRITEE
        LDAX D
        OUT CFREG0
        INX D
        JMP CFWRITE
CFWRITEE:
        RET

; ---------------------------------------------------------------------------
; CFSLBA - load CFLBAx variables into CF LBA registers
; ---------------------------------------------------------------------------
CFSLBA:
        LDA CFLBA0                      ;LBA 0
        OUT CFREG3
        LDA CFLBA1                      ;LBA 1
        OUT CFREG4
        LDA CFLBA2                      ;LBA 2
        OUT CFREG5
        LDA CFLBA3                      ;LBA 3
        ANI 0FH                         ;FILTER OUT LBA BITS
        ORI 0E0H                        ;MODE LBA, MASTER DEV
        OUT CFREG6
        RET

; ---------------------------------------------------------------------------
; CFRSECT - read single sector
; CFLBAx must be set before calling. Destination address in DE.
; ---------------------------------------------------------------------------
CFRSECT:
        CALL CFSLBA                     ;SET LBA
        MVI A, 01H
        OUT CFREG2                      ;READ ONE SECTOR
        CALL CFWAIT
        MVI A, 20H                      ;READ SECTOR COMMAND
        OUT CFREG7
        CALL CFREAD
        CALL CFCHERR
        RET

; ---------------------------------------------------------------------------
; CFRSECT_WITH_CACHE - read single sector into BLKDAT, with caching.
; CFLBAx must be set to the wanted LBA before calling.
; Returns A=0 on success (including cache hit), A<>0 on error.
;
; Cache hit (CFVAL=1 and CFLBAx==PCFLBAx): returns immediately, no card I/O.
; Cache miss: flushes dirty buffer if DEFERREDWR=1 (CFFLUSHDEFFERED, which
;   writes to the old PCFLBAx), then reads the new sector from the card.
; ---------------------------------------------------------------------------
CFRSECT_WITH_CACHE:
        LDA CFVAL                       ; is there valid data in buffer?
        ORA A
        JZ CFRSECT_WITH_CACHE_PERFORM   ; no: must read
        LXI H, CFLBA3                   ; yes: check if LBA matches
        LXI D, PCFLBA3
        CALL IS32BIT_EQUAL
        ORA A
        JZ CFRSECT_WITH_CACHE_PERFORM   ; LBA changed: must read (and flush first)
        ; Cache hit - buffer already holds the right block
        XRA A                           ; A=0: no error
        RET

CFRSECT_WITH_CACHE_PERFORM:
        ; Write out a pending deferred block before BLKDAT is reused
        CALL CFFLUSHDEFFERED
        ORA A
        JNZ CFRSECT_WITH_CACHE_BAD      ; still dirty, BLKDAT untouched
CFRSECT_WITH_CACHE_PERFORM1:
        ; Read new block from card into BLKDAT
        CALL CFSLBA                     ;SET LBA (new wanted LBA now in CFLBA)
        MVI A, 01H
        OUT CFREG2                      ;READ ONE SECTOR
        CALL CFWAIT
        MVI A, 20H                      ;READ SECTOR COMMAND
        OUT CFREG7
        LXI D, BLKDAT
        CALL CFREAD
        CALL CFCHERR
        ORA A                           ; A=0: good read
        JNZ CFRSECT_WITH_CACHE_BAD
        PUSH PSW
        MVI A, 01H
        STA CFVAL                       ; buffer is now valid
        CALL CFUPDPLBA                  ; PCFLBA = CFLBA (record what's in buffer)
        POP PSW
        RET
CFRSECT_WITH_CACHE_BAD:
        PUSH PSW
        XRA A
        STA CFVAL                       ; invalidate buffer on any error
        POP PSW
        RET

; ---------------------------------------------------------------------------
; CFWSECT - write single sector from BLKDAT to card
; CFLBAx must be set before calling.
; Returns A=0 on success, A<>0 on error.
; ---------------------------------------------------------------------------
CFWSECT:
        CALL CFSLBA                     ;SET LBA
        MVI A, 01H
        OUT CFREG2                      ;WRITE ONE SECTOR
        CALL CFWAIT
        MVI A, 30H                      ;WRITE SECTOR COMMAND
        OUT CFREG7
        CALL CFWRITE
        CALL CFCHERR
        RET

; ---------------------------------------------------------------------------
; CFGETMBR - read MBR (LBA 0) into BLKDAT
; Returns A=0 on success, A<>0 on error.
; ---------------------------------------------------------------------------
CFGETMBR:
        XRA A
        OUT CFREG3                      ;LBA 0
        OUT CFREG4                      ;LBA 1
        OUT CFREG5                      ;LBA 2
        MVI A, 0E0H
        OUT CFREG6                      ;MODE LBA, MASTER DEV
        MVI A, 01H
        OUT CFREG2                      ;READ ONE SECTOR
        CALL CFWAIT
        MVI A, 20H                      ;READ SECTOR COMMAND
        OUT CFREG7
        LXI D, BLKDAT
        CALL CFREAD
        CALL CFCHERR
        RET

; ---------------------------------------------------------------------------
; CFLDPARTADDR - parse partition table from MBR already in BLKDAT
; Call CFGETMBR first. Loads LBA start addresses for 4 partitions
; into PARTADDR table (16 bytes, 4 bytes per partition, little-endian).
; ---------------------------------------------------------------------------
CFLDPARTADDR:
        LXI D, BLKDAT+446+8             ; start address in the first entry
        LXI H, PARTADDR
        MVI C, 4                        ; 4 partitions
CFLDPART_LOOP:
        PUSH D
        MVI B, 4
CFLDPART_COPY:
        LDAX D
        MOV M, A
        INX D
        INX H
        DCR B
        JNZ CFLDPART_COPY
        INX D                           ; DE = size, bits 8-15
        LDAX D
        CPI 40H                         ; 4000H sectors = 8 MB
        JNC CFLDPART_NEXT
        INX D
        LDAX D
        MOV B, A
        INX D
        LDAX D
        ORA B
        JNZ CFLDPART_NEXT
        ; Too small: the BDOS would write past its end. Clear the start
        ; address, so that SELDSK treats the partition as missing.
        PUSH H
        MVI B, 4
CFLDPART_CLEAR:
        DCX H
        MVI M, 00H
        DCR B
        JNZ CFLDPART_CLEAR
        POP H
CFLDPART_NEXT:
        POP D
        MVI A, 16                       ; next partition table entry
        ADD E
        MOV E, A
        JNC CFLDPART_NC
        INR D
CFLDPART_NC:
        DCR C
        JNZ CFLDPART_LOOP
        RET

; ---------------------------------------------------------------------------
; CFUPDPLBA - copy CFLBAx to PCFLBAx
; Records which block is currently resident in BLKDAT.
; Clobbers A only.
; ---------------------------------------------------------------------------
CFUPDPLBA:
        LDA CFLBA3
        STA PCFLBA3
        LDA CFLBA2
        STA PCFLBA2
        LDA CFLBA1
        STA PCFLBA1
        LDA CFLBA0
        STA PCFLBA0
        RET

; ---------------------------------------------------------------------------
; CFSWAPLBA - swap CFLBAx <-> PCFLBAx
; Used by CFRSECT_WITH_CACHE_PERFORM to temporarily install the old (dirty)
; LBA into CFLBAx for CFWSECT, then swap back to the new wanted LBA.
; Clobbers A and B only.
; ---------------------------------------------------------------------------
CFSWAPLBA:
        LDA CFLBA0
        MOV B, A
        LDA PCFLBA0
        STA CFLBA0
        MOV A, B
        STA PCFLBA0

        LDA CFLBA1
        MOV B, A
        LDA PCFLBA1
        STA CFLBA1
        MOV A, B
        STA PCFLBA1

        LDA CFLBA2
        MOV B, A
        LDA PCFLBA2
        STA CFLBA2
        MOV A, B
        STA PCFLBA2

        LDA CFLBA3
        MOV B, A
        LDA PCFLBA3
        STA CFLBA3
        MOV A, B
        STA PCFLBA3
        RET

; ---------------------------------------------------------------------------
; CFFLUSHDEFFERED - write the deferred block (if any) to the card
; The block in BLKDAT belongs to PCFLBAx, which may differ from CFLBAx
; (the current request), so swap them for the write and swap back.
; Returns A=0 on success (or nothing to do). On error DEFERREDWR stays set,
; so the data is not lost and the next flush retries it.
; CFVAL is not checked: an error path may clear it while data is pending.
; Clobbers A, B, D, E.
; ---------------------------------------------------------------------------
CFFLUSHDEFFERED:
        LDA DEFERREDWR
        ORA A
        RZ                              ; nothing pending (A=0)
        CALL CFSWAPLBA
        LXI D, BLKDAT
        CALL CFWSECT
        PUSH PSW
        CALL CFSWAPLBA                  ; restore, success or not
        POP PSW
        ORA A
        RNZ                             ; write failed: keep DEFERREDWR
        STA DEFERREDWR                  ; A = 0
        RET
