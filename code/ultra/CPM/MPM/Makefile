# MP/M II for the POLON 7880 (8080)
#
#   make            MPMLDR.COM, MPM.SYS (and SYSTEM.DAT), the EPROM loader
#   make image      mpm.img: disk for CP/M 2.2 and MP/M II, with the
#                   programs and games of the CP/M image (../poloncpm.img)
#   make rom        what ../eprom.bin needs: MPM.SYS and the EPROM loader
#   make test-image mpm-test.img: mpm.img plus hardware tests (MMUTEST, RAMTEST, CFTEST, PORTTEST)
#   make map        print the MP/M II memory map
#   make test       boot the image in the simulator (tools/sim) and check it
#   make fetch      download the DRI MP/M II V2.1 distribution
#   make clean      remove build results (keeps the download)
#   make distclean  also remove the download
#
# Tools: asl + p2bin (Macro Assembler AS), python3, curl, unzip,
#        cpmtools (mkfs.cpm, cpmcp, cpmchattr) for the disk image.
#
# The board settings below go into both the XIOS and MPM.SYS.  Override
# on the command line, e.g.  make NCONS=1 TICKSRC=duart; for the EPROM do
# that in the directory above, which passes them on.

TICKSRC ?= rtc                  # rtc: M6242B on IR3 (64 Hz); duart: SCN2681 timer on IR2
NCONS   ?= 2                    # consoles: 1 = DUART A, 2 = DUART A + B
BAUDB   ?= 9600                 # DUART channel B baud rate (channel A keeps the BIOS's)
NBANKS  ?= 7                    # user memory banks (48K TPA each)
RSPS    ?= ABORT SCHED SPOOL MPMSTAT

# the RTC can only tick at 64 Hz; the DUART timer at (nearly) any rate
ifeq ($(strip $(TICKSRC)),rtc)
TICKSRC_N := 0
TICKS     := 64
else ifeq ($(strip $(TICKSRC)),duart)
TICKSRC_N := 1
TICKS     ?= 50
else
$(error TICKSRC must be rtc or duart)
endif

COMMON  := C0                   # fixed by the MMU: 0000-BFFF banked, C000-FFFF common

empty :=
space := $(empty) $(empty)

DIST_URL := http://www.cpm.z80.de/download/mpm2dist.zip
DIST     := dist
BUILD    := build

ASL      := asl
P2BIN    := p2bin
PYTHON   := python3
DISKFMT  := polon-2k-8m-rom

XIOS_DEFS := NCONS=$(strip $(NCONS)),BAUDB=$(strip $(BAUDB)),TICKS=$(strip $(TICKS)),TICKSRC=$(TICKSRC_N),NBANKS=$(strip $(NBANKS)),COMMON=0$(strip $(COMMON))H

GENSYS_SET := --set consoles=$(strip $(NCONS)) --set ticks=$(strip $(TICKS)) \
	--set user_segments=$(strip $(NBANKS)) --set common_base=$(strip $(COMMON)) \
	--set "rsps=$(strip $(RSPS))"

# DRI modules that go into MPM.SYS
SYS_MODULES := RESBDOS.SPR XDOS.SPR BNKBDOS.SPR BNKXDOS.SPR TMP.SPR

# settings, so that changing one on the command line rebuilds
SETTINGS := $(BUILD)/settings.$(strip $(NCONS))-$(strip $(BAUDB))-$(strip $(TICKS))-$(TICKSRC_N)-$(strip $(NBANKS))-$(subst $(space),_,$(strip $(RSPS)))

.PHONY: all rom image test-image map fetch test test-wait test-1 test-2 clean distclean

all: rom MPMLDR.COM $(BUILD)/MMUTEST.COM $(BUILD)/RAMTEST.COM $(BUILD)/CFTEST.COM $(BUILD)/PORTTEST.COM

#--------------------------------------------------------------------------
# DRI distribution (MP/M II V2.1): GENSYS modules, MPMLDR.COM, utilities
#--------------------------------------------------------------------------
fetch: $(DIST)/.unpacked

$(DIST)/.unpacked:
	mkdir -p $(DIST)
	[ -f $(DIST)/mpm2dist.zip ] || curl -fsSL -o $(DIST)/mpm2dist.zip $(DIST_URL)
	cd $(DIST) && unzip -q -o mpm2dist.zip
	touch $@

$(addprefix $(DIST)/,$(SYS_MODULES) MPMLDR.COM): $(DIST)/.unpacked

$(BUILD):
	mkdir -p $(BUILD)

$(SETTINGS): | $(BUILD)
	rm -f $(BUILD)/settings.*
	touch $@

#--------------------------------------------------------------------------
# XIOS: two absolute assemblies (0000H and 0100H) -> BNKXIOS.SPR
#--------------------------------------------------------------------------
XIOS_SRC := bnkxios_8080.asm cf_mpm.asm ../../common/definitions.asm

$(BUILD)/bnkxios_%.bin: $(XIOS_SRC) $(SETTINGS)
	$(ASL) -q -cpu 8080 -D RELOC=0$*H,$(XIOS_DEFS) -L -OLIST $(BUILD)/bnkxios_$*.lst \
		-o $(BUILD)/bnkxios_$*.p bnkxios_8080.asm
	$(P2BIN) -q -l '$$00' $(BUILD)/bnkxios_$*.p $@

$(BUILD)/BNKXIOS.SPR: $(BUILD)/bnkxios_0000.bin $(BUILD)/bnkxios_0100.bin tools/mkspr.py
	$(PYTHON) tools/mkspr.py $(BUILD)/bnkxios_0000.bin $(BUILD)/bnkxios_0100.bin $@

#--------------------------------------------------------------------------
# EPROM loader: starts the MP/M image in the EPROM (see ../mkrom.py)
#--------------------------------------------------------------------------
rom: MPM.SYS $(BUILD)/mpmboot.bin

$(BUILD)/mpmboot.bin: mpmboot_8080.asm ../../common/definitions.asm | $(BUILD)
	$(ASL) -q -cpu 8080 -L -OLIST $(BUILD)/mpmboot.lst -o $(BUILD)/mpmboot.p mpmboot_8080.asm
	$(P2BIN) -q -l '$$ff' $(BUILD)/mpmboot.p $@

#--------------------------------------------------------------------------
# LDRBIOS at 1700H, overlaid on DRI's MPMLDR.COM
#--------------------------------------------------------------------------
LDRBIOS_SRC := ldrbios_8080.asm cf_mpm.asm ../../common/definitions.asm

$(BUILD)/ldrbios.bin: $(LDRBIOS_SRC) | $(BUILD)
	$(ASL) -q -cpu 8080 -L -OLIST $(BUILD)/ldrbios.lst -o $(BUILD)/ldrbios.p ldrbios_8080.asm
	$(P2BIN) -q -l '$$00' $(BUILD)/ldrbios.p $@

# MPMLDR.COM = DRI loader + loader BDOS (0100H..16FFH) + our LDRBIOS
MPMLDR.COM: $(DIST)/MPMLDR.COM $(BUILD)/ldrbios.bin
	$(PYTHON) -c "import sys; l=open(sys.argv[1],'rb').read(); b=open(sys.argv[2],'rb').read(); \
		assert len(l) >= 0x1600, 'short MPMLDR.COM'; \
		o=l[:0x1600]+b; o+=bytes(-len(o)%128); open(sys.argv[3],'wb').write(o)" \
		$(DIST)/MPMLDR.COM $(BUILD)/ldrbios.bin $@

#--------------------------------------------------------------------------
# Hardware tests: CP/M 2.2 programs, hwtest/name.asm -> NAME.COM
#   MMUTEST.COM  MMU latch and the RTC/8259 interrupt path
#   RAMTEST.COM  every byte of 0000-BFFF in RAM segments 8..15
#   CFTEST.COM   CF reads, burst (as MP/M) and polled (as CP/M), with interrupts
#   PORTTEST.COM I/O port reads under MP/M interrupts (runs under MP/M too)
#--------------------------------------------------------------------------
define hwtest
$(BUILD)/$(1).COM: hwtest/$(2).asm ../../common/definitions.asm | $(BUILD)
	$(ASL) -q -cpu 8080 -L -OLIST $(BUILD)/$(2).lst -o $(BUILD)/$(2).p hwtest/$(2).asm
	$(P2BIN) -q -l '$$$$00' $(BUILD)/$(2).p $$@
endef
$(eval $(call hwtest,MMUTEST,mmutest))
$(eval $(call hwtest,RAMTEST,ramtest))
$(eval $(call hwtest,CFTEST,cftest))
$(eval $(call hwtest,PORTTEST,porttest))

#--------------------------------------------------------------------------
# MPM.SYS
#--------------------------------------------------------------------------
GENSYS_DEPS := gensys.cfg tools/gensys.py $(BUILD)/BNKXIOS.SPR $(SETTINGS) \
	$(addprefix $(DIST)/,$(SYS_MODULES) MPMLDR.COM)

MPM.SYS SYSTEM.DAT &: $(GENSYS_DEPS)
	rm -rf $(BUILD)/sys && mkdir -p $(BUILD)/sys
	cp $(addprefix $(DIST)/,$(SYS_MODULES)) $(BUILD)/BNKXIOS.SPR $(BUILD)/sys/
	for r in $(RSPS); do cp $(DIST)/$$r.RSP $(BUILD)/sys/; \
		if [ -f $(DIST)/$$r.BRS ]; then cp $(DIST)/$$r.BRS $(BUILD)/sys/; fi; done
	$(PYTHON) tools/gensys.py -c gensys.cfg -d $(BUILD)/sys -o MPM.SYS \
		--system-dat SYSTEM.DAT --loader $(DIST)/MPMLDR.COM $(GENSYS_SET) \
		--map > $(BUILD)/mpm.map
	cat $(BUILD)/mpm.map

map: MPM.SYS
	@cat $(BUILD)/mpm.map

#--------------------------------------------------------------------------
# Disk image: files only, for CP/M 2.2 and MP/M II (both start from the
# EPROM).  MPMLDR.COM and MPM.SYS are there to try a new MPM.SYS: boot CP/M,
# then type MPMLDR.
#--------------------------------------------------------------------------
../eprom.bin: FORCE
	$(MAKE) -C .. eprom.bin
FORCE:

image: mpm.img
test-image: mpm-test.img

# Programs and games the CP/M image (../Makefile, poloncpm.img) carries
# too, relative to the CP/M directory; missing directories are skipped
EXTRA_DIRS ?= adventure/adv-B03 basic zork1
EXTRA_FILES ?= time/TIME.COM
# hardware test programs, on mpm-test.img only
TEST_TOOLS ?= $(BUILD)/MMUTEST.COM $(BUILD)/RAMTEST.COM $(BUILD)/CFTEST.COM $(BUILD)/PORTTEST.COM

# MP/M II compatibility attributes for CP/M 2.2 programs, as FILE:ATTRS
# (cpmchattr digits 1-4 = F1'-F4'; gensys.cfg enables them):
#   F1' open files read-only by default     F2' partial close by default
#   F3' close despite an FCB checksum error F4' no FCB checksum checks
# Without F3', ZORK1 RESTORE fails with "Close Checksum Error".
COMPAT ?= ZORK1.COM:3

../time/TIME.COM: ../time/time.c
	$(MAKE) -C ../time

# $(call mkimage,image,extra dirs,extra files,more files from MPM/)
define mkimage
	rm -f $(1)
	cd .. && mkfs.cpm -f $(DISKFMT) MPM/$(1)
	cd .. && cpmcp -f $(DISKFMT) MPM/$(1) ./filesystem/* 0:
	for d in $(2); do \
		[ -d ../$$d ] || { echo "skipping missing ../$$d"; continue; }; \
		(cd .. && cpmcp -f $(DISKFMT) MPM/$(1) ./$$d/* 0:) || exit 1; \
	done
	for f in $(3); do (cd .. && cpmcp -f $(DISKFMT) MPM/$(1) ./$$f 0:) || exit 1; done
	cpm_has() { ls ../filesystem | tr a-z A-Z | grep -qx "$$1"; }; \
	for f in $(DIST)/*.PRL $(DIST)/*.RSP $(DIST)/*.BRS $(DIST)/*.SPR $(DIST)/*.COM; do \
		n=$$(basename $$f); [ $$n = MPMLDR.COM ] && continue; \
		cpm_has $$n && continue; \
		(cd .. && cpmcp -f $(DISKFMT) MPM/$(1) MPM/$$f 0:) || exit 1; \
	done
	cd .. && cpmcp -f $(DISKFMT) MPM/$(1) MPM/MPMLDR.COM MPM/MPM.SYS MPM/SYSTEM.DAT \
		MPM/$(BUILD)/BNKXIOS.SPR $(addprefix MPM/,$(4)) 0:
	for c in $(COMPAT); do \
		f=$$(echo $${c%%:*} | tr A-Z a-z); \
		(cd .. && cpmls -f $(DISKFMT) MPM/$(1) 0:$$f) 2>/dev/null | grep -q . || continue; \
		(cd .. && cpmchattr -f $(DISKFMT) MPM/$(1) $${c#*:} 0:$$f) || exit 1; \
	done
	# MP/M finds user-0 commands from the other user areas (console n
	# starts in user n) only when they have the SYS attribute
	cpm_has() { ls ../filesystem | tr a-z A-Z | grep -qx "$$1"; }; \
	for f in $(DIST)/*.PRL $(DIST)/*.COM; do n=$$(basename $$f); \
		[ $$n = MPMLDR.COM ] && continue; \
		cpm_has $$n && continue; \
		(cd .. && cpmchattr -f $(DISKFMT) MPM/$(1) s 0:$$n) || exit 1; \
	done
endef

IMAGE_DEPS := MPMLDR.COM MPM.SYS SYSTEM.DAT $(DIST)/.unpacked Makefile

IMAGE_EXTRA := $(addprefix ../,$(EXTRA_FILES)) \
	$(wildcard $(addprefix ../,$(addsuffix /*,$(EXTRA_DIRS))))

mpm.img: $(IMAGE_DEPS) $(IMAGE_EXTRA)
	$(call mkimage,$@,$(EXTRA_DIRS),$(EXTRA_FILES),)

# mpm.img plus the hardware test programs
mpm-test.img: $(IMAGE_DEPS) $(IMAGE_EXTRA) $(TEST_TOOLS)
	$(call mkimage,$@,$(EXTRA_DIRS),$(EXTRA_FILES),$(TEST_TOOLS))

#--------------------------------------------------------------------------
# Boot MP/M II and CP/M from the EPROM in a simulated POLON 7880 and run a
# short session (file copy, CP/M program in a user bank).
#--------------------------------------------------------------------------
test: test-wait test-1 test-2			# make -j3 test: at the same time

# at the boot menu: wait, press 1 (MP/M), press 2 (CP/M, then MPMLDR)
test-wait test-1 test-2: test-%: mpm.img ../eprom.bin
	$(PYTHON) tools/sim/mpmtest.py --boot $* --consoles $(strip $(NCONS)) \
		--ticksrc $(strip $(TICKSRC)) --ticks $(strip $(TICKS)) mpm.img ../eprom.bin

#--------------------------------------------------------------------------
clean:
	rm -rf $(BUILD) MPMLDR.COM MPM.SYS SYSTEM.DAT mpm.img mpm-test.img

distclean: clean
	rm -rf $(DIST)
