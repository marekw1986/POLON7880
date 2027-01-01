# Example Makefile for CP/M 2.2 bdos and ccp using Macro Assembler AS

#all: boot.bin boot.lst ccp.bin ccp.lst bdos.bin bdos.lst bios.bin bios.lst
#all: cpm22.bin boot.lst ccp.lst bdos.lst bios.lst

all: eprom.bin poloncpm.img MPM/mpm.img

# Boot loader, CP/M and MP/M: 128 kB, for address 0 of the 27C4001. The
# MP/M settings (MPM/Makefile) can be given here too: make NCONS=1
eprom.bin: ../CPMBootloader/bootloader.hex cpm22.bin MPM/MPM.SYS MPM/build/mpmboot.bin mkrom.py crc.py ../common/definitions.asm
	python3 mkrom.py ../CPMBootloader/bootloader.hex cpm22.bin MPM/build/mpmboot.bin MPM/MPM.SYS eprom.bin

../CPMBootloader/bootloader.hex: $(wildcard ../CPMBootloader/*.asm ../common/*.asm)
	$(MAKE) -C ../CPMBootloader

# MPM/Makefile knows what these depend on
MPM/MPM.SYS MPM/build/mpmboot.bin &: FORCE
	$(MAKE) -C MPM rom

# Disk with the files for both systems
MPM/mpm.img: FORCE
	$(MAKE) -C MPM image
FORCE:

# Disk images hold files only: write one to the start of a partition of at
# least 16384 sectors. This one has the CP/M files only.

poloncpm.img : diskdefs time/TIME.COM
	rm -f poloncpm.img
	mkfs.cpm -f polon-2k-8m-rom poloncpm.img
	cpmcp -f polon-2k-8m-rom poloncpm.img ./filesystem/* 0:
	cpmcp -f polon-2k-8m-rom poloncpm.img ./time/TIME.COM 0:
	cpmcp -f polon-2k-8m-rom poloncpm.img ./adventure/adv-B03/* 0:
	cpmcp -f polon-2k-8m-rom poloncpm.img ./basic/* 0:
	cpmcp -f polon-2k-8m-rom poloncpm.img ./zork1/* 0:
#	cpmcp -f polon-2k-8m-rom poloncpm.img ./sargon/* 0:

prepare_files: 
	git clone https://github.com/Z80-Retro/cpm-2.2.git
	mv ./cpm-2.2/filesystem ./
	rm -rf ./cpm-2.2

#boot.p boot.lst: boot.asm
#	asl -o boot.p -L -OLIST boot.lst boot.asm -cpu 8080
	
ccp.asm bdos.asm:
	git clone https://github.com/brouhaha/cpm22.git
	cp ./cpm22/bdos.asm ./
	cp ./cpm22/ccp.asm ./
	sed -i '/.cpu	8080/d' ./bdos.asm
	sed -i '/.cpu	8080/d' ./ccp.asm
	rm -rf ./cpm22
	
# CP/M addresses: CCP = LOAD_BASE in ../common/definitions.asm, BDOS = CCP+806h.
# The Makefile is a prerequisite so that a changed origin rebuilds both.
ccp.p ccp.lst: ccp.asm Makefile
	asl -D origin=0d600h -o ccp.p -L -OLIST ccp.lst ccp.asm -cpu 8080

bdos.p bdos.lst: bdos.asm Makefile
	asl -D origin=0de06h -o bdos.p -L -OLIST bdos.lst bdos.asm -cpu 8080
	
bios.p bios.lst: bios.asm cf.asm utils.asm variables.asm ../common/definitions.asm ../common/hexdump.asm
	asl -o bios.p -L -OLIST bios.lst bios.asm -cpu 8080
	
cpm22.bin: ccp.p bdos.p bios.p crc.py
	p2bin -l '$$00' ccp.p bdos.p bios.p cpm22.bin
	python3 crc.py --patch cpm22.bin || { rm -f cpm22.bin; exit 1; }
	
time/TIME.COM: time/time.c
	$(MAKE) -C time

clean:
	rm -f *.p *.bin *.lst *.img
	rm -rf ./cpm-2.2
	make -C time clean
