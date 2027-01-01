# RAM test EPROM. Uses the Macro Assembler AS (asl), because the test is
# built from macros: it has no subroutines, so it needs no working RAM.
all: test_ram.hex test_ram.bin

test_ram.p: test_ram.asm ../common/definitions.asm
	asl -cpu 8080 -L -OLIST test_ram.lst -o test_ram.p test_ram.asm

test_ram.hex: test_ram.p
	p2hex -F Intel test_ram.p test_ram.hex

test_ram.bin: test_ram.p
	p2bin -l '$$FF' -r '$$0000-$$FFFF' test_ram.p test_ram.bin

clean:
	$(RM) *.lst *.hex *.bin *.p

distclean: clean
