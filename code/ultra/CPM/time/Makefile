ZCC = /opt/z88dk/bin/zcc
CFLAGS = 

all: TIME.COM

TIME.COM: time.c
	$(ZCC) +cpm -create-app -o time.com time.c

clean:
	rm -f time.com time.bin time.o time.map time.lst *.COM *com
