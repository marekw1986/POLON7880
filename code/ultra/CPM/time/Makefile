ZCC = /opt/z88dk/bin/zcc
CFLAGS = 

all: TIME.COM

TIME.COM: time.c
	$(ZCC) +cpm -clib=8080 -m8080 -create-app -o TIME.COM time.c

clean:
	rm -f time.com time.bin time.o time.map time.lst *.COM *com
