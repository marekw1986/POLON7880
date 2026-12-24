#include <stdio.h>
#include <string.h>
#include <stdlib.h>

/* MSM6242B register addresses */
#define R_S1    0x00
#define R_S10   0x01
#define R_MI1   0x02
#define R_MI10  0x03
#define R_H1    0x04
#define R_H10   0x05
#define R_D1    0x06
#define R_D10   0x07
#define R_MO1   0x08
#define R_MO10  0x09
#define R_Y1    0x0A
#define R_Y10   0x0B
#define R_W     0x0C
#define R_CF    0x0F

/* ---- reads: one function per port ---- */
unsigned char rtc_read_s1(void)
{
#asm
    in a,(0x00)
    ld l,a
    ld h,0
    ret
#endasm
}

unsigned char rtc_read_s10(void)
{
#asm
    in a,(0x01)
    ld l,a
    ld h,0
    ret
#endasm
}

unsigned char rtc_read_mi1(void)
{
#asm
    in a,(0x02)
    ld l,a
    ld h,0
    ret
#endasm
}

unsigned char rtc_read_mi10(void)
{
#asm
    in a,(0x03)
    ld l,a
    ld h,0
    ret
#endasm
}

unsigned char rtc_read_h1(void)
{
#asm
    in a,(0x04)
    ld l,a
    ld h,0
    ret
#endasm
}

unsigned char rtc_read_h10(void)
{
#asm
    in a,(0x05)
    ld l,a
    ld h,0
    ret
#endasm
}

unsigned char rtc_read_d1(void)
{
#asm
    in a,(0x06)
    ld l,a
    ld h,0
    ret
#endasm
}

unsigned char rtc_read_d10(void)
{
#asm
    in a,(0x07)
    ld l,a
    ld h,0
    ret
#endasm
}

unsigned char rtc_read_mo1(void)
{
#asm
    in a,(0x08)
    ld l,a
    ld h,0
    ret
#endasm
}

unsigned char rtc_read_mo10(void)
{
#asm
    in a,(0x09)
    ld l,a
    ld h,0
    ret
#endasm
}

unsigned char rtc_read_y1(void)
{
#asm
    in a,(0x0A)
    ld l,a
    ld h,0
    ret
#endasm
}

unsigned char rtc_read_y10(void)
{
#asm
    in a,(0x0B)
    ld l,a
    ld h,0
    ret
#endasm
}

unsigned char rtc_read_w(void)
{
#asm
    in a,(0x0C)
    ld l,a
    ld h,0
    ret
#endasm
}

/* ---- writes: value goes through a global so we never depend on
   sccz80's parameter-passing register convention ---- */
static unsigned char rtc_out_val;

void rtc_write_s1(void)
{
#asm
    ld a,(_rtc_out_val)
    out (0x00),a
    ret
#endasm
}

void rtc_write_s10(void)
{
#asm
    ld a,(_rtc_out_val)
    out (0x01),a
    ret
#endasm
}

void rtc_write_mi1(void)
{
#asm
    ld a,(_rtc_out_val)
    out (0x02),a
    ret
#endasm
}

void rtc_write_mi10(void)
{
#asm
    ld a,(_rtc_out_val)
    out (0x03),a
    ret
#endasm
}

void rtc_write_h1(void)
{
#asm
    ld a,(_rtc_out_val)
    out (0x04),a
    ret
#endasm
}

void rtc_write_h10(void)
{
#asm
    ld a,(_rtc_out_val)
    out (0x05),a
    ret
#endasm
}

void rtc_write_d1(void)
{
#asm
    ld a,(_rtc_out_val)
    out (0x06),a
    ret
#endasm
}

void rtc_write_d10(void)
{
#asm
    ld a,(_rtc_out_val)
    out (0x07),a
    ret
#endasm
}

void rtc_write_mo1(void)
{
#asm
    ld a,(_rtc_out_val)
    out (0x08),a
    ret
#endasm
}

void rtc_write_mo10(void)
{
#asm
    ld a,(_rtc_out_val)
    out (0x09),a
    ret
#endasm
}

void rtc_write_y1(void)
{
#asm
    ld a,(_rtc_out_val)
    out (0x0A),a
    ret
#endasm
}

void rtc_write_y10(void)
{
#asm
    ld a,(_rtc_out_val)
    out (0x0B),a
    ret
#endasm
}

void rtc_write_w(void)
{
#asm
    ld a,(_rtc_out_val)
    out (0x0C),a
    ret
#endasm
}

void rtc_write_cf(void)
{
#asm
    ld a,(_rtc_out_val)
    out (0x0F),a
    ret
#endasm
}

#define RTC_OUT(fn, val) do { rtc_out_val = (unsigned char)(val); fn(); } while (0)

/* ---- tear-safe read: snapshot twice, retry until they match ---- */
struct rtc_time {
    unsigned char sec, min, hour, day, mon, year, week;
};

static void rtc_snap(struct rtc_time *t)
{
    t->sec  = (rtc_read_s10()  & 0x07) * 10 + (rtc_read_s1()  & 0x0F);
    t->min  = (rtc_read_mi10() & 0x07) * 10 + (rtc_read_mi1() & 0x0F);
    t->hour = (rtc_read_h10()  & 0x03) * 10 + (rtc_read_h1()  & 0x0F);
    t->day  = (rtc_read_d10()  & 0x03) * 10 + (rtc_read_d1()  & 0x0F);
    t->mon  = (rtc_read_mo10() & 0x01) * 10 + (rtc_read_mo1() & 0x0F);
    t->year = (rtc_read_y10()  & 0x0F) * 10 + (rtc_read_y1()  & 0x0F);
    t->week =  rtc_read_w()    & 0x07;
}

static int rtc_time_equal(const struct rtc_time *a, const struct rtc_time *b)
{
    return a->sec  == b->sec  &&
           a->min  == b->min  &&
           a->hour == b->hour &&
           a->day  == b->day  &&
           a->mon  == b->mon  &&
           a->year == b->year &&
           a->week == b->week;
}

static void rtc_copy_time(struct rtc_time *dst, const struct rtc_time *src)
{
    dst->sec  = src->sec;
    dst->min  = src->min;
    dst->hour = src->hour;
    dst->day  = src->day;
    dst->mon  = src->mon;
    dst->year = src->year;
    dst->week = src->week;
}

static void rtc_read_time(struct rtc_time *out)
{
    struct rtc_time a, b;
    do {
        rtc_snap(&a);
        rtc_snap(&b);
    } while (!rtc_time_equal(&a, &b));
    rtc_copy_time(out, &b);
}

/* ---- set: STOP the divider, load every register, resume.
   24/12 bit can only be latched while REST=1. CF layout:
   D0=REST D1=STOP D2=24/12 D3=TEST */
static void rtc_set_time(unsigned yy, unsigned mo, unsigned dd,
                          unsigned hh, unsigned mi, unsigned ss,
                          unsigned wk)
{
    RTC_OUT(rtc_write_cf, 0x07); /* REST=1 STOP=1 24/12=1 TEST=0 */
    RTC_OUT(rtc_write_cf, 0x06); /* REST=0 STOP=1 24/12=1 TEST=0 */

    RTC_OUT(rtc_write_s1,   ss % 10);
    RTC_OUT(rtc_write_s10,  ss / 10);
    RTC_OUT(rtc_write_mi1,  mi % 10);
    RTC_OUT(rtc_write_mi10, mi / 10);
    RTC_OUT(rtc_write_h1,   hh % 10);
    RTC_OUT(rtc_write_h10,  hh / 10);
    RTC_OUT(rtc_write_d1,   dd % 10);
    RTC_OUT(rtc_write_d10,  dd / 10);
    RTC_OUT(rtc_write_mo1,  mo % 10);
    RTC_OUT(rtc_write_mo10, mo / 10);
    RTC_OUT(rtc_write_y1,   yy % 10);
    RTC_OUT(rtc_write_y10,  yy / 10);
    RTC_OUT(rtc_write_w,    wk);

    RTC_OUT(rtc_write_cf, 0x04); /* REST=0 STOP=0 24/12=1 TEST=0 -> run */
}

static const char *dow[] = { "Sun","Mon","Tue","Wed","Thu","Fri","Sat" };

static void print_time(void)
{
    struct rtc_time t;
    rtc_read_time(&t);
    printf("20%02u-%02u-%02u %02u:%02u:%02u (%s)\n",
           t.year, t.mon, t.day, t.hour, t.min, t.sec, dow[t.week % 7]);
}

static void usage(void)
{
    printf("usage: TIME              show current time\n");
    printf("       TIME SET yymmdd hhmmss w\n");
    printf("         yymmdd : 2-digit year, month, day (e.g. 260905)\n");
    printf("         hhmmss : 24-hour time (e.g. 143005)\n");
    printf("         w      : weekday 0=Sun..6=Sat\n");
}

static int parse2(const char *s) { return (s[0]-'0')*10 + (s[1]-'0'); }

/* Leave through 0000H.  Returning from main makes the z88dk runtime
   set a return code with BDOS 108, which CP/M 2.2 lacks and MP/M II
   (version 30H, mistaken for CP/M 3) rejects with "Bdos Err". */
static void quit(void)
{
#asm
    jp 0
#endasm
}

int main(int argc, char *argv[])
{
    if (argc == 1) {
        print_time();
        quit();
    }

    if (argc == 5 && strcmp(argv[1], "SET") == 0
        && strlen(argv[2]) == 6 && strlen(argv[3]) == 6) {
        unsigned yy = parse2(argv[2]);
        unsigned mo = parse2(argv[2] + 2);
        unsigned dd = parse2(argv[2] + 4);
        unsigned hh = parse2(argv[3]);
        unsigned mi = parse2(argv[3] + 2);
        unsigned ss = parse2(argv[3] + 4);
        unsigned wk = argv[4][0] - '0';

        if (mo < 1 || mo > 12 || dd < 1 || dd > 31 ||
            hh > 23 || mi > 59 || ss > 59 || wk > 6) {
            printf("value out of range\n");
            quit();
        }
        rtc_set_time(yy, mo, dd, hh, mi, ss, wk);
        printf("clock set.\n");
        print_time();
        quit();
    }

    usage();
    quit();
    return 0;
}
