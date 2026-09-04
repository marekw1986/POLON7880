#include <stdio.h>

/* M6442B RTC I/O port assignments */
#define RTC_1_SEC_REG    0x00
#define RTC_10_SEC_REG   0x01
#define RTC_1_MIN_REG    0x02
#define RTC_10_MIN_REG   0x03
#define RTC_1_HOUR_REG   0x04
#define RTC_10_HOUR_REG  0x05
#define RTC_1_DAY_REG    0x06
#define RTC_10_DAY_REG   0x07
#define RTC_1_MON_REG    0x08
#define RTC_10_MON_REG   0x09
#define RTC_1_YEAR_REG   0x0A
#define RTC_10_YEAR_REG  0x0B
#define RTC_WEEK_REG     0x0C
#define RTC_CTRLD_REG    0x0D

unsigned char rtc_read_1sec(void)
{
#asm
    in a,(0x00)
    ret
#endasm
}

unsigned char rtc_read_10sec(void)
{
#asm
    in a,(0x01)
    ret
#endasm
}

unsigned char rtc_read_1min(void)
{
#asm
    in a,(0x02)
    ret
#endasm
}

unsigned char rtc_read_10min(void)
{
#asm
    in a,(0x03)
    ret
#endasm
}

unsigned char rtc_read_1hour(void)
{
#asm
    in a,(0x04)
    ret
#endasm
}

unsigned char rtc_read_10hour(void)
{
#asm
    in a,(0x05)
    ret
#endasm
}

unsigned char rtc_read_1day(void)
{
#asm
    in a,(0x06)
    ret
#endasm
}

unsigned char rtc_read_10day(void)
{
#asm
    in a,(0x07)
    ret
#endasm
}

unsigned char rtc_read_1mon(void)
{
#asm
    in a,(0x08)
    ret
#endasm
}

unsigned char rtc_read_10mon(void)
{
#asm
    in a,(0x09)
    ret
#endasm
}

unsigned char rtc_read_1year(void)
{
#asm
    in a,(0x0A)
    ret
#endasm
}

unsigned char rtc_read_10year(void)
{
#asm
    in a,(0x0B)
    ret
#endasm
}

unsigned char rtc_read_week(void)
{
#asm
    in a,(0x0C)
    ret
#endasm
}

unsigned char rtc_read_ctrld(void)
{
#asm
    in a,(0x0D)
    ret
#endasm
}

static const char *dow[] = { "Sun","Mon","Tue","Wed","Thu","Fri","Sat" };

int main(void)
{
    unsigned char sec, min, hour, day, mon, year, week;

    sec  = (rtc_read_10sec()  & 0x0F) * 10 + (rtc_read_1sec()  & 0x0F);
    min  = (rtc_read_10min()  & 0x0F) * 10 + (rtc_read_1min()  & 0x0F);
    hour = (rtc_read_10hour() & 0x0F) * 10 + (rtc_read_1hour() & 0x0F);
    day  = (rtc_read_10day()  & 0x0F) * 10 + (rtc_read_1day()  & 0x0F);
    mon  = (rtc_read_10mon()  & 0x0F) * 10 + (rtc_read_1mon()  & 0x0F);
    year = (rtc_read_10year() & 0x0F) * 10 + (rtc_read_1year() & 0x0F);
    week = rtc_read_week() & 0x07;

    printf("20%02u-%02u-%02u %02u:%02u:%02u (%s)\n",
           year, mon, day, hour, min, sec, dow[week % 7]);
    return 0;
}
