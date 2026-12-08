.PHONY: all data clean

PYTHON ?= python3
IMG = ../../../bin/6502PC/DOS65_6502PC.IMG

all: mctest.com

# Regenerate the art include from tools/mc-mockup.html (the generated file is
# committed, so this is only needed after the mockup art changes).
data:
	cd .. && $(PYTHON) tools/gen_mctest_data.py

mctest.out: mctest.asm mctest_data.inc
	ca65 mctest.asm -l mctest.lst
	ld65 mctest.o -vm -m mctest.map -C ../dos65.cfg -o mctest.out

mctest.com: mctest.out
	srec_cat  mctest.out -binary -offset 0x0100 -exclude 0x0000 0x0800 -o  mctest.s19  -data-only
	srec_cat  mctest.s19  -offset -0x0800  -o  mctestA.s  -data-only
	srec_cat  mctestA.s -o mctest.com  -BINARY
	@rm -f mctestA.s
	@cpmrm -f wbw_hd512 $(IMG) 0:MCTEST.COM
	cpmcp -f wbw_hd512 $(IMG) mctest.com 0:MCTEST.COM

clean:
	@rm -f *.o *.out *.com *.map *.lst *.s19 *.s
