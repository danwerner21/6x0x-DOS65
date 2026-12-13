.PHONY: all data clean

PYTHON ?= python3
IMG = ../../bin/6502PC/DOS65_6502PC.IMG
SRCS = vanguard.asm defines.asm math.asm video.asm sound.asm objects.asm game.asm frontier.asm music.asm title.asm scores.asm data.inc
ART = art/palette.txt art/sprites.txt art/hud.txt art/map.txt

all: vanguard.com

# art -> data.inc (committed; only needed after the art or tools change)
data: data.inc

art/sprites.txt: tools/shapes.py art/ships.txt
	$(PYTHON) tools/shapes.py

data.inc: tools/pack.py $(ART)
	$(PYTHON) tools/pack.py

vanguard.out: $(SRCS)
	ca65 vanguard.asm -l vanguard.lst
	ld65 vanguard.o -vm -m vanguard.map -C dos65.cfg -o vanguard.out

vanguard.com: vanguard.out
	srec_cat  vanguard.out -binary -offset 0x0100 -exclude 0x0000 0x0800 -o  vanguard.s19  -data-only
	srec_cat  vanguard.s19  -offset -0x0800  -o  vanguardA.s  -data-only
	srec_cat  vanguardA.s -o vanguard.com  -BINARY
	@rm -f vanguardA.s
	@cpmrm -f wbw_hd512 $(IMG) 0:VANGUARD.COM
	cpmcp -f wbw_hd512 $(IMG) vanguard.com 0:VANGUARD.COM

clean:
	@rm -f *.o *.out *.com *.map *.lst *.s19 *.s
