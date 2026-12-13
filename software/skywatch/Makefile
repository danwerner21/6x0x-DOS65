.PHONY: all data clean

PYTHON ?= python3
IMG = ../../bin/6502PC/DOS65_6502PC.IMG
SRCS = skywatch.asm defines.asm math.asm video.asm sound.asm objects.asm game.asm music.asm title.asm scores.asm data.inc
ART = art/palette.txt art/sprites.txt art/hud.txt art/valley.txt

all: skywatch.com

# art -> data.inc (committed; only needed after the art or tools change)
data: data.inc

art/sprites.txt: tools/shapes.py art/craft.txt
	$(PYTHON) tools/shapes.py

art/valley.txt: tools/scene.py
	$(PYTHON) tools/scene.py

data.inc: tools/pack.py $(ART)
	$(PYTHON) tools/pack.py

skywatch.out: $(SRCS)
	ca65 skywatch.asm -l skywatch.lst
	ld65 skywatch.o -vm -m skywatch.map -C dos65.cfg -o skywatch.out

skywatch.com: skywatch.out
	srec_cat  skywatch.out -binary -offset 0x0100 -exclude 0x0000 0x0800 -o  skywatch.s19  -data-only
	srec_cat  skywatch.s19  -offset -0x0800  -o  skywatchA.s  -data-only
	srec_cat  skywatchA.s -o skywatch.com  -BINARY
	@rm -f skywatchA.s
	@cpmrm -f wbw_hd512 $(IMG) 0:SKYWATCH.COM
	cpmcp -f wbw_hd512 $(IMG) skywatch.com 0:SKYWATCH.COM

clean:
	@rm -f *.o *.out *.com *.map *.lst *.s19 *.s
