.PHONY: all data clean

PYTHON ?= python3
IMG = ../../bin/6502PC/DOS65_6502PC.IMG
SRCS = waypoint.asm defines.asm video.asm sound.asm game.asm hazards.asm music.asm scores.asm title.asm data.inc
ART = art/palette.txt art/sprites.txt $(wildcard art/moon*.txt)

all: waypoint.com

# art -> data.inc (committed; only needed after the art or tools change)
data: data.inc

art/sprites.txt: tools/shapes.py art/lander.txt
	$(PYTHON) tools/shapes.py

data.inc: tools/pack.py $(ART)
	$(PYTHON) tools/pack.py

waypoint.out: $(SRCS)
	ca65 waypoint.asm -l waypoint.lst
	ld65 waypoint.o -vm -m waypoint.map -C dos65.cfg -o waypoint.out

waypoint.com: waypoint.out
	srec_cat  waypoint.out -binary -offset 0x0100 -exclude 0x0000 0x0800 -o  waypoint.s19  -data-only
	srec_cat  waypoint.s19  -offset -0x0800  -o  waypointA.s  -data-only
	srec_cat  waypointA.s -o waypoint.com  -BINARY
	@rm -f waypointA.s
	@cpmrm -f wbw_hd512 $(IMG) 0:WAYPOINT.COM
	cpmcp -f wbw_hd512 $(IMG) waypoint.com 0:WAYPOINT.COM

clean:
	@rm -f *.o *.out *.com *.map *.lst *.s19 *.s
