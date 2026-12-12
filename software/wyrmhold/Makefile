.PHONY: all assets validate clean cleandust pretty

PYTHON ?= python3
IMG = ../../bin/6502PC/DOS65_6502PC.IMG
# every source file: wyrmhold.asm includes the rest (high.asm last)
SRCS = wyrmhold.asm macro.asm defines.asm sound.asm video.asm gfx.asm sprites.asm scroll.asm world.asm rng.asm ui.asm entity.asm combat.asm player.asm town.asm castle.asm shrine.asm barrow.asm title.asm ending.asm save.asm high.asm
ART = art/palette.txt art/hud.txt art/tiles.txt art/sprites.txt art/music.txt

all: wyrmhold.com

validate:
	$(PYTHON) tools/validate.py

# Art -> WYRMHOLD.GFX (loaded at run time) + assets.inc (glyph numbers).
# Both outputs are committed; this reruns when the art or packer changes.
assets: assets.inc

assets.inc: tools/pack_assets.py defines.asm $(ART)
	$(PYTHON) tools/pack_assets.py

WYRMHOLD.GFX title_song.inc: assets.inc

wyrmhold.out: $(SRCS) assets.inc title_song.inc
	ca65 wyrmhold.asm -l wyrmhold.lst
	ld65 wyrmhold.o -vm -v -m wyrmhold.map -C dos65.cfg -o wyrmhold.out


wyrmhold.com: wyrmhold.out WYRMHOLD.GFX
	srec_cat  wyrmhold.out -binary -offset 0x0100 -exclude 0x0000 0x0800 -o  wyrmhold.s19  -data-only
	srec_cat  wyrmhold.s19  -offset -0x0800  -o  wyrmholdA.s  -data-only
	srec_cat  wyrmholdA.s -o wyrmhold.com  -BINARY
	@rm -f wyrmholdA.s
	sed -i -e '$$aS9' wyrmhold.s19
	@cpmrm -f wbw_hd512 $(IMG) 0:WYRMHOLD.COM
	cpmcp -f wbw_hd512 $(IMG) wyrmhold.com 0:WYRMHOLD.COM
	@cpmrm -f wbw_hd512 $(IMG) 0:WYRMHOLD.GFX
	cpmcp -f wbw_hd512 $(IMG) WYRMHOLD.GFX 0:WYRMHOLD.GFX


clean:
	@rm -f *.o
	@rm -f *.out
	@rm -f *.com
	@rm -f *.COM
	@rm -f *.co6
	@rm -f *.map
	@rm -f *.lst
	@rm -f *.hex
	@rm -f *.s19
	@rm -f *.s

cleandust:
	@rm -f *.o
	@rm -f *.out
	@rm -f *.map
	@rm -f *.lst


pretty:
	cp *.asm ./backup
	for f in $(SRCS); do pretty6502 -p1 -a0 -du -mu -l ./backup/$$f $$f || exit 1; done
