.PHONY: all data clean pretty

PYTHON ?= python3
IMG = ../../bin/6502PC/DOS65_6502PC.IMG
BIN = ../../bin/6502PC
SRCS = bitsweep.asm defines.asm video.asm sound.asm actors.asm game.asm title.asm data.inc
ASMS = $(filter %.asm,$(SRCS))
ART = art/palette.txt art/boards.txt art/maze.txt art/maze2.txt art/maze3.txt art/maze4.txt art/sprites.txt art/title.txt

all: bitsweep.com

# art -> data.inc (committed; only needed after the art or packer changes)
data: data.inc

data.inc: tools/pack.py $(ART)
	$(PYTHON) tools/pack.py

bitsweep.out: $(SRCS)
	ca65 bitsweep.asm -l bitsweep.lst
	ld65 bitsweep.o -vm -m bitsweep.map -C dos65.cfg -o bitsweep.out

bitsweep.com: bitsweep.out
	srec_cat  bitsweep.out -binary -offset 0x0100 -exclude 0x0000 0x0800 -o  bitsweep.s19  -data-only
	srec_cat  bitsweep.s19  -offset -0x0800  -o  bitsweepA.s  -data-only
	srec_cat  bitsweepA.s -o bitsweep.com  -BINARY
	@rm -f bitsweepA.s
	@cpmrm -f wbw_hd512 $(IMG) 0:BITSWEEP.COM
	cpmcp -f wbw_hd512 $(IMG) bitsweep.com 0:BITSWEEP.COM
	cp bitsweep.com $(BIN)/BITSWEEP.COM

clean:
	@rm -f *.o *.out *.com *.map *.lst *.s19 *.s

# reformat the sources (the originals are kept in ./backup)
pretty:
	mkdir -p ./backup
	cp $(ASMS) ./backup
	for f in $(ASMS); do pretty6502 -p1 -a0 -du -mu -l ./backup/$$f $$f || exit 1; done
