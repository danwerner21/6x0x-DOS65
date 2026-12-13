.PHONY: all data clean pretty

PYTHON ?= python3
IMG = ../../bin/6502PC/DOS65_6502PC.IMG
BIN = ../../bin/6502PC
SRCS = swarmfall.asm defines.asm video.asm sound.asm objects.asm game.asm title.asm hive.asm music.asm scores.asm data.inc
ASMS = $(filter %.asm,$(SRCS))
ART = art/palette.txt art/sprites.txt art/hive.txt

all: swarmfall.com

# art -> data.inc (committed; only needed after the art or packer changes)
data: data.inc

data.inc: tools/pack.py $(ART)
	$(PYTHON) tools/pack.py

swarmfall.out: $(SRCS)
	ca65 swarmfall.asm -l swarmfall.lst
	ld65 swarmfall.o -vm -m swarmfall.map -C dos65.cfg -o swarmfall.out

swarmfall.com: swarmfall.out
	srec_cat  swarmfall.out -binary -offset 0x0100 -exclude 0x0000 0x0800 -o  swarmfall.s19  -data-only
	srec_cat  swarmfall.s19  -offset -0x0800  -o  swarmfallA.s  -data-only
	srec_cat  swarmfallA.s -o swarmfall.com  -BINARY
	@rm -f swarmfallA.s
	@cpmrm -f wbw_hd512 $(IMG) 0:SWARMFAL.COM
	cpmcp -f wbw_hd512 $(IMG) swarmfall.com 0:SWARMFAL.COM
	cp swarmfall.com $(BIN)/SWARMFAL.COM

clean:
	@rm -f *.o *.out *.com *.map *.lst *.s19 *.s

# reformat the sources (the originals are kept in ./backup)
pretty:
	mkdir -p ./backup
	cp $(ASMS) ./backup
	for f in $(ASMS); do pretty6502 -p1 -a0 -du -mu -l ./backup/$$f $$f || exit 1; done
