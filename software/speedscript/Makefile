all: spsc.com spscansi.com spscduo.com

spsc.out: spsc.asm macro.asm io.asm screen.asm defines.asm print.asm
	ca65 spsc.asm -l spsc.lst
	ld65 spsc.o -vm -v -m spsc.map -C dos65.cfg -o spsc.out


spsc.com: spsc.out
	srec_cat  spsc.out -binary -offset 0x0100 -exclude 0x0000 0x0800 -o  spsc.s19  -data-only
	srec_cat  spsc.s19  -offset -0x0800  -o  spscA.s  -data-only
	srec_cat  spscA.s -o spsc.com  -BINARY
	@rm -f spscA.s
	sed -i -e '$$aS9' spsc.s19
	@cpmrm -f wbw_hd512 ../../bin/6502PC/DOS65_6502PC.IMG 0:spsc.com
	cpmcp -f wbw_hd512 ../../bin/6502PC/DOS65_6502PC.IMG  spsc.com 0:spsc.com

# serial / ANSI terminal version (same source, assembled with -D ANSI)
spscansi.out: spsc.asm macro.asm io.asm screen_ansi.asm defines.asm print.asm
	ca65 -D ANSI -o spscansi.o -l spscansi.lst spsc.asm
	ld65 spscansi.o -vm -v -m spscansi.map -C dos65.cfg -o spscansi.out

spscansi.com: spscansi.out
	srec_cat  spscansi.out -binary -offset 0x0100 -exclude 0x0000 0x0800 -o  spscansi.s19  -data-only
	srec_cat  spscansi.s19  -offset -0x0800  -o  spscansiA.s  -data-only
	srec_cat  spscansiA.s -o spscansi.com  -BINARY
	@rm -f spscansiA.s
	sed -i -e '$$aS9' spscansi.s19
	@cpmrm -f wbw_hd512 ../../bin/6502PC/DOS65_6502PC.IMG 0:spscansi.com
	cpmcp -f wbw_hd512 ../../bin/6502PC/DOS65_6502PC.IMG  spscansi.com 0:spscansi.com
	cp spscansi.com ../../bin/6x0x/
	cp spscansi.s19 ../../bin/6x0x/
	cp spscansi.com ../../bin/nhyodyne/spscansi.co6

# serial / ANSI version for the Duodyne 6502 board (DO_FARCALL at $0200)
spscduo.out: spsc.asm macro.asm io.asm screen_ansi.asm defines.asm print.asm
	ca65 -D ANSI -D DUODYNE02 -o spscduo.o -l spscduo.lst spsc.asm
	ld65 spscduo.o -vm -v -m spscduo.map -C dos65.cfg -o spscduo.out

spscduo.com: spscduo.out
	srec_cat  spscduo.out -binary -offset 0x0100 -exclude 0x0000 0x0800 -o  spscduo.s19  -data-only
	srec_cat  spscduo.s19  -offset -0x0800  -o  spscduoA.s  -data-only
	srec_cat  spscduoA.s -o spscduo.com  -BINARY
	@rm -f spscduoA.s
	cp spscduo.com ../../bin/duodyne02/spscansi.co6
	@cpmrm -f wbw_hd512 ../../bin/duodyne02/hd512_duodyne.img 0:spscansi.co6
	cpmcp -f wbw_hd512 ../../bin/duodyne02/hd512_duodyne.img  spscduo.com 0:spscansi.co6




pretty:
	cp *.asm ./backup
	pretty6502 -p1 -a0 -du -mu -l ./backup/spsc.asm spsc.asm
	pretty6502 -p1 -a0 -du -mu -l ./backup/io.asm io.asm
	pretty6502 -p1 -a0 -du -mu -l ./backup/screen.asm screen.asm
	pretty6502 -p1 -a0 -du -mu -l ./backup/print.asm print.asm


clean:
	@rm -f *.o
	@rm -f *.out
	@rm -f *.com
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
