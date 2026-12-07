
all:  	cobol64.prg coedit.prg cosyn.prg cosynp.prg cord.prg

cobol64.prg: cobol64.s cobol64.inc cobol64.cfg
	ca65 cobol64.s -l cobol64.lst
	ld65 cobol64.o -m cobol64.map -C cobol64.cfg -o cobol64.prg

coedit.prg: coedit.s cobol64.inc cobol64.cfg
	ca65 coedit.s -l coedit.lst
	ld65 coedit.o -m coedit.map -C cobol64.cfg -o coedit.prg

cosyn.prg: cosyn.s cobol64.inc cobol64.cfg
	ca65 cosyn.s -l cosyn.lst
	ld65 cosyn.o -m cosyn.map -C cobol64.cfg -o cosyn.prg

cosynp.prg: cosynp.s cobol64.inc cobol64.cfg
	ca65 cosynp.s -l cosynp.lst
	ld65 cosynp.o -m cosynp.map -C cobol64.cfg -o cosynp.prg

cord.prg: cord.s cobol64.inc cobol64.cfg
	ca65 cord.s -l cord.lst
	ld65 cord.o -m cord.map -C cobol64.cfg -o cord.prg

compare: all
	cmp cobol64.prg ../orig/COBOL_64.prg
	cmp coedit.prg  ../orig/COEDIT.prg
	cmp cosyn.prg   ../orig/COSYN.prg
	cmp cosynp.prg  ../orig/COSYNP.prg
	cmp cord.prg    ../orig/CORD.prg

clean:
	@rm -f *.o
	@rm -f *.prg
	@rm -f *.map
	@rm -f *.lst

cleandust:
	@rm -f *.o
	@rm -f *.map
	@rm -f *.lst
