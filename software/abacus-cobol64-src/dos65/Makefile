all:  	cobr.com cobrv.com cobc.com coedit.ovl cosyn.ovl cosynp.ovl ADDING.C1 BUILDD1.C1 LISTD1.C1 RELW.C1 RELR.C1 FORM.C1

cobr.com: cobr.s res_c64.s cord.s dos65.inc pemcon.s screen.s term_ansi.s dos65.cfg
	ca65 cobr.s -l cobr.lst
	ld65 cobr.o -m cobr.map -C dos65.cfg -o cobr.com

cobrv.com: cobr.s res_c64.s cord.s dos65.inc pemcon.s screen.s term_video.s dos65.cfg
	ca65 -D VIDEO cobr.s -o cobrv.o -l cobrv.lst
	ld65 cobrv.o -m cobrv.map -C dos65.cfg -o cobrv.com

cobc.com coedit.ovl cosyn.ovl cosynp.ovl: cobc.s res_cobc.s coedit.s cosyn.s cosynp.s dt_escape.s dos65.inc pemcon.s cobc.cfg
	ca65 -g cobc.s -l cobc.lst
	ld65 cobc.o -m cobc.map -Ln cobc.lbl -C cobc.cfg -o cobc.com

ADDING.C1: ../tests/samples/ADDING.COB cobc.com
	python3 ../tools/cobc.py ../tests/samples/ADDING.COB -o ADDING

BUILDD1.C1: ../tests/samples/BUILD-DATA1.COB cobc.com
	python3 ../tools/cobc.py ../tests/samples/BUILD-DATA1.COB -o BUILDD1

LISTD1.C1: ../tests/samples/LIST-DATA1.COB cobc.com
	python3 ../tools/cobc.py ../tests/samples/LIST-DATA1.COB -o LISTD1

RELW.C1: ../tests/samples/RELW.COB cobc.com
	python3 ../tools/cobc.py ../tests/samples/RELW.COB -o RELW

RELR.C1: ../tests/samples/RELR.COB cobc.com
	python3 ../tools/cobc.py ../tests/samples/RELR.COB -o RELR

FORM.C1: ../tests/samples/FORM.COB cobc.com
	python3 ../tools/cobc.py ../tests/samples/FORM.COB -o FORM

test: cobr.com cobrv.com cobc.com coedit.ovl cosyn.ovl cosynp.ovl
	python3 ../tools/cobrtest.py
	python3 ../tools/cobctest.py

clean:
	@rm -f *.o
	@rm -f *.com
	@rm -f *.ovl
	@rm -f *.lbl
	@rm -f *.map
	@rm -f *.lst
	@rm -f *.C1
	@rm -f *.C2

cleandust:
	@rm -f *.o
	@rm -f *.map
	@rm -f *.lst
