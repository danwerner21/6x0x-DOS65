@echo off
rem Assemble all modules with ca65/ld65 and compare with the original binaries.
if "%CC65%"=="" set CC65=\\truenas\Development\cc65\bin
pushd "%~dp0"
if not exist out mkdir out
"%CC65%\ca65.exe" -I src -o out\cobol64.o src\cobol64.s
"%CC65%\ld65.exe" -C src\cobol64.cfg -o out\cobol64.prg out\cobol64.o
fc /b out\cobol64.prg orig\COBOL_64.prg >nul && echo OK    cobol64.s == orig\COBOL_64.prg || echo DIFF  cobol64.s
"%CC65%\ca65.exe" -I src -o out\coedit.o src\coedit.s
"%CC65%\ld65.exe" -C src\cobol64.cfg -o out\coedit.prg out\coedit.o
fc /b out\coedit.prg orig\COEDIT.prg >nul && echo OK    coedit.s == orig\COEDIT.prg || echo DIFF  coedit.s
"%CC65%\ca65.exe" -I src -o out\cosyn.o src\cosyn.s
"%CC65%\ld65.exe" -C src\cobol64.cfg -o out\cosyn.prg out\cosyn.o
fc /b out\cosyn.prg orig\COSYN.prg >nul && echo OK    cosyn.s == orig\COSYN.prg || echo DIFF  cosyn.s
"%CC65%\ca65.exe" -I src -o out\cosynp.o src\cosynp.s
"%CC65%\ld65.exe" -C src\cobol64.cfg -o out\cosynp.prg out\cosynp.o
fc /b out\cosynp.prg orig\COSYNP.prg >nul && echo OK    cosynp.s == orig\COSYNP.prg || echo DIFF  cosynp.s
"%CC65%\ca65.exe" -I src -o out\cord.o src\cord.s
"%CC65%\ld65.exe" -C src\cobol64.cfg -o out\cord.prg out\cord.o
fc /b out\cord.prg orig\CORD.prg >nul && echo OK    cord.s == orig\CORD.prg || echo DIFF  cord.s
popd
