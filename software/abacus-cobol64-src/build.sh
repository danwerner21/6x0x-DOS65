#!/bin/sh
# Assemble all modules with ca65/ld65 and compare with the original binaries.
# usage: ./build.sh            (CC65 defaults to //truenas/Development/cc65/bin)
CC65=${CC65:-//truenas/Development/cc65/bin}
cd "$(dirname "$0")" && mkdir -p out
fail=0
for m in cobol64:COBOL_64 coedit:COEDIT cosyn:COSYN cosynp:COSYNP cord:CORD; do
  s=${m%%:*}; o=${m##*:}
  "$CC65/ca65.exe" -I src -o out/$s.o src/$s.s || exit 1
  "$CC65/ld65.exe" -C src/cobol64.cfg -o out/$s.prg out/$s.o || exit 1
  if cmp -s out/$s.prg orig/$o.prg; then echo "OK    $s.s == orig/$o.prg"; else echo "DIFF  $s.s != orig/$o.prg"; fail=1; fi
done
exit $fail
