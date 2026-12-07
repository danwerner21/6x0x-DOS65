#!/bin/sh
# Regenerate src/*.s from orig/*.prg + the hint files in this folder.
# All naming and commenting lives in n_*.py / h_*.py, so edits there survive regeneration.
cd "$(dirname "$0")"
O=../orig; S=../src
py -3 -I dis65.py $O/COBOL_64.prg $S/cobol64.s h_cobol64.py n_common.py n_ovl_entries.py n_cobol64.py --export resident_syms || exit 1
mv resident_syms.inc $S/cobol64.inc
for f in COEDIT COSYN COSYNP CORD; do
  l=$(echo $f | tr A-Z a-z)
  py -3 -I dis65.py $O/$f.prg $S/$l.s h_overlay_common.py resident_syms.py n_common.py h_$l.py n_$l.py || exit 1
done
# DOS/65 port: CORD and the compiler overlays without resident equates, and
# the kept resident pieces
for f in COEDIT COSYN COSYNP CORD; do
  l=$(echo $f | tr A-Z a-z)
  py -3 -I dis65.py $O/$f.prg ../dos65/$l.s h_overlay_common.py resident_syms.py n_common.py h_$l.py n_$l.py --port > /dev/null || exit 1
done
py -3 -I mkres.py cobr $S/cobol64.s ../dos65/res_c64.s || exit 1
py -3 -I mkres.py cobc $S/cobol64.s ../dos65/res_cobc.s || exit 1
../build.sh
