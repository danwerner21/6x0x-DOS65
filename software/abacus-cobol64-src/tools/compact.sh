#!/bin/sh
# compact view: label lines, and "addr: insn" lines
awk -v s=$2 -v e=$3 '
/^[A-Za-z_][A-Za-z0-9_]*:/ {lab=$0; next}
/; [0-9A-F][0-9A-F][0-9A-F][0-9A-F]/ {
  i=index($0,";"); addr=substr($0,i+2,4); a=strtonum("0x" addr)
  if (a>=strtonum("0x" s) && a<strtonum("0x" e)) {
    code=substr($0,1,i-1); gsub(/^ +| +$/,"",code); gsub(/  +/," ",code)
    if (lab!="") {printf "%s ", lab; lab=""}
    printf "%s\n", code
  } else lab="" }' $1
