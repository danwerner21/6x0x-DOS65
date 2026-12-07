import sys
sys.path.insert(0,'.'); from dis65 import OPS, SIZE
raw=open(sys.argv[1],'rb').read(); base=raw[0]|raw[1]<<8; b=raw[2:]
a=int(sys.argv[2],16); stop=int(sys.argv[3],16); mode=sys.argv[4] if len(sys.argv)>4 else 'd'
if mode=='x':
    while a<stop:
        ch=b[a-base:a-base+16]; print('%04X '%a+' '.join('%02X'%c for c in ch)+'  '+''.join(chr(c) if 32<=c<127 else '.' for c in ch)); a+=16
else:
    while a<stop:
        o=b[a-base]
        if o not in OPS: print('%04X  .byte $%02X'%(a,o)); a+=1; continue
        mn,md=OPS[o]; n=SIZE[md]; v=b[a-base+1:a-base+n]
        w=(v[0]|v[1]<<8) if n==3 else (v[0] if n==2 else None)
        if md=='rel': w=a+2+((v[0]^0x80)-0x80)
        print('%04X  %-9s %s %s'%(a,' '.join('%02X'%c for c in b[a-base:a-base+n]),mn,'' if w is None else '$%04X %s'%(w,md)))
        a+=n
