import sys; sys.path.insert(0,'.')
from dis65 import Dis
d=Dis(sys.argv[1],sys.argv[2:]); d.run()
a=d.base
while a<d.end:
    if a not in d.kind:
        s=a
        while a<d.end and a not in d.kind: a+=1
        chunk=d.b[s-d.base:a-d.base]
        print('%04X-%04X %5d  %s'%(s,a-1,a-s,' '.join('%02X'%c for c in chunk[:20])))
    else: a+=1
