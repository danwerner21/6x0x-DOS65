# Suggest code entry points inside unclassified gaps (strict criteria)
import sys; sys.path.insert(0,'.')
from dis65 import Dis, OPS, SIZE, KERNAL
import runpy
d=Dis(sys.argv[1],sys.argv[2:]); d.run()
known=set(KERNAL)
for h in sys.argv[2:]:
    known|=set(runpy.run_path(h).get('LABELS',{}).keys())
def trial(a):
    x=a; n=0; tgts=[]
    while True:
        if not d.inr(x) or x in d.kind: return None
        o=d.byte(x)
        if o not in OPS or o==0: return None
        mn,md=OPS[o]; sz=SIZE[md]
        if any((x+i) in d.kind for i in range(sz)): return None
        if md in('abs','abx','aby','ind') and d.word(x+1)<0x100 : return None
        if mn in('jsr','jmp') and md=='abs':
            t=d.word(x+1)
            if not (d.kind.get(t)=='c' or t in known or (d.inr(t) and t not in d.kind)): return None
            if d.kind.get(t)=='c' or t in known: tgts.append(t)
        n+=1; x+=sz
        if mn in('rts','rti') or (mn=='jmp'): return (n,x,tgts)
out=[]
a=d.base
while a<d.end:
    if a in d.kind: a+=1; continue
    s=a
    while a<d.end and a not in d.kind: a+=1
    # candidate starts: gap start, and right after an rts/jmp terminator inside the gap
    cands=[s]
    r=trial(s)
    if r and r[1]<a: cands.append(r[1])
    for c in cands:
        r=trial(c)
        if r and r[0]>=3 and r[2]: out.append(c); print('%04X  %3d insns, calls %s'%(c,r[0],' '.join('%04X'%t for t in r[2][:4])))
print('SUGGEST =',['0x%04X'%x for x in out])
