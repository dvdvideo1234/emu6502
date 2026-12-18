# -*- coding: cp1251 -*-
# кроскомпилация на NVM65 (XCOMP KT.F) на 6502 с emu6502; NVM65=<папката new6502>, CPU=nmos за NMOS
import sys, os, time
D=os.environ.get('NVM65','new6502'); sys.path.insert(0,D); sys.path.insert(0,os.path.dirname(os.path.abspath(__file__)))
import nibforth, asm6502, host, nvm
D=D.rstrip('/\\')+'/'
src=open(D+'N65FORTH.src',encoding='cp1251').read()
org,vm,sym=asm6502.assemble(src+'\n  align 2\nforth:\n')
kern=open(sys.argv[1] if len(sys.argv)>1 else D+'kernel.f',encoding='cp1251').read()
# KT: ядрото без CODE>/ASM (етап 5) - (FINDX) става празна дума
kt=kern
# домакинът: същото ядро, сглобено на $3000, без махане на имената
hx=nibforth.build(kern,base=0x3000,strip=False)
vms=''.join('$%X VMSYM %s\n'%(v,k.upper()) for k,v in sorted(sym.items()))
L1=lambda s: s.encode('cp1251').decode('latin1')
files={'XCOMP.F':L1(open(D+'XCOMP.F',encoding='cp1251').read()),'VMSYMS.F':vms,'KT.F':L1(kt)}
mem=bytearray(65536); img=hx.image(); mem[hx.base:hx.base+len(img)]=img
h=host.Host(mem,'LOAD XCOMP.F\nLOAD VMSYMS.F\nXCOMP KT.F\nXIMAGE SAVE OUT.BIN\n',files)
hx.vmsyms()
n=None and nvm.NVM(mem,bios=h.bios,biosxt=hx.vmsym['bios'],native=nvm.natives(hx))
import os
import fast6502
import os; CMOS=(os.environ.get('CPU','c02')!='nmos'); c=fast6502.FCPU(cmos=CMOS,prof=True); mem=c.m; mem[0x300:0x300+len(vm)]=vm
img=hx.image(); mem[hx.base:hx.base+len(img)]=img
c0=hx.words['COLD'].xt; mem[sym['forth']]=c0&255; mem[sym['forth']+1]=c0>>8
h=host.Host(mem,'LOAD XCOMP.F\nLOAD VMSYMS.F\nXCOMP KT.F\nXIMAGE SAVE OUT.BIN\n',files)
c.bios=h.bios; c.pc=sym['init']
t0=time.time(); r=c.run(); dt=time.time()-t0
print(h.out.decode('latin1')[-120:]); print('emu6502 (%s): %.2fs'%('W65C02' if CMOS else 'NMOS',dt),c.counts())
import bisect, json
PI,PC=c.profile(); L=sorted((v,k) for k,v in sym.items() if 0x300<=v<sym['forth']); A=[v for v,_ in L]
agg={}
for a in range(0x300,sym['forth']):
    if PI[a]:
        i=bisect.bisect_right(A,a)-1; k=L[i][1]; x=agg.setdefault(k,[0,0]); x[0]+=PI[a]; x[1]+=PC[a]
oth=sum(PC[a] for a in range(65536) if not (0x300<=a<sym['forth'])); T=c.cycles
json.dump({'cmos':CMOS,'counts':c.counts(),'agg':agg,'other':oth},open('prof_%s.json'%('c02' if CMOS else 'nmos'),'w'),ensure_ascii=False)
for k,(n,cy) in sorted(agg.items(),key=lambda x:-x[1][1])[:22]: print('  %-14s инстр %11d  тактове %11d  %5.1f%%'%(k,n,cy,100*cy/T))
print('  извън VM (BIOS)', oth)
out=h.wfiles.get('OUT.BIN'); print('OUT',len(out) if out else None)
nibforth.SHORTLIT=False
class X2(nibforth.X):
    def __init__(s,*a,**k): super().__init__(*a,**k); s.tail=False
nibforth.X=X2
ref=nibforth.build(kt,base=sym['forth']).image(); print('същият като еталона:', bytes(out)==ref)
