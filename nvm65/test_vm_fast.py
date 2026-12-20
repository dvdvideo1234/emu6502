# -*- coding: cp1251 -*-
# test_vm с emu6502 (бърз) срещу cpu6502.py и NVM
import sys, os, glob, time
D=os.environ.get('NVM65','new6502'); sys.path.insert(0,D); sys.path.insert(0,os.path.dirname(os.path.abspath(__file__))); os.chdir(D)
import cpu6502, asm6502, run_nvm, host, fast6502
src=open('N65FORTH.src',encoding='cp1251').read()
org,vm,sym=asm6502.assemble(src+'\n  align 2\nforth:\n')
data=open('N65FORTH.bin','rb').read()
def runfast(text):
    c=fast6502.FCPU(); c.m[0x300:0x300+len(data)]=data
    h=host.Host(c.m,text); c.bios=h.bios; c.pc=sym['init']
    c.close(); c.rd={a:h.rd for a in host.Host.RD}; c.wr={a:h.wr for a in host.Host.WR}
    for a in set(c.rd)|set(c.wr): fast6502.L.emu_io_port(a,1)
    c._ports=set(c.rd)|set(c.wr); r=c.run(); c.close()
    if c.err and not isinstance(c.err,host.Done): raise c.err
    return h.out.decode('latin1'),c.steps,r
def runslow(text):
    mem=bytearray(65536); mem[0x300:0x300+len(data)]=data; h=host.Host(mem,text)
    c=cpu6502.CPU(mem,rd={a:h.rd for a in host.Host.RD},wr={a:h.wr for a in host.Host.WR},bios=h.bios); c.pc=sym['init']
    try:
        while c.steps<400_000_000: c.step()
    except host.Done: pass
    return h.out.decode('latin1'),c.steps
bad=0; T=[open(f).read() for f in sorted(glob.glob('tests_*.txt'))]
for t in T:
    t0=time.time(); of,sf,r=runfast(t); t1=time.time(); os_,ss=runslow(t); t2=time.time(); on,n,x=run_nvm.run('kernel.f',t)
    ok=of==os_==on; bad+=not ok
    print('OK ' if ok else 'DIFF', repr(t[:30]).ljust(34),'emu6502 %9d инстр %6.2fs | cpu6502.py %9d инстр %6.1fs | x%.0f'%(sf,t1-t0,ss,t2-t1,(t2-t1)/max(t1-t0,1e-3)), '' if sf==ss else 'БРОЙ РАЗЛИЧЕН')
    if not ok: print('--- emu6502:\n'+of[-400:]+'\n--- cpu6502:\n'+os_[-400:])
print('неуспешни',bad,'от',len(T))
