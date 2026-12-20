# -*- coding: cp1251 -*-
# сверка на тактовете: emu6502 (NMOS) срещу отделен справочен брояч върху cpu6502.py
import sys, os
D=os.environ.get('NVM65','new6502'); sys.path.insert(0,D); sys.path.insert(0,os.path.dirname(os.path.abspath(__file__))); os.chdir(D)
import cpu6502, asm6502, host, fast6502
src=open('N65FORTH.src',encoding='cp1251').read(); org,vm,sym=asm6502.assemble(src+'\n  align 2\nforth:\n')
data=open('N65FORTH.bin','rb').read(); text=open(sys.argv[1] if len(sys.argv)>1 else 'tests_arith.txt').read()
RMW={'inc','dec','asl','lsr','rol','ror'}; ST={'sta','stx','sty'}
def base(mn,md):
    if md=='imp': return {'pha':3,'php':3,'pla':4,'plp':4,'rts':6,'rti':6,'brk':7}.get(mn,2)
    if md in('imm','acc','a','rel'): return 2
    if md=='zp': return 5 if mn in RMW else 3
    if md in('zpx','zpy'): return 6 if mn in RMW else 4
    if md=='abs': return 6 if mn in RMW or mn=='jsr' else 3 if mn=='jmp' else 4
    if md in('absx','absy'): return 7 if mn in RMW else 5 if mn in ST else 4
    if md=='indx': return 6
    if md=='indy': return 6 if mn in ST else 5
    if md=='ind': return 5
    return 2
mem=bytearray(65536); mem[0x300:0x300+len(data)]=data; h=host.Host(mem,text)
c=cpu6502.CPU(mem,rd={a:h.rd for a in host.Host.RD},wr={a:h.wr for a in host.Host.WR},bios=h.bios); c.pc=sym['init']
cyc=0; px=0; br=0; brp=0
try:
    while True:
        pc=c.pc
        if 0xF000<=pc<=0xF01F: c.step(); cyc+=6; continue
        o=mem[pc]; mn,md=cpu6502.OP[o]; k=base(mn,md)
        if md in('absx','absy'):
            b=mem[pc+1]|mem[pc+2]<<8; i=c.X if md=='absx' else c.Y
            if (b>>8)!=((b+i)&0xFFFF)>>8:
                px+=1
                if mn not in RMW and mn not in ST: k+=1
        if md=='indy':
            z=mem[pc+1]; b=mem[z]|mem[(z+1)&255]<<8
            if (b>>8)!=((b+c.Y)&0xFFFF)>>8:
                px+=1
                if mn not in ST: k+=1
        c.step()
        if md=='rel' and c.pc!=pc+2:
            k+=1; br+=1
            if (c.pc>>8)!=((pc+2)>>8): k+=1; brp+=1
        cyc+=k
except host.Done: pass
print('справочен: инструкции %d тактове %d нова страница %d взети разклонения %d в нова страница %d'%(c.steps,cyc,px,br,brp))
f=fast6502.FCPU(bios=None,cmos=False); f.m[0x300:0x300+len(data)]=data; h2=host.Host(f.m,text); f.bios=h2.bios; f.pc=sym['init']; f.run()
print('emu6502  :',f.counts()); print('еднакъв изход:',h.out==h2.out)
