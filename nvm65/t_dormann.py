# -*- coding: cp1251 -*-
# Функционалният тест на Клаус Дорман (6502_functional_test.bin) и десетичният тест на Брус Кларк върху emu6502
#   py t_dormann.py <bin> <старт> <адрес на успеха> [cmos]
import sys, os, time
sys.path.insert(0,os.path.dirname(os.path.abspath(__file__))); import fast6502
L=fast6502.L
def trapped(m,pc,c=None):
    if c is not None:                                   # наистина ли стои на място: още 3 инструкции
        c.run(c.steps+3)
        if c.pc!=pc: return False
    o=m[pc]
    if o==0x4C and (m[pc+1]|m[pc+2]<<8)==pc: return True          # jmp *
    if (o&0x1F)==0x10 and m[pc+1]==0xFE: return True                # bxx *
    return False
def run(binfile,start,ok,cmos=False,limit=200_000_000):
    c=fast6502.FCPU(cmos=cmos); data=open(binfile,'rb').read(); c.m[:len(data)]=data
    L.emu_set_brk(1); c.pc=start; t=time.time()
    try:
        while c.steps<limit:
            c.run(c.steps+100_000)
            if trapped(c.m,c.pc,c): break
    finally: L.emu_set_brk(0)
    return c.pc, c.steps, c.cycles, time.time()-t
if __name__=='__main__':
    pc,st,cy,dt=run(sys.argv[1],int(sys.argv[2],0),int(sys.argv[3],0),len(sys.argv)>4)
    print('спря на $%04X (%s), %d инструкции, %d такта, %.2f с'%(pc,'УСПЕХ' if pc==int(sys.argv[3],0) else 'ГРЕШКА',st,cy,dt))
