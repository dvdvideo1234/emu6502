# -*- coding: cp1251 -*-
# проверки: десетичен режим (65C02 и NMOS), PHP/PLP, входно-изходни портове
import sys; import os; sys.path.insert(0,os.path.dirname(os.path.abspath(__file__))); import fast6502
def run(code,cmos=True,**kw):
    code=code+[0]; c=fast6502.FCPU(cmos=cmos,**kw); c.m[0x800:0x800+len(code)]=bytes(code); c.pc=0x800; r=c.run(1000); c.close()
    return c
F=lambda c: c.reg('P')
# (A, операнд, C, ADC/SBC) -> очаквано за 65C02: (A, C, Z, N)
DEC=[('ADC',0x58,0x46,0,(0x04,1)),('ADC',0x12,0x34,0,(0x46,0)),('ADC',0x15,0x26,0,(0x41,0)),('ADC',0x81,0x92,0,(0x73,1)),
     ('ADC',0x99,0x01,0,(0x00,1)),('ADC',0x79,0x00,1,(0x80,0)),('SBC',0x46,0x12,1,(0x34,1)),('SBC',0x40,0x13,1,(0x27,1)),
     ('SBC',0x32,0x02,0,(0x29,1)),('SBC',0x12,0x21,1,(0x91,0)),('SBC',0x21,0x34,1,(0x87,0)),('SBC',0x00,0x01,1,(0x99,0))]
ok=0
for cmos in (True,False):
    for op,a,b,cin,(ea,ec) in DEC:
        code=[0xF8, 0x38 if cin else 0x18, 0xA9,a, 0x69 if op=='ADC' else 0xE9, b, 0xD8]
        c=run(code,cmos); A=c.reg('A'); P=F(c); C=P&1; Z=(P>>1)&1; N=P>>7
        good=A==ea and C==ec and (not cmos or (Z==(A==0) and N==(A>>7)))
        ok+=good
        if not good: print('ГРЕШКА', 'CMOS' if cmos else 'NMOS',op,hex(a),hex(b),cin,'->',hex(A),C,Z,N,'очаквано',hex(ea),ec)
    print('десетичен режим','65C02' if cmos else 'NMOS ','тактове на последния тест',c.cycles)
print('десетичен режим: верни',ok,'от',2*len(DEC))
# PHP/PLP: P в стека с B=1 и бит5=1; PLP не слага B
c=run([0xA9,0x00, 0x08, 0x68, 0x85,0x10, 0xA9,0xFF, 0x48, 0x28])
print('PHP -> в стека $%02X (очаквано $32: Z+B+бит5)'%c.m[0x10], ' PLP $FF -> P = $%02X (очаквано $EF)'%F(c))
# входно-изходни портове: LDA $F004 (знак), STA $F001 (изход), INC $F010 (четене-промяна-запис)
out=[]; inp=[ord('Q')]; log=[]
c=run([0xAD,0x04,0xF0, 0x8D,0x01,0xF0, 0xEE,0x10,0xF0, 0xAD,0x10,0xF0, 0x85,0x11],
      rd={0xF004:lambda a: inp.pop(0), 0xF010:lambda a:(log.append(('rd',a)),7)[1]},
      wr={0xF001:lambda a,v: out.append(v), 0xF010:lambda a,v: log.append(('wr',a,v))})
print('порт $F004->$F001:',bytes(out),' INC $F010:',log,' $11 =',c.m[0x11])
