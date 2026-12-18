# -*- coding: cp1251 -*-
# fast6502.py - emu6502 (Free Pascal, В.) като споделена библиотека
#   BIOS ($F000-$F01F) и входно-изходните портове в паметта се викат в Python (host.py)
import ctypes, os
_root=os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
LIB=os.environ.get('EMU6502LIB') or os.path.join(_root,'emu6502lib.dll' if os.name=='nt' else 'libemu6502lib.so')
L=ctypes.CDLL(LIB)
CB=ctypes.CFUNCTYPE(ctypes.c_int32,ctypes.c_int32,ctypes.c_int32)
WRCB=ctypes.CFUNCTYPE(None,ctypes.c_int32,ctypes.c_int32)
RDCB=ctypes.CFUNCTYPE(ctypes.c_int32,ctypes.c_int32)
for f in ('emu_mem','emu_prof_ins','emu_prof_cyc'): getattr(L,f).restype=ctypes.c_void_p
L.emu_count.restype=ctypes.c_uint64
L.emu_run.argtypes=[ctypes.c_int32,ctypes.c_uint64]; L.emu_run.restype=ctypes.c_int32
MEM=memoryview((ctypes.c_ubyte*65536).from_address(L.emu_mem())).cast('B')
PINS=(ctypes.c_uint64*65536).from_address(L.emu_prof_ins()); PCYC=(ctypes.c_uint64*65536).from_address(L.emu_prof_cyc())
class FCPU:
    """rd/wr: {адрес: функция} както в cpu6502.CPU; bios(adr, ay) -> ay; cmos: W65C02 (по подразбиране) / NMOS"""
    def __init__(s,rd=None,wr=None,bios=None,cmos=True,prof=False):
        s.m=MEM; s.m[:]=bytes(65536); s.bios=bios; s.rd=rd or {}; s.wr=wr or {}; s.pc=0; s.err=None
        L.emu_set_cmos(int(cmos)); L.emu_reset_counts(); L.emu_prof(int(prof))
        def cb(adr,ay):
            try: return s.bios(adr,ay)&0xFFFF
            except Exception as e: s.err=e; return -1
        def rdcb(a):
            try: return s.rd[a](a)&255
            except Exception as e: s.err=e; return -1
        def wrcb(a,v):
            try: s.wr[a](a,v)
            except Exception as e: s.err=e
        s._cb=CB(cb); s._rd=RDCB(rdcb); s._wr=WRCB(wrcb)
        L.emu_set_bios(s._cb); L.emu_set_io(s._rd,s._wr)
        for a in range(65536): pass
        s._ports=set(s.rd)|set(s.wr)
        for a in s._ports: L.emu_io_port(a,1)
        L.emu_set_s(0xFF)
    def close(s):
        for a in s._ports: L.emu_io_port(a,0)
    steps=property(lambda s: L.emu_count(0))
    cycles=property(lambda s: L.emu_count(1))
    def counts(s): return dict(zip(('инструкции','тактове','нова страница (индекс)','взети разклонения','разклонения в нова страница','десетични ADC/SBC'),(L.emu_count(k) for k in range(6))))
    def reg(s,r): return L.emu_get_reg('AXYPS'.index(r) if r!='PC' else 5)
    def setreg(s,r,v): L.emu_set_reg('AXYPS'.index(r) if r!='PC' else 5,v)
    def profile(s): return PINS,PCYC
    def run(s,maxsteps=400_000_000):
        r=L.emu_run(s.pc,maxsteps); s.pc=L.emu_pc(); return r
