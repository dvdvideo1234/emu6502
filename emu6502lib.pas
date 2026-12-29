library emu6502lib;
{$mode objfpc}{$H+}
{ Библиотека около EmuUnit (emu6502 на В.):
  памет, BIOS на $F000-$F01F, входно-изходни портове в паметта, брояч на инструкции и тактове,
  профил по адреси (брой изпълнения и тактове на всеки адрес) }
uses BaseUnit, EmuUnit;
type TBiosCB = function(adr: longint; ay: longint): longint; cdecl;
     TQArr = array[word] of QWord;
var bioscb: TBiosCB = nil; steps: QWord = 0; cycles: QWord = 0;
    cntPX: QWord = 0; cntBrPage: QWord = 0; cntBrTaken: QWord = 0; cntDec: QWord = 0;
    BaseCyc: array[byte] of byte; PXcyc: array[byte] of byte;   { основни тактове; +1 при нова страница }
    Prof: boolean = false; ProfIns, ProfCyc: TQArr;

function nm(o: byte): string; begin result := cpu.fopers[cpu.fOpInds[o]].n; end;

procedure MakeTables;
var o: integer; n: string; a: aType; rd, st, rmw: boolean;
begin
  for o := 0 to 255 do begin
    n := nm(o); a := cpu.fprecode[o];
    st := (n = 'STA') or (n = 'STX') or (n = 'STY') or (n = 'STZ');
    rmw := ((n = 'INC') or (n = 'DEC') or (n = 'ASL') or (n = 'LSR') or (n = 'ROL') or (n = 'ROR')
            or (n = 'TRB') or (n = 'TSB') or (n = 'RMB') or (n = 'SMB')) and (a <> aRa);
    rd := not st and not rmw;
    if st then OpKind[o] := 1 else if rmw then OpKind[o] := 2 else OpKind[o] := 0;
    PXcyc[o] := 0;
    case a of
      aIM, aRl: BaseCyc[o] := 2;
      aZ:  if rmw then BaseCyc[o] := 5 else BaseCyc[o] := 3;
      aZX, aZY: if rmw then BaseCyc[o] := 6 else BaseCyc[o] := 4;
      aA:  if rmw then BaseCyc[o] := 6 else BaseCyc[o] := 4;
      aAX, aAY: if rmw then begin
                  BaseCyc[o] := 7;
                  if Cmos and (n <> 'INC') and (n <> 'DEC') then begin BaseCyc[o] := 6; PXcyc[o] := 1; end;
                end else if st then BaseCyc[o] := 5
                else begin BaseCyc[o] := 4; PXcyc[o] := 1; end;
      aIX: BaseCyc[o] := 6;
      aIY: if st then BaseCyc[o] := 6 else begin BaseCyc[o] := 5; PXcyc[o] := 1; end;
      aZI, aZR: BaseCyc[o] := 5;
      aXI: BaseCyc[o] := 6;
    else BaseCyc[o] := 2;
    end;
    if (n = 'PHA') or (n = 'PHP') or (n = 'PHX') or (n = 'PHY') or (n = 'WAI') or (n = 'STP') then BaseCyc[o] := 3;
    if (n = 'PLA') or (n = 'PLP') or (n = 'PLX') or (n = 'PLY') then BaseCyc[o] := 4;
    if (n = 'RTS') or (n = 'RTI') or (n = 'JSR') then BaseCyc[o] := 6;
    if n = 'BRK' then BaseCyc[o] := 7;
    if Cmos and (n = 'NOP') and (o <> $EA) then          { свободните кодове на 65C02 }
      if (o and $07) = 3 then BaseCyc[o] := 1 else if o = $5C then BaseCyc[o] := 8;
    if o = $4C then BaseCyc[o] := 3;
    if o = $6C then if Cmos then BaseCyc[o] := 6 else BaseCyc[o] := 5;
  end;
end;

function emu_mem: pointer; cdecl; begin result := @cpu.fmemory[0]; end;
procedure emu_set_bios(cb: TBiosCB); cdecl; begin bioscb := cb; end;
procedure emu_set_io(rd: TIoRd; wr: TIoWr); cdecl; begin IoRd := rd; IoWr := wr; end;
procedure emu_io_port(adr: longint; on: longint); cdecl;
var i: integer;
begin
  IoMap[adr and $FFFF] := on <> 0; IoAny := false;
  for i := 0 to $FFFF do if IoMap[i] then begin IoAny := true; break; end;
end;
procedure emu_set_cmos(on: longint); cdecl; begin Cmos := on <> 0; cpu.SetModel; MakeTables; end;
procedure emu_set_brk(real: longint); cdecl; begin BrkReal := real <> 0; end;
procedure emu_reset_counts; cdecl;
begin steps := 0; cycles := 0; cntPX := 0; cntBrPage := 0; cntBrTaken := 0; cntDec := 0;
      FillChar(ProfIns, SizeOf(ProfIns), 0); FillChar(ProfCyc, SizeOf(ProfCyc), 0); end;
procedure emu_prof(on: longint); cdecl; begin Prof := on <> 0; end;
function emu_prof_ins: pointer; cdecl; begin result := @ProfIns; end;
function emu_prof_cyc: pointer; cdecl; begin result := @ProfCyc; end;
{ k: 0 инструкции, 1 тактове, 2 нови страници (индекс), 3 взети разклонения, 4 разклонения в нова страница, 5 десетични ADC/SBC }
function emu_count(k: longint): QWord; cdecl;
begin
  case k of 0: result := steps; 1: result := cycles; 2: result := cntPX; 3: result := cntBrTaken;
            4: result := cntBrPage; 5: result := cntDec; else result := 0; end;
end;
function emu_pc: longint; cdecl; begin result := cpu.pc; end;
procedure emu_set_s(s: longint); cdecl; begin cpu.regs.sReg.fReg := s; end;
function emu_get_reg(r: longint): longint; cdecl;
begin case r of 0: result := cpu.a; 1: result := cpu.x; 2: result := cpu.y; 3: result := cpu.p; 4: result := cpu.regs.sReg.fReg; else result := cpu.pc; end; end;
procedure emu_set_reg(r, v: longint); cdecl;
begin case r of 0: cpu.regs.aReg.fReg := v; 1: cpu.regs.xReg.fReg := v; 2: cpu.regs.yReg.fReg := v; 3: cpu.p := v; 4: cpu.regs.sReg.fReg := v; else cpu.pc := v; end; end;

{ изпълнява от pc, докато BIOS/порт не спре (1), maxsteps (2), BRK или непознат код (3), WAI или STP (4) }
function emu_run(pc: longint; maxsteps: QWord): longint; cdecl;
var r: longint; p: word; o: byte; c: longint;
begin
  cpu.Debug := false; cpu.Running := true; cpu.Halted := false; cpu.pc := pc;
  while cpu.Running do begin
    if steps >= maxsteps then exit(2);
    p := cpu.pc;
    if (p >= $F000) and (p <= $F01F) then begin          { BIOS: A:Y -> A:Y, после RTS (6 такта) }
      inc(steps);
      r := bioscb(p, (cpu.a shl 8) or cpu.y);
      if r < 0 then exit(1);
      inc(cycles, 6);                                      { RTS; самата подпрограма не се брои }
      if Prof then begin inc(ProfIns[p]); inc(ProfCyc[p], 6); end;
      cpu.a := (r shr 8) and 255; cpu.regs.yReg.fReg := r and 255;
      cpu.pc := cpu.popAdr + 1;
      continue;
    end;
    o := cpu.fmemory[p]; DecExtra := 0;
    cpu.Execute;
    if not cpu.Running and (o <> 0) and not cpu.Halted then exit(1);           { спрян от порт }
    inc(steps);
    c := BaseCyc[o] + cpu.fExtra + DecExtra;
    if cpu.fPX then begin inc(cntPX); c := c + PXcyc[o]; end;
    if cpu.fExtra > 0 then begin inc(cntBrTaken); if cpu.fExtra > 1 then inc(cntBrPage); end;
    if DecExtra > 0 then inc(cntDec);
    inc(cycles, c);
    if Prof then begin inc(ProfIns[p]); inc(ProfCyc[p], c); end;
    if cpu.Halted then exit(4);                              { WAI или STP }
    cpu.pc := cpu.pc + 1;
  end;
  result := 3;   { BRK / непознат код }
end;

exports emu_mem, emu_set_bios, emu_set_brk, emu_set_io, emu_io_port, emu_set_cmos, emu_reset_counts, emu_prof,
        emu_prof_ins, emu_prof_cyc, emu_count, emu_pc, emu_set_s, emu_get_reg, emu_set_reg, emu_run;
begin
  MakeTables;
end.
