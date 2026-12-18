program t1;
{$mode objfpc}{$H+}
uses BaseUnit, EmuUnit, SysUtils;
procedure run(name: string; const code: array of byte; org: word);
var i: integer;
begin
  for i := 0 to $FFFF do cpu.fmemory[i] := 0;
  for i := 0 to high(code) do cpu.fmemory[org+i] := code[i];
  cpu.Debug := false; cpu.regs.sReg.fReg := $FF;
  cpu.ExecEmul(org);
  writeln(name:8, '  A=', byte2hex(cpu.a), ' X=', byte2hex(cpu.x), ' Y=', byte2hex(cpu.y), ' PC=', word2hex(cpu.pc));
end;
begin
  // JMP $0806 ; LDA #1 ; BRK ; LDA #2 ; BRK          -> очаквано A=02
  run('JMP', [$4C,$06,$08, $A9,$01, $00, $A9,$02, $00], $800);
  // LDX #3 ; DEX ; BNE -3 ; BRK                       -> очаквано X=00
  run('BNE', [$A2,$03, $CA, $D0,$FD, $00], $800);
  // LDA #0 ; BEQ +2 ; LDY #1 ; LDX #9 ; BRK           -> очаквано Y=00 X=09
  run('BEQ', [$A9,$00, $F0,$02, $A0,$01, $A2,$09, $00], $800);
  // JSR $0810 ; LDY #5 ; BRK ; ... $0810: LDA #7 ; RTS -> очаквано A=07 Y=05
  run('JSR/RTS', [$20,$10,$08, $A0,$05, $00, 0,0,0,0,0,0,0,0,0,0, $A9,$07, $60], $800);
end.
