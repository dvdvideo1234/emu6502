program bench;
{$mode objfpc}{$H+}
uses BaseUnit, EmuUnit, SysUtils, DateUtils;
const code: array[0..19] of byte = ($A9,$00, $85,$10, $A2,$00, $A0,$00, $C8, $D0,$FD, $E8, $D0,$F8, $C6,$10, $D0,$F2, $00, $00);
var i: integer; t: TDateTime; ms: Int64;
begin
  for i := 0 to $FFFF do cpu.fmemory[i] := 0;
  for i := 0 to high(code) do cpu.fmemory[$800+i] := code[i];
  cpu.Debug := false; cpu.regs.sReg.fReg := $FF;
  t := Now; cpu.ExecEmul($800); ms := MilliSecondsBetween(Now, t);
  writeln('X=', byte2hex(cpu.x), ' Y=', byte2hex(cpu.y), ' [$10]=', byte2hex(cpu.fmemory[$10]), ' PC=', word2hex(cpu.pc));
  writeln('33751811 инструкции за ', ms, ' ms = ', (33751811/ms/1000):0:1, ' млн./с');
end.
