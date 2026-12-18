unit BaseUnit;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils;

type
  bytep = ^byte;
  str3   = string[3];
  str7   = string[7];
  str15  = string[15];
  byteAry  = array of byte;
  tCPUflag = (fc, fz, fi, fd, fb, fx, fv, fn);
  flagSet = packed set of tCPUflag;
  pFlagset= ^FlagSet;
  wordAdressable = array[word] of byte;

  tByteRegister = object
    fReg: byte;
    //function  Adr: bytep;
  end;

  tbyteIndex = object(tByteRegister)
    procedure incr;
    procedure decr;
  end;

  tFlagRegister = object(tByteRegister)
    procedure SetFlags(f: flagset; NewStates: byte);
    procedure SetFlag(f: tCPUflag; stat: boolean = true);
    procedure clrFlag(f: tCPUflag);
    function  GetFlag(f: tCPUflag): boolean;
    function  ZN(Value: byte): byte;
    function  GetC: boolean;
  end;


  tRegisters = packed object
    yReg, aReg, xReg:  tByteRegister;
    pReg:  tFlagRegister;
    sReg, shReg: tbyteIndex;
    pcLo, PcHi: tByteRegister;
    procedure RL(var b: byte; f: boolean = false);
    procedure RR(var b: byte; f: boolean = false);
    procedure SB(Value: byte);
    procedure AD(Value: byte);
    procedure cp(reg, value: byte);
    procedure incr(var b: byte);
    procedure decr(var b: byte);
  end;

  function byte2hex(nr: byte): str3;
  function word2hex(address: word): str7;
  function byte2bin(nr: byte): str15;
  function divmod(var w: dword; d: dword): dword;
  function fromTwosCom(v, mask: BYTE): integer;
  {$asmMode intel}
  function  ROLD(d: dword; ind: byte): dword;

var
  Cmos: boolean = true;      { W65C02 (Neo6502): N,Z от десетичния резултат, +1 такт }
  DecExtra: byte = 0;

const
  testary: array[0..8] of byte = ($a2,1, $ca, $ca, $a0, $ff, $c8, $c8, 0);

implementation

{num2hex}

  function divmod(var w: dword; d: dword): dword;   { чист Pascal: работи и на 64 бита }
  begin
    Result := w mod d;
    w := w div d;
  end;

  {$asmMode intel}
  function  ROLD(d: dword; ind: byte): dword;
  label stayz;
  begin asm
    xor edx,edx
    inc edx
    mov cl,ind
    mov eax,d
    and cl,31
    shl edx,cl

    mov ecx,edx
    and ecx,eax // one bit isolate
    xor eax,ecx // and zeroed

    dec edx    // mask

    and edx,eax
    xor eax,edx
    shl edx,1
    jecxz stayz
    inc  edx
stayz:
    or  eax,edx
    mov Result,eax
  end; end;

function  RORD(d: dword; ind: byte): dword;
label stayz;
begin asm
  xor edx,edx
  inc edx
  mov cl,ind
  mov eax,d
  and cl,31
  shl edx,cl

  mov ecx,edx  // one bit isolate

  dec edx    // mask
  or  edx,ecx

  and edx,eax
  xor eax,edx
  shr edx,1
  jnc stayz
  or  edx,ecx
stayz:
  or  eax,edx
  mov Result,eax
end; end;

  function fromTwosCom(v, mask: BYTE): integer;
  begin
    result :=  (v and pred(mask)) - (v and mask);
  end;

  function FromBCD(b: byte): byte;
  var  tmp: dword;
  begin
    tmp := b;
    result := divmod(tmp, 16) + (10 * tmp);
  end;

  function ToBCD(w: byte): word;
  var  tmp: dword;
  begin
    tmp := w;
    result := divmod(tmp, 10) + (16 * tmp);
  end;


  function dig2char(nr: byte): char;
  const
    HexStr: packed array[0..15] of char =
      ('0', '1', '2', '3', '4', '5', '6', '7', '8', '9', 'A', 'B', 'C', 'D', 'E', 'F');
  begin
    Result :=  HexStr[nr and $F];
  end;

  function byte2hex(nr: byte): str3;
  begin
    Result := dig2char(nr shr 4) + dig2char(nr);
  end;

  function byte2bin(nr: byte): str15;
  var i: word;
  begin result := '';
    for i := 1 to 8 do begin
      Result := Result + dig2char(ord(nr > $7f));
      nr := nr shl 1;
    end;
  end;

  function word2hex(address: word): str7;
  begin
    Result := byte2hex(wordRec(address).hi) + byte2hex(wordRec(address).lo);
  end; {num2hex}


  procedure tbyteIndex.incr;
  begin
    inc(fReg);
  end;

  procedure tbyteIndex.decr;
  begin
    dec(fReg);
  end;

  function tFlagRegister.ZN(Value: byte): byte;
  begin
    setflag(fz, Value = 0);
    setflags([fn], Value);
    result := Value;
  end;

  procedure tFlagRegister.SetFlags(f: flagset; NewStates: byte);
  begin
    newStates := bytep(@f)^ and NewStates;
    pflagset(@fReg)^ := pflagset(@fReg)^ - f;
    fReg := fReg or NewStates;
  end;

  procedure tFlagRegister.clrFlag(f: tCPUflag);
  begin
    pflagset(@fReg)^ := pflagset(@fReg)^ - [f];
  end;

  procedure tFlagRegister.SetFlag(f: tCPUflag; stat: boolean);
  begin
    if stat then
      pflagset(@fReg)^ := pflagset(@fReg)^ + [f]
    else  clrFlag(f);
  end;

  function  tFlagRegister.GetFlag(f: tCPUflag): boolean;
  begin
    result := f in pflagset(@fReg)^;
  end;

  function  tFlagRegister.GetC: boolean;
  begin
    result := fc in pflagset(@fReg)^;
  end;

procedure tRegisters.SB(Value: byte);
  var  r, al: integer;   v, c: byte;
  begin
    v := aReg.fReg; c := Ord(odd(pReg.fReg));
    r := v - Value - 1 + c;                                  { двоичен резултат: C и V }
    preg.setflag(fc, r >= 0);
    preg.setflag(fv, (v xor Value) and (v xor r) and $80 <> 0);
    if pReg.Getflag(fd) then begin
      if Cmos then begin                                     { 65C02 }
        al := (v and $0F) - (Value and $0F) + c - 1;
        if r < 0 then r := r - $60;
        if al < 0 then r := r - $06;
        aReg.fReg := r and $ff;
        preg.zn(aReg.fReg); DecExtra := 1;
      end else begin                                         { NMOS: N, V, Z от двоичния резултат }
        preg.zn(r and $ff);
        al := (v and $0F) - (Value and $0F) + c - 1;
        if al < 0 then al := ((al - $06) and $0F) - $10;
        r := (v and $F0) - (Value and $F0) + al;
        if r < 0 then r := r - $60;
        aReg.fReg := r and $ff;
      end;
    end else begin
      aReg.fReg := r and $ff;
      preg.zn(aReg.fReg);
    end;
  end;

  procedure  tRegisters.cp(reg, value: byte);
  var res: SmallInt;
  begin
    res := Reg - value;
    preg.setflag(fc, res >= 0);
    preg.zn(res);
  end;

  procedure tRegisters.AD(Value: byte);
    var  r, al, sv: integer;   v, c: byte;
    begin
      v := aReg.fReg; c := Ord(odd(pReg.fReg));
      if preg.Getflag(fd) then begin
        al := (v and $0F) + (Value and $0F) + c;
        if al >= $0A then al := ((al + $06) and $0F) + $10;
        r := (v and $F0) + (Value and $F0) + al;
        sv := shortint(v and $F0) + shortint(Value and $F0) + al;
        preg.setflag(fv, (sv < -128) or (sv > 127));
        if not Cmos then begin
          preg.zn(r and $ff);                                { NMOS: N от междинния, Z от двоичния }
          preg.setflag(fz, ((v + Value + c) and $ff) = 0);
        end;
        if r >= $A0 then r := r + $60;
        preg.setflag(fc, r >= $100);
        aReg.fReg := r and $ff;
        if Cmos then begin preg.zn(aReg.fReg); DecExtra := 1; end;
      end else begin
        r := v + Value + c;
        preg.setflag(fc, r > $ff);
        preg.setflag(fv, (not (v xor Value)) and (v xor r) and $80 <> 0);
        aReg.fReg := r and $ff;
        preg.zn(aReg.fReg);
      end;
    end;

  procedure  tRegisters.RL(var b: byte; f: boolean);
  begin
    preg.setflag(fc, b>$7f );
    b := preg.zn((b shl 1)  or ord(f));
  end;

  procedure  tRegisters.RR(var b: byte; f: boolean);
  begin
    preg.setflag(fc, odd(b) );
    b := preg.zn((b shr 1) or (ord(f) shl 7));
  end;

  procedure  tRegisters.incr(var b: byte);
  begin
    b := preg.zn(b+1);
  end;

  procedure  tRegisters.decr(var b: byte);
  begin
    b := preg.zn(b-1);
  end;

end.


