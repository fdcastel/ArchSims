{ Runs cases on the original Neander, which is used as a whole unit, unchanged. }
program OracleNeander;

uses
  {$IFDEF UNIX} cthreads, {$ENDIF} SysUtils, Classes, Neander;

{$I common.inc}

type
  TNothing = class
    procedure DoNothing;
  end;

procedure TNothing.DoNothing;
begin
end;

var
  CPU: TNeander;
  Nothing: TNothing;
  Line, Steps, Regs, Cells, Text, Changes: string;
  Before: array[0..255] of byte;
  i, n, Address, Size: integer;
  Halted: boolean;

procedure Clear;
var
  k: integer;
begin
  for k := 0 to 255 do
    CPU.Memoria[k] := 0;
end;

begin
  Nothing := TNothing.Create;
  CPU := TNeander.Create;
  CPU.OnBaseChanged := Nothing.DoNothing;
  CPU.OnACChanged := Nothing.DoNothing;
  CPU.OnPCChanged := Nothing.DoNothing;
  CPU.OnCountersChanged := Nothing.DoNothing;
  CPU.OnMemoryChanged := Nothing.DoNothing;

  if ParamStr(1) = 'mem' then
  begin
    for i := 0 to 255 do
      CPU.Memoria[i] := (i * 7 + 3) and 255;
    Halt(CPU.Memoria.Salvar(ParamStr(2)));
  end;

  while not Eof do
  begin
    ReadLn(Line);
    Steps := Next(Line, ' ');
    Regs := Next(Line, ' ');
    Next(Line, ' ');                        { N and Z always follow AC }
    Clear;
    Cells := Next(Line, ' ');
    while (Cells <> '') and (Cells <> '-') do
    begin
      Text := Next(Cells, ';');
      Address := Num(Next(Text, '='));
      while Text <> '' do
      begin
        CPU.Memoria[Address] := Num(Copy(Text, 1, 2));
        Address := (Address + 1) and 255;
        Delete(Text, 1, 2);
      end;
    end;
    CPU.AC := Num(Next(Regs, ','));
    CPU.PC := Num(Next(Regs, ','));
    for i := 0 to 255 do
      Before[i] := CPU.Memoria[i];
    CPU.ZerarContadores;

    Text := CPU.Mnemonico(CPU.PC);
    if CPU.Memoria[CPU.PC] and $F0 in TemOperando then
      Size := 2
    else
      Size := 1;

    n := 0;
    Halted := False;
    while (n < Num(Steps)) and not Halted do
    begin
      Halted := CPU.Mnemonico(CPU.PC) = 'HLT';
      CPU.Step;
      inc(n);
    end;

    Changes := '';
    for i := 0 to 255 do
      if CPU.Memoria[i] <> Before[i] then
        Changes := Changes + Hex(i, 2) + '=' + Hex(CPU.Memoria[i], 2) + ';';
    Line := '';
    if CPU.N then Line := Line + 'N';
    if CPU.Z then Line := Line + 'Z';
    if Halted then Line := Line + 'H';
    WriteLn(Hex(CPU.AC, 2), ',', Hex(CPU.PC, 2), ' ', OrDash(Line), ' ', OrDash(Changes), ' ',
      CPU.Memoria.Acessos, ' ', n, ' ', Size, ' ', Text);
  end;
  Halt(0);                                  { the CPU is a suspended thread: do not wait for it }
end.
