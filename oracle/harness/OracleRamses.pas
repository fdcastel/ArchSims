{ Runs cases on the original Ramses. Its unit depends on the windows, so the
  generator cuts the procedures out of it, unchanged, into the .inc files. }
program OracleRamses;

uses
  SysUtils, Math;

type
  TipoDado = (Hexadecimal, Decimal);

{$I vars.inc}

procedure Informa(s: string);
begin
end;

function HexToInt(s: string): integer; forward;

{$I Formata.inc}
{$I Valor.inc}
{$I Montar.inc}
{$I HexToInt.inc}
{$I Mnemonico.inc}
{$I ProximoPasso.inc}
{$I SalvarMemoria.inc}

{$I common.inc}

var
  Line, Steps, Regs, Flags, Cells, Text, Changes: string;
  Before: array[0..255] of byte;
  i, Count, Address, Size, Instr, Oper: integer;

begin
  Formato := Decimal;

  if ParamStr(1) = 'mem' then
  begin
    for i := 0 to 255 do
      Memoria[i] := (i * 7 + 3) and 255;
    SalvarMemoria(ParamStr(2));
    Halt(0);
  end;

  if ParamStr(1) = 'asm' then
  begin
    while not Eof do
    begin
      ReadLn(Line);
      Instr := 0;
      Oper := -1;
      if not Montar(Line, Instr, Oper) then
        WriteLn('ERROR')
      else if Oper < 0 then
        WriteLn(Hex(Instr, 2))
      else
        WriteLn(Hex(Instr, 2), Hex(Oper, 2));
    end;
    Halt(0);
  end;

  while not Eof do
  begin
    ReadLn(Line);
    Steps := Next(Line, ' ');
    Regs := Next(Line, ' ');
    Flags := Next(Line, ' ');
    Cells := Next(Line, ' ');
    FillChar(Memoria, 256, 0);
    while (Cells <> '') and (Cells <> '-') do
    begin
      Text := Next(Cells, ';');
      Address := Num(Next(Text, '='));
      while Text <> '' do
      begin
        Memoria[Address] := Num(Copy(Text, 1, 2));
        Address := (Address + 1) and 255;
        Delete(Text, 1, 2);
      end;
    end;
    Move(Memoria, Before, 256);
    for i := 0 to 3 do
      R[i] := Num(Next(Regs, ','));
    PC := Num(Next(Regs, ','));
    N := Has(Flags, 'N');
    Z := Has(Flags, 'Z');
    C := Has(Flags, 'C');
    Acessos := 0;

    Text := Trim(Mnemonico(PC));
    Size := 0;
    Count := 0;
    ContExec := True;                       { HLT clears it }
    { Past the first step, stop where the original would read outside its memory:
      an instruction in the last byte that needs an operand. }
    while (Count < Num(Steps)) and ContExec and
          ((Count = 0) or (PC < 255) or ((Memoria[255] and 240) in [$00, $60, $D0, $E0, $F0])) do
    begin
      ProximoPasso;
      inc(Count);
      if Size = 0 then
        Size := 1 + Ord(Pos(' ', RI) > 0);  { RI shows one or two bytes }
    end;

    Changes := '';
    for i := 0 to 255 do
      if Memoria[i] <> Before[i] then
        Changes := Changes + Hex(i, 2) + '=' + Hex(Memoria[i], 2) + ';';
    Line := '';
    if N = 1 then Line := Line + 'N';
    if Z = 1 then Line := Line + 'Z';
    if C = 1 then Line := Line + 'C';
    if not ContExec then Line := Line + 'H';
    Regs := '';
    for i := 0 to 3 do
      Regs := Regs + Hex(R[i], 2) + ',';
    WriteLn(Regs, Hex(PC, 2), ' ', OrDash(Line), ' ', OrDash(Changes), ' ', Acessos, ' ', Count, ' ', Size, ' ', Text);
  end;
end.
