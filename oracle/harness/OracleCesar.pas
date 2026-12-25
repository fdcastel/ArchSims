{ Runs cases on the original Cesar. Its unit depends on the windows, so the
  generator cuts the procedures out of it, unchanged, into the .inc files. }
program OracleCesar;

uses
  SysUtils;

type
  TipoDado = (Hexadecimal, Decimal);
  TGrid = record Row: integer; end;
  TForm = record Grid: TGrid; end;

{$I vars.inc}
  ProgramaForm: TForm;                      { Entrada assembles at the selected grid row }

procedure Informa(s: string);
begin
end;

procedure Atualiza;
begin
end;

procedure AtualizaDisplay;
begin
end;

function HexToInt(s: string): integer; forward;
function DesmontaEndereco(m, reg: byte; ind: word): string; forward;

{$I Formata.inc}
{$I Valor.inc}
{$I Modo.inc}
{$I Entrada.inc}
{$I HexToInt.inc}
{$I Mnemonico.inc}
{$I DesmontaEndereco.inc}
{$I Operando.inc}
{$I Soma.inc}
{$I ProximoPasso.inc}
{$I SalvarMemoria.inc}

{$I common.inc}

var
  Line, Steps, Regs, Flags, Cells, Text, Changes: string;
  Before: array[0..65535] of byte;
  i, Count, Address, Size: integer;
  Shift: boolean;

begin
  Formato := Decimal;

  if ParamStr(1) = 'mem' then
  begin
    for i := 0 to 65535 do
      Memoria[i] := (i * 7 + i shr 8) and 255;
    SalvarMemoria(ParamStr(2));
    Halt(0);
  end;

  if ParamStr(1) = 'asm' then
  begin
    while not Eof do
    begin
      ReadLn(Line);
      Address := Num(Next(Line, ' '));
      ProgramaForm.Grid.Row := Address + 1;
      Size := Entrada(Line);
      Text := '';
      for i := 0 to Size - 1 do
        Text := Text + Hex(Memoria[Address + i], 2);
      if Size = 0 then
        Text := 'ERROR';
      WriteLn(Text);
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
    FillChar(Memoria, 65536, 0);
    while (Cells <> '') and (Cells <> '-') do
    begin
      Text := Next(Cells, ';');
      Address := Num(Next(Text, '='));
      while Text <> '' do
      begin
        Memoria[Address] := Num(Copy(Text, 1, 2));
        Address := (Address + 1) and 65535;
        Delete(Text, 1, 2);
      end;
    end;
    Move(Memoria, Before, 65536);
    for i := 0 to 7 do
      R[i] := Num(Next(Regs, ','));
    N := Has(Flags, 'N');
    Z := Has(Flags, 'Z');
    V := Has(Flags, 'V');
    C := Has(Flags, 'C');
    Acessos := 0;

    ProxInstr := R[7];
    Text := Trim(Mnemonico(R[7]));
    Size := ProxInstr - R[7];               { Mnemonico moves ProxInstr past the instruction }
    if R[7] > $FFF8 then
    begin                                   { It read past the end of Memoria: garbage }
      Text := '';
      Size := 0;
    end;
    Count := 0;
    ContExec := True;                       { HLT clears it }
    { ASR and ASL run alone. ArchSims corrects their overflow flag, so what
      follows them could differ. }
    Shift := False;
    while (Count < Num(Steps)) and ContExec and not Shift do
    begin
      Shift := Memoria[R[7]] in [$88, $89];
      if Shift and (Count > 0) then
        break;
      ProximoPasso;
      inc(Count);
    end;

    Changes := '';
    for i := 0 to 65535 do
      if Memoria[i] <> Before[i] then
        Changes := Changes + Hex(i, 4) + '=' + Hex(Memoria[i], 2) + ';';
    Line := '';
    if N = 1 then Line := Line + 'N';
    if Z = 1 then Line := Line + 'Z';
    if V = 1 then Line := Line + 'V';
    if C = 1 then Line := Line + 'C';
    if not ContExec then Line := Line + 'H';
    Regs := Hex(R[0], 4);
    for i := 1 to 7 do
      Regs := Regs + ',' + Hex(R[i], 4);
    WriteLn(Regs, ' ', OrDash(Line), ' ', OrDash(Changes), ' ', Acessos, ' ', Count, ' ', Size, ' ', Text);
  end;
end.
