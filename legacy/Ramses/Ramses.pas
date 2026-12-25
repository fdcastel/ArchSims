unit Ramses;

interface

uses ComCtrls, Classes, SysUtils, Graphics, Dialogs, Windows, Math, Grids, ExtCtrls, Forms, Controls;

{ --- Declaracoes ------------------------------------------------------ }

type
  TipoDado = (Hexadecimal, Decimal);

var
  Memoria: array[0..255] of byte; { Memória do Ramses }
  R: array[0..3] of byte;         { Registradores }
  PC: byte;                       { Program Counter }
  BP: byte;                       { Breakpoint }
  RI: string;                     { Registrador de Instruções }
  N: byte;                        { Indicador de Negativo }
  Z: byte;                        { Indicador de Zero }
  C: byte;                        { Indicador de Carry }
  Acessos: integer;               { Contador de acessos a memória }
  Instrucoes: integer;            { Contador de instruções }
  Mnem: string;                   { Mnemonico da instrução executada }
  Operando: integer;              { Valor do operando }
  ContExec: Boolean;              { Continua a execucao do programa ? }
  Modific: Boolean;               { Memoria modificada ? }
  Formato: TipoDado;              { Formato dos dados: Hexa ou Decimal }
  ProgramaAtivo: Boolean;         { Janela Programa esta ativada ? }

procedure Inicializa;
function  Formata(i: integer): string;
function  Valor(s: string): integer;
function  Montar(s: string; var Instr, Oper: integer): Boolean;
function  HexToInt(s: string): integer;
procedure AtualizaPC;
procedure Atualiza;
procedure AnalisaMnemonicos;
function  Mnemonico(i: byte): string;
procedure ProximoPasso;
procedure RodaPrograma;
procedure Informa(s: string);
procedure CarregarMemoria(NomeArq: string);
procedure SalvarMemoria(NomeArq: string);
procedure SalvarTexto(NomeArq: string);

implementation

uses Main, Programa, Dados, SalvarTexto;

{ --- Inicializa as variáveis ------------------------------------------ }

procedure Inicializa;
var
  i: integer;
begin
  for i := 0 to 255 do
    Memoria[i] := 0;
  for i := 0 to 3 do
    R[i] := 0;
  PC := 0;
  BP := 255;
  RI := Formata(0);
  N := 0;
  Z := 1;
  C := 0;
  Acessos := 0;
  Instrucoes := 0;
  Mnem := 'NOP';
  Operando := -1;            // -1 : nao existe operando para o comando
  ContExec := False;
  Modific := False;
  Formato := Hexadecimal;
end;

{ --- Converte o parametro para string hexadecimal/decimal ------------- }

function Formata(i: integer): string;
var
  s: string;
begin
  s := '';
  if Formato = Hexadecimal then      { Hexadecimal }
    s := Format('%x', [i])
  else                                 { Decimal }
    s := IntToStr(i);
  Formata := s;
end;

{ --- Retorna o valor numerico do parametro ---------------------------- }

function Valor(s: string): integer;
var
  i: integer;
begin
  if Formato = Hexadecimal then      { Hexadecimal }
    i := HexToInt(s)
  else                                 { Decimal }
    try
      i := StrToInt(s);
    except
      i := -1;                    // ERRO: Retorna -1
    end;
  Valor := i;
end;

{ --- Monta a instrucao fornecida. Retorna False se ocorreu erro ------- }

function Montar(s: string; var Instr, Oper: Integer): Boolean;
const
  Mnemonicos = 'NOPSTRLDRADDOR ANDNOTSUBJMPJN JZ JC JSRNEGSHRHLT';
var
  PosVirgula, PosEspaco: integer;
begin
  Montar := True;

  s := UpperCase(Trim(s));        { Analisa instrucao }
  if (Copy(s, 1, 2) = 'OR') or (Copy(s, 1, 2) = 'JN') or
     (Copy(s, 1, 2) = 'JZ') or (Copy(s, 1, 2) = 'JC') then
    Insert(' ', s, 3);            { completa o espaco que falta }
  Instr := Pos(Copy(s, 1, 3), Mnemonicos);
  if Instr = 0 then
  begin
    { Nao está na lista de mnemonicos, tenta analisar como entrada dupla }
    PosEspaco := Pos(' ', s);
    if PosEspaco = 0 then         { Sem espaco, nao é entrada dupla }
      Instr := -1
    else
    begin
      Instr := Valor(Trim(Copy(s, 1, PosEspaco - 1)));
      Oper := Valor(Trim(Copy(s, PosEspaco + 1, 255)));
    end;
    Montar := (0 <= Instr) and (Instr <= 255) and (0 <= Oper) and (Oper <= 255);
    Exit;
  end;
  Delete(s, 1, 3);
  Instr := ((Instr - 1) div 3) shl 4;

  s := Trim(s);                   { Analisa registrador }
  if not (Instr in [$00, $80, $90, $A0, $B0, $C0, $F0]) then
  begin
    if s = '' then
      s := '?';        { Evita excecao se s for nulo }
    case s[1] of
      'A': ;
      'B': inc(Instr, 4);
      'X': inc(Instr, 8);
    else
      begin
        Montar := False;
        Exit;
      end;
    end;
    Delete(s, 1, 1);
  end;

  s := Trim(s);                   { Analisa operando e modo }
  if s <> '' then
    if s[1] = ',' then
      Delete(s, 1, 1);
  if not ((Instr and 240) in [$00, $60, $D0, $E0, $F0]) then
  begin
    if s = '' then                  { Evita excecao se s for nulo }
    begin
      Montar := False;
      Exit;
    end;
    if s[1] = '#' then              { Modo imediato }
    begin
      Delete(s, 1, 1);
      inc(Instr, 2);
      Oper := Valor(s);
      Montar := (0 <= Oper) and (Oper <= 255);
      Exit;
    end;
    PosVirgula := Pos(',', s);
    if PosVirgula = 0 then          { Sem virgula, modo direto }
    begin
      Oper := Valor(s);
      Montar := (0 <= Oper) and (Oper <= 255);
      Exit;
    end
    else
    begin
      if PosVirgula > Length(s) then
      begin
        Montar := False;
        Exit;
      end;
      case s[PosVirgula + 1] of
        'I': begin                  { Modo indireto }
               Delete(s, PosVirgula, 255);
               inc(Instr, 1);
               Oper := Valor(s);
               Montar := (0 <= Oper) and (Oper <= 255);
               Exit;
             end;
        'X': begin                  { Modo indexado }
               Delete(s, PosVirgula, 255);
               inc(Instr, 3);
               Oper := Valor(s);
               Montar := (0 <= Oper) and (Oper <= 255);
               Exit;
             end;
      end;
    end;
  end
  else                            { Instrucao sem operando }
    Oper := -1;
end;

{ --- Converte uma string hexadecimal em inteiro decimal --------------- }

function HexToInt(s: string): integer;
var
  i, r, v: integer;
  c: char;
begin
  s := Trim(s);
  if s = '' then
  begin
    HexToInt := -1;
    Exit;
  end;

  c := UpCase(s[1]);
  r := -1;

  if Length(s) = 1 then           { So um caracter }
  begin
    case c of
      '0'..'9': r := StrToInt(c);
      'A'..'F': r := Ord(c) - 55;
    end;
  end
  else                            { Mais de um caracter - Recursao }
  begin
    r := 0;
    for i := 1 to Length(s) do
    begin
      v := HexToInt(s[i]);
      if v = -1 then
      begin
        r := -1;
        break;
      end
      else
        r := r + v * Trunc(Power(16, Length(s) - i));
    end;
  end;

  HexToInt := r;
end;

{ --- Atualiza tudo referente ao PC ------------------------------------ }

procedure AtualizaPC;
begin
  if ProgramaForm.Grid.Row = PC + 1 then
    MainForm.GrpPC.Font.Color := clLime
  else
    MainForm.GrpPC.Font.Color := clGreen;

  MainForm.LcdPC.Value := Formata(PC);
  MainForm.BitsPC.Value := PC;
  ProgramaForm.Grid.Invalidate;
end;

{ --- Atualiza a janela com as informacoes das variaveis --------------- }

procedure Atualiza;
begin
  MainForm.LcdRA.Value := Formata(R[0]);
  MainForm.BitsRA.Value := R[0];
  MainForm.LcdRB.Value := Formata(R[1]);
  MainForm.BitsRB.Value := R[1];
  MainForm.LcdRX.Value := Formata(R[2]);
  MainForm.BitsRX.Value := R[2];
  MainForm.LcdAcessos.Value := IntToStr(Acessos);
  MainForm.LcdInstrucoes.Value := IntToStr(Instrucoes);
  AtualizaPC;

  with MainForm do
  begin
    EditRi.Text := RI;
    EditMnem.Text := Mnem;

    LedN.Lit := (N = 1);
    LedZ.Lit := (Z = 1);
    LedC.Lit := (C = 1);
  end;
  AnalisaMnemonicos;
  ProgramaForm.GridClick(ProgramaForm.Grid);
  ProgramaForm.Grid.Invalidate;
  DadosForm.Grid.Invalidate;
  DadosForm.EditDado.Text := Formata(Memoria[DadosForm.Grid.Selection.Top - 1]);
end;

{ --- Analisa a memoria exibida construindo a tabela de mnemonicos ----- }

procedure AnalisaMnemonicos;
var
  i: integer;

begin
  if not MainForm.MnuVisualizarMnemRelat.Checked then
  begin
    i :=  0; // ProgramaForm.Grid.TopRow - 1;
    while i < 256 do //ProgramaForm.Grid.TopRow + 16 do
    begin
      ProgramaForm.Grid.Cells[3, i + 1] := Mnemonico(i);
      // Se o comando tem operando, nao analisa a proxima posição
      if not ((Memoria[i] and 240) in [$00, $60, $D0, $E0, $F0]) then
      begin
        inc(i);
        ProgramaForm.Grid.Cells[3, i + 1] := '';
      end;
      inc(i);
    end;
  end
  else
    ProgramaForm.GridTopLeftChanged(ProgramaForm.Grid);
end;

{ --- Retorna o mnemonico da instrucao em i ---------------------------- }

function Mnemonico(i: byte): string;
var
  j, k, l, Op: byte;
  s: string;

begin
  j := Memoria[i] and 240;        { XXXXxxxx - Instrucao }
  k := Memoria[i] and 12;         { xxxxXXxx - Registrador }
  l := Memoria[i] and 3;          { xxxxxxXX - Modo }
  s := '';

  Op := Memoria[i + 1];           { Operando (se houver) }

  case j of
    $00: s := ' NOP';
    $10: s := ' STR';
    $20: s := ' LDR';
    $30: s := ' ADD';
    $40: s := ' OR ';
    $50: s := ' AND';
    $60: s := ' NOT';
    $70: s := ' SUB';
    $80: s := ' JMP';
    $90: s := ' JN ';
    $A0: s := ' JZ ';
    $B0: s := ' JC ';
    $C0: s := ' JSR';
    $D0: s := ' NEG';
    $E0: s := ' SHR';
    $F0: s := ' HLT';
  end;

  // Adiciona o registrador, se aplicavel
  if not (j in [$00, $80, $90, $A0, $B0, $C0, $F0]) then
    case k of
      $00: s := s + ' A';
      $04: s := s + ' B';
      $08: s := s + ' X';
      $0C: s := s + ' ?';
    end;

  // Adiciona o operando, se houver
  if not (j in [$00, $60, $D0, $E0, $F0]) then
    s := s + ' ' + Formata(Op);

  // Adiciona o modo, se aplicavel
  if not (j in [$00, $60, $D0, $E0, $F0]) then
    case l of
      1: s := s + ',I';
      2: Insert('#', s, 8);
      3: s := s + ',X';
    end;

  Mnemonico := s;
end;

{ --- Executa o proximo comando apontado por PC ------------------------ }

procedure ProximoPasso;
var
  j, k, l, Op, Reg: byte;
begin
  j := Memoria[PC] and 240;       { XXXXxxxx - Instrucao }
  k := Memoria[PC] and 12;        { xxxxXXxx - Registrador }
  l := Memoria[PC] and 3;         { xxxxxxXX - Modo }

  { Busca }
  RI := Formata(Memoria[PC]);     { Registrador de instrucoes }
  Mnem := Trim(Mnemonico(PC));    { Tira o primeiro espaco }

  Reg := k shr 2;                 { Registrador: 1 - A, 2 - B, 3 - X, 4 - SDS }

  Op := 0;
  if not (j in [$00, $60, $D0, $E0, $F0]) then   { Possui operando }
  begin
    case l of                     { Operando da instrucao de acordo com o modo }
      0 : Op := Memoria[PC + 1];
      1 : begin
            Op := Memoria[Memoria[PC + 1]];
            inc(Acessos);
          end;
      2 : if j > $70 then
            Op := Memoria[PC + 1]
          else
          begin
            Op := PC + 1;
            dec(Acessos);
          end;
      3 : Op := R[2] + Memoria[PC + 1];
    end;

    RI := RI + ' ' + Formata(Memoria[PC + 1]);
    inc(Acessos);                      { Leitura do operando na memoria }
    inc(PC);                           { Pula o operando }
    Operando := Memoria[Op];           { Conteudo da posicao apontada por Op }
  end
  else
    Operando := -1;                    { Nao possui operando }

  inc(Acessos);
  inc(Instrucoes);
  inc(PC);

  { Execucao }
  case j of
    $00: ;                                  { NOP }
    $10: begin                              { STR }
           Memoria[Op] := R[Reg];
           Modific := True;
         end;
    $20: R[Reg] := Operando;                { LDR }
    $30: begin                              { ADD }
           if Integer(R[Reg] + Operando) > 255 then        { Detecta Carry }
             C := 1
           else
             C := 0;
           R[Reg] := R[Reg] + Operando;
         end;
    $40: R[Reg] := R[Reg] or Operando;      { OR }
    $50: R[Reg] := R[Reg] and Operando;     { AND }
    $60: R[Reg] := not R[Reg];              { NOT }
    $70: begin                              { SUB }
           if Integer(R[Reg] + 256 - Operando) > 255 then  { Detecta Carry }
             C := 1
           else
             C := 0;
           R[Reg] := R[Reg] - Operando;
         end;
    $80: PC := Op;                          { JMP }
    $90: if N = 1 then                      { JN }
           PC := Op;
    $A0: if Z = 1 then                      { JZ }
           PC := Op;
    $B0: if C = 1 then                      { JC }
           PC := Op;
    $C0: begin                              { JSR }
           Memoria[Op] := PC;
           Modific := True;
           PC := Op + 1;
         end;
    $D0: begin                              { NEG }
           if Integer(256 - R[Reg]) > 255 then         { Detecta Carry }
             C := 1
           else
             C := 0;
           R[Reg] := -R[Reg];
         end;
    $E0: begin                              { SHR }
           C := R[Reg] and 1;
           R[Reg] := R[Reg] shr 1;
         end;
    $F0: if ContExec then                   { HLT }
         begin
           ContExec := False;
           Informa('HLT atingido. Execução terminada.');
         end;
  end;

  { Precisa ajustar N e Z ?}
  if j in [$20, $30, $40, $50, $60, $70, $D0, $E0] then
  begin
    if R[Reg] > 127 then           { Testa negativo }
      N := 1
    else
      N := 0;

    if R[Reg] = 0 then             { Testa zero }
      Z := 1
    else
      Z := 0;
  end;

  { Fez alguma operacao na memoria ? }
  if j in [$10, $20, $30, $40, $50, $70, $C0] then
    inc(Acessos);
end;

{ --- Executa o programa ate encontrar HLT ou BP ----------------------- }

procedure RodaPrograma;
begin
  if ContExec then
  begin
    Screen.Cursor := crDefault;
    Informa('Execução cancelada pelo usuário.');
    MainForm.MnuExecRodar.Caption := '&Rodar';
    MainForm.MnuExecRodar.Hint := 'Roda o programa';
    MainForm.SBRodar.Hint := 'Rodar (F9)|';
    ContExec := False;
  end
  else
    try
      Screen.Cursor := crAppStart;
      MainForm.Show;
      MainForm.TimerStatus.Enabled := False;
      MainForm.TimerStatus.Interval := 5000;
      MainForm.StatusBar.Font.Style := MainForm.StatusBar.Font.Style - [fsBold];
      MainForm.StatusBar.Panels[0].Text := 'Rodando...';
      MainForm.MnuExecRodar.Caption := 'Pa&rar';
      MainForm.MnuExecRodar.Hint := 'Cancela a execução do programa';
      MainForm.SBRodar.Hint := 'Parar (F9)|';

      ContExec := True;
      while (ContExec) and (PC <> BP) do
      begin
        ProximoPasso;

        if MainForm.MnuExecAtualizarRegistradores.Checked then
        begin
          MainForm.LcdAcessos.Value := IntToStr(Acessos);
          MainForm.LcdInstrucoes.Value := IntToStr(Instrucoes);
          MainForm.LcdRA.Value := Formata(R[0]);
          MainForm.BitsRA.Value := R[0];
          MainForm.LcdRB.Value := Formata(R[1]);
          MainForm.BitsRB.Value := R[1];
          MainForm.LcdRX.Value := Formata(R[2]);
          MainForm.BitsRX.Value := R[2];
          MainForm.LcdPC.Value := Formata(PC);
          MainForm.BitsPC.Value := PC;
          MainForm.LedN.Lit := (N = 1);
          MainForm.LedZ.Lit := (Z = 1);
          MainForm.LedC.Lit := (C = 1);
        end;

        Application.ProcessMessages;
      end;

      if PC = BP then
        Informa('Breakpoint atingido. Execução terminada.');

      Atualiza;
    finally
      Screen.Cursor := crDefault;
      MainForm.MnuExecRodar.Caption := '&Rodar';
      MainForm.MnuExecRodar.Hint := 'Roda o programa';
      MainForm.SBRodar.Hint := 'Rodar (F9)|';
      ContExec := False;
    end;
end;

procedure Informa(s: string);
begin
  MessageBeep(MB_OK);             { Emite um bip no speaker }
  MainForm.StatusBar.Font.Style := MainForm.StatusBar.Font.Style + [fsBold];
  MainForm.StatusBar.Panels[0].Text := s;
  MainForm.TimerStatus.Enabled := False;
  MainForm.TimerStatus.Interval := 5000;
  MainForm.TimerStatus.Enabled := True;
end;

{ --- Carrega um arquivo NEANDER / RAMSES (*.MEM) para a memória -------- }

procedure CarregarMemoria(NomeArq: string);
var
  Arq: File;                      { Arquivo }
  Dado: Char;                     { Byte lido do arquivo }
  Cabec: string;                  { Cabeçalho do arquivo }
  Tipo: string;                   { Tipo do arquivo }
  i: integer;
begin
  AssignFile(Arq, NomeArq);
  Reset(Arq, 1);                  { Abre o arquivo }

  Cabec := '';

  for i := 1 to 4 do              { Obtem cabecalho }
  begin
    BlockRead(Arq, Dado, 1);
    Cabec := Cabec + Dado;
  end;

  if Cabec = #3 + 'NDR' then      { Determina o tipo do arquivo }
    Tipo := 'NEANDER'
  else if Cabec = #3 + 'RMS' then
    Tipo := 'RAMSES'
  else
    Tipo := '';

  if Tipo = '' then
    Informa('ERRO: Arquivo incompatível com NEANDER / RAMSES')
  else
  begin
    for i := 0 to 255 do
    begin
      BlockRead(Arq, Dado, 1);    { Carrega o primeiro byte }
      Memoria[i] := Ord(Dado);
      BlockRead(Arq, Dado, 1);    { Descarta o segundo byte }
    end;
    Atualiza;
    NomeArq := ExtractFileName(NomeArq);
    Informa('Arquivo ' + NomeArq + ' (' + Tipo + ') carregado');
  end;
  CloseFile(Arq);                 { Fecha o arquivo }
  Modific := False;
end;

{ --- Salva a memória para um arquivo RAMSES (*.MEM) -------------------- }

procedure SalvarMemoria(NomeArq: string);
var
  Arq: File;                      { Arquivo }
  Dado: Byte;                     { Byte a gravar no arquivo }
  i: integer;
begin
  AssignFile(Arq, NomeArq);
  Rewrite(Arq, 1);                          { Abre o arquivo }

  { Grava o cabecalho RAMSES }
  Dado := $03; BlockWrite(Arq, Dado, 1);    { ^C }
  Dado := $52; BlockWrite(Arq, Dado, 1);    { R }
  Dado := $4D; BlockWrite(Arq, Dado, 1);    { M }
  Dado := $53; BlockWrite(Arq, Dado, 1);    { S }

  { Grava a memoria para o arquivo }
  for i := 0 to 255 do
  begin
    Dado := Memoria[i];
    BlockWrite(Arq, Dado, 1);               { Grava um byte da memoria }
    Dado := 0;
    BlockWrite(Arq, Dado, 1);               { Insere um byte nulo }
  end;
  NomeArq := ExtractFileName(NomeArq);
  Informa('Arquivo ' + NomeArq + ' (RAMSES) salvo');
  CloseFile(Arq);                           { Fecha o arquivo }
  Modific := False;
end;

{ --- Salva a memória para um arquivo texto (*.TXT) -------------------- }

procedure SalvarTexto(NomeArq: string);
var
  Arq: Text;
  Erro, i: integer;
  s, Mnem: string;
begin
  if SalvarTextoForm.ShowModal = mrOk then
  begin
    Erro := 0;
    try
      Screen.Cursor := crHourGlass;
      MainForm.StatusBar.Panels[0].Text := 'Salvando arquivo ' + ExtractFileName(NomeArq) + '. Aguarde...';
      Application.ProcessMessages;
      AssignFile(Arq, NomeArq);
      Rewrite(Arq);

      // Salva o programa
      i := SalvarTextoForm.IniP;
      while (i <= SalvarTextoForm.FimP) and (Erro = 0) do
      begin
        Mnem := Mnemonico(i);
        if Formato = Hexadecimal then
          s := Format('%2s  %2s ', [Formata(i), Formata(Memoria[i])])
        else
          s := Format('%3s  %3s ', [Formata(i), Formata(Memoria[i])]);

        { Se tem operando coloca nessa linha e nao interpreta a proxima }
        if not ((Memoria[i] and 240) in [$00, $60, $D0, $E0, $F0]) then
        begin
          if Formato = Hexadecimal then
            s := s + Format('%2s  ', [Formata(Memoria[i + 1])])
          else
            s := s + Format('%3s  ', [Formata(Memoria[i + 1])]);
          inc(i);
        end
        else                        { Nao tem operando }
          if Formato = Hexadecimal then
            s := s + Format('%2s  ', [''])
          else
            s := s + Format('%3s  ', ['']);
        s := s + Mnem;
        Writeln(Arq, s);
        Erro := IOResult;
        inc(i);
      end;

      Writeln(Arq, '');      // Deixa uma linha entre programa e dados

      // Salva os dados
      i := SalvarTextoForm.IniD;
      while (i <= SalvarTextoForm.FimD) and (Erro = 0) do
      begin
        if Formato = Hexadecimal then
          s := Format('%2s  %2s ', [Formata(i), Formata(Memoria[i])])
        else
          s := Format('%3s  %3s ', [Formata(i), Formata(Memoria[i])]);

        if Formato = Hexadecimal then
          s := s + Format('%2s  ', [''])
        else
          s := s + Format('%3s  ', ['']);

        Writeln(Arq, s);
        Erro := IOResult;
        inc(i);
      end;
      
      Close(Arq);
    finally
      Screen.Cursor := crDefault;
      if Erro <> 0 then
        Informa('Erro na gravacao. Verifique disco.')
      else
        Informa('Arquivo ' + ExtractFileName(NomeArq) + 'salvo.');
    end;
  end;
end;

{ --- EOF Ramses.pas ---------------------------------------------------- }

end.
