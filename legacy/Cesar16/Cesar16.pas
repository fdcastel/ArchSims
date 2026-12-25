unit Cesar16;

interface

uses Forms, ComCtrls, Classes, SysUtils, Graphics, Dialogs, Windows,
     Math, Grids, ExtCtrls, Lcd, Bits, Display, Controls;

{ --- Declaracoes ------------------------------------------------------ }

type
  TipoDado = (Hexadecimal, Decimal);

var
  Memoria: array[0..65535] of byte; { Memória do Cesar }
  R: array[0..7] of word;           { Registradores }
  BP: word;                         { Breakpoint }
  RI: string;                       { Registrador de Instruções }
  RI_d: array [0..7] of byte;
  TamRI: byte;                      { Quantidade de dados no RI }
  N: byte;                          { Indicador de Negativo }
  Z: byte;                          { Indicador de Zero }
  V: byte;                          { Indicador de Overflow }
  C: byte;                          { Indicador de Carry }
  Acessos: integer;                 { Contador de acessos a memória }
  Instrucoes: integer;              { Contador de instruções }
  Mnem: string;                     { Mnemonico da instrução executada }
  ContExec: Boolean;                { Continua a execucao do programa ? }
  Modific: Boolean;                 { Memoria modificada ? }
  Formato: TipoDado;                { Formato dos dados: Hexa ou Decimal }
  ProxInstr: integer;               { Posicao da proxima instrucao }
  ProgramaAtivo: Boolean;           { Janela Programa esta ativada ? }

procedure Inicializa;
function  Formata(i: integer): string;
function  Valor(s: string): integer;
function  Modo(s: string; var m, reg, Extra: integer): boolean;
function  Entrada(s: string): byte;
function  HexToInt(s: string): integer;
procedure AtualizaPC;
procedure Atualiza;
procedure AtualizaDisplay;
procedure AnalisaMnemonicos;
function  Mnemonico(i: word): string;
function  DesmontaEndereco(m, reg: byte; ind: word): string;
function  Operando(m, reg: byte): integer;
function  Soma(opA, opB, cIn: word): word;
procedure ProximoPasso;
procedure RodaPrograma;
procedure Informa(s: string);
procedure CarregarMemoria(NomeArq: string);
procedure CarregarMemoriaParcial(NomeArq: string);
procedure SalvarMemoria(NomeArq: string);
procedure SalvarTexto(NomeArq: string);

implementation

uses Main, Programa, Dados, SalvarTexto;

{ --- Inicializa as variáveis ------------------------------------------ }

procedure Inicializa;
var
  i: integer;
begin
  for i := 0 to 65535 do
    Memoria[i] := 0;
  for i := 0 to 7 do
    R[i] := 0;
  BP := 65535;
  RI := Formata(0);
  TamRI := 1;
  Mnem := 'NOP';
  N := 0;
  Z := 1;
  V := 0;
  C := 0;
  Acessos := 0;
  Instrucoes := 0;
  ContExec := False;
  Modific := False;
  Atualiza;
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
  if Formato = Hexadecimal then        { Hexadecimal }
    i := HexToInt(s)
  else                                 { Decimal }
    try
      i := StrToInt(s);
    except
      i := -65535;                     { ERRO: Retorna -65535 }
    end;
  if (-32768 <= i) and (i <= -1) then
    inc(i, 65536);
  Valor := i;
end;

{ --- Retorna o modo de enderecamento e o registrador usado em s --------- }
{ --- Extra recebe deslocamento ou valor. Em caso de erro retorna True --- }
function Modo(s: string; var m, reg, Extra: integer): boolean;
var
  PosParent: byte;
  Indireto: boolean;
begin
  s := Uppercase(Trim(s));
  if s = '' then
  begin
    Informa('ERRO: Operando inválido.');
    Modo := True;
    Exit;
  end;

  Indireto := False;
  if (s[1] = '(') and (s[Length(s)] = ')') then
  begin
    Indireto := True;                { Tudo entre parenteses, modo indireto }
    s := Trim(Copy(s, 2, Length(s) - 1));   { Remove os parenteses externos }
  end;

  Modo := True;
  case s[1] of
    'R': begin                         { Modo Registrador }
           m := 0;
           reg := Ord(s[2]) - 48;
           if (reg < 0) or (reg > 7) then
             Informa('ERRO: Registrador inválido (R' + s[2] + ').')
           else
             Modo := False;
         end;
    '(': begin                         { Modo Registrador Pos-Incrementado }
           m := 1;
           reg := Ord(s[3]) - 48;
           if (s[2] <> 'R') or (reg < 0) or (reg > 7) then
             Informa('ERRO: Registrador inválido (' + s[2] + s[3] + ').')
           else if (s[4] <> ')') then
             Informa('ERRO: Expressão inválida.')
           else if (s[5] <> '+') then
             Informa('ERRO: Modo inválido.')
           else
             Modo := False;
         end;
    '-': begin
           if s[2] = '(' then
           begin
             m := 2;         { Modo Registrador Pré-Decrementado }
             reg := Ord(s[4]) - 48;
             if (s[3] <> 'R') or (reg < 0) or (reg > 7) then
               Informa('ERRO: Registrador inválido (' + s[3] + s[4] + ').')
             else if (s[5] <> ')') then
               Informa('ERRO: Expressão inválida.')
             else
               Modo := False;
           end
           else
           begin
             m := 5;         { Modo direto (valor negativo) }
             reg := 7;
             Extra := Valor(s);
             if (0 <= Extra) and (Extra <= 65535) then
               Modo := False
             else
               Informa('ERRO: Valor inválido (' + s + ').');
           end;
         end;
    '0'..'9', 'A'..'F':
         begin
           PosParent := Pos('(', s);
           if PosParent = 0 then       { Nao tem '(' - Modo direto }
           begin
             m := 5;
             reg := 7;
             Extra := Valor(s);
             if (0 <= Extra) and (Extra <= 65535) then
               Modo := False
             else
               Informa('ERRO: Valor inválido (' + s + ').');
           end
           else                        { Tem '(' - Modo Deslocamento }
           begin
             m := 3;
             Extra := Valor(Copy(s, 1, PosParent - 1));
             if (0 <= Extra) and (Extra <= 65535) then
             begin
               reg := Ord(s[PosParent + 2]) - 48;
               if (s[PosParent + 1] <> 'R') or (reg < 0) or (reg > 7) then
                 Informa('ERRO: Registrador inválido (' + s[PosParent + 1] + s[PosParent + 2] + ').')
               else if (s[PosParent + 3] <> ')') then
                 Informa('ERRO: Expressão inválida.')
               else
                 Modo := False;
             end
             else
               Informa('ERRO: Expressão inválida.');
           end;
         end;
    '#': begin                         { Modo imediato }
           Delete(s, 1, 1);
           m := 1;
           reg := 7;
           Extra := Valor(s);
           if (0 <= Extra) and (Extra <= 65535) then
             Modo := False
           else
             Informa('ERRO: Valor inválido (' + s + ').');
         end;
  else
    Informa('ERRO: Modo inválido.');
  end;
  if Indireto then
    inc(m, 4);
end;

{ --- Processa a entrada de dados. Retorna o numero de posicoes da memoria }
{ --- que foram preenchidas ---------------------------------------------- }
function Entrada(s: string): byte;
const
  Mnemonicos = 'NOP CCC SCC BR  BNE BEQ BPL BMI BVC BVS BCC BCS BGE BLT ' +
               'BGT BLE BHI BLS JMP SOB JSR RTS CLR NOT INC DEC NEG TST ' +
               'ROR ROL ASR ASL ADC SBC MOV ADD SUB CMP AND OR  HLT ';
var
  Buffer: array[0..7] of integer;
  PosBuf: integer;
  Montar, Erro: boolean;
  i, j, Dado, PosEspaco, PosVirgula, Codigo: integer;
  m, reg, Extra, Extra2: integer;
  tmp: string;
begin
  Erro := False;
  s := Trim(UpperCase(s));

  //  Montar := False;

  // "Contorno" - interpretava CCC C como dois numeros
  tmp := Copy(s, 1, 3);
  Montar := ((tmp = 'CCC') or (tmp = 'BCC'));

  { Inicio - Processa entrada de ate 4 numeros }

  PosBuf := -1;
  Extra := -1;
  Extra2 := -1;
  tmp := s;
  while (tmp <> '') and (PosBuf < 7) and (not Montar) do
  begin
    PosEspaco := Pos(' ', tmp);
    if PosEspaco <> 0 then
      Dado := Valor(Copy(tmp, 1, PosEspaco - 1))
    else
    begin
      Dado := Valor(tmp);
      PosEspaco := Length(tmp);
    end;
    Delete(tmp, 1, PosEspaco);
    tmp := Trim(tmp);

    if (0 <= Dado) and (Dado <= 255) then
    begin
      inc(PosBuf, 1);
      Buffer[PosBuf] := Dado;
    end
    else if (256 <= Dado) and (Dado <= 65535) then
    begin
      inc(PosBuf, 2);
      Buffer[PosBuf - 1] := Dado shr 8;
      Buffer[PosBuf] := Dado and 255;
    end
    else
      Montar := True;        { Ocorreu um erro. Tenta montar }
  end;

  if Montar then
  begin                      { Inicio da rotina de montagem }
    if (Copy(s, 1, 2) = 'BR') or (Copy(s, 1, 2) = 'OR') then
      Insert(' ', s, 3);            { Completa o espaco que falta }

  // "Contorno" - interpretava fim do ROR como OR
    if Copy(s,1,3) = 'OR '
    then Codigo := 39*4
    else Codigo := Pos(Copy(s, 1, 3), Mnemonicos);
    if Codigo <> 0 then
    begin
      Delete(s, 1, 3);                      { Remove mnemonico }

      i := 1;                               { Remove espacos de 's' }
      while i <= Length(s) do
      begin
        if s[i] = ' ' then
          Delete(s, i, 1);
        inc(i);
      end;

      PosBuf := 0;
      Codigo := Codigo div 4;
      case Codigo of
        0: begin                            { NOP }
             Buffer[0] := 0;
           end;
        1, 2: begin                         { CCC, SCC }
                Buffer[0] := Codigo * 16;
                while (s <> '') and (not Erro) do
                begin
                  case s[1] of
                    'N': Buffer[0] := Buffer[0] or 8;
                    'Z': Buffer[0] := Buffer[0] or 4;
                    'V': Buffer[0] := Buffer[0] or 2;
                    'C': Buffer[0] := Buffer[0] or 1;
                  else
                    begin
                      Informa('ERRO: Código de condição inválido (' + s[1] + ').');
                      Erro := True;
                    end;
                  end;
                  Delete(s, 1, 1);
                end;
              end;
        3..17: begin                        { Branch }
                 PosBuf := 1;
                 Buffer[0] := 48 + (Codigo - 3);
                 if s[1] = 'A' then
                   Buffer[1] := Valor(Copy(s, 2, 255)) - (ProgramaForm.Grid.Row - 1 + 2) and 255
                 else
                   Buffer[1] := Valor(s);

                 if Buffer[1] > 32767 then
                   Buffer[1] := Buffer[1] - 65536;

                 if s = '' then
                 begin
                   Informa('ERRO: Deslocamento requerido.');
                   Erro := True;
                 end;
               end;
        18: begin                           { JMP }
              PosBuf := 1;
              Buffer[0] := 64;
              Erro := Modo(s, m, reg, Extra);
              if not Erro then
                if m = 0 then
                begin
                  Informa('ERRO: Modo ilegal (0).');
                  Erro := True;
                end
                else
                  Buffer[1] := m * 8 + reg;
            end;
        19: begin                           { SOB }
              PosBuf := 1;
              Buffer[0] := 80;
              PosVirgula := Pos(',', s);
              if PosVirgula = 0 then
              begin
                Informa('ERRO: Esperado '',''.');
                Erro := True;
              end
              else
              begin
                Erro := Modo(Copy(s, 1, PosVirgula - 1), m, reg, Extra);
                Delete(s, 1, PosVirgula);
                if Trim(s) = '' then
                begin
                  Informa('ERRO: Operando inválido.');
                  Erro := True;
                end;
                if not Erro then
                begin
                  Buffer[0] := 80 or reg;
                  if s[1] = 'A' then
                    Buffer[1] := ((ProgramaForm.Grid.Row - 1 + 2) - Valor(Copy(s, 2, 255))) and 255
                  else
                    Buffer[1] := Valor(s);

                   if Buffer[1] > 32767 then
                     Buffer[1] := Buffer[1] - 65536;

                  if not ((-128 <= Buffer[1]) and (Buffer[1] <= 127)) then
                  begin
                    Informa('ERRO: Valor inválido (' + s + ').');
                    Erro := True;
                  end;
                end;
              end;
            end;
        20: begin                          { JSR }
              PosBuf := 1;
              PosVirgula := Pos(',', s);
              if PosVirgula = 0 then
              begin
                Informa('ERRO: Esperado '',''.');
                Erro := True;
              end
              else
              begin
                reg := Ord(s[2]) - 48;
                if (s[1] <> 'R') or (reg < 0) or (reg > 7) then
                begin
                  Informa('ERRO: Registrador inválido (' + s[1] + s[2] + ').');
                  Erro := True;
                end
                else
                begin
                  Delete(s, 1, PosVirgula);
                  Buffer[0] := 96 + reg;
                  Erro := Modo(s, m, reg, Extra);
                  if not Erro then
                  begin
                    if m = 0 then
                    begin
                      Informa('ERRO: Modo ilegal (0).');
                      Erro := True;
                    end
                    else
                      Buffer[1] := m * 8 + reg;
                  end;
                end;
              end;
            end;
        21: begin                           { RTS }
              PosBuf := 0;
              if s = '' then
              begin
                Informa('ERRO: Registrador requerido.');
                Erro := True;
              end;
              if not Erro then
              begin
                reg := Ord(s[2]) - 48;
                if (s[1] <> 'R') or (reg < 0) or (reg > 7) then
                begin
                  Informa('ERRO: Registrador inválido (' + s[1] + s[2] + ').');
                  Erro := True;
                end;
              end;
              if not Erro then
                Buffer[0] := 112 + reg;
            end;
        22..33: begin                       { 1OP }
                  PosBuf := 1;
                  Erro := Modo(s, m, reg, Extra);
                  if not Erro then
                  begin
                    Buffer[0] := 128 + (Codigo - 22);
                    Buffer[1] := m * 8 + reg;
                  end;
                end;
        34..39: begin                      { 2OP }
                  PosBuf := 1;
                  PosVirgula := Pos(',', s);
                  if PosVirgula = 0 then
                  begin
                    Informa('ERRO: Esperado '',''.');
                    Erro := True;
                  end
                  else
                  begin
                    Erro := Modo(Copy(s, 1, PosVirgula - 1), m, reg, Extra);
                    if not Erro then
                    begin
                      Delete(s, 1, PosVirgula);
                      Buffer[0] := ($90 + (Codigo - 34) * 16) or (m shl 1) or (reg shr 2);
                      Buffer[1] := (reg shl 6);
                      Erro := Modo(s, m, reg, Extra2);
                      if not Erro then
                        Buffer[1] := Buffer[1] or (m * 8 + reg)
                    end;
                  end;
                end;
        40: begin
              PosBuf := 0;
              Buffer[0] := 240;
            end;
      end;
    end
    else                               { Mnemonico inválido }
    begin
      Informa('ERRO: Instrução desconhecida (' + s + ').');
      Erro := True;
    end;
  end;

  if not Erro then
  begin
    if Extra <> -1 then                { Adiciona Extras no buffer }
    begin
      inc(PosBuf, 2);
      Buffer[PosBuf - 1] := Extra shr 8;
      Buffer[PosBuf] := Extra and 255;
    end;
    if Extra2 <> -1 then
    begin
      inc(PosBuf, 2);
      Buffer[PosBuf - 1] := Extra2 shr 8;
      Buffer[PosBuf] := Extra2 and 255;
    end;

    { Coloca os dados do buffer do interpretador na memoria }
    for j := 0 to PosBuf do
      if Memoria[ProgramaForm.Grid.Row - 1 + j] <> Buffer[j] then
      begin
        Memoria[ProgramaForm.Grid.Row - 1 + j] := Buffer[j];     { Atualiza }
        Modific := True;
      end;
    Atualiza;
    Entrada := PosBuf + 1;
  end
  else
    Entrada := 0;
end;

{ --- Converte uma string hexadecimal em inteiro decimal --------------- }

function HexToInt(s: string): integer;
begin
  s := Trim(s);
  try
    if s[1] = '-' then
      Result := -StrToInt('$' + Copy(s, 2, Length(s)))
    else
      Result := StrToInt('$' + s);
  except
    Result := -65535;
  end;
end;

{ --- Atualiza tudo referente ao PC ------------------------------------ }

procedure AtualizaPC;
begin
  if ProgramaForm.Grid.Row = R[7] + 1 then
    MainForm.GrpR7.Font.Color := clLime
  else
    MainForm.GrpR7.Font.Color := clGreen;

  MainForm.LcdR7.Value := Formata(R[7]);
  MainForm.BitsR7.Value := R[7];
  ProgramaForm.Grid.Invalidate;
end;

{ --- Atualiza a janela com as informacoes das variaveis --------------- }

procedure Atualiza;
var
  Componente: TComponent;
  i: integer;
begin
  // Atualiza os registradores
  for i := 0 to 6 do
  begin
    Componente := MainForm.FindComponent('LcdR' + IntToStr(i));
    (Componente as TLcd).Value := Formata(R[i]);
    Componente := MainForm.FindComponent('BitsR' + IntToStr(i));
    (Componente as TBits).Value := R[i];
  end;
  AtualizaPC;

  MainForm.LcdAcessos.Value := IntToStr(Acessos);
  MainForm.LcdInstrucoes.Value := IntToStr(Instrucoes);

  with MainForm do
  begin
    EditRi.Text := RI;
    EditMnem.Text := Mnem;

    LedN.Lit := (N = 1);
    LedZ.Lit := (Z = 1);
    LedC.Lit := (C = 1);
    LedV.Lit := (V = 1);
  end;

  AtualizaDisplay;
  AnalisaMnemonicos;
  ProgramaForm.GridClick(ProgramaForm.Grid);
  ProgramaForm.Grid.Invalidate;
  DadosForm.Grid.Invalidate;
  DadosForm.EditDado.Text := Formata(Memoria[DadosForm.Grid.Selection.Top - 1]);
end;

{ --- Atualiza o display ------------------------------------------------- }

procedure AtualizaDisplay;
var
  i: integer;
begin
  for i := 0 to 35 do                  { Atualiza o display }
    case Memoria[65500 + i] of
      65..90, // Letras maiusculas
      97..122, // Letras minusculas
      48..57,  // Digitos
      34,39,42..47,58..64,91,92,93,95,96 // Diversos
      : DisplayForm.aLcd[i].Value := Chr(Memoria[i + 65500]);
    else
     DisplayForm.aLcd[i].Value := ' ';
    end; 
end;

{ --- Analisa a memoria exibida construindo a tabela de mnemonicos ----- }

procedure AnalisaMnemonicos;
var
  i, j: integer;
begin
  if not MainForm.MnuVisualizarMnemRelat.Checked then
  begin
    i :=  0;
    while i < 65536 do
    begin
      ProxInstr := i;
      ProgramaForm.Grid.Cells[3, i + 1] := ' ' + Mnemonico(i);

      for j := i + 1 to ProxInstr do
        ProgramaForm.Grid.Cells[3, j + 1] := '';

      i := ProxInstr;        { Mnemonico() altera ProxInstr }
    end;
  end
  else
    ProgramaForm.GridTopLeftChanged(ProgramaForm.Grid);
end;

{ --- Retorna o mnemonico da instrucao em i ---------------------------- }
{ --- Incrementa o conteudo de ProxInstr de acordo com a instrucao ----- }

function Mnemonico(i: word): string;
var
  j, reg, m: byte;
  RI_d: array [0..7] of byte;
  s: string;
begin
  for j := 0 to 7 do              { Dados do RI - le ate 8 posicoes a frente }
    RI_d[j] := Memoria[i + j];

  inc(ProxInstr);
  s := '';
  case (RI_d[0] and 240) of
    $00: s := 'NOP';
    $10: begin
           s := 'CCC ';
           if (RI_d[0] and 8) <> 0 then s := s + 'N';
           if (RI_d[0] and 4) <> 0 then s := s + 'Z';
           if (RI_d[0] and 2) <> 0 then s := s + 'V';
           if (RI_d[0] and 1) <> 0 then s := s + 'C';
         end;
    $20: begin
           s := 'SCC ';
           if (RI_d[0] and 8) <> 0 then s := s + 'N';
           if (RI_d[0] and 4) <> 0 then s := s + 'Z';
           if (RI_d[0] and 2) <> 0 then s := s + 'V';
           if (RI_d[0] and 1) <> 0 then s := s + 'C';
         end;
    $30: begin
           case (RI_d[0] and 15) of
             $00: s := 'BR  ';
             $01: s := 'BNE ';
             $02: s := 'BEQ ';
             $03: s := 'BPL ';
             $04: s := 'BMI ';
             $05: s := 'BVC ';
             $06: s := 'BVS ';
             $07: s := 'BCC ';
             $08: s := 'BCS ';
             $09: s := 'BGE ';
             $0A: s := 'BLT ';
             $0B: s := 'BGT ';
             $0C: s := 'BLE ';
             $0D: s := 'BHI ';
             $0E: s := 'BLS ';
           end;
           s := s + Formata(RI_d[1]);
           inc(ProxInstr, 1);
         end;
    $40: begin
           s := 'JMP ';
           m := (RI_d[1] shr 3) and 7;
           reg := RI_d[1] and 7;
           inc(ProxInstr);
           if m <> 0 then             // Modo 0 é ilegal !
             s := s + DesmontaEndereco(m, reg, (RI_d[2] shl 8) or RI_d[3])
           else
             s := s + 'R' + Chr(48 + reg);
       end;
    $50: begin
           reg := (RI_d[0] and 7);
           s := 'SOB R' + Chr(48 + reg) + ', ' + Formata(RI_d[1]);
           inc(ProxInstr, 1);
         end;
    $60: begin
           reg := RI_d[0] and 7;
           s := 'JSR R' + Chr(48 + reg) + ', ';
           m := (RI_d[1] shr 3) and 7;
           reg := RI_d[1] and 7;
           inc(ProxInstr);
           if m <> 0 then             // Modo 0 é ilegal !
             s := s + DesmontaEndereco(m, reg, (RI_d[2] shl 8) or RI_d[3])
           else
             s := s + 'R' + Chr(48 + reg);
         end;
    $70: begin
           reg := (RI_d[0] and 7);
           s := 'RTS R' + Chr(48 + reg);
         end;
    $80: begin
           m := (RI_d[1] shr 3) and 7;
           reg := RI_d[1] and 7;

           case RI_d[0] and 15 of
             $00: s := 'CLR ';
             $01: s := 'NOT ';
             $02: s := 'INC ';
             $03: s := 'DEC ';
             $04: s := 'NEG ';
             $05: s := 'TST ';
             $06: s := 'ROR ';
             $07: s := 'ROL ';
             $08: s := 'ASR ';
             $09: s := 'ASL ';
             $0A: s := 'ADC ';
             $0B: s := 'SBC ';
           end;
           inc(ProxInstr);
           s := s + DesmontaEndereco(m, reg, (RI_d[2] shl 8) or RI_d[3]);
         end;
    $90..$E0:
         begin
           m := (RI_d[0] shr 1) and 7;
           reg := (RI_d[1] shr 6) + ((RI_d[0] and 1) shl 2);

           case (RI_d[0] and 240) of
             $90: s := 'MOV ';
             $A0: s := 'ADD ';
             $B0: s := 'SUB ';
             $C0: s := 'CMP ';
             $D0: s := 'AND ';
             $E0: s := 'OR  ';
           end;
           inc(ProxInstr);
           s := s + DesmontaEndereco(m, reg, (RI_d[2] shl 8) or RI_d[3]) + ', ';

           if (m = 3) or (m = 7) or ((reg=7) and ((m=1) or (m=5)))
           then      // Modo indexado ou pos-incrementado com PC
           begin
             m := (RI_d[1] shr 3) and 7;
             reg := RI_d[1] and 7;
             s := s + DesmontaEndereco(m, reg, (RI_d[4] shl 8) or RI_d[5]);
           end
           else
           begin
             m := (RI_d[1] shr 3) and 7;
             reg := RI_d[1] and 7;
             s := s + DesmontaEndereco(m, reg, (RI_d[2] shl 8) or RI_d[3]);
           end;
       end;
    $F0: s := 'HLT'
  end;
  Mnemonico := s;
end;

{ --- Retorna um mnemonico para o registrador e o modo indicado -------- }
{ --- ind é o deslocamento do modo indexado ---------------------------- }

function DesmontaEndereco(m, reg: byte; ind: word): string;
var
  s: string;
begin
  case m of
    0, 4 : s := 'R' + Chr(48 + reg);
    1, 5 : begin
             s := '(R' + Chr(48 + reg)+')+';
             if reg = 7 then
               inc(ProxInstr, 2);
           end;
    2, 6 : s := '-(R' + Chr(48 + reg)+')';
    3, 7 : begin
             s := Formata(ind) + '(R' + Chr(48 + reg)+')';
             inc(ProxInstr, 2);
           end;
  else
    s := '(BUG !)';
  end;

  if m > 3 then              { Modo Indireto }
    s := '(' + s + ')';

  DesmontaEndereco := s;
end;

{ --- Retorna a posicao da memoria do operando da instrucao -------------- }
{ --- Se o operando esta num registrador retorna o (registrador - 8) ----- }

function Operando(m, Reg: byte): integer;
var
  DeslocH, DeslocL: byte;
  Endereco: word;
begin
  Operando := 0;
  case m of
    0: Operando := Reg - 8;            { Modo registrador }
    1: begin                           { Modo registrador pós-incrementado }
         Operando := R[Reg];
         inc(R[Reg], 2);
       end;
    2: begin                           { Modo registrador pré-decrementado }
         dec(R[Reg], 2);
         Operando := R[Reg];
       end;
    3: begin                           { Modo indexado }
         DeslocH := Memoria[R[7]];
         DeslocL := Memoria[Word(R[7] + 1)];
         inc(Acessos, 2);

         inc(R[7], 2);
         Operando := Word(R[Reg] + ((DeslocH shl 8) or DeslocL));
         inc(TamRI, 2);
         RI_d[TamRI - 2] := DeslocH;
         RI_d[TamRI - 1] := DeslocL;
       end;
    4: Operando := R[Reg];
    5: begin
         Operando := (Memoria[R[Reg]] shl 8) or Memoria[Word(R[Reg] + 1)];
         inc(Acessos, 2);
         inc(R[Reg], 2);
       end;
    6: begin
         dec(R[Reg], 2);
         Operando := (Memoria[R[Reg]] shl 8) or Memoria[Word(R[Reg] + 1)];
         inc(Acessos, 2);
       end;
    7: begin
         DeslocH := Memoria[R[7]];
         DeslocL := Memoria[Word(R[7] + 1)];
         inc(Acessos, 2);

         inc(R[7], 2);
         Endereco := Word(R[Reg] + ((DeslocH shl 8) or DeslocL));
         Operando := (Memoria[Endereco] shl 8) or Memoria[Word(Endereco+1)];
         inc(Acessos, 2);

         inc(TamRI, 2);
         RI_d[TamRI - 2] := DeslocH;
         RI_d[TamRI - 1] := DeslocL;
       end;
  end;
end;

{ --- Soma dois valores e ajusta os sinais de carry e overflow ----------- }

function Soma(opA, opB, cIn: word): word;
var
  tmp: integer;
begin
  tmp := opA + opB + cIn;
  if tmp > 65535 then
    C := 1
  else
    C := 0;

  tmp := tmp and 65535;
  if ((opA > 32767) and (opB > 32767) and (tmp < 32768)) or
     ((opA < 32768) and (opB < 32768) and (tmp > 32767)) then
    V := 1
  else
    V := 0;

  Soma := tmp;
end;

{ --- Executa o proximo comando apontado por PC ------------------------ }

procedure ProximoPasso;
var
  i, j, reg, tmpC: byte;
  Desvia: boolean;
  OpDest, OpOrig: integer;
  Dest, Orig: word;
begin
  OpDest := 0;
  OpOrig := 0;
  Dest := 0;

  { Busca }
  Mnem := Mnemonico(R[7]);

  inc(Instrucoes);
  TamRI := 1;
  RI_d[0] := Memoria[R[7]];            inc(Acessos);
  inc(R[7]);

  j := RI_d[0] and 240;
  if not (j in [$00, $10, $20, $70, $F0]) then
  begin                      { Tem operando }
    TamRI := 2;
    RI_d[1] := Memoria[R[7]];          inc(Acessos);
    inc(R[7]);
    if not (j in [$30, $50]) then
    begin
      if j in [$90..$E0] then
        opOrig := Operando((RI_d[0] shr 1) and 7, (RI_d[1] shr 6) + ((RI_d[0] and 1) shl 2));
      opDest := Operando((RI_d[1] shr 3) and 7, RI_d[1] and 7);
    end;
  end;

  RI := '';
  for i := 0 to TamRI - 1 do
    RI := RI + Formata(RI_d[i]) + ' ';

  { Execucao }
  case j of
    $00: ;                             { NOP }
    $10: begin                         { CCC }
           if (RI_d[0] and 8) <> 0 then N := 0;
           if (RI_d[0] and 4) <> 0 then Z := 0;
           if (RI_d[0] and 2) <> 0 then V := 0;
           if (RI_d[0] and 1) <> 0 then C := 0;
         end;
    $20: begin                         { SCC }
           if (RI_d[0] and 8) <> 0 then N := 1;
           if (RI_d[0] and 4) <> 0 then Z := 1;
           if (RI_d[0] and 2) <> 0 then V := 1;
           if (RI_d[0] and 1) <> 0 then C := 1;
         end;
    $30: begin                         { BR? }
           Desvia := False;
           case (RI_d[0] and 15) of
             $00: Desvia := True;
             $01: Desvia := (Z = 0);
             $02: Desvia := (Z = 1);
             $03: Desvia := (N = 0);
             $04: Desvia := (N = 1);
             $05: Desvia := (V = 0);
             $06: Desvia := (V = 1);
             $07: Desvia := (C = 0);
             $08: Desvia := (C = 1);
             $09: Desvia := (N = V);
             $0A: Desvia := (N <> V);
             $0B: Desvia := ((N = V) and (Z = 0));
             $0C: Desvia := ((N <> V) or (Z = 1));
             $0D: Desvia := ((C = 0) and (Z = 0));
             $0E: Desvia := ((C = 1) or  (Z = 1));
           end;

           if Desvia then
             inc(R[7], ShortInt(RI_d[1]));

         end;
    $40: begin                         { JMP }
           if OpDest >= 0 then         { (OpDest < 0): Modo 0 (ilegal!) }
             R[7] := OpDest;
         end;
    $50: begin                         { SOB }
           reg := RI_d[0] and 7;
           dec(R[reg], 1);

           if R[reg] <> 0 then
             inc(R[7], -ShortInt(RI_d[1]));

          { if ShortInt(RI_d[1]) < 0 then
             dec(R[7], 2);  porque isto ?? Weber, Out.2000 }

         end;
    $60: begin                         { JSR }
           reg := RI_d[0] and 7;
           if OpDest >= 0 then         { (OpDest < 0): Modo 0 (ilegal!) }
           begin
             dec(R[6], 2);
             Memoria[R[6]] := R[reg] shr 8;
             Memoria[Word(R[6] + 1)] := R[reg] and 255;
             inc(Acessos, 2);

             R[reg] := R[7];
             R[7] := OpDest;
           end;
         end;
    $70: begin                         { RTS }
           reg := (RI_d[0] and 7);
           R[7] := R[reg];
           R[Reg] := (Memoria[R[6]] shl 8) or Memoria[Word(R[6] + 1)];
           inc(Acessos, 2);

           inc(R[6], 2);
         end;
    $80: begin                         { 1OP }
           if OpDest < 0 then
              Dest := R[OpDest + 8]
           else if (RI_d[0] and 15) <> 0 then    { Nao le destino em CLR }
           begin
              if OpDest >= 65498 then      { Só considera 8 bits }
              begin
                Dest := Memoria[OpDest];
                inc(Acessos);
              end
              else
              begin
                Dest := (Memoria[OpDest] shl 8) or Memoria[Word(OpDest + 1)];
                inc(Acessos, 2);
              end;
           end;

           case RI_d[0] and 15 of
             $00: begin                               { CLR }
                    Dest := 0;
                    C := 0;
                    V := 0;
                  end;
             $01: begin                               { NOT }
                    Dest := not Dest;
                    C := 1;
                    V := 0;
                  end;
             $02: Dest := Soma(Dest, 1, 0);           { INC }
             $03: begin                               { DEC }
                    Dest := Soma(Dest, 65535, 0);
                    C := 1 - C;
                  end;
             $04: begin                               { NEG }
                    Dest := Soma(65535 - Dest, 1, 0);
                    C := 1 - C;
                  end;
             $05: begin                               { TST }
                    C := 0;
                    V := 0;
                  end;
             $06: begin                               { ROR }
                    tmpC := C;
                    if (Dest and 1) <> 0 then
                      C := 1
                    else
                      C := 0;
                    Dest := Dest shr 1;
                    if tmpC <> 0 then
                      Dest := Dest or 32768;
                    if Dest > 32767 then
                      N := 1
                    else
                      N := 0;
                    if C <> N then
                      V := 1
                    else
                      V := 0;
                  end;
             $07: begin                               { ROL }
                    tmpC := C;
                    if (Dest and 32768) <> 0 then
                      C := 1
                    else
                      C := 0;
                    Dest := Dest shl 1;
                    if tmpC <> 0 then
                      Dest := Dest or 1;
                    if Dest > 32767 then
                      N := 1
                    else
                      N := 0;
                    if C <> N then
                      V := 1
                    else
                      V := 0;
                  end;
             $08: begin                               { ASR }
                    if Dest > 32767 then
                      tmpC := 1
                    else
                      tmpC := 0;
                    if (Dest and 1) <> 0 then
                      C := 1
                    else
                      C := 0;
                    Dest := Dest shr 1;
                    if tmpC <> 0 then
                      Dest := Dest or 32768;
                    if Dest < 32768 then
                      N := 1
                    else
                      N := 0;
                    if C <> N then
                      V := 1
                    else
                      V := 0;
                  end;
             $09: begin                               { ASL }
                    if (Dest and 32768) <> 0 then
                      C := 1
                    else
                      C := 0;
                    Dest := Dest shl 1;
                    if Dest < 32768 then
                      N := 1
                    else
                      N := 0;
                    if C <> N then
                      V := 1
                    else
                      V := 0;
                  end;
             $0A: Dest := Soma(Dest, C, 0);           { ADC }
             $0B: Dest := Soma(Dest, 65535 - C, 1);   { SBC }
           end;
           if Dest = 0 then                 { Ajusta Z }
             Z := 1
           else
             Z := 0;
           if Dest > 32767 then             { Ajusta N }
             N := 1
           else
             N := 0;

           if (RI_d[0] and 15) <> 5 then    { Se nao for TST, grava o resultado }
             if OpDest < 0 then
               R[OpDest + 8] := Dest
             else
             begin
               if OpDest >= 65498 then      { So considera 8 bits }
               begin
                 Memoria[OpDest] := Dest and 255;
                 inc(Acessos);
                 if OpDest >= 65500 then
                   AtualizaDisplay;
               end
               else
               begin
                 Memoria[OpDest] := Dest shr 8;
                 Memoria[Word(OpDest + 1)] := Dest and 255;
                 inc(Acessos, 2);
               end;
             end;
         end;
    $90..$E0:
         begin
           if OpDest < 0 then
              Dest := R[OpDest + 8]
           else if j <> $90 then                 { Nao le destino em MOV }
           begin
              if OpDest >= 65498 then      { Só considera 8 bits }
              begin
                Dest := Memoria[OpDest];
                inc(Acessos);
              end
              else
              begin
                Dest := (Memoria[OpDest] shl 8) or Memoria[Word(OpDest + 1)];
                inc(Acessos, 2);
              end;
           end;
           if OpOrig < 0 then
              Orig := R[OpOrig + 8]
           else
           begin
              if OpOrig >= 65498 then      { Só considera 8 bits }
              begin
                Orig := Memoria[OpOrig];
                inc(Acessos);
              end
              else
              begin
                Orig := (Memoria[OpOrig] shl 8) or Memoria[Word(OpOrig + 1)];
                inc(Acessos, 2);
              end;
           end;

           case (RI_d[0] and 240) of
             $90: begin                                    { MOV }
                    Dest := Orig;
                    V := 0;
                  end;
             $A0: Dest := Soma(Orig, Dest, 0);             { ADD }
             $B0: begin
                    Dest := Soma(65535 - Orig, Dest, 1);   { SUB }
                    C := 1 - C;
                  end;
             $C0: begin
                    Dest := Soma(Orig, 65535 - Dest, 1);   { CMP }
                    C := 1 - C;
                  end;
             $D0: begin
                    Dest := Dest and Orig;                 { AND }
                    V := 0;
                  end;
             $E0: begin
                    Dest := Dest or Orig;                  { OR }
                    V := 0;
                  end;
           end;
           if Dest = 0 then                 { Ajusta Z }
             Z := 1
           else
             Z := 0;
           if Dest > 32767 then             { Ajusta N }
             N := 1
           else
             N := 0;

           if j <> $C0 then                 { CMP nao grava o resultado }
             if OpDest < 0 then
               R[OpDest + 8] := Dest
             else
             begin
               if OpDest >= 65498 then      { Só considera 8 bits }
               begin
                 Memoria[OpDest] := Dest and 255;
                 inc(Acessos);
                 if OpDest >= 65500 then
                   AtualizaDisplay;
               end
               else
               begin
                 Memoria[OpDest] := Dest shr 8;
                 Memoria[Word(OpDest + 1)] := Dest and 255;
                 inc(Acessos, 2);
               end;
             end;
       end;
    $F0: if ContExec then                   { HLT }
         begin
           ContExec := False;
           Informa('HLT atingido. Execução terminada.');
         end;
  end;
end;

{ --- Executa o programa ate encontrar HLT ou BP ----------------------- }

procedure RodaPrograma;
var
  i: integer;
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
      try
        MainForm.Animate.Active := True;
      except
      end;
      MainForm.Show;
      MainForm.TimerStatus.Enabled := False;
      MainForm.TimerStatus.Interval := 5000;
      MainForm.StatusBar.Panels[0].Text := 'Rodando...';
      MainForm.MnuExecRodar.Caption := 'Pa&rar';
      MainForm.MnuExecRodar.Hint := 'Cancela a execução do programa';
      MainForm.SBRodar.Hint := 'Parar (F9)|';

      ContExec := True;
      while (ContExec) and (R[7] <> BP) do
      begin
        ProximoPasso;

        if MainForm.MnuExecAtualizarRegistradores.Checked then
        begin
          MainForm.LcdAcessos.Value := IntToStr(Acessos);
          MainForm.LcdInstrucoes.Value := IntToStr(Instrucoes);
          for i := 0 to 7 do
          begin
            (MainForm.FindComponent('LcdR' + IntToStr(i)) as TLcd).Value := Formata(R[i]);
            (MainForm.FindComponent('BitsR' + IntToStr(i)) as TBits).Value := R[i];
          end;
          MainForm.LedN.Lit := (N = 1);
          MainForm.LedZ.Lit := (Z = 1);
          MainForm.LedV.Lit := (V = 1);
          MainForm.LedC.Lit := (C = 1);
        end;

        Application.ProcessMessages;
      end;

      try
        MainForm.Animate.Active := False;
      except
      end;

      if R[7] = BP then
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

{ --- Carrega um arquivo CESAR (*.MEM) para a memória ------------------ }

procedure CarregarMemoria(NomeArq: string);
var
  Arq: File;                      { Arquivo }
  Cabec: array[1..4] of char;     { Cabeçalho do arquivo }
  Tipo: string;                   { Tipo do arquivo }
begin
  AssignFile(Arq, NomeArq);
  Reset(Arq, 1);                  { Abre o arquivo }

  BlockRead(Arq, Cabec, 4);       { Obtem cabecalho }

  { Determina o tipo do arquivo }
  if Cabec = #3 + 'C16' then
    Tipo := 'CESAR 16'
  else
    Tipo := '';

  if Tipo = '' then
    Informa('ERRO: Arquivo incompatível com CESAR 16.')
  else
  begin
    BlockRead(Arq, Memoria, 65535);
    Atualiza;
    NomeArq := ExtractFileName(NomeArq);
    Informa('Arquivo ' + NomeArq + ' (CESAR 16) carregado.');
  end;
  CloseFile(Arq);                 { Fecha o arquivo }
  Modific := False;
end;

{ --- Carrega um arquivo CESAR (*.MEM) para a memória ------------------ }

procedure CarregarMemoriaParcial(NomeArq: string);
var
  Arq: File;                      { Arquivo }
  Cabec: array[1..4] of char;     { Cabeçalho do arquivo }
  Tipo: string;                   { Tipo do arquivo }
  Inicio, Fim, Dest, i: integer;
  sInicio, sFim, sDest: string;
  Conta: integer;
  memAux: array[0..65535] of byte;

begin
  AssignFile(Arq, NomeArq);
  Reset(Arq, 1);                  { Abre o arquivo }
  BlockRead(Arq, Cabec, 4);       { Obtem cabecalho }
  { Determina o tipo do arquivo }
  if Cabec = #3 + 'C16' then
    Tipo := 'CESAR 16'
  else
    Tipo := '';

  if Tipo = '' then
    Informa('ERRO: Arquivo incompatível com CESAR 16.')
  else
  begin // 0
    BlockRead(Arq, memAux, 65535);
    NomeArq := ExtractFileName(NomeArq);
    Informa('Arquivo ' + NomeArq + ' (CESAR 16) lido.');
    sInicio := Formata(0);
    sFim := Formata(65535);
    sDest := sInicio;
    try       { Evita exceção se string nula }
      if InputQuery('Carga Parcial de Memória', 'Digite o endereço inicial da memoria a copiar:', sInicio) then
      begin  // 1
        Inicio := Valor(sInicio);
        if (0 <= Inicio) and (Inicio <= 65535) then
        begin  // 2
          if InputQuery('Carga Parcial de Memória', 'Digite o endereço final da memoria a copiar:', sFim) then
          begin  // 3
            Fim := Valor(sFim);
            if (0 <= Fim) and (Fim <= 65535) and (Fim > Inicio) then
            begin  //4
              if InputQuery('Carga Parcial de Memória', 'Digite o endereço de destino:', sDest) then
              begin //5
                Dest := Valor(sDest);
                if (0 <= Dest) and (Dest <= 65535) then
                begin  // 6
                  if Inicio <= Fim then
                    Conta := Fim - Inicio + 1
                  else
                    Conta := 65535 - Inicio + Fim + 2;
                  for i := 1 to Conta do
                  begin  // 7
                    Memoria[Dest] := memAux[Inicio];
                    Dest := (Dest + 1) and 65535;
                    Inicio := (Inicio + 1) and 65535;
                  end;  // 7
                  Atualiza;
                end  // 6
                else
                  Informa('ERRO: Posição de memória inválida (' + UpperCase(sDest) + ').');
              end;  // 5
            end  // 4
            else
              Informa('ERRO: Posicao de memória inválida (' + UpperCase(sFim) + ').');
          end; // 3
        end  // 2
        else
          Informa('ERRO: Posicao de memória inválida (' + UpperCase(sInicio) + ').');
      end; // 1
    except end;
  end;  // 0
  CloseFile(Arq);                 { Fecha o arquivo }
  Modific := False;
end;

{ --- Salva a memória para um arquivo RAMSES (*.MEM) -------------------- }

procedure SalvarMemoria(NomeArq: string);
var
  Arq: File;                      { Arquivo }
  Dado: Byte;                     { Byte a gravar no arquivo }
begin
  AssignFile(Arq, NomeArq);
  Rewrite(Arq, 1);                          { Abre o arquivo }

  { Grava o cabecalho CESAR 16 }
  Dado := $03; BlockWrite(Arq, Dado, 1);    { ^C }
  Dado := $43; BlockWrite(Arq, Dado, 1);    { C }
  Dado := $31; BlockWrite(Arq, Dado, 1);    { 1 }
  Dado := $36; BlockWrite(Arq, Dado, 1);    { 6 }

  { Grava a memoria para o arquivo }
  BlockWrite(Arq, Memoria, 65535);

  NomeArq := ExtractFileName(NomeArq);
  Informa('Arquivo ' + NomeArq + ' (CESAR 16) salvo.');
  CloseFile(Arq);                           { Fecha o arquivo }
  Modific := False;
end;

{ --- Salva a memória para um arquivo texto (*.TXT) -------------------- }

procedure SalvarTexto(NomeArq: string);
var
  Arq: Text;
  Erro, i, j: integer;
  Mnem, s: string;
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
        ProxInstr := i;
        Mnem := Mnemonico(i);
        if Formato = Hexadecimal then
          s := Format('%4s   ', [Formata(i)])
        else
          s := Format('%5s   ', [Formata(i)]);

        for j := i to i + 5 do
          if Formato = Hexadecimal then
            if j < ProxInstr then
              s := s + Format('%2s  ', [Formata(Memoria[j])])
            else
              s := s + '    '
          else
            if j < ProxInstr then
              s := s + Format('%3s  ', [Formata(Memoria[j])])
            else
              s := s + '     ';

        s := s + ' ' + Mnem;
        Writeln(Arq, s);
        Erro := IOResult;
        i := ProxInstr;        { Mnemonico() altera ProxInstr }
      end;

      Writeln(Arq, '');      // Deixa uma linha entre programa e dados

      // Salva os dados
      i := SalvarTextoForm.IniD;
      while (i <= SalvarTextoForm.FimD) and (Erro = 0) do
      begin
        if Formato = Hexadecimal then
          s := Format('%4s   ', [Formata(i)])
        else
          s := Format('%5s   ', [Formata(i)]);

        ProxInstr := i + 1;
        for j := i to i + 5 do
          if Formato = Hexadecimal then
            if j < ProxInstr then
              s := s + Format('%2s  ', [Formata(Memoria[j])])
            else
              s := s + '    '
          else
            if j < ProxInstr then
              s := s + Format('%3s  ', [Formata(Memoria[j])])
            else
              s := s + '     ';

        Writeln(Arq, s);
        Erro := IOResult;
        i := ProxInstr;        { Mnemonico() altera ProxInstr }
      end;

      CloseFile(Arq);
    finally
      Screen.Cursor := crDefault;
      if Erro <> 0 then
        Informa('Erro na gravacao. Verifique disco.')
      else
        Informa('Arquivo ' + ExtractFileName(NomeArq) + ' salvo.');
    end;
  end;
end;

{ --- EOF Cesar16.pas --------------------------------------------------- }

end.
