unit Neander;

// To do

//   Arrumar os eventos do popupmenu em ProgramaForm

interface

uses
  Classes, SysUtils;

const
  arqOk = 0;
  arqIncompat = 1;
  arqOpenError = 2;
  arqWriteError = 3;

  // Instrucoes com operando
  TemOperando = [$10, $20, $30, $40, $50, $80, $90, $A0];

type
  TEvents = (eNull, eBaseChanged, eACChanged, ePCChanged, eCountersChanged,
             eMemoryChanged, eStart, eStop, eHalt, eBreak, eInterrupt);

  TBase = (bHexadecimal, bDecimal);

  TBaseChangedEvent = procedure of object;
  TACChangedEvent = procedure of object;
  TPCChangedEvent = procedure of object;
  TCountersChangedEvent = procedure of object;
  TMemoryChangedEvent = procedure of object;
  TStartEvent = procedure of object;
  TStopEvent = procedure of object;
  THaltEvent = procedure of object;
  TBreakEvent = procedure of object;
  TInterruptEvent = procedure of object;

  TNeander = class;

  TMemoria = class
  private
    FParent: TNeander;
    FMemoria: array[0..255] of Byte;
    FModificada: Boolean;              // Memoria modificada ?
    FAcessos: Integer;                 // Contador de acessos a memória

    Buffer: array[0..255] of Byte;     // Buffer do clipboard
    TamBuffer: Integer;                // Numero de bytes contidos no clipboard

    function GetMemoria(Posicao: Byte): Byte;
    procedure SetMemoria(Posicao: Byte; Valor: Byte);
    function GetAMemoria(Posicao: Byte): Byte;
    procedure SetAMemoria(Posicao: Byte; Valor: Byte);
  public
    constructor Create(Parent: TNeander);
    procedure Recortar(Inicio, Fim: Byte);
    procedure Copiar(Inicio, Fim: Byte);
    procedure Colar(Inicio: Byte);
    procedure Apagar(Inicio, Fim: Byte);

    function Carregar(NomeArq: string): Byte;
    function Salvar(NomeArq: string): Byte;
    function SalvarTexto(NomeArq: string; IniP, FimP, IniD, FimD: Byte): Byte;

    property Memoria[Posicao: Byte]: Byte read GetMemoria write SetMemoria; default;
    property Acessar[Posicao: Byte]: Byte read GetAMemoria write SetAMemoria;
    property Modificada: Boolean read FModificada;
    property Acessos: Integer read FAcessos;
  end;

  TRI = class
  private
    FParent: TNeander;
    FAsString: String;
    FMnem: String;
    FMemoryPos: Byte;
    FData: array[0..1] of Byte;
    function GetData(I: Byte): Byte;
  public
    constructor Create(Parent: TNeander);
    procedure Update;
    property AsString: String read FAsString;
    property Mnem: String read FMnem;
    property MemoryPos: Byte read FMemoryPos;
    property Data[I: Byte]: Byte read GetData; default;
  end;

  TNeander = class(TThread)
  private
    FMemoria: TMemoria;                // Memoria do Neander
    FRI: TRI;                          // Registrador de Instruções
    FBase: TBase;                      // Formato dos dados: Hexa ou Decimal
    FAC: Byte;                         // Acumulador
    FPC: Byte;                         // Program Counter
    FBP: Byte;                         // Breakpoint
    FN: Boolean;                       // Indicador de Negativo
    FZ: Boolean;                       // Indicador de Zero
    FInstrucoes: Integer;              // Contador de instruções
    FRunning: Boolean;                 // O programa está rodando ?
    FAtualizaRegs: Boolean;            // Atualiza o valor dos registradores durante a execução ?

    Interrupted: Boolean;              // Se TRUE para na proxima instrucao
    Halted: Boolean;                   // Se TRUE para na proxima instrucao
    CPUEvents: set of TEvents;

    FOnBaseChanged: TBaseChangedEvent;
    FOnACChanged: TACChangedEvent;
    FOnPCChanged: TPCChangedEvent;
    FOnCountersChanged: TCountersChangedEvent;
    FOnMemoryChanged: TMemoryChangedEvent;
    FOnStart: TStartEvent;
    FOnStop: TStopEvent;
    FOnHalt: THaltEvent;
    FOnBreak: TBreakEvent;
    FOnInterrupt: TInterruptEvent;

    procedure DispatchEvent(Event: TEvents);

    procedure SetBase(Valor: TBase);
    procedure SetAC(Valor: Byte);
    procedure SetPC(Valor: Byte);
  protected
    procedure Execute; override;
  public
    constructor Create;
    destructor Destroy; override;

    function Mnemonico(i: Byte): string;
    procedure Step;
    procedure Start;
    procedure Stop;
    function IntToHexDec(i: integer): string;
    function HexDecToInt(s: string): integer;
    procedure ZerarContadores;

    property Memoria: TMemoria read FMemoria;
    property RI: TRI read FRI;
    property Base: TBase read FBase write SetBase;
    property AC: Byte read FAC write SetAC;
    property PC: Byte read FPC write SetPC;
    property BP: Byte read FBP write FBP;
    property N: Boolean read FN;
    property Z: Boolean read FZ;
    property Instrucoes: Integer read FInstrucoes;
    property Running: Boolean read FRunning;
    property AtualizaRegs: Boolean read FAtualizaRegs write FAtualizaRegs;

    property OnBaseChanged: TBaseChangedEvent read FOnBaseChanged write FOnBaseChanged;
    property OnACChanged: TACChangedEvent read FOnACChanged write FOnACChanged;
    property OnPCChanged: TPCChangedEvent read FOnPCChanged write FOnPCChanged;
    property OnCountersChanged: TCountersChangedEvent read FOnCountersChanged write FOnCountersChanged;
    property OnMemoryChanged: TMemoryChangedEvent read FOnMemoryChanged write FOnMemoryChanged;
    property OnStart: TStartEvent read FOnStart write FOnStart;
    property OnStop: TStopEvent read FOnStop write FOnStop;
    property OnHalt: THaltEvent read FOnHalt write FOnHalt;
    property OnBreak: TBreakEvent read FOnBreak write FOnBreak;
    property OnInterrupt: TInterruptEvent read FOnInterrupt write FOnInterrupt;
  end;

implementation

// --- TMemoria ----------------------------------------------------------

constructor TMemoria.Create(Parent: TNeander);
begin
  FParent := Parent;

  FillChar(FMemoria, 256, 0);
  FModificada := False;
  FAcessos := 0;

  FillChar(Buffer, 256, 0);
  TamBuffer := 0;
end;

procedure TMemoria.Recortar(Inicio, Fim: Byte);
var
  i: integer;
begin
  TamBuffer := Fim - Inicio + 1;
  Move(FMemoria[Inicio], Buffer, TamBuffer);
  FillChar(FMemoria[Inicio], Fim - Inicio + 1, 0);
  if FModificada then
  begin
    i := 0;
    while (i <= 255) and (FMemoria[i] = 0) do
      inc(i);
    FModificada := (i <> 256);
  end;
  FParent.DispatchEvent(eMemoryChanged);
end;

procedure TMemoria.Copiar(Inicio, Fim: Byte);
begin
  TamBuffer := Fim - Inicio + 1;
  Move(FMemoria[Inicio], Buffer, TamBuffer);
  FParent.DispatchEvent(eMemoryChanged);
end;

procedure TMemoria.Colar(Inicio: Byte);
begin
  Move(Buffer, FMemoria[Inicio], TamBuffer);
  FParent.DispatchEvent(eMemoryChanged);
end;

procedure TMemoria.Apagar(Inicio, Fim: Byte);
var
  i: integer;
begin
  FillChar(FMemoria[Inicio], Fim - Inicio + 1, 0);
  if FModificada then
  begin
    i := 0;
    while (i <= 255) and (FMemoria[i] = 0) do
      inc(i);
    FModificada := (i <> 256);
  end;
  FParent.DispatchEvent(eMemoryChanged);
end;

function TMemoria.Carregar(NomeArq: string): Byte;
var
  Stream: TFileStream;
  Cabec: array[0..3] of Char;
  i: integer;
begin
  try
    Stream := TFileStream.Create(NomeArq, fmOpenRead);
    Stream.Read(Cabec, 4);

    if Cabec = #3 + 'NDR' then
    begin
      for i := 0 to 255 do
      begin
        Stream.Read(FMemoria[i], 1);
        Stream.Position := Stream.Position + 1;
      end;
      FModificada := False;
      FParent.DispatchEvent(eMemoryChanged);
      FParent.ZerarContadores;
      Result := arqOk;
    end
    else
      Result := arqIncompat;
    Stream.Free;
  except
    Result := arqOpenError;
  end;
end;

function TMemoria.Salvar(NomeArq: string): Byte;
var
  Stream: TFileStream;
  Cabec: array[0..3] of Char;
  i: integer;
  Zero: Byte;
begin
  try
    Stream := TFileStream.Create(NomeArq, fmCreate);
    Cabec := #3 + 'NDR';
    Stream.Write(Cabec, 4);

    Zero := 0;
    for i := 0 to 255 do
    begin
      Stream.Write(FMemoria[i], 1);
      Stream.Write(Zero, 1);
    end;
    FModificada := False;
    FParent.DispatchEvent(eMemoryChanged);
    FParent.ZerarContadores;
    Result := arqOk;
    Stream.Free;
  except
    Result := arqWriteError;
  end;
end;

function TMemoria.SalvarTexto(NomeArq: string; IniP, FimP, IniD, FimD: Byte): Byte;
var
  Arq: Text;
  i: integer;
  s, Mnem: string;
begin
  Result := 0;
  AssignFile(Arq, NomeArq);
  Rewrite(Arq);

  // Salva o programa
  i := IniP;
  while (i <= FimP) and (Result = 0) do
  begin
    Mnem := FParent.Mnemonico(i);      // Mnemonico(i) precisa ser chamado aqui
    if FParent.FBase = bHexadecimal then
      s := Format('%2s  %2s ', [FParent.IntToHexDec(i), FParent.IntToHexDec(FMemoria[i])])
    else
      s := Format('%3s  %3s ', [FParent.IntToHexDec(i), FParent.IntToHexDec(FMemoria[i])]);

    // Se tem operando coloca nessa linha e nao interpreta a proxima
    if (FMemoria[i] and $F0) in TemOperando then
    begin
      if FParent.FBase = bHexadecimal then
        s := s + Format('%2s  ', [FParent.IntToHexDec(FMemoria[i + 1])])
      else
        s := s + Format('%3s  ', [FParent.IntToHexDec(FMemoria[i + 1])]);
      inc(i);
    end
    else                        // Nao tem operando
      if FParent.FBase = bHexadecimal then
        s := s + Format('%2s  ', [''])
      else
        s := s + Format('%3s  ', ['']);
    s := s + ' ' + Mnem;

    Writeln(Arq, s);
    Result := IOResult;
    inc(i);
  end;

  Writeln(Arq, '');      // Deixa uma linha entre programa e dados

  // Salva os dados
  i := IniD;
  while (i <= FimD) and (Result = 0) do
  begin
    if FParent.FBase = bHexadecimal then
      s := Format('%2s  %2s ', [FParent.IntToHexDec(i), FParent.IntToHexDec(FMemoria[i])])
    else
      s := Format('%3s  %3s ', [FParent.IntToHexDec(i), FParent.IntToHexDec(FMemoria[i])]);

    if FParent.FBase = bHexadecimal then
      s := s + Format('%2s  ', [''])
    else
      s := s + Format('%3s  ', ['']);

    Writeln(Arq, s);
    Result := IOResult;
    inc(i);
  end;

  CloseFile(Arq);
end;

function TMemoria.GetMemoria(Posicao: Byte): Byte;
begin
  Result := FMemoria[Posicao];
end;

procedure TMemoria.SetMemoria(Posicao: Byte; Valor: Byte);
begin
  if FMemoria[Posicao] <> Valor then
  begin
    FMemoria[Posicao] := Valor;
    FModificada := True;
    if not FParent.FRunning then
      FParent.DispatchEvent(eMemoryChanged);
  end;
end;

function TMemoria.GetAMemoria(Posicao: Byte): Byte;
begin
  inc(FAcessos);
  Result := FMemoria[Posicao];
end;

procedure TMemoria.SetAMemoria(Posicao: Byte; Valor: Byte);
begin
  inc(FAcessos);
  if FMemoria[Posicao] <> Valor then
  begin
    FMemoria[Posicao] := Valor;
    FModificada := True;
    if not FParent.FRunning then
      FParent.DispatchEvent(eMemoryChanged);
  end;
end;

// --- TRI ---------------------------------------------------------------

constructor TRI.Create(Parent: TNeander);
begin
  FAsString := '';
  FMnem := '';
  FMemoryPos := 0;
  FillChar(FData, SizeOf(FData), 0);
  FParent := Parent;
end;

function TRI.GetData(I: Byte): Byte;
begin
  Result := FData[I];
end;

procedure TRI.Update;
begin
  FMnem := FParent.Mnemonico(FMemoryPos);
  FAsString := FParent.IntToHexDec(FParent.FMemoria[FMemoryPos]);
  if (FParent.FMemoria[FMemoryPos] and $F0) in TemOperando then
    FAsString := FAsString + ' ' + FParent.IntToHexDec(FParent.FMemoria[(FMemoryPos + 1) and 255]);
end;

// --- TNeander ----------------------------------------------------------

constructor TNeander.Create;
begin
  inherited Create(True);         // Inicializa o Thread em modo Suspend
  FMemoria := TMemoria.Create(Self);
  FRI := TRI.Create(Self);
  FBase := bDecimal;
  FAC := 0;
  FPC := 0;
  FBP := 255;
  FN := False;
  FZ := True;
  FInstrucoes := 0;
  FRunning := False;
  FAtualizaRegs := True;
  Interrupted := False;
  Halted := False;
  CPUEvents := [];
end;

destructor TNeander.Destroy;
begin
  FRI.Free;
  FMemoria.Free;
  inherited Destroy;
end;

// --- Loop principal do thread ------------------------------------------

procedure TNeander.Execute;
begin
  repeat
    if (FPC = FBP) or Halted or Interrupted then
    begin
      if FPC = FBP then
        DispatchEvent(eBreak);

      if Halted then
        DispatchEvent(eHalt);

      if Interrupted then
        DispatchEvent(eInterrupt);

      if not FAtualizaRegs then
      begin
        DispatchEvent(eACChanged);
        DispatchEvent(ePCChanged);
        DispatchEvent(eCountersChanged);
      end;
      DispatchEvent(eMemoryChanged);
      DispatchEvent(eStop);

      Halted := False;
      Interrupted := False;
      FRunning := False;
      Suspend;
    end;
    Step;
  until Terminated;
end;

procedure TNeander.DispatchEvent(Event: TEvents);
begin
  if not (Event in CPUEvents) then
  begin
    CPUEvents := CPUEvents + [Event];
    case Event of
      eBaseChanged     : FOnBaseChanged;
      eACChanged       : FOnACChanged;
      ePCChanged       : FOnPCChanged;
      eCountersChanged : FOnCountersChanged;
      eMemoryChanged   : FOnMemoryChanged;
      eStart           : FOnStart;
      eStop            : FOnStop;
      eHalt            : FOnHalt;
      eBreak           : FOnBreak;
      eInterrupt       : FOnInterrupt;
    end;
    CPUEvents := CPUEvents - [Event];
  end
end;

// --- Retorna o mnemonico da instrucao em i -----------------------------

function TNeander.Mnemonico(i: Byte): string;
begin
  case FMemoria[i] and $F0 of
    $00: Result := 'NOP';
    $10: Result := 'STA ' + IntToHexDec(FMemoria[(i + 1) and 255]);
    $20: Result := 'LDA ' + IntToHexDec(FMemoria[(i + 1) and 255]);
    $30: Result := 'ADD ' + IntToHexDec(FMemoria[(i + 1) and 255]);
    $40: Result := 'OR  ' + IntToHexDec(FMemoria[(i + 1) and 255]);
    $50: Result := 'AND ' + IntToHexDec(FMemoria[(i + 1) and 255]);
    $60: Result := 'NOT';
    $80: Result := 'JMP ' + IntToHexDec(FMemoria[(i + 1) and 255]);
    $90: Result := 'JN  ' + IntToHexDec(FMemoria[(i + 1) and 255]);
    $A0: Result := 'JZ  ' + IntToHexDec(FMemoria[(i + 1) and 255]);
    $F0: Result := 'HLT'
  else
    Result := '';
  end;
end;

// --- Executa o proximo comando apontado por PC -------------------------

procedure TNeander.Step;
begin
  // Busca

  FRI.FMemoryPos := FPC;
  FRI.FData[0] := Memoria.Acessar[FPC];
  if FRI[0] and $F0 in TemOperando then
  begin
    FRI.FData[1] := Memoria.Acessar[FPC + 1]; // Operando da instrucao
    inc(FPC);                          // Nao interpreta o operando como instrucao
  end
  else                                 // Nao possui operando
    FRI.FData[1] := 0;

  FRI.Update;                          // Atualiza RI
  PC := FPC + 1;                       // Atualiza PC

  // Execucao
  case FRI[0] and $F0 of
    $00: ;                                            // NOP
    $10: Memoria.Acessar[FRI[1]] := AC;               // STA
    $20: AC := Memoria.Acessar[FRI[1]];               // LDA
    $30: AC := AC + Memoria.Acessar[FRI[1]];          // ADD
    $40: AC := AC or Memoria.Acessar[FRI[1]];         // OR
    $50: AC := AC and Memoria.Acessar[FRI[1]];        // AND
    $60: AC := not AC ;                               // NOT
    $80: PC := FRI[1];                                // JMP
    $90: if FN then                                   // JN
           PC := FRI[1];
    $A0: if FZ then                                   // JZ
           PC := FRI[1];
    $F0: if FRunning then                             // HLT
           Halted := True;
  end;

  inc(FInstrucoes);
  if not FRunning or FAtualizaRegs then
    DispatchEvent(eCountersChanged);
end;

// --- Inicia o processamento imediatamente ------------------------------

procedure TNeander.Start;
begin
  if not FRunning then
  begin
    DispatchEvent(eStart);
    FRunning := True;
    Resume;
  end;
end;

// --- Para o processamento assim que possivel ---------------------------

procedure TNeander.Stop;
begin
  Interrupted := True;
end;

// --- Converte um inteiro para Hexa/Dec ---------------------------------

function TNeander.IntToHexDec(i: integer): string;
begin
  if FBase = bHexadecimal then         // Hexadecimal
    Result := Format('%.2x', [i])
  else                                 // Decimal
    Result := IntToStr(i);
end;

// --- Converte um Hexa/Dec para inteiro ---------------------------------

function TNeander.HexDecToInt(s: string): integer;
begin
  if FBase = bHexadecimal then
    s := '$' + s;
  try
    Result := StrToInt(s);
  except
    Result := -1;                      // ERRO: Retorna -1
  end;
end;

// --- Zera contadores de acessos e instrucoes ---------------------------

procedure TNeander.ZerarContadores;
begin
  Memoria.FAcessos := 0;
  FInstrucoes := 0;
  DispatchEvent(eCountersChanged);
end;

// --- Funcoes de interface para as propriedades -------------------------

procedure TNeander.SetBase(Valor: TBase);
begin
  if FBase <> Valor then
  begin
    FBase := Valor;
    RI.Update;
    DispatchEvent(eBaseChanged);
  end;
end;

procedure TNeander.SetAC(Valor: Byte);
begin
  if Valor <> FAC then
  begin
    FAC := Valor;
    FN := (FAC > 127);
    FZ := (FAC = 0);
    if not FRunning or FAtualizaRegs then
      DispatchEvent(eACChanged);
  end;
end;

procedure TNeander.SetPC(Valor: Byte);
begin
  if Valor <> FPC then
  begin
    FPC := Valor;
    if not FRunning or FAtualizaRegs then
      DispatchEvent(ePCChanged);
  end;
end;

// --- (EOF) Neander.pas -------------------------------------------------

end.
