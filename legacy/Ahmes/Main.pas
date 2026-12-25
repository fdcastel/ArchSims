unit Main;

interface

uses
  Ahmes,
  Windows, Messages, SysUtils, Classes, Graphics, Controls, Forms, Dialogs,
  ExtCtrls, Menus, StdCtrls, Bits, Displays, ComCtrls, Led, Buttons, Grids;

type
  TMainForm = class(TForm)
    Bevel: TBevel;
    BevelLink: TBevel;
    SBDecimal: TSpeedButton;
    SBHexa: TSpeedButton;
    SBRodar: TSpeedButton;
    SBPasso: TSpeedButton;
    StatusBar: TStatusBar;
    GrpExecucao: TGroupBox;
    LblAcessos: TLabel;
    LblInstr: TLabel;
    GrpPC: TGroupBox;
    BitsPC: TBits;
    GrpAC: TGroupBox;
    BitsAC: TBits;
    GrpInstrucao: TGroupBox;
    LblRI: TLabel;
    LblMnem: TLabel;
    EditRI: TEdit;
    EditMnem: TEdit;
    MainMenu: TMainMenu;
    MnuArquivo: TMenuItem;
    MnuArqCarregar: TMenuItem;
    MnuArqSalvar: TMenuItem;
    MnuArqSalvarTexto: TMenuItem;
    N2: TMenuItem;
    MnuArqSair: TMenuItem;
    MnuEditar: TMenuItem;
    MnuEditIrPara: TMenuItem;
    N3: TMenuItem;
    MnuEditApagar: TMenuItem;
    MnuEditCopiar: TMenuItem;
    N4: TMenuItem;
    MnuEditDecimal: TMenuItem;
    MnuEditHexadecimal: TMenuItem;
    MnuVisualizar: TMenuItem;
    MnuVisualizarPrograma: TMenuItem;
    MnuVisualizarDados: TMenuItem;
    N5: TMenuItem;
    MnuVisualizarCodigos: TMenuItem;
    MnuVisualizarMnemRelat: TMenuItem;
    MnuExecutar: TMenuItem;
    MnuExecRodar: TMenuItem;
    MnuExecPasso: TMenuItem;
    N1: TMenuItem;
    MnuExecAlterarAC: TMenuItem;
    MnuExecAlterarPC: TMenuItem;
    MnuExecZerarPC: TMenuItem;
    N6: TMenuItem;
    MnuExecAtualizarRegistradores: TMenuItem;
    MnuHelp: TMenuItem;
    MnuHelpSobre: TMenuItem;
    OpenDialog: TOpenDialog;
    SaveDialog: TSaveDialog;
    TimerStatus: TTimer;
    SaveTxtDialog: TSaveDialog;
    MnuExecPrioridade: TMenuItem;
    MnuExecPriorAlta: TMenuItem;
    MnuExecPriorNormal: TMenuItem;
    MnuExecPriorBaixa: TMenuItem;
    MnuExecPriorBaixissima: TMenuItem;
    MnuExecPriorAltissima: TMenuItem;
    N7: TMenuItem;
    MnuExecPriorInativo: TMenuItem;
    MnuEditColar: TMenuItem;
    MnuEditRecortar: TMenuItem;
    LcdAC: TLcd;
    LcdPC: TLcd;
    LcdAcessos: TLcd;
    LcdInstrucoes: TLcd;
    LblPC: TStaticText;
    GrpN: TGroupBox;
    LedN: TLed;
    GrpZ: TGroupBox;
    LedZ: TLed;
    GrpV: TGroupBox;
    LedV: TLed;
    GrpC: TGroupBox;
    LedC: TLed;
    GrpB: TGroupBox;
    LedB: TLed;

    procedure FormCreate(Sender: TObject);
    procedure FormDestroy(Sender: TObject);
    procedure FormShow(Sender: TObject);
    procedure FormCloseQuery(Sender: TObject; var CanClose: Boolean);
    procedure FormKeyDown(Sender: TObject; var Key: Word; Shift: TShiftState);

    procedure TimerStatusTimer(Sender: TObject);

    procedure MnuArqCarregarClick(Sender: TObject);
    procedure MnuArqSalvarClick(Sender: TObject);
    procedure MnuArqSalvarTextoClick(Sender: TObject);
    procedure MnuArqSairClick(Sender: TObject);

    procedure MnuEditarClick(Sender: TObject);
    procedure MnuEditIrParaClick(Sender: TObject);
    procedure MnuEditRecortarClick(Sender: TObject);
    procedure MnuEditCopiarClick(Sender: TObject);
    procedure MnuEditColarClick(Sender: TObject);
    procedure MnuEditApagarClick(Sender: TObject);
    procedure MnuEditHexDecClick(Sender: TObject);

    procedure MnuVisualizarProgramaClick(Sender: TObject);
    procedure MnuVisualizarDadosClick(Sender: TObject);
    procedure MnuVisualizarCodigosClick(Sender: TObject);
    procedure MnuVisualizarMnemRelatClick(Sender: TObject);

    procedure MnuExecRodarClick(Sender: TObject);
    procedure MnuExecPassoClick(Sender: TObject);
    procedure MnuExecAlterarACClick(Sender: TObject);
    procedure MnuExecAlterarPCClick(Sender: TObject);
    procedure MnuExecZerarPCClick(Sender: TObject);
    procedure MnuExecPrioridadeClick(Sender: TObject);
    procedure MnuExecAtualizarRegistradoresClick(Sender: TObject);

    procedure MnuHelpSobreClick(Sender: TObject);
    procedure SBDecimalClick(Sender: TObject);
    procedure SBHexaClick(Sender: TObject);
    procedure Informa(s: string);
    procedure MostraHint(Sender: TObject);
  private
    procedure WMMove(var M: TWMMove); message WM_MOVE;
  public
    InformaAtivo: Boolean;             // Se FALSE, nao exibe informacoes
    procedure AhmesBaseChanged;
    procedure AhmesACChanged;
    procedure AhmesPCChanged;
    procedure AhmesCountersChanged;
    procedure AhmesMemoryChanged;
    procedure AhmesStart;
    procedure AhmesStop;
    procedure AhmesHalt;
    procedure AhmesBreak;
    procedure AhmesInterrupt;
  end;

var
  MainForm: TMainForm;
  CPU: TAhmes;

implementation

uses Codigos, Sobre, Dados, Programa, SalvarTexto;

{$R *.DFM}

// --- Handler: WM_MOVE --------------------------------------------------

procedure TMainForm.WMMove(var M: TWMMove);
begin
  inherited;
  if Assigned(CodigosForm) then
    SetWindowPos(CodigosForm.Handle, 0, MainForm.Left, MainForm.Top + MainForm.Height + 2, 0, 0, SWP_NOSIZE or SWP_NOZORDER or SWP_NOACTIVATE);

  if Assigned(DadosForm) then
    SetWindowPos(DadosForm.Handle, 0, MainForm.Left + MainForm.Width + 2, MainForm.Top, 0, 0, SWP_NOSIZE or SWP_NOZORDER or SWP_NOACTIVATE);

  if Assigned(ProgramaForm) then
    SetWindowPos(ProgramaForm.Handle, 0, MainForm.Left - ProgramaForm.Largura - 2, MainForm.Top, 0, 0, SWP_NOSIZE or SWP_NOZORDER);
end;

// --- Eventos do Ahmes ------------------------------------------------

procedure TMainForm.AhmesBaseChanged;
var
  Componente: TComponent;
  i: integer;
begin
  if CPU.Base = bHexadecimal then      // Hexadecimal
  begin
    SBHexa.Down := True;
    LcdAC.Places := 2;
    LcdPC.Places := 2;
    for i := 1 to 24 do
    begin
      Componente := CodigosForm.FindComponent('LblC' + IntToStr(i));
      (Componente as TLabel).Caption := Format('%x', [(StrToInt((Componente as TLabel).Caption))]);
    end;
  end
  else                                 // Decimal
  begin
    SBDecimal.Down := True;
    LcdAC.Places := 3;
    LcdPC.Places := 3;
    for i := 1 to 24 do
    begin
      Componente := CodigosForm.FindComponent('LblC' + IntToStr(i));
      (Componente as TLabel).Caption := IntToStr(StrToInt('$' + (Componente as TLabel).Caption));
    end;
  end;
  AhmesACChanged;
  AhmesPCChanged;
  AhmesMemoryChanged;
  ProgramaForm.Seleciona(ProgramaForm.EndSel);
end;

procedure TMainForm.AhmesACChanged;
begin
  LcdAC.Value := CPU.IntToHexDec(CPU.AC);
  BitsAC.Value := CPU.AC;
  LedN.Lit := CPU.N;
  LedZ.Lit := CPU.Z;
  LedV.Lit := CPU.V;
  LedC.Lit := CPU.C;
  LedB.Lit := CPU.B;
end;

procedure TMainForm.AhmesPCChanged;
begin
  LcdPC.Value := CPU.IntToHexDec(CPU.PC);
  BitsPC.Value := CPU.PC;
  EditRI.Text := CPU.RI.AsString;
  EditMnem.Text := CPU.RI.Mnem;
end;

procedure TMainForm.AhmesCountersChanged;
begin
  LCDAcessos.Value := IntToStr(CPU.Memoria.Acessos);
  LCDInstrucoes.Value := IntToStr(CPU.Instrucoes);
end;

procedure TMainForm.AhmesMemoryChanged;
begin
  if CPU.Memoria.Modificada then
    ProgramaForm.Caption := 'Programa  (*)'
  else
    ProgramaForm.Caption := 'Programa';
  ProgramaForm.Atualiza;
  DadosForm.Atualiza;
end;

procedure TMainForm.AhmesStart;
begin
  Screen.Cursor := crAppStart;

  MnuExecRodar.Caption := 'Pa&rar';
  MnuExecRodar.Hint := 'Pára a execução do programa';
  SBRodar.Hint := 'Parar (F9)|';

  MnuArqCarregar.Enabled := False;
  MnuArqSalvar.Enabled := False;
  MnuArqSalvarTexto.Enabled := False;
  MnuEditRecortar.Enabled := False;
  MnuEditCopiar.Enabled := False;
  MnuEditColar.Enabled := False;
  MnuEditApagar.Enabled := False;
  MnuExecPasso.Enabled := False;
  MnuExecAlterarAC.Enabled := False;
  MnuExecAlterarPC.Enabled := False;
  MnuExecZerarPC.Enabled := False;
  SBPasso.Enabled := False;
  ProgramaForm.PopupRecortar.Enabled := False;
  ProgramaForm.PopupCopiar.Enabled := False;
  ProgramaForm.PopupColar.Enabled := False;
  ProgramaForm.PopupApagar.Enabled := False;

  StatusBar.Font.Style := MainForm.StatusBar.Font.Style - [fsBold];
  StatusBar.Panels[0].Text := 'Rodando...';
end;

procedure TMainForm.AhmesStop;
var
  Point: TPoint;
begin
  GetCursorPos(Point);
  Screen.Cursor := crDefault;
  SetCursorPos(Point.X, Point.Y); // Sem isso o cursor nao muda imediatamente

  MnuExecRodar.Caption := '&Rodar';
  MnuExecRodar.Hint := 'Roda o programa';
  SBRodar.Hint := 'Rodar (F9)|';

  MnuArqCarregar.Enabled := True;
  MnuArqSalvar.Enabled := True;
  MnuArqSalvarTexto.Enabled := True;
  MnuEditRecortar.Enabled := True;
  MnuEditCopiar.Enabled := True;
  MnuEditColar.Enabled := True;
  MnuEditApagar.Enabled := True;
  MnuExecPasso.Enabled := True;
  MnuExecAlterarAC.Enabled := True;
  MnuExecAlterarPC.Enabled := True;
  MnuExecZerarPC.Enabled := True;
  SBPasso.Enabled := True;
  ProgramaForm.PopupRecortar.Enabled := True;
  ProgramaForm.PopupCopiar.Enabled := True;
  ProgramaForm.PopupColar.Enabled := True;
  ProgramaForm.PopupApagar.Enabled := True;

  ProgramaForm.Seleciona(CPU.PC + 1);
end;

procedure TMainForm.AhmesHalt;
begin
  MainForm.Informa('HLT atingido. Execução terminada.');
end;

procedure TMainForm.AhmesBreak;
begin
  MainForm.Informa('Breakpoint atingido. Execução terminada.');
end;

procedure TMainForm.AhmesInterrupt;
begin
  MainForm.Informa('Execução interrompida pelo usuário.');
end;

// --- Eventos do Delphi -------------------------------------------------

procedure TMainForm.FormCreate(Sender: TObject);
var
  Rect: TRect;
begin
  CPU := TAhmes.Create;
  CPU.Priority := tpNormal;

  CPU.OnBaseChanged := AhmesBaseChanged;
  CPU.OnACChanged := AhmesACChanged;
  CPU.OnPCChanged := AhmesPCChanged;
  CPU.OnCountersChanged := AhmesCountersChanged;
  CPU.OnStart := AhmesStart;
  CPU.OnStop := AhmesStop;
  CPU.OnHalt := AhmesHalt;
  CPU.OnBreak := AhmesBreak;
  CPU.OnInterrupt := AhmesInterrupt;
  CPU.OnMemoryChanged := AhmesMemoryChanged;

  Application.OnHint := MostraHint;
  InformaAtivo := True;

  SystemParametersInfo(SPI_GETWORKAREA, 0, @Rect, 0);
  Top := Rect.Top;
end;

procedure TMainForm.FormDestroy(Sender: TObject);
begin
  CPU.Free;

  // Evita erros ao fechar o programa. Ao serem destruidos, os forms continuam
  // apontando para a regiao de memoria. Isso faz com que o Assigned informe
  // que o form ainda existe.
  ProgramaForm := nil;
  DadosForm := nil;
  CodigosForm := nil;
end;

procedure TMainForm.FormShow(Sender: TObject);
begin
  Left := ProgramaForm.Left + ProgramaForm.Width + 2;
  CodigosForm.Show;
  DadosForm.Show;
  ProgramaForm.Show;
end;

procedure TMainForm.FormCloseQuery(Sender: TObject; var CanClose: Boolean);
var
  Resp, RespProg: Word;
begin
  if CPU.Memoria.Modificada then
  begin
    CanClose := False;
    Resp := MessageDlg('A memória foi modificada. Deseja salvá-la ?',
                        mtConfirmation, [mbYes, mbNo, mbCancel], 0);
    if Resp = mrYes then
    begin
      if CPU.Running then
      begin
        RespProg := MessageDlg('É necessário terminar a execução do programa antes ' + chr(13) +
                               'de salvá-lo. Deseja parar o processamento ?',
                                mtConfirmation, [mbYes, mbNo], 0);
        if RespProg = mrYes then
        begin
          CPU.Stop;
          if SaveDialog.Execute then
          begin
            CPU.Memoria.Salvar(SaveDialog.Filename);
            CanClose := True;
          end;
        end;
      end
      else
        if SaveDialog.Execute then
        begin
          CPU.Memoria.Salvar(SaveDialog.Filename);
          CanClose := True;
        end;
    end;
    if Resp = mrNo then
      CanClose := True;
  end;

  if CanClose then
  begin
    TimerStatus.Enabled := False;
    InformaAtivo := False;
    StatusBar.Font.Style := MainForm.StatusBar.Font.Style - [fsBold];
    StatusBar.Panels[0].Text := 'Desativando Ahmes. Aguarde...';
    CPU.Stop;
    while CPU.Running do
      Application.ProcessMessages;
    CPU.Terminate;
  end;
end;

procedure TMainForm.FormKeyDown(Sender: TObject; var Key: Word; Shift: TShiftState);
begin
  if (ssCtrl in Shift) and (Key = vk_Tab) then
    ProgramaForm.Show;
end;

procedure TMainForm.TimerStatusTimer(Sender: TObject);
begin
  TimerStatus.Enabled := False;
  MainForm.StatusBar.Font.Style := MainForm.StatusBar.Font.Style - [fsBold];
  if CPU.Running then
    StatusBar.Panels[0].Text := 'Rodando...'
  else
    StatusBar.Panels[0].Text := 'Ok.';
end;

procedure TMainForm.MnuArqCarregarClick(Sender: TObject);
var
  NomeArq: string;
begin
  if OpenDialog.Execute then
  begin
    NomeArq := ExtractFileName(OpenDialog.Filename);
    case CPU.Memoria.Carregar(OpenDialog.Filename) of
      arqOk: Informa('Arquivo ' + NomeArq + ' (AHMES) carregado.');
      arqNeander: Informa('Arquivo ' + NomeArq + ' (NEANDER) carregado.');
      arqIncompat: Informa('ERRO: Arquivo incompatível com NEANDER / AHMES.');
      arqOpenError: Informa('Erro na abertura do arquivo ' + NomeArq + '.');
    end;
    ProgramaForm.Atualiza;
    DadosForm.Atualiza;
  end;
end;

procedure TMainForm.MnuArqSalvarClick(Sender: TObject);
var
  NomeArq: string;
begin
  if SaveDialog.Execute then
  begin
    NomeArq := ExtractFileName(SaveDialog.Filename);
    case CPU.Memoria.Salvar(SaveDialog.Filename) of
      arqOk: Informa('Arquivo ' + NomeArq + ' (AHMES) salvo.');
      arqWriteError: Informa('Erro na gravacao. Verifique disco.');
    end;
  end;
end;

procedure TMainForm.MnuArqSalvarTextoClick(Sender: TObject);
var
  NomeArq: string;
begin
  if SaveTxtDialog.Execute then
    if SalvarTextoForm.ShowModal = mrOk then
    begin
      NomeArq := ExtractFileName(SaveTxtDialog.Filename);
      if CPU.Memoria.SalvarTexto(SaveTxtDialog.Filename, SalvarTextoForm.IniP, SalvarTextoForm.FimP, SalvarTextoForm.IniD, SalvarTextoForm.FimD) = 0 then
        Informa('Arquivo ' + ExtractFileName(NomeArq) + ' salvo.')
      else
        Informa('Erro na gravacao. Verifique disco.');
    end;
end;

procedure TMainForm.MnuArqSairClick(Sender: TObject);
begin
  Close;
end;

procedure TMainForm.MnuEditarClick(Sender: TObject);
begin
  MnuEditIrPara.Enabled := ProgramaForm.Visible or DadosForm.Visible;
end;

procedure TMainForm.MnuEditIrParaClick(Sender: TObject);
var
  Posicao: integer;
  s: string;
begin
  s := InputBox('Ir Para...', 'Digite a posição de memória a ir:', '0');
  Posicao := CPU.HexDecToInt(s);
  if (0 <= Posicao) and (Posicao <= 255) then
    if ProgramaForm.Ativo then
      ProgramaForm.Seleciona(Posicao + 1)
    else
      DadosForm.Grid.Row := Posicao + 1
  else
    Informa('ERRO: Posição de memória inválida (' + UpperCase(s) + ').');
end;

procedure TMainForm.MnuEditRecortarClick(Sender: TObject);
begin
  CPU.Memoria.Recortar(ProgramaForm.Grid.Selection.Top - 1, ProgramaForm.Grid.Selection.Bottom - 1);
end;

procedure TMainForm.MnuEditCopiarClick(Sender: TObject);
begin
  CPU.Memoria.Copiar(ProgramaForm.Grid.Selection.Top - 1, ProgramaForm.Grid.Selection.Bottom - 1);
end;

procedure TMainForm.MnuEditColarClick(Sender: TObject);
begin
  CPU.Memoria.Colar(ProgramaForm.Grid.Selection.Top - 1);
end;

procedure TMainForm.MnuEditApagarClick(Sender: TObject);
begin
  CPU.Memoria.Apagar(ProgramaForm.Grid.Selection.Top - 1, ProgramaForm.Grid.Selection.Bottom - 1);
end;

procedure TMainForm.MnuEditHexDecClick(Sender: TObject);
begin
  (Sender as TMenuItem).Checked := True;
  if MnuEditHexadecimal.Checked then
    CPU.Base := bHexadecimal
  else
    CPU.Base := bDecimal;
end;

procedure TMainForm.MnuVisualizarProgramaClick(Sender: TObject);
begin
  MnuVisualizarPrograma.Checked := not MnuVisualizarPrograma.Checked;
  ProgramaForm.Visible := MnuVisualizarPrograma.Checked;
end;

procedure TMainForm.MnuVisualizarDadosClick(Sender: TObject);
begin
  MnuVisualizarDados.Checked := not MnuVisualizarDados.Checked;
  DadosForm.Visible := MnuVisualizarDados.Checked;
end;

procedure TMainForm.MnuVisualizarCodigosClick(Sender: TObject);
begin
  MnuVisualizarCodigos.Checked := not MnuVisualizarCodigos.Checked;
  CodigosForm.Visible := MnuVisualizarCodigos.Checked;
end;

procedure TMainForm.MnuVisualizarMnemRelatClick(Sender: TObject);
begin
  MnuVisualizarMnemRelat.Checked := not MnuVisualizarMnemRelat.Checked;
  ProgramaForm.Atualiza;
end;

procedure TMainForm.MnuExecRodarClick(Sender: TObject);
begin
  if CPU.Running then
    CPU.Stop
  else
    CPU.Start;
end;

procedure TMainForm.MnuExecPassoClick(Sender: TObject);
begin
  CPU.Step;
  ProgramaForm.Seleciona(CPU.PC + 1);
end;

procedure TMainForm.MnuExecAlterarACClick(Sender: TObject);
var
  s: string;
  i: integer;
begin
  if not CPU.Running then
  begin
    s := InputBox('Alterar AC', 'Digite o novo valor do AC:', CPU.IntToHexDec(CPU.AC));
    if Trim(s) = '' then
      Exit;
    i := CPU.HexDecToInt(s);
    if (0 <= i) and (i <= 255) then
      CPU.AC := i
    else
      Informa('ERRO: Valor inválido (' + UpperCase(s) + ').');
  end;
end;

procedure TMainForm.MnuExecAlterarPCClick(Sender: TObject);
var
  s: string;
  i: integer;
begin
  if not CPU.Running then
  begin
    s := InputBox('Alterar PC', 'Digite o novo valor do PC:', CPU.IntToHexDec(CPU.PC));
    if Trim(s) = '' then
      Exit;
    i := CPU.HexDecToInt(s);
    if (0 <= i) and (i <= 255) then
    begin
      CPU.PC := i;
      CPU.ZerarContadores;
      ProgramaForm.Seleciona(CPU.PC + 1);
    end
    else
      Informa('ERRO: Valor inválido (' + UpperCase(s) + ').');
  end;
end;

procedure TMainForm.MnuExecZerarPCClick(Sender: TObject);
begin
  CPU.PC := 0;
  AhmesPCChanged;
  CPU.ZerarContadores;
  ProgramaForm.Seleciona(CPU.PC + 1);
end;

procedure TMainForm.MnuExecPrioridadeClick(Sender: TObject);
begin
  (Sender as TMenuItem).Checked := not (Sender as TMenuItem).Checked;

  case (Sender as TMenuItem).Tag of
    6: CPU.Priority := tpHighest;
    5: CPU.Priority := tpHigher;
    4: CPU.Priority := tpNormal;
    3: CPU.Priority := tpLower;
    2: CPU.Priority := tpLowest;
    1: CPU.Priority := tpIdle;
  end;
end;

procedure TMainForm.MnuExecAtualizarRegistradoresClick(Sender: TObject);
begin
  MnuExecAtualizarRegistradores.Checked := not MnuExecAtualizarRegistradores.Checked;
  CPU.AtualizaRegs := MnuExecAtualizarRegistradores.Checked;
end;

procedure TMainForm.MnuHelpSobreClick(Sender: TObject);
begin
  SobreForm.ShowModal;
end;

procedure TMainForm.SBDecimalClick(Sender: TObject);
begin
  MnuEditHexDecClick(MnuEditDecimal);
end;

procedure TMainForm.SBHexaClick(Sender: TObject);
begin
  MnuEditHexDecClick(MnuEditHexadecimal);
end;

procedure TMainForm.Informa(s: string);
begin
  if InformaAtivo then
  begin
    MessageBeep(MB_OK);             { Emite um bip no speaker }
    StatusBar.Font.Style := MainForm.StatusBar.Font.Style + [fsBold];
    StatusBar.Panels[0].Text := s;
    TimerStatus.Enabled := False;
    TimerStatus.Interval := 5000;
    TimerStatus.Enabled := True;
  end;
end;

procedure TMainForm.MostraHint(Sender: TObject);
begin
  StatusBar.Font.Style := StatusBar.Font.Style - [fsBold];
  StatusBar.Panels[0].Text := Application.Hint;
  MainForm.TimerStatus.Enabled := False;
  MainForm.TimerStatus.Interval := 5000;
  MainForm.TimerStatus.Enabled := True;
end;


end.
