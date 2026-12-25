unit Main;

interface

uses
  Windows, Messages, SysUtils, Classes, Graphics, Controls, Forms, Dialogs,
  StdCtrls, Grids, Menus, ExtCtrls, ComCtrls, Led, Lcd, Bits, Buttons,
  Displays;

type
  TMainForm = class(TForm)
    StatusBar: TStatusBar;
    Bevel: TBevel;
    MainMenu: TMainMenu;
    MnuArquivo: TMenuItem;
    MnuEditar: TMenuItem;
    MnuExecutar: TMenuItem;
    MnuHelp: TMenuItem;
    MnuArqCarregar: TMenuItem;
    MnuArqSalvar: TMenuItem;
    MnuArqSalvarTexto: TMenuItem;
    MnuArqSair: TMenuItem;
    N2: TMenuItem;
    MnuEditIrPara: TMenuItem;
    N3: TMenuItem;
    MnuEditZerar: TMenuItem;
    MnuEditCopiar: TMenuItem;
    MnuExecRodar: TMenuItem;
    MnuExecPasso: TMenuItem;
    MnuHelpSobre: TMenuItem;
    OpenDialog: TOpenDialog;
    SaveDialog: TSaveDialog;
    GrpPC: TGroupBox;
    GrpExecucao: TGroupBox;
    GrpInstrucao: TGroupBox;
    LblRI: TLabel;
    EditRI: TEdit;
    LblMnem: TLabel;
    EditMnem: TEdit;
    LblAcessos: TLabel;
    LblInstr: TLabel;
    TimerStatus: TTimer;
    MnuExecZerarPC: TMenuItem;
    N1: TMenuItem;
    SaveTxtDialog: TSaveDialog;
    GrpRA: TGroupBox;
    PanelRA: TPanel;
    LcdRA: TLcd;
    PanelPC: TPanel;
    LcdPC: TLcd;
    MnuExecAlterarPC: TMenuItem;
    N4: TMenuItem;
    MnuVisualizarPrograma: TMenuItem;
    MnuVisualizarDados: TMenuItem;
    GrpN: TGroupBox;
    LedN: TLed;
    GrpZ: TGroupBox;
    LedZ: TLed;
    GrpC: TGroupBox;
    LedC: TLed;
    MnuEditDecimal: TMenuItem;
    MnuEditHexadecimal: TMenuItem;
    MnuExecAlterarRA: TMenuItem;
    MnuVisualizar: TMenuItem;
    MnuVisualizarCodigos: TMenuItem;
    N5: TMenuItem;
    PanelAcessos: TPanel;
    LcdAcessos: TLcd;
    PanelInstrucoes: TPanel;
    LcdInstrucoes: TLcd;
    BitsRA: TBits;
    BitsPC: TBits;
    GrpRB: TGroupBox;
    BitsRB: TBits;
    PanelRB: TPanel;
    LcdRB: TLcd;
    GrpRX: TGroupBox;
    BitsRX: TBits;
    PanelRX: TPanel;
    LcdRX: TLcd;
    MnuExecAlterarRB: TMenuItem;
    MnuExecAlterarRX: TMenuItem;
    N6: TMenuItem;
    Bevel1: TBevel;
    SBDecimal: TSpeedButton;
    SBHexa: TSpeedButton;
    SBRodar: TSpeedButton;
    SBPasso: TSpeedButton;
    MnuVisualizarMnemRelat: TMenuItem;
    N7: TMenuItem;
    MnuExecAtualizarRegistradores: TMenuItem;
    procedure FormCreate(Sender: TObject);
    procedure FormDestroy(Sender: TObject);
    procedure FormKeyDown(Sender: TObject; var Key: Word; Shift: TShiftState);
    procedure FormShow(Sender: TObject);
    procedure FormCloseQuery(Sender: TObject; var CanClose: Boolean);
    procedure MostraHint(Sender: TObject);
    procedure TimerStatusTimer(Sender: TObject);

    procedure MnuArqCarregarClick(Sender: TObject);
    procedure MnuArqSalvarClick(Sender: TObject);
    procedure MnuArqSalvarTextoClick(Sender: TObject);
    procedure MnuArqSairClick(Sender: TObject);

    procedure MnuEditIrParaClick(Sender: TObject);
    procedure MnuEditZerarClick(Sender: TObject);
    procedure MnuEditCopiarClick(Sender: TObject);
    procedure MnuHexDecClick(Sender: TObject);

    procedure MnuVisualizarDadosClick(Sender: TObject);
    procedure MnuVisualizarProgramaClick(Sender: TObject);
    procedure MnuVisualizarCodigosClick(Sender: TObject);
    procedure MnuVisualizarMnemRelatClick(Sender: TObject);

    procedure MnuExecRodarClick(Sender: TObject);
    procedure MnuExecPassoClick(Sender: TObject);
    procedure MnuExecAlterarRegsClick(Sender: TObject);
    procedure MnuExecAlterarPCClick(Sender: TObject);
    procedure MnuExecZerarPCClick(Sender: TObject);
    procedure MnuExecAtualizarRegistradoresClick(Sender: TObject);

    procedure MnuHelpSobreClick(Sender: TObject);
    procedure SBDecimalClick(Sender: TObject);
    procedure SBHexaClick(Sender: TObject);
  private
    procedure WMMove(var M: TWMMove); message WM_MOVE;
  public
    { Public declarations }
  end;

var
  MainForm: TMainForm;

implementation

uses Ramses, Programa, Dados, Sobre, Codigos;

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

// --- Eventos do Delphi -------------------------------------------------

procedure TMainForm.FormCreate(Sender: TObject);
var
  Rect: TRect;
begin
  SystemParametersInfo(SPI_GETWORKAREA, 0, @Rect, 0);
  Top := Rect.Top;
  Left := 201;

  Inicializa;
  Application.OnHint := MostraHint;
end;

procedure TMainForm.FormDestroy(Sender: TObject);
begin
  // Evita erros ao fechar o programa. Ao serem destruidos, os forms continuam
  // apontando para a regiao de memoria. Isso faz com que o Assigned informe
  // que o form ainda existe.

  ProgramaForm := nil;
  DadosForm := nil;
  CodigosForm := nil;
end;

procedure TMainForm.FormKeyDown(Sender: TObject; var Key: Word; Shift: TShiftState);
begin
  if (ssAlt in Shift) and (Key = Ord('B')) then
  begin
    PostMessage(ProgramaForm.Handle, WM_KEYDOWN, Key, 0);
    Key := 0;
  end;
end;

procedure TMainForm.FormShow(Sender: TObject);
begin
  Atualiza;
  Refresh;
  Left := ProgramaForm.Left + ProgramaForm.Width + 2;
  DadosForm.Show;
  CodigosForm.Show;
  ProgramaForm.Show;
end;

procedure TMainForm.FormCloseQuery(Sender: TObject; var CanClose: Boolean);
var
  Resp: Word;
begin
  if Modific then
  begin
    CanClose := False;
    Resp := MessageDlg('A memória foi modificada. Deseja salvá-la ?',
                        mtConfirmation, [mbYes, mbNo, mbCancel], 0);
    if Resp = mrYes then
    begin
      if SaveDialog.Execute then
      begin
        SalvarMemoria(SaveDialog.Filename);
        CanClose := True;
      end;
    end;
    if Resp = mrNo then
      CanClose := True;
  end;
  ContExec := not CanClose;
end;

procedure TMainForm.MostraHint(Sender: TObject);
begin
  StatusBar.Font.Style := StatusBar.Font.Style - [fsBold];
  StatusBar.Panels[0].Text := Application.Hint;
  MainForm.TimerStatus.Enabled := False;
  MainForm.TimerStatus.Interval := 5000;
  MainForm.TimerStatus.Enabled := True;
end;

procedure TMainForm.TimerStatusTimer(Sender: TObject);
begin
  TimerStatus.Enabled := False;
  MainForm.StatusBar.Font.Style := MainForm.StatusBar.Font.Style - [fsBold];
  if ContExec then
    StatusBar.Panels[0].Text := 'Rodando...'
  else
    StatusBar.Panels[0].Text := 'Ok.';
end;

procedure TMainForm.MnuArqCarregarClick(Sender: TObject);
begin
  if OpenDialog.Execute then
    CarregarMemoria(OpenDialog.Filename);
end;

procedure TMainForm.MnuArqSalvarClick(Sender: TObject);
begin
  if SaveDialog.Execute then
    SalvarMemoria(SaveDialog.Filename);
end;

procedure TMainForm.MnuArqSalvarTextoClick(Sender: TObject);
begin
  if SaveTxtDialog.Execute then
    SalvarTexto(SaveTxtDialog.Filename);
end;

procedure TMainForm.MnuArqSairClick(Sender: TObject);
begin
  Close;
end;

procedure TMainForm.MnuEditIrParaClick(Sender: TObject);
var
  Posicao: integer;
  sPosic: string;
begin
  sPosic := InputBox('Ir Para...', 'Digite a posição de memória a ir:', '0');
  Posicao := Valor(sPosic);
  if (0 <= Posicao) and (Posicao <= 255) then
    if ProgramaAtivo then
      ProgramaForm.Grid.Row := Posicao + 1
    else
      DadosForm.Grid.Row := Posicao + 1
  else
    Informa('ERRO: Posicao de memória inválida (' + UpperCase(sPosic) + ')');
end;

procedure TMainForm.MnuEditZerarClick(Sender: TObject);
var
  Inicio, Fim, i: integer;
  sInicio, sFim: string;
begin
  sInicio := Formata(0);
  sFim := Formata(255);

  try                             { Evita exceção se string nula }
    if InputQuery('Zerar Memória', 'Digite o endereço inicial:', sInicio) then
    begin
      Inicio := Valor(sInicio);
      if (0 <= Inicio) and (Inicio <= 255) then
      begin
        if InputQuery('Zerar Memória', 'Digite o endereço final:', sFim) then
        begin
          Fim := Valor(sFim);
          if (0 <= Fim) and (Fim <= 255) then
          begin
            for i := Inicio to Fim do
              Memoria[i] := 0;
            Atualiza;
          end
          else
            Informa('ERRO: Posicao de memória inválida (' + UpperCase(sFim) + ')');
        end;
      end
      else
        Informa('ERRO: Posicao de memória inválida (' + UpperCase(sInicio) + ')');
    end;
  except
  end;
end;

procedure TMainForm.MnuEditCopiarClick(Sender: TObject);
var
  Inicio, Fim, Dest, i: integer;
  sInicio, sFim, sDest: string;
  Conta: integer;
  memAux: array[0..255] of byte;
begin
  sInicio := Formata(0);
  sFim := Formata(255);
  sDest := sInicio;

  for Conta := 0 to 255 do
    memAux[Conta] := Memoria[Conta];

  try                             { Evita exceção se string nula }
    if InputQuery('Copiar Memória', 'Digite o endereço inicial da regiao a copiar:', sInicio) then
    begin
      Inicio := Valor(sInicio);
      if (0 <= Inicio) and (Inicio <= 255) then
      begin
        if InputQuery('Copiar Memória', 'Digite o endereço final da regiao a copiar:', sFim) then
        begin
          Fim := Valor(sFim);
          if (0 <= Fim) and (Fim <= 255) and (Fim > Inicio) then
          begin
            if InputQuery('Copiar Memória', 'Digite o endereço de destino:', sDest) then
            begin
              Dest := Valor(sDest);
              if (0 <= Dest) and (Dest <= 255) then
              begin
                if Inicio <= Fim then
                  Conta := Fim - Inicio + 1
                else
                  Conta := 255 - Inicio + Fim + 2;
                for i := 1 to Conta do
                begin
                  Memoria[Dest] := memAux[Inicio];
                  Dest := (Dest + 1) and 255;
                  Inicio := (Inicio + 1) and 255;
                end;
                Atualiza;
              end
              else
                Informa('ERRO: Posição de memória inválida (' + UpperCase(sDest) + ')');
            end;
          end
          else
            Informa('ERRO: Posicao de memória inválida (' + UpperCase(sFim) + ')');
        end;
      end
      else
        Informa('ERRO: Posicao de memória inválida (' + UpperCase(sInicio) + ')');
    end;
  except
  end;
end;

procedure TMainForm.MnuHexDecClick(Sender: TObject);
var
  Componente: TComponent;
  i: integer;
begin
  if Sender is TMenuItem then
    (Sender as TMenuItem).Checked := not (Sender as TMenuItem).Checked;

  // Exibe os codigos das instrucoes em Hexa ou Decimal
  if MnuEditHexadecimal.Checked and (Formato = Decimal) then
  begin
    Formato := Hexadecimal;
    LcdRA.Places := 2;
    LcdRB.Places := 2;
    LcdRX.Places := 2;
    LcdPC.Places := 2;
    for i := 1 to 16 do
    begin
      Componente := CodigosForm.FindComponent('LblC' + IntToStr(i));
      (Componente as TLabel).Caption := Format('%x', [(StrToInt((Componente as TLabel).Caption))]);
    end;
    SBHexa.Down := True;
  end;
  if MnuEditDecimal.Checked and (Formato = Hexadecimal) then
  begin
    Formato := Decimal;
    LcdRA.Places := 3;
    LcdRB.Places := 3;
    LcdRX.Places := 3;
    LcdPC.Places := 3;
    for i := 1 to 16 do
    begin
      Componente := CodigosForm.FindComponent('LblC' + IntToStr(i));
      (Componente as TLabel).Caption := IntToStr((HexToInt((Componente as TLabel).Caption)));
    end;
    SBDecimal.Down := True;
  end;
  Atualiza;
  ProgramaForm.EditBP.Text := Formata(BP);
  DadosForm.LblDado.Caption := '[' + Formata(DadosForm.Grid.Selection.Top - 1) + ']:';
end;

procedure TMainForm.MnuVisualizarDadosClick(Sender: TObject);
begin
  MnuVisualizarDados.Checked := not MnuVisualizarDados.Checked;
  DadosForm.Visible := MnuVisualizarDados.Checked;
  if ProgramaForm.Visible then
    ProgramaForm.EditDado.SetFocus;
end;

procedure TMainForm.MnuVisualizarProgramaClick(Sender: TObject);
begin
  MnuVisualizarPrograma.Checked := not MnuVisualizarPrograma.Checked;
  ProgramaForm.Visible := MnuVisualizarPrograma.Checked;
  if ProgramaForm.Visible then
    ProgramaForm.EditDado.SetFocus;
end;

procedure TMainForm.MnuVisualizarCodigosClick(Sender: TObject);
begin
  MnuVisualizarCodigos.Checked := not MnuVisualizarCodigos.Checked;
  CodigosForm.Visible := MnuVisualizarCodigos.Checked;
  if ProgramaForm.Visible then
    ProgramaForm.EditDado.SetFocus;
end;

procedure TMainForm.MnuVisualizarMnemRelatClick(Sender: TObject);
begin
  MnuVisualizarMnemRelat.Checked := not MnuVisualizarMnemRelat.Checked;
  Atualiza;
end;

procedure TMainForm.MnuExecRodarClick(Sender: TObject);
begin
  RodaPrograma;
end;

procedure TMainForm.MnuExecPassoClick(Sender: TObject);
begin
  ProximoPasso;
  ProgramaForm.Grid.Row := PC + 1;
  Atualiza;
end;

procedure TMainForm.MnuExecAlterarRegsClick(Sender: TObject);
var
  sReg, Resp: string;
  Reg: Byte;
  i: integer;
begin
  if Sender is TMenuItem then
    Reg := (Sender as TMenuItem).Tag
  else
    Reg := (Sender as TLcd).Tag;

  case Reg of
    0: sReg := 'RA';
    1: sReg := 'RB';
    2: sReg := 'RX';
    3: Exit;                      { BUG ??? }
  end;

  Resp := InputBox('Alterar Registrador', 'Digite o novo valor do ' + sReg + ':', Formata(R[Reg]));
  if Trim(Resp) = '' then
    Exit;
  i := Valor(Resp);
  if (0 <= i) and (i <= 255) then
  begin
    R[Reg] := i;
    if R[Reg] > 127 then           { Testa negativo }
      N := 1
    else
      N := 0;
    if R[Reg] = 0 then             { Testa zero }
      Z := 1
    else
      Z := 0;
    Atualiza;
  end
  else
    Informa('ERRO: Valor inválido (' + UpperCase(Resp) + ')');
end;

procedure TMainForm.MnuExecAlterarPCClick(Sender: TObject);
var
  Resp: string;
  i: integer;
begin
  Resp := InputBox('Alterar PC', 'Digite o novo valor do PC:', Formata(PC));
  if Trim(Resp) = '' then
    Exit;
  i := Valor(Resp);
  if (0 <= i) and (i <= 255) then
  begin
    PC := i;
    Acessos := 0;
    Instrucoes := 0;
    AtualizaPC;
    LcdAcessos.Value := IntToStr(Acessos);
    LcdInstrucoes.Value := IntToStr(Instrucoes);
  end
  else
    Informa('ERRO: Valor inválido (' + UpperCase(Resp) + ')');
end;

procedure TMainForm.MnuExecZerarPCClick(Sender: TObject);
begin
  PC := 0;
  Acessos := 0;
  Instrucoes := 0;
  AtualizaPC;
  LcdAcessos.Value := IntToStr(Acessos);
  LcdInstrucoes.Value := IntToStr(Instrucoes);
end;

procedure TMainForm.MnuExecAtualizarRegistradoresClick(Sender: TObject);
begin
  MnuExecAtualizarRegistradores.Checked := not MnuExecAtualizarRegistradores.Checked;
end;

procedure TMainForm.MnuHelpSobreClick(Sender: TObject);
begin
  SobreForm.ShowModal;
end;


procedure TMainForm.SBDecimalClick(Sender: TObject);
begin
  MnuHexDecClick(MnuEditDecimal);
end;

procedure TMainForm.SBHexaClick(Sender: TObject);
begin
  MnuHexDecClick(MnuEditHexadecimal);
end;

end.
