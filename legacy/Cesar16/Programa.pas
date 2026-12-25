unit Programa;

interface

uses
  Windows, Messages, SysUtils, Classes, Graphics, Controls, Forms, Dialogs,
  Grids, StdCtrls, ExtCtrls;

type
  TProgramaForm = class(TForm)
    PnlBottom: TPanel;
    LblBP: TLabel;
    LblDado: TLabel;
    EditBP: TEdit;
    EditDado: TEdit;
    PnlGrid: TPanel;
    Grid: TStringGrid;
    procedure FormCreate(Sender: TObject);
    procedure GridClick(Sender: TObject);
    procedure GridDblClick(Sender: TObject);
    procedure GridDrawCell(Sender: TObject; Col, Row: Integer; Rect: TRect; State: TGridDrawState);
    procedure EditDadoEnter(Sender: TObject);
    procedure EditDadoKeyDown(Sender: TObject; var Key: Word; Shift: TShiftState);
    procedure EditDadoKeyPress(Sender: TObject; var Key: Char);
    procedure EditBPEnter(Sender: TObject);
    procedure EditBPKeyPress(Sender: TObject; var Key: Char);
    procedure EditBPExit(Sender: TObject);
    procedure FormClose(Sender: TObject; var Action: TCloseAction);
    procedure GridTopLeftChanged(Sender: TObject);
    procedure FormActivate(Sender: TObject);
    procedure FormResize(Sender: TObject);
  private
    ChamandoMnemonico: Boolean;
    procedure WMGetMinMaxInfo(var MSG: Tmessage); message WM_GETMINMAXINFO;
    procedure WMWindowPosChanging(var MSG: TMessage); message WM_WINDOWPOSCHANGING;
  public
    Largura: Integer;
  end;

var
  ProgramaForm: TProgramaForm;

implementation

uses Cesar16, Main;

{$R *.DFM}

// --- Handler: WM_GETMINMAXINFO -----------------------------------------

procedure TProgramaForm.WMGetMinMaxInfo(var MSG: TMessage);
begin
  inherited;
  with PMinMaxInfo(MSG.LParam)^ do
  begin
    ptMinTrackSize.X := Largura;
    ptMinTrackSize.Y := 394;
    ptMaxTrackSize.X := Largura;
    ptMaxTrackSize.Y := ptMaxSize.Y;
  end;
end;

// --- Handler: WM_WINDOWPOSCHANGING -------------------------------------

procedure TProgramaForm.WMWindowPosChanging(var MSG: TMessage);
begin
  with PWindowPos(MSG.LParam)^ do
  begin
    if Abs(cy - Height) < 18 then
      cy := Height;
    cy := 394 + ((cy - 394) div 19) * 19;
  end;
end;

// --- Eventos do Delphi -------------------------------------------------

procedure TProgramaForm.FormCreate(Sender: TObject);
begin
  with Grid do
  begin
    Cells[0,0] := 'P';
    Cells[1,0] := 'Ender.';
    Cells[2,0] := 'Dado';
    Cells[3,0] := 'Mnemônico';
    ColWidths[0] := 10;
    ColWidths[1] := 40;
    ColWidths[2] := 28;
    ColWidths[3] := 210;
  end;
  ChamandoMnemonico := False;
  Largura := PnlGrid.BorderWidth * 2 + 304 + GetSystemMetrics(SM_CXVSCROLL);
  EditDado.Left := Largura - EditDado.Width - 15;
  LblDado.Left := EditDado.Left - LblDado.Width - 4;
  SetBounds(0, MainForm.Top, Largura, 394)
end;

procedure TProgramaForm.GridClick(Sender: TObject);
var
  Retan: TGridRect;
begin
  with Grid do
  begin
    Col := 0;
    Retan.Top := Grid.Row;
    Retan.Left := 0;
    Retan.Bottom := Grid.Row;
    Retan.Right := 3;
    Selection := Retan;
  end;
  LblDado.Caption := '[' + Formata(Grid.Row - 1) + ']:';

  if ProgramaForm.Visible then
    with EditDado do
    begin
      SetFocus;
      Text := Formata(Memoria[Grid.Row - 1]);
      SelStart := 0;
      SelLength := Length(Text);
    end;

  if Grid.Row = R[7] + 1 then
    MainForm.GrpR7.Font.Color := clLime
  else
    MainForm.GrpR7.Font.Color := clGreen;

  if Grid.Row = BP + 1 then
    LblBP.Font.Color := clRed
  else
    LblBP.Font.Color := clMaroon;
end;

procedure TProgramaForm.GridDblClick(Sender: TObject);
begin
  // Seta o conteudo do PC para esta posicao da memoria
  R[7] := Grid.Row - 1;
  Acessos := 0;
  Instrucoes := 0;
  AtualizaPC;
  MainForm.LcdAcessos.Value := IntToStr(Acessos);
  MainForm.LcdInstrucoes.Value := IntToStr(Instrucoes);
end;

procedure TProgramaForm.GridDrawCell(Sender: TObject; Col, Row: Longint;
  Rect: TRect; State: TGridDrawState);
begin
  if (Col = 0) and (Row = R[7] + 1) then
  begin
    Grid.Canvas.Font.Name := 'Wingdings';
    Grid.Canvas.Font.Size := 7;
    if Grid.Selection.Top = R[7] + 1 then
      Grid.Canvas.Font.Color := clLime
    else
      Grid.Canvas.Font.Color := clGreen;
    Grid.Canvas.TextRect(Rect, Rect.Left, Rect.Top + 4, 'è');
    Grid.Canvas.Font.Size := 8;
  end;

  if (Col = 0) and (Row = BP + 1) then
  begin
    Grid.Canvas.Font.Name := 'Wingdings';
    Grid.Canvas.Font.Size := 7;
    if Grid.Selection.Top = BP + 1 then
      Grid.Canvas.Font.Color := clRed
    else
      Grid.Canvas.Font.Color := clMaroon;
    Grid.Canvas.TextRect(Rect, Rect.Left, Rect.Top + 4, 'è');
    Grid.Canvas.Font.Size := 8;
  end;

  if (Col = 0) and (Row = R[7] + 1) and (Row = BP + 1) then
  begin
    Grid.Canvas.Font.Name := 'Wingdings';
    Grid.Canvas.Font.Size := 7;
    if Grid.Selection.Top = R[7] + 1 then
      Grid.Canvas.Font.Color := clBlue
    else
      Grid.Canvas.Font.Color := clNavy;
    Grid.Canvas.TextRect(Rect, Rect.Left, Rect.Top + 4, 'è');
    Grid.Canvas.Font.Size := 8;
  end;

  if Row = 0 then
    Grid.Canvas.Font.Name := 'Arial'
  else
    Grid.Canvas.Font.Name := 'Courier New';

  if (Row > 0) then
  begin
    if (Col = 1) or (Col = 2) then  { Colunas 1 e 2 alinhadas a direita }
    begin
      SetTextAlign(Grid.Canvas.Handle, TA_RIGHT);
      if (Col = 1) then
        Grid.Canvas.TextRect(Rect, Rect.Right - 2, Rect.Top + 2, Formata(Row - 1))
      else
        Grid.Canvas.TextRect(Rect, Rect.Right - 2, Rect.Top + 2, Formata(Memoria[Row - 1]));
      SetTextAlign(Grid.Canvas.Handle, TA_LEFT);
    end;

    if (Col = 3) then
      Grid.Canvas.TextRect(Rect, Rect.Left + 2, Rect.Top + 2, Grid.Cells[3, Row]);
  end
  else
    Grid.Canvas.TextRect(Rect, Rect.Left + 2, Rect.Top + 2, Grid.Cells[Col, 0]);
end;

procedure TProgramaForm.EditDadoEnter(Sender: TObject);
begin
  EditDado.SelStart := 0;
  EditDado.SelLength := Length(EditDado.Text);
end;

procedure TProgramaForm.EditDadoKeyDown(Sender: TObject; var Key: Word;
  Shift: TShiftState);
var
  Avancos: byte;
  i: integer;
begin
  if (ssCtrl in Shift) and (Key = VK_SPACE) then { Ctrl-Espaco: Edita mnem. }
  begin
    ChamandoMnemonico := True;
    EditDado.Text := Trim(Mnemonico(Grid.Row - 1));
    EditDado.SelStart := 0;
    EditDado.SelLength := Length(EditDado.Text);
    Key := 0;
  end;

  if Key = 13 then                               { Enter }
  begin
    if Trim(EditDado.Text) = '' then
    begin
      EditDado.Text := Formata(Memoria[Grid.Row - 1]);
      Exit;
    end;
    Avancos := Entrada(EditDado.Text);
    if Avancos <> 0 then
      Key := 240 + Avancos
    else
      Key := 27;                                 { Cancela }
  end;

  if Key = 27 then                               { ESC }
  begin
    EditDado.Text := Formata(Memoria[Grid.Row - 1]);
    EditDado.SelStart := 0;
    EditDado.SelLength := Length(EditDado.Text);
  end;

  i := 0;
  case Key of
    12: i := R[7] + 1;                                {KeyPad 5}
    33: i := Grid.Row - Grid.VisibleRowCount;         {PgUp}
    34: i := Grid.Row + Grid.VisibleRowCount;         {PgDn}
    38: i := Grid.Row - 1;                            {Up}
    40: i := Grid.Row + 1;                            {Down}

    35: if (ssCtrl in Shift) then      {Ctrl-End}
          i := 65536;
    36: if (ssCtrl in Shift) then      {Ctrl-Home}
          i := 1;

    241..248: i := Grid.Row + Key - 240;      {Especiais}
  end;

  if (Key in [12, 33, 34, 38, 40, 241..248]) or ((ssCtrl in Shift) and (Key in [35, 36])) then
  begin
    Key := 0;                     { Remove a tecla do buffer }
    if (i < 1) then
      i := 1;
    if (i > 65536) then
      i := 65536;
    Grid.Row := i;
  end;
end;

procedure TProgramaForm.EditDadoKeyPress(Sender: TObject; var Key: Char);
begin
  if ChamandoMnemonico and (Key = ' ') then { Remove o Espaco de Ctrl-Espaco }
  begin
    ChamandoMnemonico := False;
    Key := #0;
  end;
  if (Key = #13) or (Key = #27) then        { Evita o bip }
    Key := #0;
end;

procedure TProgramaForm.EditBPEnter(Sender: TObject);
begin
  EditBP.SelStart := 0;
  EditBP.SelLength := 4;
end;

procedure TProgramaForm.EditBPKeyPress(Sender: TObject; var Key: Char);
var
  i: integer;
begin
  if Key = #13 then                              { Enter }
  begin
    if Trim(EditBP.Text) = '' then
      EditBP.Text := Formata(BP);
    i := Valor(EditBP.Text);
    if (0 <= i) and (i <= 65535) then
    begin
      BP := i;
      if Grid.Row = BP + 1 then
        LblBP.Font.Color := clRed
      else
        LblBP.Font.Color := clMaroon;
      EditBP.Text := UpperCase(EditBP.Text);
      Grid.Invalidate;
      EditDado.SetFocus;
      Key := #0;                    { Remove tecla do buffer }
    end
    else
    begin
      Informa('ERRO: Valor inválido (' + UpperCase(EditBP.Text) + ').');
      Key := #27;                 { Cancela }
    end;
  end;

  if Key = #27 then                              { ESC }
  begin
    EditBP.Text := Formata(BP);
    EditBP.SelStart := 0;
    EditBP.SelLength := 3;
    Key := #0;                    { Remove tecla do buffer }
  end;
end;

procedure TProgramaForm.EditBPExit(Sender: TObject);
begin
  EditBP.Text := Formata(BP);
end;

procedure TProgramaForm.FormClose(Sender: TObject; var Action: TCloseAction);
begin
  MainForm.MnuVisualizarPrograma.Checked := False;
end;

procedure TProgramaForm.GridTopLeftChanged(Sender: TObject);
var
  i, j: integer;
begin
  if MainForm.MnuVisualizarMnemRelat.Checked then
    with ProgramaForm.Grid do
    begin
      i := TopRow - 1;
      while i < TopRow + (ClientHeight div DefaultRowHeight) - 3 do
      begin
        ProxInstr := i;
        Cells[3, i + 1] := ' ' + Mnemonico(i);

        for j := i + 1 to ProxInstr do
          Cells[3, j + 1] := '';

        i := ProxInstr;        { Mnemonico() altera ProxInstr }
      end;
    end;
end;

procedure TProgramaForm.FormActivate(Sender: TObject);
begin
  ProgramaAtivo := True;
  EditDado.SetFocus;
end;

procedure TProgramaForm.FormResize(Sender: TObject);
begin
  GridTopLeftChanged(Grid);
end;

end.

