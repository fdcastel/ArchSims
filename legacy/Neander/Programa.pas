unit Programa;

interface

uses
  Windows, Messages, SysUtils, Classes, Graphics, Controls, Forms, Dialogs,
  Grids, StdCtrls, ExtCtrls, Math, Menus;

type
  TProgramaForm = class(TForm)
    PnlBottom: TPanel;
    LblBP: TLabel;
    LblDado: TLabel;
    EditBP: TEdit;
    EditDado: TEdit;
    PnlGrid: TPanel;
    Grid: TStringGrid;
    PopupMenu: TPopupMenu;
    PopupRecortar: TMenuItem;
    PopupCopiar: TMenuItem;
    PopupColar: TMenuItem;
    PopupApagar: TMenuItem;
    N1: TMenuItem;
    PopupIrPara: TMenuItem;
    procedure FormCreate(Sender: TObject);
    procedure FormActivate(Sender: TObject);
    procedure FormClose(Sender: TObject; var Action: TCloseAction);
    procedure FormKeyDown(Sender: TObject; var Key: Word; Shift: TShiftState);
    procedure GridDblClick(Sender: TObject);
    procedure GridMouseDown(Sender: TObject; Button: TMouseButton; Shift: TShiftState; X, Y: Integer);
    procedure GridMouseMove(Sender: TObject; Shift: TShiftState; X, Y: Integer);
    procedure GridDrawCell(Sender: TObject; Col, Row: Integer; Rect: TRect; State: TGridDrawState);
    procedure GridTopLeftChanged(Sender: TObject);

    procedure EditDadoEnter(Sender: TObject);
    procedure EditDadoKeyPress(Sender: TObject; var Key: Char);

    procedure EditBPEnter(Sender: TObject);
    procedure EditBPKeyPress(Sender: TObject; var Key: Char);
    procedure EditBPExit(Sender: TObject);
  private
    procedure WMGetMinMaxInfo(var MSG: TMessage); message WM_GETMINMAXINFO;
    procedure WMWindowPosChanging(var MSG: TMessage); message WM_WINDOWPOSCHANGING;
  public
    Largura: Integer;
    Ativo: Boolean;
    StartSel: integer;                  // Posicao inicial da selecao
    EndSel: integer;                    // Posicao final da selecao
    InEditBP: Boolean;                  // EditBP está ativo ?
    procedure Atualiza;
    procedure Seleciona(i: integer);
    procedure GerarMnemonicos(Inicio, Fim: Integer);
  end;

var
  ProgramaForm: TProgramaForm;

implementation

uses Main, Dados, Neander;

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
    if Abs(cy - Height) < 17 then
      cy := Height;
    cy := 394 + ((cy - 394) div 18) * 18;
  end;
end;

// --- Atualiza os mnemonicos e os dados da janela -----------------------

procedure TProgramaForm.Atualiza;
begin
  // Atualiza mnemonicos
  if not MainForm.MnuVisualizarMnemRelat.Checked then
    GerarMnemonicos(0, 255)
  else
    GridTopLeftChanged(Grid);

  EditBP.Text := CPU.IntToHexDec(CPU.BP);
  Seleciona(Grid.Selection.Top);
end;

// --- Seleciona uma linha de memória no grid ----------------------------

procedure TProgramaForm.Seleciona(i: integer);
var
  GridSel: TGridRect;
begin
  StartSel := i;
  EndSel := i;
  Grid.Row := i;

  GridSel.Left := 0;
  GridSel.Right := 3;
  GridSel.Top := i;
  GridSel.Bottom := i;
  Grid.Selection := GridSel;

  Grid.Invalidate;
  if ProgramaForm.Visible then
    GridMouseDown(Grid, mbLeft, [], -1, -1);
end;

// --- Atualiza os mnemonicos na regiao especificada ---------------------

procedure TProgramaForm.GerarMnemonicos(Inicio, Fim: Integer);
var
  i: integer;
begin
  i := Inicio;
  while i <= Fim do
  begin
    Grid.Cells[3, i + 1] := ' ' + CPU.Mnemonico(i);
    // Se o comando tem operando, nao analisa a proxima posição
    if (CPU.Memoria[i] and $F0) in TemOperando then
    begin
      inc(i);
      Grid.Cells[3, i + 1] := '';
    end;
    inc(i);
  end;
end;

// --- Eventos do Delphi -------------------------------------------------

procedure TProgramaForm.FormCreate(Sender: TObject);
begin
  with Grid do
  begin
    Cells[0,0] := 'P';
    Cells[1,0] := 'End.';
    Cells[2,0] := 'Dado';
    Cells[3,0] := 'Mnemônico';
    ColWidths[0] := 10;
    ColWidths[1] := 26;
    ColWidths[2] := 32;
    ColWidths[3] := 70;
  end;

  Largura := PnlGrid.BorderWidth * 2 + 154 + GetSystemMetrics(SM_CXVSCROLL);
  EditDado.Left := Largura - EditDado.Width - 15;
  LblDado.Left := EditDado.Left - LblDado.Width - 4;
  SetBounds(0, MainForm.Top, Largura, 394);

  StartSel := 1;
  EndSel := 1;
  InEditBP := False;

  // Por que isso nao entra no Object inspector ????
  PopupRecortar.OnClick := MainForm.MnuEditRecortarClick;
  PopupCopiar.OnClick := MainForm.MnuEditCopiarClick;
  PopupColar.OnClick := MainForm.MnuEditColarClick;
  PopupApagar.OnClick := MainForm.MnuEditApagarClick;
  PopupIrPara.OnClick := MainForm.MnuEditIrParaClick;
end;

procedure TProgramaForm.FormActivate(Sender: TObject);
begin
  Ativo := True;
  if EditDado.Enabled then
  begin
    EditDado.SetFocus;
    Seleciona(EndSel);
  end
  else
    Grid.SetFocus;
end;

procedure TProgramaForm.FormClose(Sender: TObject; var Action: TCloseAction);
begin
  MainForm.MnuVisualizarPrograma.Checked := False;
end;

procedure TProgramaForm.FormKeyDown(Sender: TObject; var Key: Word; Shift: TShiftState);
var
  GridSel: TGridRect;
begin
  if EditBP.Focused then
    Exit;

  if (ssCtrl in Shift) then
    case Key of
      09: begin                                       // Ctrl-Tab
            DadosForm.Show;
            Exit;
          end;
      35: EndSel := 256;                              // Ctrl-End
      36: EndSel := 1;                                // Ctrl-Home
    else
      Exit;                                           // Outra tecla, sai
    end
  else
    case Key of
      12: EndSel := CPU.PC + 1;                       // KeyPad 5
      33: EndSel := EndSel - Grid.VisibleRowCount;    // PgUp
      34: EndSel := EndSel + Grid.VisibleRowCount;    // PgDn
      38: EndSel := EndSel - 1;                       // Up
      40: EndSel := EndSel + 1;                       // Down
    else
      Exit;                                           // Outra tecla, sai
    end;

  if (EndSel < 1) then
    EndSel := 1;
  if (EndSel > 256) then
    EndSel := 256;

  Grid.Row := EndSel;             // Garante que EndSel estara visivel

  GridSel := Grid.Selection;
  GridSel.Left := 0;
  GridSel.Right := 3;
  if (ssShift in Shift) then
  begin                                // Shift pressionado
    if StartSel < EndSel then
    begin
      GridSel.Top := StartSel;
      GridSel.Bottom := EndSel;
    end
    else
    begin
      GridSel.Top := EndSel;
      GridSel.Bottom := StartSel;
    end;
  end
  else
  begin                                // Shift nao pressionado
    GridSel.Top := GridSel.Bottom;
    StartSel := EndSel;
  end;
  Grid.Selection := GridSel;

  GridMouseMove(Grid, [ssLeft], -1, -1);
  Key := 0;                          // Remove a tecla do buffer
end;

procedure TProgramaForm.GridDblClick(Sender: TObject);
begin
  // Seta o conteudo do PC para esta posicao da memoria
  if not CPU.Running then
  begin
    CPU.ZerarContadores;
    CPU.PC := EndSel - 1;
    Seleciona(CPU.PC + 1);
  end;
end;

procedure TProgramaForm.GridMouseDown(Sender: TObject; Button: TMouseButton; Shift: TShiftState; X, Y: Integer);
var
  Col, Lin: integer;
begin
  if Button = mbRight then
  begin
    Grid.MouseToCell(X, Y, Col, Lin);
    if not ((Grid.Selection.Top <= Lin) and (Lin <= Grid.Selection.Bottom)) then
      Seleciona(Lin);
  end;
  if Button = mbLeft then
  begin
    LblDado.Enabled := True;
    EditDado.Enabled := True;

    StartSel := Grid.Row;
    EndSel := Grid.Row;

    EditDado.Text := CPU.IntToHexDec(CPU.Memoria[EndSel - 1]);
    LblDado.Caption := '[' + CPU.IntToHexDec(EndSel - 1) + ']:';
    EditDado.SetFocus;
    EditDado.SelStart := 0;
    EditDado.SelLength := Length(EditDado.Text);
  end;
  GridMouseMove(Sender, Shift, X, Y);
end;

procedure TProgramaForm.GridMouseMove(Sender: TObject; Shift: TShiftState; X, Y: Integer);
var
  tmp: integer;
begin
  if ssLeft in Shift then
  begin
    if (X <> -1) and (Y <> -1) then
      Grid.MouseToCell(X, Y, tmp, EndSel);

    LblDado.Enabled := (Grid.Selection.Top = Grid.Selection.Bottom);
    EditDado.Enabled := (Grid.Selection.Top = Grid.Selection.Bottom);

    with Grid do
    begin
      if (Selection.Top <= (CPU.PC + 1)) and ((CPU.PC + 1) <= Selection.Bottom) then
        MainForm.LblPC.Font.Color := clLime
      else
        MainForm.LblPC.Font.Color := clGreen;

      if (Selection.Top <= (CPU.BP + 1)) and ((CPU.BP + 1) <= Selection.Bottom) then
        ProgramaForm.LblBP.Font.Color := clRed
      else
        ProgramaForm.LblBP.Font.Color := clMaroon;
    end;

    if EditDado.Enabled then           // So uma linha selecionada
    begin
      LblDado.Caption := '[' + CPU.IntToHexDec(EndSel - 1) + ']:';
      EditDado.Text := CPU.IntToHexDec(CPU.Memoria[EndSel - 1]);
      EditDado.SetFocus;
      EditDado.SelStart := 0;
      EditDado.SelLength := Length(EditDado.Text);
    end
    else                               // Mais de uma linha selecionada
    begin
      LblDado.Caption := '[' + CPU.IntToHexDec(Grid.Selection.Top - 1) + '..' +
                               CPU.IntToHexDec(Grid.Selection.Bottom - 1) + ']:';
      EditDado.Text := '';
    end;
  end;
end;

procedure TProgramaForm.GridDrawCell(Sender: TObject; Col, Row: Longint; Rect: TRect; State: TGridDrawState);
begin
  if gdFixed in State then
  begin
    Grid.Canvas.Font.Name := 'Arial';
    Grid.Canvas.Font.Color := clBlack;
    Grid.Canvas.Brush.Color := clBtnFace;
    Grid.Canvas.FillRect(Rect);
    Grid.Canvas.TextRect(Rect, Rect.Left + 2, Rect.Top + 2, Grid.Cells[Col, 0]);
    DrawEdge(Grid.Canvas.Handle, Rect, BDR_RAISEDINNER, BF_LEFT or BF_TOP or BF_RIGHT or BF_BOTTOM);
  end
  else
  begin
    if gdSelected in State then
    begin
      Grid.Canvas.Font.Color := clWhite;
      Grid.Canvas.Brush.Color := clActiveCaption
    end
    else
    begin
      Grid.Canvas.Font.Color := clBlack;
      Grid.Canvas.Brush.Color := clWindow;
    end;

    if Col = 0 then
    begin
      Grid.Canvas.Font.Name := 'Wingdings';
      Grid.Canvas.Font.Size := 7;

      if gdSelected in State then
      begin
        if Row = CPU.PC + 1 then
          Grid.Canvas.Font.Color := clLime;
        if Row = CPU.BP + 1 then
          Grid.Canvas.Font.Color := clRed;
        if (Row = CPU.PC + 1) and (Row = CPU.BP + 1) then
          Grid.Canvas.Font.Color := clBlue;
      end
      else
      begin
        if Row = CPU.PC + 1 then
          Grid.Canvas.Font.Color := clGreen;
        if Row = CPU.BP + 1 then
          Grid.Canvas.Font.Color := clMaroon;
        if (Row = CPU.PC + 1) and (Row = CPU.BP + 1) then
          Grid.Canvas.Font.Color := clNavy;
      end;
    end;

    Grid.Canvas.FillRect(Rect);
    if (Grid.Canvas.Font.Color <> clBlack) and (Grid.Canvas.Font.Color <> clWhite) then
      Grid.Canvas.TextRect(Rect, Rect.Left, Rect.Top + 4, #232);

    Grid.Canvas.Font.Size := 8;
    Grid.Canvas.Font.Name := 'Courier New';

    if (Col = 1) or (Col = 2) then     // Colunas 1 e 2 alinhadas a direita
    begin
      SetTextAlign(Grid.Canvas.Handle, TA_RIGHT);
      if (Col = 1) then
        Grid.Canvas.TextRect(Rect, Rect.Right - 2, Rect.Top + 2, CPU.IntToHexDec(Row - 1))
      else
        Grid.Canvas.TextRect(Rect, Rect.Right - 2, Rect.Top + 2, CPU.IntToHexDec(CPU.Memoria[Row - 1]));
      SetTextAlign(Grid.Canvas.Handle, TA_LEFT);
    end;

    if (Col = 3) then
      Grid.Canvas.TextRect(Rect, Rect.Left + 2, Rect.Top + 2, Grid.Cells[3, Row]);
  end;
end;

procedure TProgramaForm.GridTopLeftChanged(Sender: TObject);
begin
  if MainForm.MnuVisualizarMnemRelat.Checked then
    GerarMnemonicos(Grid.TopRow - 1, Grid.TopRow - 1 + Grid.VisibleRowCount - 1);
end;

procedure TProgramaForm.EditDadoEnter(Sender: TObject);
begin
  EditDado.SelStart := 0;
  EditDado.SelLength := Length(EditDado.Text);
end;

procedure TProgramaForm.EditDadoKeyPress(Sender: TObject; var Key: Char);
var i: integer;
begin
//  if (Key = #13) or (Key = #27) then
//    Key := #0;
  if Key = #13 then                          // Enter
  begin
    if Trim(EditDado.Text) = '' then
      EditDado.Text := '0';
    i := CPU.HexDecToInt(EditDado.Text);
    if (0 <= i) and (i <= 255) then
    begin
      EditDado.Text := UpperCase(EditDado.Text);
      CPU.Memoria[EndSel - 1] := i;
      Key := #40;                            // Vai para a proxima posicao
    end
    else
    begin
      MainForm.Informa('ERRO: Código inválido (' + UpperCase(EditDado.Text) + ').');
      Key := #27;                           // Cancela
    end;
  end;

  if Key = #27 then                         // ESC
  begin
    EditDado.Text := CPU.IntToHexDec(CPU.Memoria[EndSel - 1]);
    EditDado.SelStart := 0;
    EditDado.SelLength := Length(EditDado.Text);
  end;

  case Key of
      #12: EndSel := CPU.PC + 1;                       // KeyPad 5
      #33: EndSel := EndSel - Grid.VisibleRowCount;    // PgUp
      #34: EndSel := EndSel + Grid.VisibleRowCount;    // PgDn
      #38: EndSel := EndSel - 1;                       // Up
      #40: EndSel := EndSel + 1;                       // Down
    else
      Exit;                                           // Outra tecla, sai
    end;

  if (EndSel < 1) then
    EndSel := 1;
  if (EndSel > 256) then
    EndSel := 256;

  Grid.Row := EndSel;             // Garante que EndSel estara visivel

  StartSel := EndSel;

  GridMouseMove(Grid, [ssLeft], -1, -1);

  Key := #0;                          // Remove a tecla do buffer
end;

procedure TProgramaForm.EditBPEnter(Sender: TObject);
begin
  InEditBP := True;
  EditBP.SelStart := 0;
  EditBP.SelLength := 3;
end;

procedure TProgramaForm.EditBPKeyPress(Sender: TObject; var Key: Char);
begin
  if Key = #13 then                              // ENTER
  begin
    EditDado.SetFocus;
    Key := #0;
  end
  else if Key = #27 then                         // ESC
  begin
    EditBP.Text := CPU.IntToHexDec(CPU.BP);
    EditBP.SelStart := 0;
    EditBP.SelLength := 3;
    Key := #0;                                   // Remove tecla do buffer
  end;
end;

procedure TProgramaForm.EditBPExit(Sender: TObject);
var
  i: integer;
begin
  if Trim(EditBP.Text) = '' then
  begin
    EditBP.Text := CPU.IntToHexDec(255);
    CPU.BP := 255;
    Atualiza;
    InEditBP := False;
  end
  else
  begin
    i := CPU.HexDecToInt(EditBP.Text);
    if (0 <= i) and (i <= 255) then
    begin
      CPU.BP := i;
      Atualiza;
      InEditBP := False;
    end
    else
    begin
      MainForm.Informa('ERRO: Valor inválido (' + UpperCase(EditBP.Text) + ').');
      EditBP.SetFocus;
    end;
  end;
end;

end.

