unit Dados;

interface

uses
  Windows, Messages, SysUtils, Classes, Graphics, Controls, Forms, Dialogs,
  Grids, StdCtrls, ExtCtrls;

type
  TDadosForm = class(TForm)
    PnlBottom: TPanel;
    LblDado: TLabel;
    EditDado: TEdit;
    PnlGrid: TPanel;
    Grid: TStringGrid;
    procedure FormCreate(Sender: TObject);
    procedure FormActivate(Sender: TObject);
    procedure FormShow(Sender: TObject);
    procedure FormClose(Sender: TObject; var Action: TCloseAction);
    procedure FormKeyDown(Sender: TObject; var Key: Word; Shift: TShiftState);

    procedure GridClick(Sender: TObject);
    procedure GridDrawCell(Sender: TObject; Col, Row: Integer; Rect: TRect; State: TGridDrawState);
    procedure EditDadoEnter(Sender: TObject);
    procedure EditDadoKeyPress(Sender: TObject; var Key: Char);
  private
    procedure WMGetMinMaxInfo(var MSG: Tmessage); message WM_GETMINMAXINFO;
    procedure WMWindowPosChanging(var MSG: TMessage); message WM_WINDOWPOSCHANGING;
  public
    Largura: Integer;
    procedure Atualiza;
  end;

var
  DadosForm: TDadosForm;

implementation

uses Programa, Main;

{$R *.DFM}

// --- Handler: WM_GETMINMAXINFO -----------------------------------------

procedure TDadosForm.WMGetMinMaxInfo(var MSG: TMessage);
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

procedure TDadosForm.WMWindowPosChanging(var MSG: TMessage);
begin
  with PWindowPos(MSG.LParam)^ do
  begin
    if Abs(cy - Height) < 17 then
      cy := Height;
    cy := 394 + ((cy - 394) div 18) * 18;
  end;
end;

// --- Atualiza todos os dados da janela ---------------------------------

procedure TDadosForm.Atualiza;
begin
  LblDado.Caption := '[' + CPU.IntToHexDec(Grid.Selection.Top - 1) + ']:';
  EditDado.Text := CPU.IntToHexDec(CPU.Memoria[Grid.Selection.Top - 1]);
  Grid.Invalidate;
end;

// --- Eventos do Delphi -------------------------------------------------

procedure TDadosForm.FormCreate(Sender: TObject);
begin
  with Grid do
  begin
    Cells[0,0] := 'End.';
    Cells[1,0] := 'Dado';
    ColWidths[0] := 26;
    ColWidths[1] := 32;
  end;
  Largura := PnlGrid.BorderWidth * 2 + 72 + GetSystemMetrics(SM_CXVSCROLL);
  EditDado.Left := Largura - EditDado.Width - 15;
  LblDado.Left := EditDado.Left - LblDado.Width - 4;
  SetBounds(0, MainForm.Top, Largura, 394);
end;

procedure TDadosForm.FormActivate(Sender: TObject);
begin
  ProgramaForm.Ativo := False;
  GridClick(Sender);
end;

procedure TDadosForm.FormShow(Sender: TObject);
var
  Retan: TGridRect;
begin
  // Posiciona na posicao 128 (80h)
  with Grid do
  begin
    TopRow := 129;
    Retan.Top := 129;
    Retan.Left := 0;
    Retan.Bottom := 129;
    Retan.Right := 1;
    Selection := Retan;
  end;
  SetBounds(MainForm.Left + MainForm.Width + 2, MainForm.Top, Largura, 394)
end;

procedure TDadosForm.FormClose(Sender: TObject; var Action: TCloseAction);
begin
  MainForm.MnuVisualizarDados.Checked := False;
end;

procedure TDadosForm.FormKeyDown(Sender: TObject; var Key: Word; Shift: TShiftState);
var
  i: integer;
begin
  if Key = 13 then                               // Enter
  begin
    if Trim(EditDado.Text) = '' then
      EditDado.Text := '0';
    i := CPU.HexDecToInt(EditDado.Text);
    if (0 <= i) and (i <= 255) then
    begin
      EditDado.Text := UpperCase(EditDado.Text);
      CPU.Memoria[Grid.Row - 1] := i;
      Key := 40;                                 // Vai para a proxima posicao
    end
    else
    begin
      MainForm.Informa('ERRO: Dado inválido (' + UpperCase(EditDado.Text) + ').');
      Key := 27;                                 // Cancela
    end;
  end;

  if Key = 27 then                               // ESC
  begin
    EditDado.Text := CPU.IntToHexDec(CPU.Memoria[Grid.Row - 1]);
    EditDado.SelStart := 0;
    EditDado.SelLength := Length(EditDado.Text);
  end;

  if (ssCtrl in Shift) then
    case Key of
      09: begin                                  // Ctrl-Tab
            ProgramaForm.Show;
            Exit;
          end;
      35: i := 256;                              // Ctrl-End
      36: i := 1;                                // Ctrl-Home
    else
      Exit;                                      // Outra tecla, sai
    end
  else
    case Key of
      12: i := 129;                              // KeyPad 5
      33: i := Grid.Row - Grid.VisibleRowCount;  // PgUp
      34: i := Grid.Row + Grid.VisibleRowCount;  // PgDn
      38: i := Grid.Row - 1;                     // Up
      40: i := Grid.Row + 1;                     // Down
    else
      Exit;                                      // Outra tecla, sai
    end;

  Key := 0;                       // Remove a tecla do buffer
  if (i < 1) then
    i := 1;
  if (i > 256) then
    i := 256;
  Grid.Row := i;
end;

procedure TDadosForm.GridClick(Sender: TObject);
begin
  LblDado.Caption := '[' + CPU.IntToHexDec(Grid.Selection.Top - 1) + ']:';
  EditDado.Text := CPU.IntToHexDec(CPU.Memoria[Grid.Selection.Top - 1]);

  EditDado.SetFocus;
  EditDado.SelStart := 0;
  EditDado.SelLength := Length(EditDado.Text);
end;

procedure TDadosForm.GridDrawCell(Sender: TObject; Col, Row: Integer; Rect: TRect; State: TGridDrawState);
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

    Grid.Canvas.FillRect(Rect);
    Grid.Canvas.Font.Size := 8;
    Grid.Canvas.Font.Name := 'Courier New';

    if (Col = 0) or (Col = 1) then     // Colunas 0 e 1 alinhadas a direita
    begin
      SetTextAlign(Grid.Canvas.Handle, TA_RIGHT);
      if (Col = 0) then
        Grid.Canvas.TextRect(Rect, Rect.Right - 2, Rect.Top + 2, CPU.IntToHexDec(Row - 1))
      else
        Grid.Canvas.TextRect(Rect, Rect.Right - 2, Rect.Top + 2, CPU.IntToHexDec(CPU.Memoria[Row - 1]));
      SetTextAlign(Grid.Canvas.Handle, TA_LEFT);
    end;
  end;
end;

procedure TDadosForm.EditDadoEnter(Sender: TObject);
begin
  EditDado.SelStart := 0;
  EditDado.SelLength := Length(EditDado.Text);
end;

procedure TDadosForm.EditDadoKeyPress(Sender: TObject; var Key: Char);
begin
  if (Key = #13) or (Key = #27) then
    Key := #0;
end;

end.
