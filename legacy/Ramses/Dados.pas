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
    procedure GridDrawCell(Sender: TObject; Col, Row: Integer; Rect: TRect; State: TGridDrawState);
    procedure GridClick(Sender: TObject);
    procedure FormShow(Sender: TObject);
    procedure FormClose(Sender: TObject; var Action: TCloseAction);
    procedure EditDadoKeyDown(Sender: TObject; var Key: Word; Shift: TShiftState);
    procedure EditDadoKeyPress(Sender: TObject; var Key: Char);
    procedure FormActivate(Sender: TObject);
  private
    procedure WMGetMinMaxInfo(var MSG: Tmessage); message WM_GETMINMAXINFO;
    procedure WMWindowPosChanging(var MSG: TMessage); message WM_WINDOWPOSCHANGING;
  public
    Largura: Integer;
  end;

var
  DadosForm: TDadosForm;

implementation

uses Ramses, Programa, Main;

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
    if Abs(cy - Height) < 18 then
      cy := Height;
    cy := 394 + ((cy - 394) div 19) * 19;
  end;
end;

// --- Eventos do Delphi -------------------------------------------------

procedure TDadosForm.FormCreate(Sender: TObject);
begin
  Top := 0;
  Left := MainForm.Left + MainForm.Width + 2;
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

procedure TDadosForm.GridDrawCell(Sender: TObject; Col, Row: Integer; Rect: TRect; State: TGridDrawState);
begin
  if Row = 0 then
    Grid.Canvas.Font.Name := 'Arial'
  else
    Grid.Canvas.Font.Name := 'Courier New';

  if (Row > 0) then
  begin
    if (Col = 0) or (Col = 1) then  { Colunas 1 e 2 alinhadas a direita }
    begin
      SetTextAlign(Grid.Canvas.Handle, TA_RIGHT);
      if (Col = 0) then
        Grid.Canvas.TextRect(Rect, Rect.Right - 2, Rect.Top + 2, Formata(Row - 1))
      else
        Grid.Canvas.TextRect(Rect, Rect.Right - 2, Rect.Top + 2, Formata(Memoria[Row - 1]));
      SetTextAlign(Grid.Canvas.Handle, TA_LEFT);
    end;
  end
  else
    Grid.Canvas.TextRect(Rect, Rect.Left + 2, Rect.Top + 2, Grid.Cells[Col, 0]);
end;

procedure TDadosForm.GridClick(Sender: TObject);
begin
  EditDado.SetFocus;
  LblDado.Caption := '[' + Formata(Grid.Selection.Top - 1) + ']:';
  EditDado.Text := Formata(Memoria[Grid.Selection.Top - 1]);
  EditDado.SelStart := 0;
  EditDado.SelLength := Length(EditDado.Text);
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

procedure TDadosForm.EditDadoKeyDown(Sender: TObject; var Key: Word; Shift: TShiftState);
var
  i: integer;
begin
  if Key = 13 then                               { Enter }
  begin
    if Trim(EditDado.Text) = '' then
      EditDado.Text := Formata(Memoria[Grid.Row - 1]);
    i := Valor(EditDado.Text);
    if (0 <= i) and (i <= 255) then
    begin
      EditDado.Text := UpperCase(EditDado.Text);
      if Memoria[Grid.Row - 1] <> i then    { Se foi modificado... }
      begin
        Memoria[Grid.Row - 1] := i;         { Atualiza }
        Modific := True;
        Atualiza;
      end;
      Key := 40;                            { Vai para a proxima posicao }
    end
    else                                    { Valor inválido }
    begin
      Informa('ERRO: Dado inválido (' + UpperCase(EditDado.Text) + ')');
      Key := 27;                  { Cancela }
    end;
  end;

  if Key = 27 then                               { ESC }
  begin
    EditDado.Text := Formata(Memoria[Grid.Row - 1]);
    EditDado.SelStart := 0;
    EditDado.SelLength := Length(EditDado.Text);
  end;

  i := 0;
  case Key of
    33: i := Grid.Row - Grid.VisibleRowCount;         {PgUp}
    34: i := Grid.Row + Grid.VisibleRowCount;         {PgDn}
    38: i := Grid.Row - 1;                            {Up}
    40: i := Grid.Row + 1;                            {Down}

    35: if (ssCtrl in Shift) then      {Ctrl-End}
          i := 256;
    36: if (ssCtrl in Shift) then      {Ctrl-Home}
          i := 1;
  end;

  if (Key in [33, 34, 38, 40]) or ((ssCtrl in Shift) and (Key in [35, 36])) then
  begin
    Key := 0;                     { Remove a tecla do buffer }
    if (i < 1) then
      i := 1;
    if (i > 256) then
      i := 256;
    Grid.Row := i;
  end;
end;

procedure TDadosForm.EditDadoKeyPress(Sender: TObject; var Key: Char);
begin
  if (Key = #13) or (Key = #27) then        { Evita o bip }
    Key := #0;
end;



procedure TDadosForm.FormActivate(Sender: TObject);
begin
  ProgramaAtivo := False;
end;

end.
