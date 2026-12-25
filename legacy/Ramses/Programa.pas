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
    procedure FormResize(Sender: TObject);
    procedure FormActivate(Sender: TObject);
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

uses Ramses, Main;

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
    Cells[1,0] := 'End.';
    Cells[2,0] := 'Dado';
    Cells[3,0] := 'Mnemônico';
    ColWidths[0] := 10;
    ColWidths[1] := 26;
    ColWidths[2] := 28;
    ColWidths[3] := 92;
  end;
  ChamandoMnemonico := False;
  Largura := PnlGrid.BorderWidth * 2 + 172 + GetSystemMetrics(SM_CXVSCROLL);
  EditDado.Left := Largura - EditDado.Width - 15;
  LblDado.Left := EditDado.Left - LblDado.Width - 4;
  SetBounds(0, MainForm.Top, Largura, 394);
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

  if Grid.Row = PC + 1 then
    MainForm.GrpPC.Font.Color := clLime
  else
    MainForm.GrpPC.Font.Color := clGreen;

  if Grid.Row = BP + 1 then
    LblBP.Font.Color := clRed
  else
    LblBP.Font.Color := clMaroon;
end;

procedure TProgramaForm.GridDblClick(Sender: TObject);
begin
  // Seta o conteudo do PC para esta posicao da memoria
  PC := Grid.Row - 1;
  Acessos := 0;
  Instrucoes := 0;
  AtualizaPC;
  MainForm.LcdAcessos.Value := IntToStr(Acessos);
  MainForm.LcdInstrucoes.Value := IntToStr(Instrucoes);
end;

procedure TProgramaForm.GridDrawCell(Sender: TObject; Col, Row: Longint; Rect: TRect; State: TGridDrawState);
begin
  if (Col = 0) and (Row = PC + 1) then
  begin
    Grid.Canvas.Font.Name := 'Wingdings';
    Grid.Canvas.Font.Size := 7;
    if Grid.Selection.Top = PC + 1 then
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

  if (Col = 0) and (Row = PC + 1) and (Row = BP + 1) then
  begin
    Grid.Canvas.Font.Name := 'Wingdings';
    Grid.Canvas.Font.Size := 7;
    if Grid.Selection.Top = PC + 1 then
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

procedure TProgramaForm.EditDadoKeyDown(Sender: TObject; var Key: Word; Shift: TShiftState);
var
  Instrucao, Operando: integer;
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

  i := 0;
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
    else                                    { Valor nao aceito, tenta montar }
    begin
      if Montar(EditDado.Text, Instrucao, Operando) then
      begin
        if (Memoria[Grid.Row - 1] <> Instrucao) or   { Se foi modificado... }
           (Memoria[Grid.Row] <> Operando) then
        begin
          Memoria[Grid.Row - 1] := Instrucao;
          if Operando <> -1 then
            Memoria[Grid.Row]     := Operando;
          Modific := True;
          Atualiza;
        end;
        if Operando = -1 then
          Key := 40                         { Sem Op -> Avanca uma posicao }
        else
          Key := 255;                       { Tem Op -> Avanca duas posicoes }
      end
      else
      begin
        Informa('ERRO: Instrução inválida (' + UpperCase(EditDado.Text) + ')');
        Key := 27;                  { Cancela }
      end;
    end;
  end;

  if Key = 27 then                               { ESC }
  begin
    EditDado.Text := Formata(Memoria[Grid.Row - 1]);
    EditDado.SelStart := 0;
    EditDado.SelLength := Length(EditDado.Text);
  end;

  case Key of
    12: i := PC + 1;                                  {KeyPad 5}
    33: i := Grid.Row - Grid.VisibleRowCount;         {PgUp}
    34: i := Grid.Row + Grid.VisibleRowCount;         {PgDn}
    38: i := Grid.Row - 1;                            {Up}
    40: i := Grid.Row + 1;                            {Down}

    35: if (ssCtrl in Shift) then      {Ctrl-End}
          i := 256;
    36: if (ssCtrl in Shift) then      {Ctrl-Home}
          i := 1;

   255: i := Grid.Row + 2;      {Especial ! Usado para montagem}
  end;

  if (Key in [12, 33, 34, 38, 40, 255]) or ((ssCtrl in Shift) and (Key in [35, 36])) then
  begin
    Key := 0;                     { Remove a tecla do buffer }
    if (i < 1) then
      i := 1;
    if (i > 256) then
      i := 256;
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
  EditBP.SelLength := 3;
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
    if (0 <= i) and (i <= 255) then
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
      Informa('ERRO: Valor inválido (' + UpperCase(EditBP.Text) + ')');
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
  i: integer;
begin
  if MainForm.MnuVisualizarMnemRelat.Checked then
    with ProgramaForm.Grid do
    begin
      i := TopRow - 1;
      while i < TopRow + (ClientHeight div DefaultRowHeight) - 3 do
      begin
        Cells[3, i + 1] := Mnemonico(i);
        // Se o comando tem operando, nao analisa a proxima posição
        if not ((Memoria[i] and 240) in [$00, $60, $D0, $E0, $F0]) then
        begin
          inc(i);
          Cells[3, i + 1] := '';
        end;
        inc(i);
      end;
    end;
end;

procedure TProgramaForm.FormResize(Sender: TObject);
begin
  GridTopLeftChanged(Grid);
end;

procedure TProgramaForm.FormActivate(Sender: TObject);
begin
  ProgramaAtivo := True;
  EditDado.SetFocus;
end;

end.

