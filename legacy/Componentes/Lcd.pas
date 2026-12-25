unit Lcd;

interface

uses
  Windows, Messages, SysUtils, Classes, Graphics, Controls, Forms, Dialogs;

type           
  TLcd = class(TGraphicControl)
  private
    FAlignment: TAlignment;
    FLcdBackColor: TColor;
    FLcdColor: TColor;
    FOffsetX: Integer;
    FOffsetY: Integer;
    FPlaces: Byte;
    FSpacing: Integer;
    FValue: String;
    procedure SetAlignment(Value: TAlignment);
    procedure SetLcdBackColor(Value: TColor);
    procedure SetLcdColor(Value: TColor);
    procedure SetOffsetX(Value: Integer);
    procedure SetOffsetY(Value: Integer);
    procedure SetPlaces(Value: Byte);
    procedure SetSpacing(Value: Integer);
    procedure SetValue(Value: String);

    function  GetTransparent: Boolean;
    procedure SetTransparent(Value: Boolean);

    procedure DrawChar(C: Char; X: Integer; Inverte: Boolean);
    procedure DrawLCD(Posic: Integer; X: Integer; Y: Integer);
  protected
    procedure Paint; override;
  public
    constructor Create(AOwner: TComponent); override;
  published
    property Align;
    property Alignment: TAlignment read FAlignment write SetAlignment default taLeftJustify;
    property Color;
    property DragCursor;
    property DragMode;
    property Enabled;
    property LcdBackColor: TColor read FLcdBackColor write SetLcdBackColor default clGreen;
    property LcdColor: TColor read FLcdColor write SetLcdColor default clLime;
    property OffsetX: Integer read FOffsetX write SetOffsetX default 2;
    property OffsetY: Integer read FOffsetY write SetOffsetY default 2;
    property ParentShowHint;
    property Places: Byte read FPlaces write SetPlaces default 1;
    property PopupMenu;
    property ShowHint;
    property Spacing: Integer read FSpacing write SetSpacing default 2;
    property Transparent: Boolean read GetTransparent write SetTransparent default False;
    property Value: String read FValue write SetValue;
    property Visible;

    property OnClick;
    property OnDblClick;
    property OnDragDrop;
    property OnDragOver;
    property OnEndDrag;
    property OnMouseDown;
    property OnMouseMove;
    property OnMouseUp;
    property OnStartDrag;
  end;

procedure Register;

implementation

procedure Register;
begin
  RegisterComponents('By FADC', [TLcd]);
end;

constructor TLcd.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);
  ControlStyle := ControlStyle + [csOpaque];

  Color := clBlack;
  FLcdBackColor := clGreen;
  FLcdColor := clLime;
  FOffsetX := 2;
  FOffsetY := 2;
  FPlaces := 1;
  FSpacing := 2;
  FValue := '0';

  Height := 21;
  Width := 16;
end;

procedure TLcd.Paint;
var
  Tamanho: Integer;
  Diferenca, i: Integer;
  sValue: string;
begin
  sValue := '                ' + FValue;
  Delete(sValue, 1, Length(sValue) - FPlaces);

  if not Transparent then
  begin
    Canvas.Brush.Color := Color;
    Canvas.Brush.Style := bsSolid;
    Canvas.FillRect(ClientRect);
  end;
  Canvas.Brush.Style := bsClear;

  Tamanho := Length(sValue) * (12 + FSpacing) + FOffsetX * 2;

  Diferenca := 0;
  case FAlignment of
    taRightJustify: Diferenca := Width - Tamanho;
    taCenter      : Diferenca := (Width - Tamanho) div 2;
  end;

  Canvas.Pen.Color := FLcdColor;
  for i := 1 to length(sValue) do
    DrawChar(sValue[i], Diferenca + (i - 1) * (12 + FSpacing), False);

  Canvas.Pen.Color := FLcdBackColor;
  for i := 1 to length(sValue) do
    DrawChar(sValue[i], Diferenca + (i - 1) * (12 + FSpacing), True);
end;

// --- Desenha um digito na posição especificada -------------------------------

procedure TLcd.DrawChar(C: Char; X: Integer; Inverte: Boolean);
var
  Codigo: Integer;
begin
  case UpCase(C) of
    '0': Codigo := 119;
    '1': Codigo := 36;
    '2': Codigo := 93;
    '3': Codigo := 109;
    '4': Codigo := 46;
    '5': Codigo := 107;
    '6': Codigo := 123;
    '7': Codigo := 37;
    '8': Codigo := 127;
    '9': Codigo := 111;
    'A': Codigo := 63;
    'B': Codigo := 122;
    'C': Codigo := 83;
    'D': Codigo := 124;
    'E': Codigo := 91;
    'F': Codigo := 27;
    ' ': Codigo := 0;                  // Todos leds apagados
  else
    Exit;                              // Espaco em branco
  end;

  if Inverte then
    DrawLCD(not Codigo, X + OffsetX, OffSetY)
  else
    DrawLCD(Codigo, X + OffsetX, OffSetY);
end;

// --- Desenha os Leds ---------------------------------------------------------

procedure TLcd.DrawLCD(Posic: Integer; X: Integer; Y:Integer);
begin
  With Canvas do
  begin
    if (Posic and 1) = 1 then               // Superior           (bit 0)
    begin
      MoveTo(X + 1, Y);     LineTo(X + 11, Y);
      MoveTo(X + 2, Y + 1); LineTo(X + 10, Y + 1);
      MoveTo(X + 3, Y + 2); LineTo(X + 9,  Y + 2);
    end;
    if (Posic and 2) = 2 then               // Superior esquerdo  (bit 1)
    begin
      MoveTo(X,     Y + 1); LineTo(X,     Y + 8);
      MoveTo(X + 1, Y + 2); LineTo(X + 1, Y + 8);
      MoveTo(X + 2, Y + 3); LineTo(X + 2, Y + 7);
    end;
    if (Posic and 4) = 4 then               // Superior direito   (bit 2)
    begin
      MoveTo(X + 9,  Y + 3); LineTo(X + 9,  Y + 7);
      MoveTo(X + 10, Y + 2); LineTo(X + 10, Y + 8);
      MoveTo(X + 11, Y + 1); LineTo(X + 11, Y + 8);
    end;
    if (Posic and 8) = 8 then               // Central            (bit 3)
    begin
      MoveTo(X + 3, Y + 7); LineTo(X + 9,  Y + 7);
      MoveTo(X + 2, Y + 8); LineTo(X + 10, Y + 8);
      MoveTo(X + 3, Y + 9); LineTo(X + 9,  Y + 9);
    end;
    if (Posic and 16) = 16 then             // Inferior esquerdo  (bit 4)
    begin
      MoveTo(X,     Y + 9);  LineTo(X,     Y + 16);
      MoveTo(X + 1, Y + 9);  LineTo(X + 1, Y + 15);
      MoveTo(X + 2, Y + 10); LineTo(X + 2, Y + 14);
    end;
    if (Posic and 32) = 32 then             // Inferior direito   (bit 5)
    begin
      MoveTo(X + 9,  Y + 10); LineTo(X + 9,  Y + 14);
      MoveTo(X + 10, Y + 9);  LineTo(X + 10, Y + 15);
      MoveTo(X + 11, Y + 9);  LineTo(X + 11, Y + 16);
    end;
    if (Posic and 64) = 64 then             // Inferior           (bit 6)
    begin
      MoveTo(X + 3, Y + 14); LineTo(X + 9,  Y + 14);
      MoveTo(X + 2, Y + 15); LineTo(X + 10, Y + 15);
      MoveTo(X + 1, Y + 16); LineTo(X + 11, Y + 16);
    end;
  end;
end;

procedure TLcd.SetAlignment(Value: TAlignment);
begin
  if FAlignment <> Value then
  begin
    FAlignment := Value;
    Invalidate;
  end;
end;

procedure TLcd.SetLcdBackColor(Value: TColor);
begin
  if FLcdBackColor <> Value then
  begin
    FLcdBackColor := Value;
    Invalidate
  end;
end;

procedure TLcd.SetLcdColor(Value: TColor);
begin
  if FLcdColor <> Value then
  begin
    FLcdColor := Value;
    Invalidate
  end;
end;

procedure TLcd.SetOffsetX(Value: Integer);
begin
  if FOffsetX <> Value then
  begin
    FOffsetX := Value;
    Invalidate;
  end;
end;

procedure TLcd.SetOffsetY(Value: Integer);
begin
  if FOffsetY <> Value then
  begin
    FOffsetY := Value;
    Invalidate;
  end;
end;

procedure TLcd.SetPlaces(Value: Byte);
begin
  if FPlaces <> Value then
  begin
    FPlaces := Value;
    Invalidate;
  end;
end;

procedure TLcd.SetSpacing(Value: Integer);
begin
  if FSpacing <> Value then
  begin
    FSpacing := Value;
    Invalidate;
  end;
end;

procedure TLcd.SetValue(Value: String);
begin
  if FValue <> Value then
  begin
    FValue := Value;
    Invalidate;
  end;
end;

function TLcd.GetTransparent: Boolean;
begin
  Result := not (csOpaque in ControlStyle);
end;

procedure TLcd.SetTransparent(Value: Boolean);
begin
  if Transparent <> Value then
  begin
    if Value then
      ControlStyle := ControlStyle - [csOpaque] else
      ControlStyle := ControlStyle + [csOpaque];
    Invalidate;
  end;
end;

end.
