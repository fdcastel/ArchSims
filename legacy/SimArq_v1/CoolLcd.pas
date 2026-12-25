unit CoolLcd;

interface

uses
  Windows, Messages, SysUtils, Classes, Graphics, Controls, Forms, Dialogs;

type
  TCoolLcd = class(TGraphicControl)
  private
    FAlignment: TAlignment;
    FColorMid: TColor;
    FColorOff: TColor;
    FColorOn: TColor;
    FOffsetX: integer;
    FOffsetY: integer;
    FPlaces: byte;
    FSpacing: integer;
    FValue: string;
    procedure SetAlignment(Value: TAlignment);
    procedure SetColorMid(Value: TColor);
    procedure SetColorOff(Value: TColor);
    procedure SetColorOn(Value: TColor);
    procedure SetOffsetX(Value: Integer);
    procedure SetOffsetY(Value: Integer);
    procedure SetPlaces(Value: Byte);
    procedure SetSpacing(Value: Integer);
    procedure SetValue(Value: String);

    function  GetTransparent: Boolean;
    procedure SetTransparent(Value: Boolean);

    procedure DrawChar(C: Char; Espaco: Integer);
    procedure DrawLCD(Posic: Integer; X: Integer; Y: Integer);
    procedure DrawLCDHi(Posic: Integer; X: Integer; Y: Integer);
  protected
    procedure Paint; override;
  public
    constructor Create(AOwner: TComponent); override;
  published
    property Align;
    property Alignment: TAlignment read FAlignment write SetAlignment default taLeftJustify;
    property Color;
    property ColorMid: TColor read FColorMid write SetColorMid default $00FFA030;
    property ColorOff: TColor read FColorOff write SetColorOff default $00A00000;
    property ColorOn:  TColor read FColorOn  write SetColorOn  default clAqua;
    property DragCursor;
    property DragMode;
    property Enabled;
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
  RegisterComponents('By FADC', [TCoolLcd]);
end;

constructor TCoolLcd.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);
  ControlStyle := ControlStyle + [csFixedHeight] + [csOpaque];

  Color := clBlack;
  FColorMid := $00FFA030;
  FColorOff := $00A00000;
  FColorOn := clAqua;
  FOffsetX := 2;
  FOffsetY := 2;
  FPlaces := 1;
  FSpacing := 2;
  FValue := '0';

  Height := 37;
  Width := 23;
end;

procedure TCoolLcd.Paint;
var
  Tamanho: Integer;
  Diferenca, i: Integer;
  sValue: string;
begin
  sValue := '                                                                                ' + FValue;
  Delete(sValue, 1, Length(sValue) - FPlaces);

  if not Transparent then
  begin
    Canvas.Brush.Color := Color;
    Canvas.Brush.Style := bsSolid;
    Canvas.FillRect(ClientRect);
  end;
  Canvas.Brush.Style := bsClear;

  Tamanho := Length(sValue) * (18 + FSpacing) + FOffsetX * 2;

  Diferenca := 0;
  case FAlignment of
    taRightJustify: Diferenca := Width - Tamanho;
    taCenter      : Diferenca := (Width - Tamanho) div 2;
  end;

  for i := 1 to length(sValue) do
    DrawChar(sValue[i], Diferenca + (i - 1) * (18 + FSpacing));
end;

// --- Desenha um digito na posição especificada -------------------------------

procedure TCoolLcd.DrawChar(C: Char; Espaco: Integer);
var
  Codigo: Integer;
begin
  case UpCase(C) of
    '0': Codigo := 1+2+4+16+128+512+1024+2048;
    '1': Codigo := 1+8+256+1024+2048;
    '2': Codigo := 1+2+16+32+64+128+1024+2048;
    '3': Codigo := 1+2+16+64+512+1024+2048;
    '4': Codigo := 4+16+32+64+512;
    '5': Codigo := 1+2+4+32+64+512+1024+2048;
    '6': Codigo := 1+2+4+32+64+128+512+1024+2048;
    '7': Codigo := 1+2+16+512;
    '8': Codigo := 1+2+4+16+32+64+128+512+1024+2048;
    '9': Codigo := 1+2+4+16+32+64+512+1024+2048;
    'A': Codigo := 1+2+4+16+32+64+128+512;
    'B': Codigo := 1+2+8+16+64+256+512+1024+2048;
    'C': Codigo := 1+2+4+128+1024+2048;
    'D': Codigo := 1+2+8+16+256+512+1024+2048;
    'E': Codigo := 1+2+4+32+128+1024+2048;
    'F': Codigo := 1+2+4+32+128;
    'G': Codigo := 1+2+4+64+128+512+1024+2048;
    'H': Codigo := 4+16+32+64+128+512;
    'I': Codigo := 1+2+8+256+1024+2048;
    'J': Codigo := 16+128+512+1024+2048;
    'K': Codigo := 4+32+128+8192+32768;
    'L': Codigo := 4+128+1024+2048;
    'M': Codigo := 4+16+128+512+4096+8192;
    'N': Codigo := 4+16+128+512+4096+32768;
    'O': Codigo := 1+2+4+16+128+512+1024+2048;
    'P': Codigo := 1+2+4+16+32+64+128;
    'Q': Codigo := 1+2+4+16+128+512+1024+2048+32768;
    'R': Codigo := 1+2+4+16+32+64+128+32768;
    'S': Codigo := 1+2+4+32+64+512+1024+2048;
    'T': Codigo := 1+2+8+256;
    'U': Codigo := 4+16+128+512+1024+2048;
    'V': Codigo := 4+128+8192+16384;
    'W': Codigo := 4+16+128+512+16384+32768;
    'X': Codigo := 4096+8192+16384+32768;
    'Y': Codigo := 256+4096+8192;
    'Z': Codigo := 1+2+1024+2048+8192+16384;
    '+': Codigo := 8+32+64+256;
    '-': Codigo := 32+64;
    '=': Codigo := 32+64+1024+2048;
    '/': Codigo := 8192+16384;
    '\': Codigo := 4096+32768;
    '*': Codigo := 8+32+64+256+4096+8192+16384+32768;
    '`': Codigo := 4096;
    '''': Codigo:= 8;
    '>': Codigo := 4096+16384;
    '<': Codigo := 8192+32768;
    '[': Codigo := 2+8+256+2048;
    ']': Codigo := 1+8+256+1024;
    '_': Codigo := 1024+2048;
    ',': Codigo := 16384;
    '.': Codigo := 256;
    ':': Codigo := 8+256;
    ';': Codigo := 8+16384;
    '"': Codigo := 4+8;
    '?': Codigo := 1+2+16+64+256;
    '@': Codigo := 1+2+4+16+64+128+1024+2048+8192;
    ' ': Codigo := 0;                  // Todos leds apagados
  else
    Exit;                              // Espaco em branco
  end;

  Canvas.Pen.Color := FColorMid;
  DrawLCD(Codigo, Espaco + OffsetX, OffsetY);
  Canvas.Pen.Color := FColorOn;
  DrawLCDHi(Codigo, Espaco + OffsetX, OffsetY);
  Canvas.Pen.Color := FColorOff;
  DrawLCD(not Codigo, Espaco + OffsetX, OffsetY);
end;

// --- Desenha os Leds ---------------------------------------------------------

procedure TCoolLcd.DrawLCD(Posic: Integer; X: Integer; Y:Integer);
begin
  with Canvas do
  begin
    if (Posic and 1) <> 0 then         // Bit 1 ligado
    begin
      MoveTo(X + 1, Y);       LineTo(X + 9, Y);
      MoveTo(X + 2, Y + 1);   LineTo(X + 9, Y + 1);
      MoveTo(X + 3, Y + 2);   LineTo(X + 8, Y + 2);
    end;
    if (Posic and 2) <> 0 then         // Bit 2 ligado
    begin
      MoveTo(X + 10, Y);       LineTo(X + 18, Y);
      MoveTo(X + 10, Y + 1);   LineTo(X + 17, Y + 1);
      MoveTo(X + 11, Y + 2);   LineTo(X + 16, Y + 2);
    end;
    if (Posic and 4) <> 0 then         // Bit 3 ligado
    begin
      MoveTo(X    , Y + 1);   LineTo(X    , Y + 16);
      MoveTo(X + 1, Y + 2);   LineTo(X + 1, Y + 16);
      MoveTo(X + 2, Y + 3);   LineTo(X + 2, Y + 15);
    end;
    if (Posic and 8) <> 0 then         // Bit 4 ligado
    begin
      MoveTo(X + 8 , Y + 4);   LineTo(X + 8 , Y + 15);
      MoveTo(X + 9 , Y + 3);   LineTo(X + 9 , Y + 16);
      MoveTo(X + 10, Y + 4);   LineTo(X + 10, Y + 15);
    end;
    if (Posic and 16) <> 0 then        // Bit 5 ligado
    begin
      MoveTo(X + 16, Y + 3);   LineTo(X + 16, Y + 15);
      MoveTo(X + 17, Y + 2);   LineTo(X + 17, Y + 16);
      MoveTo(X + 18, Y + 1);   LineTo(X + 18, Y + 16);
    end;
    if (Posic and 32) <> 0 then        // Bit 6 ligado
    begin
      MoveTo(X + 4, Y + 15);   LineTo(X + 8, Y + 15);
      MoveTo(X + 3, Y + 16);   LineTo(X + 9, Y + 16);
      MoveTo(X + 4, Y + 17);   LineTo(X + 8, Y + 17);
    end;
    if (Posic and 64) <> 0 then        // Bit 7 ligado
    begin
      MoveTo(X + 11, Y + 15);   LineTo(X + 15, Y + 15);
      MoveTo(X + 10, Y + 16);   LineTo(X + 16, Y + 16);
      MoveTo(X + 11, Y + 17);   LineTo(X + 15, Y + 17);
    end;
    if (Posic and 128) <> 0 then       // Bit 8 ligado
    begin
      MoveTo(X    , Y + 17);   LineTo(X    , Y + 32);
      MoveTo(X + 1, Y + 17);   LineTo(X + 1, Y + 31);
      MoveTo(X + 2, Y + 18);   LineTo(X + 2, Y + 30);
    end;
    if (Posic and 256) <> 0 then       // Bit 9 ligado
    begin
      MoveTo(X + 8 , Y + 18);   LineTo(X + 8 , Y + 29);
      MoveTo(X + 9 , Y + 17);   LineTo(X + 9 , Y + 30);
      MoveTo(X + 10, Y + 18);   LineTo(X + 10, Y + 29);
    end;
    if (Posic and 512) <> 0 then       // Bit 10 ligado
    begin
      MoveTo(X + 16, Y + 18);   LineTo(X + 16, Y + 30);
      MoveTo(X + 17, Y + 17);   LineTo(X + 17, Y + 31);
      MoveTo(X + 18, Y + 17);   LineTo(X + 18, Y + 32);
    end;
    if (Posic and 1024) <> 0 then      // Bit 11 ligado
    begin
      MoveTo(X + 3, Y + 30);   LineTo(X + 8, Y + 30);
      MoveTo(X + 2, Y + 31);   LineTo(X + 9, Y + 31);
      MoveTo(X + 1, Y + 32);   LineTo(X + 9, Y + 32);
    end;
    if (Posic and 2048) <> 0 then      // Bit 12 ligado
    begin
      MoveTo(X + 11, Y + 30);   LineTo(X + 16, Y + 30);
      MoveTo(X + 10, Y + 31);   LineTo(X + 17, Y + 31);
      MoveTo(X + 10, Y + 32);   LineTo(X + 18, Y + 32);
    end;
    if (Posic and 4096) <> 0 then      // Bit 13 ligado
    begin
      MoveTo(X + 4, Y + 4); LineTo(X + 4, Y + 10);
      MoveTo(X + 5, Y + 6); LineTo(X + 5, Y + 12);
      MoveTo(X + 6, Y + 8); LineTo(X + 6, Y + 14);
    end;
    if (Posic and 8192) <> 0 then      // Bit 14 ligado
    begin
      MoveTo(X + 12, Y + 8); LineTo(X + 12, Y + 14);
      MoveTo(X + 13, Y + 6); LineTo(X + 13, Y + 12);
      MoveTo(X + 14, Y + 4); LineTo(X + 14, Y + 10);
    end;
    if (Posic and 16384) <> 0 then     // Bit 15 ligado
    begin
      MoveTo(X + 4, Y + 23); LineTo(X + 4, Y + 29);
      MoveTo(X + 5, Y + 21); LineTo(X + 5, Y + 27);
      MoveTo(X + 6, Y + 19); LineTo(X + 6, Y + 25);
    end;
    if (Posic and 32768) <> 0 then     // Bit 16 ligado
    begin
      MoveTo(X + 12, Y + 19); LineTo(X + 12, Y + 25);
      MoveTo(X + 13, Y + 21); LineTo(X + 13, Y + 27);
      MoveTo(X + 14, Y + 23); LineTo(X + 14, Y + 29);
    end;
  end;
end;

procedure TCoolLcd.DrawLCDHi(Posic: Integer; X: Integer; Y:Integer);
begin
  with Canvas do
  begin
    if (Posic and 1) <> 0 then         // Bit 1 ligado
    begin
      MoveTo(X + 3, Y + 1); LineTo(X + 8, Y + 1);
    end;
    if (Posic and 2) <> 0 then         // Bit 2 ligado
    begin
      MoveTo(X + 11, Y + 1); LineTo(X + 16, Y + 1);
    end;
    if (Posic and 4) <> 0 then         // Bit 3 ligado
    begin
      MoveTo(X + 1, Y + 3); LineTo(X + 1, Y + 15);
    end;
    if (Posic and 8) <> 0 then         // Bit 4 ligado
    begin
      MoveTo(X + 9, Y + 4); LineTo(X + 9, Y + 15);
    end;
    if (Posic and 16) <> 0 then        // Bit 5 ligado
    begin
      MoveTo(X + 17, Y + 3); LineTo(X + 17, Y + 15);
    end;
    if (Posic and 32) <> 0 then        // Bit 6 ligado
    begin
      MoveTo(X + 4, Y + 16); LineTo(X + 8, Y + 16);
    end;
    if (Posic and 64) <> 0 then        // Bit 7 ligado
    begin
      MoveTo(X + 11, Y + 16); LineTo(X + 15, Y + 16);
    end;
    if (Posic and 128) <> 0 then       // Bit 8 ligado
    begin
      MoveTo(X + 1, Y + 18); LineTo(X + 1, Y + 30);
    end;
    if (Posic and 256) <> 0 then       // Bit 9 ligado
    begin
      MoveTo(X + 9, Y + 18); LineTo(X + 9, Y + 29);
    end;
    if (Posic and 512) <> 0 then       // Bit 10 ligado
    begin
      MoveTo(X + 17, Y + 18); LineTo(X + 17, Y + 30);
    end;
    if (Posic and 1024) <> 0 then      // Bit 11 ligado
    begin
      MoveTo(X + 3, Y + 31); LineTo(X + 8, Y + 31);
    end;
    if (Posic and 2048) <> 0 then      // Bit 12 ligado
    begin
      MoveTo(X + 11, Y + 31); LineTo(X + 16, Y + 31);
    end;
    if (Posic and 4096) <> 0 then      // Bit 13 ligado
    begin
      MoveTo(X + 4, Y + 5); LineTo(X + 4, Y + 9);
      MoveTo(X + 5, Y + 7); LineTo(X + 5, Y + 11);
      MoveTo(X + 6, Y + 9); LineTo(X + 6, Y + 13);

//      MoveTo(X + 7, Y + 11); LineTo(X + 7, Y + 15);
    end;
    if (Posic and 8192) <> 0 then      // Bit 14 ligado
    begin
//      MoveTo(X + 11, Y + 11); LineTo(X + 11, Y + 15);

      MoveTo(X + 12, Y + 9); LineTo(X + 12, Y + 13);
      MoveTo(X + 13, Y + 7); LineTo(X + 13, Y + 11);
      MoveTo(X + 14, Y + 5); LineTo(X + 14, Y + 9);
    end;
    if (Posic and 16384) <> 0 then     // Bit 15 ligado
    begin
      MoveTo(X + 4, Y + 24); LineTo(X + 4, Y + 28);
      MoveTo(X + 5, Y + 22); LineTo(X + 5, Y + 26);
      MoveTo(X + 6, Y + 20); LineTo(X + 6, Y + 24);

//      MoveTo(X + 7, Y + 18); LineTo(X + 7, Y + 22);
    end;
    if (Posic and 32768) <> 0 then     // Bit 16 ligado
    begin
//      MoveTo(X + 11, Y + 18); LineTo(X + 11, Y + 22);

      MoveTo(X + 12, Y + 20); LineTo(X + 12, Y + 24);
      MoveTo(X + 13, Y + 22); LineTo(X + 13, Y + 26);
      MoveTo(X + 14, Y + 24); LineTo(X + 14, Y + 28);
    end;
  end;
end;

procedure TCoolLcd.SetAlignment(Value: TAlignment);
begin
  if FAlignment <> Value then
  begin
    FAlignment := Value;
    Invalidate;
  end;
end;

procedure TCoolLcd.SetColorMid(Value: TColor);
begin
  if FColorMid <> Value then
  begin
    FColorMid := Value;
    Invalidate
  end;
end;

procedure TCoolLcd.SetColorOff(Value: TColor);
begin
  if FColorOff <> Value then
  begin
    FColorOff := Value;
    Invalidate
  end;
end;

procedure TCoolLcd.SetColorOn(Value: TColor);
begin
  if FColorOn <> Value then
  begin
    FColorOn := Value;
    Invalidate
  end;
end;

procedure TCoolLcd.SetOffsetX(Value: Integer);
begin
  if FOffsetX <> Value then
  begin
    FOffsetX := Value;
    Invalidate;
  end;
end;

procedure TCoolLcd.SetOffsetY(Value: Integer);
begin
  if FOffsetY <> Value then
  begin
    FOffsetY := Value;
    Invalidate;
  end;
end;

procedure TCoolLcd.SetPlaces(Value: Byte);
begin
  if FPlaces <> Value then
  begin
    FPlaces := Value;
    Invalidate;
  end;
end;

procedure TCoolLcd.SetSpacing(Value: Integer);
begin
  if FSpacing <> Value then
  begin
    FSpacing := Value;
    Invalidate;
  end;
end;

procedure TCoolLcd.SetValue(Value: String);
begin
  if FValue <> Value then
  begin
    FValue := Value;
    Paint;
  end;
end;

function TCoolLcd.GetTransparent: Boolean;
begin
  Result := not (csOpaque in ControlStyle);
end;

procedure TCoolLcd.SetTransparent(Value: Boolean);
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
