unit Displays;

interface

uses
  Windows, Messages, SysUtils, Classes, Graphics, Controls, Forms, Dialogs;

const
  MaxPlaces = 64;                      // TAbstractDisplay

  LcdWidth = 13;                       // TLcd
  LcdHeight = 18;

  CoolLcdWidth = 20;                   // TCoolLcd
  CoolLcdHeight = 34;

  CharWidth = 7;                       // TDisplay
  CharHeight = 14;

type
  TBorderStyle = (bsNone, bsLowered, bsRaised);

  { TAbstractDisplay }

  TAbstractDisplay = class(TControl)
  private
    FAlignment: TAlignment;
    FAutoSize: Boolean;
    FBorderStyle: TBorderStyle;
    FColor: TColor;
    FValue: String;
    FOffsetX: Integer;
    FOffsetY: Integer;
    FPlaces: Byte;
    FSpacing: Integer;
    sValue: String;
    sOldValue: String;
    OffsetLeft: Integer;
    DC: hDC;
    Brush: hBrush;
    procedure SetAlignment(Value: TAlignment);
    procedure SetAutoSize(Value: Boolean);
    procedure SetBorderStyle(Value: TBorderStyle);
    procedure SetColor(Value: TColor);
    procedure SetColorOff(Value: TColor); virtual; abstract;
    procedure SetColorOn(Value: TColor); virtual; abstract;
    procedure SetOffsetX(Value: Integer);
    procedure SetOffsetY(Value: Integer);
    procedure SetPlaces(Value: Byte);
    procedure SetSpacing(Value: Integer);
    procedure SetValue(Value: String);

    procedure AdjustBounds; virtual; abstract;
    procedure Atualiza; virtual;
    function  GetTransparent: Boolean;
    procedure SetTransparent(Value: Boolean);
    procedure DrawChar(i: Byte); virtual; abstract;
  protected
    FColorOff: TColor;
    FColorOn: TColor;
    procedure WMPaint(var M: TMessage); message WM_PAINT;
  public
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;
  published
    property Align;
    property Alignment: TAlignment read FAlignment write SetAlignment default taLeftJustify;
    property AutoSize: Boolean read FAutoSize write SetAutoSize default True;
    property BorderStyle: TBorderStyle read FBorderStyle write SetBorderStyle default bsNone;
    property Color: TColor read FColor write SetColor default clBlack;
    property ColorOff: TColor read FColorOff write SetColorOff default clGreen;
    property ColorOn: TColor read FColorOn write SetColorOn default clLime;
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

  { TLcd }

  TLcd = class(TAbstractDisplay)
  private
    PenOff: hPen;
    PenOn: hPen;
    procedure AdjustBounds; override;
    procedure Atualiza; override;
    procedure SetColorOff(Value: TColor); override;
    procedure SetColorOn(Value: TColor); override;
    procedure DrawChar(i: Byte); override;
    procedure DrawLCD(Leds: Integer; X: Integer; Y: Integer);
  public
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;
  end;

  { TCoolLcd }

  TCoolLcd = class(TAbstractDisplay)
  private
    FColorMid: TColor;
    PenMid: hPen;
    PenOff: hPen;
    PenOn: hPen;
    procedure AdjustBounds; override;
    procedure Atualiza; override;
    procedure SetColorMid(Value: TColor);
    procedure SetColorOff(Value: TColor); override;
    procedure SetColorOn(Value: TColor); override;
    procedure DrawChar(i: Byte); override;
    procedure DrawLCD(Leds: Integer; X: Integer; Y: Integer);
    procedure DrawLCDHi(Leds: Integer; X: Integer; Y: Integer);
  public
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;
  published
    property ColorMid: TColor read FColorMid write SetColorMid default $00FFA030;
  end;

  { TDisplay }

  TDisplay = class(TAbstractDisplay)
  private
    FInternational: Boolean;
    FLedSize: Byte;
    BitmapRect: TRect;
    BrushOff: hBrush;
    BrushOn: hBrush;
    CharBitmap: hBitmap;
    CharFont: hFont;
    TmpDC: hDC;

    procedure AdjustBounds; override;
    procedure Atualiza; override;
    procedure SetColorOff(Value: TColor); override;
    procedure SetColorOn(Value: TColor); override;
    procedure SetLedSize(Value: Byte);
    procedure SetInternational(Value: Boolean);
    procedure DrawChar(I: Byte); override;
  public
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;
  published
    property LedSize: Byte read FLedSize write SetLedSize default 2;
    property International: Boolean read FInternational write SetInternational default True;
  end;

var
  CriticalSection: TRTLCriticalSection;

procedure Register;

implementation

procedure Register;
begin
  RegisterComponents('By FADC', [TLcd, TCoolLcd, TDisplay]);
end;

// --- TAbstractDisplay --------------------------------------------------

constructor TAbstractDisplay.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);
  ControlStyle := ControlStyle + [csFixedHeight] + [csOpaque];

  Color := clBlack;
  FAutoSize := True;
  FValue := '0';
  FOffsetX := 2;
  FOffsetY := 2;
  FPlaces := 1;
  FSpacing := 1;
  sOldValue := 'x';

  Brush := CreateSolidBrush(clBlack);

  Atualiza;
  AdjustBounds;
end;

destructor TAbstractDisplay.Destroy;
begin
  DeleteObject(Brush);
  inherited Destroy;
end;

procedure TAbstractDisplay.WMPaint;
var
  Rgn: hRGN;
  i: Integer;
  R: TRect;
begin
  Atualiza;
  AdjustBounds;

  EnterCriticalSection(CriticalSection);
  DC := GetDC(Parent.Handle);
  SetViewportOrgEx(DC, Left, Top, nil);
  Rgn := CreateRectRgn(Left, Top, Left + Width - 1, Top + Height - 1);
  SelectClipRgn(DC, Rgn);
  R := ClientRect;

  if not Transparent then
    FillRect(DC, R, Brush);

  for i := 1 to Length(sValue) do
    DrawChar(i);

  case FBorderStyle of
    bsNone:    ;
    bsLowered: DrawEdge(DC, R, BDR_SUNKENOUTER, BF_ADJUST or BF_TOPLEFT or BF_BOTTOMRIGHT);
    bsRaised:  DrawEdge(DC, R, BDR_RAISEDOUTER, BF_ADJUST or BF_TOPLEFT or BF_BOTTOMRIGHT);
  end;

  DeleteObject(Rgn);
  ReleaseDC(Parent.Handle, DC);
  LeaveCriticalSection(CriticalSection);
end;

procedure TAbstractDisplay.Atualiza;
var
  ss: string[MaxPlaces];
begin
  FillChar(ss, MaxPlaces + 1, 32);
  ss[0] := Char(MaxPlaces);
  sValue := ss + FValue;
  Delete(sValue, 1, Length(sValue) - FPlaces);
end;

// --- Funcoes de interface das propriedades -----------------------------

procedure TAbstractDisplay.SetAlignment(Value: TAlignment);
begin
  if FAlignment <> Value then
  begin
    FAlignment := Value;
//    Atualiza;
    Invalidate;
  end;
end;

procedure TAbstractDisplay.SetAutoSize(Value: Boolean);
begin
  if FAutoSize <> Value then
  begin
    FAutoSize := Value;
//    AdjustBounds;
    Invalidate;
  end;
end;

procedure TAbstractDisplay.SetBorderStyle(Value: TBorderStyle);
begin
  if FBorderStyle <> Value then
  begin
    FBorderStyle := Value;
    Invalidate;
  end;
end;

procedure TAbstractDisplay.SetColor(Value: TColor);
begin
  if FColor <> Value then
  begin
    FColor := Value;
    DeleteObject(Brush);
    Brush := CreateSolidBrush(FColor);
    Invalidate;
  end;
end;

procedure TAbstractDisplay.SetOffsetX(Value: Integer);
begin
  if FOffsetX <> Value then
  begin
    FOffsetX := Value;
//    Atualiza;
//    AdjustBounds;
    Invalidate;
  end;
end;

procedure TAbstractDisplay.SetOffsetY(Value: Integer);
begin
  if FOffsetY <> Value then
  begin
    FOffsetY := Value;
//    AdjustBounds;
    Invalidate;
  end;
end;

procedure TAbstractDisplay.SetPlaces(Value: Byte);
begin
  if FPlaces <> Value then
  begin
    if FPlaces > MaxPlaces then
      FPlaces := MaxPlaces;
    FPlaces := Value;
//    Atualiza;
//    AdjustBounds;
    Invalidate;
  end;
end;

procedure TAbstractDisplay.SetSpacing(Value: Integer);
begin
  if FSpacing <> Value then
  begin
    FSpacing := Value;
//    Atualiza;
//    AdjustBounds;
    Invalidate;
  end;
end;

procedure TAbstractDisplay.SetValue(Value: String);
var
  Rgn: hRGN;
  i: integer;
begin
  if FValue <> Value then
  begin
    EnterCriticalSection(CriticalSection);
    sOldValue := sValue;
    FValue := Value;
    Atualiza;

    DC := GetDC(Parent.Handle);
    SetViewportOrgEx(DC, Left, Top, nil);
    Rgn := CreateRectRgn(Left, Top, Left + Width - 1, Top + Height - 1);
    SelectClipRgn(DC, Rgn);

    for i := 1 to Length(sValue) do
      if sValue[i] <> sOldValue[i] then
        DrawChar(i);

    DeleteObject(Rgn);
    ReleaseDC(Parent.Handle, DC);
    LeaveCriticalSection(CriticalSection);
  end;
end;

function TAbstractDisplay.GetTransparent: Boolean;
begin
  Result := not (csOpaque in ControlStyle);
end;

procedure TAbstractDisplay.SetTransparent(Value: Boolean);
begin
  if Transparent <> Value then
  begin
    if Value then
      ControlStyle := ControlStyle - [csOpaque] else
      ControlStyle := ControlStyle + [csOpaque];
    Invalidate;
  end;
end;

// --- TLcd --------------------------------------------------------------

constructor TLcd.Create(AOwner: TComponent);
begin
  FColorOff := clGreen;
  FColorOn := clLime;

  PenOff := CreatePen(PS_SOLID, 1, FColorOff);
  PenOn := CreatePen(PS_SOLID, 1, FColorOn);

  inherited Create(AOwner);
end;

destructor TLcd.Destroy;
begin
  DeleteObject(PenOff);
  DeleteObject(PenOn);
  inherited Destroy;
end;

procedure TLcd.AdjustBounds;
begin
  if FAutoSize then
    SetBounds(Left,
              Top,
              Length(sValue) * (LcdWidth + FSpacing) + FOffsetX * 2 - FSpacing,
              LcdHeight + FOffsetY * 2);
end;

procedure TLcd.Atualiza;
begin
  inherited Atualiza;
  case FAlignment of
    taLeftJustify : OffsetLeft := FOffsetX;
    taRightJustify: OffsetLeft :=  Width - Length(sValue) * (LcdWidth + FSpacing) - FOffsetX + FSpacing;
  else
    OffsetLeft := (Width - Length(sValue) * (LcdWidth + FSpacing) + FSpacing) div 2;
  end;
end;

procedure TLcd.DrawChar(I: Byte);
var
  Codigo: Integer;
  CharRect: TRect;
begin
  CharRect.Left := OffsetLeft + (i - 1) * (LcdWidth + FSpacing);
  CharRect.Top := FOffsetY;
  case UpCase(sValue[I]) of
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
    begin                              // Espaco em branco
      CharRect.Right := CharRect.Left + LcdWidth;
      CharRect.Bottom := CharRect.Top + LcdHeight;
      FillRect(DC, CharRect, Brush);
      Exit;
    end;
  end;

  SelectObject(DC, PenOn);
  DrawLCD(Codigo, CharRect.Left, CharRect.Top);
  SelectObject(DC, PenOff);
  DrawLCD(not Codigo, CharRect.Left, CharRect.Top);
end;

procedure TLcd.DrawLCD(Leds: Integer; X: Integer; Y:Integer);
  procedure DrawLine(x1, y1, x2, y2: integer);
  begin
    MoveToEx(DC, x1, y1, nil);
    LineTo(DC, x2, y2);
  end;
begin
  if (Leds and 1) = 1 then               // Superior           (bit 0)
  begin
    DrawLine(X + 1, Y,     X + 11, Y);
    DrawLine(X + 2, Y + 1, X + 10, Y + 1);
    DrawLine(X + 3, Y + 2, X + 9,  Y + 2);
  end;
  if (Leds and 2) = 2 then               // Superior esquerdo  (bit 1)
  begin
    DrawLine(X,     Y + 1, X,     Y + 8);
    DrawLine(X + 1, Y + 2, X + 1, Y + 8);
    DrawLine(X + 2, Y + 3, X + 2, Y + 7);
  end;
  if (Leds and 4) = 4 then               // Superior direito   (bit 2)
  begin
    DrawLine(X + 9,  Y + 3, X + 9,  Y + 7);
    DrawLine(X + 10, Y + 2, X + 10, Y + 8);
    DrawLine(X + 11, Y + 1, X + 11, Y + 8);
  end;
  if (Leds and 8) = 8 then               // Central            (bit 3)
  begin
    DrawLine(X + 3, Y + 7, X + 9,  Y + 7);
    DrawLine(X + 2, Y + 8, X + 10, Y + 8);
    DrawLine(X + 3, Y + 9, X + 9,  Y + 9);
  end;
  if (Leds and 16) = 16 then             // Inferior esquerdo  (bit 4)
  begin
    DrawLine(X,     Y + 9,  X,     Y + 16);
    DrawLine(X + 1, Y + 9,  X + 1, Y + 15);
    DrawLine(X + 2, Y + 10, X + 2, Y + 14);
  end;
  if (Leds and 32) = 32 then             // Inferior direito   (bit 5)
  begin
    DrawLine(X + 9,  Y + 10, X + 9,  Y + 14);
    DrawLine(X + 10, Y + 9,  X + 10, Y + 15);
    DrawLine(X + 11, Y + 9,  X + 11, Y + 16);
  end;
  if (Leds and 64) = 64 then             // Inferior           (bit 6)
  begin
    DrawLine(X + 3, Y + 14, X + 9,  Y + 14);
    DrawLine(X + 2, Y + 15, X + 10, Y + 15);
    DrawLine(X + 1, Y + 16, X + 11, Y + 16);
  end;
end;

// --- Funcoes de interface das propriedades -----------------------------

procedure TLcd.SetColorOff(Value: TColor);
begin
  if FColorOff <> Value then
  begin
    FColorOff := Value;
    DeleteObject(PenOff);
    PenOff := CreatePen(PS_SOLID, 1, FColorOff);
    Invalidate;
  end;
end;

procedure TLcd.SetColorOn(Value: TColor);
begin
  if FColorOn <> Value then
  begin
    FColorOn := Value;
    DeleteObject(PenOn);
    PenOn := CreatePen(PS_SOLID, 1, FColorOn);
    Invalidate;
  end;
end;

// --- TCoolLcd ----------------------------------------------------------

constructor TCoolLcd.Create(AOwner: TComponent);
begin
  FColorMid := $00FFA030;
  FColorOff := $00A00000;
  FColorOn := clAqua;

  PenMid := CreatePen(PS_SOLID, 1, FColorMid);
  PenOn := CreatePen(PS_SOLID, 1, FColorOn);
  PenOff := CreatePen(PS_SOLID, 1, FColorOff);

  inherited Create(AOwner);
end;

destructor TCoolLcd.Destroy;
begin
  DeleteObject(PenOff);
  DeleteObject(PenOn);
  DeleteObject(PenMid);
  inherited Destroy;
end;

procedure TCoolLcd.AdjustBounds;
begin
  if FAutoSize then
    SetBounds(Left,
              Top,
              Length(sValue) * (CoolLcdWidth + FSpacing) + FOffsetX * 2 - FSpacing,
              CoolLcdHeight + FOffsetY * 2);
end;

procedure TCoolLcd.Atualiza;
begin
  inherited Atualiza;
  case FAlignment of
    taLeftJustify : OffsetLeft := FOffsetX;
    taRightJustify: OffsetLeft :=  Width - Length(sValue) * (CoolLcdWidth + FSpacing) - FOffsetX + FSpacing;
  else
    OffsetLeft := (Width - Length(sValue) * (CoolLcdWidth + FSpacing) + FSpacing) div 2;
  end;
end;

procedure TCoolLcd.DrawChar(i: Byte);
var
  Codigo: Integer;
  CharRect: TRect;
begin
  CharRect.Left := OffsetLeft + (i - 1) * (CoolLcdWidth + FSpacing);
  CharRect.Top := FOffsetY;
  case UpCase(sValue[i]) of
    '0': Codigo := 1+2+4+16+128+512+1024+2048;
    '1': Codigo := 16 + 512;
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
    ' ': Codigo := 0;                  // Todos leds apagados
  else
    begin
      CharRect.Right := CharRect.Left + CoolLcdWidth;
      CharRect.Bottom := CharRect.Top + CoolLcdHeight;
      FillRect(DC, CharRect, Brush);
      Exit;
    end;
  end;

  SelectObject(DC, PenMid);
  DrawLCD(Codigo, CharRect.Left, CharRect.Top);
  SelectObject(DC, PenOn);
  DrawLCDHI(Codigo, CharRect.Left, CharRect.Top);
  SelectObject(DC, PenOff);
  DrawLCD(not Codigo, CharRect.Left, CharRect.Top);
end;

procedure TCoolLcd.DrawLCD(Leds: Integer; X: Integer; Y: Integer);
  procedure DrawLine(x1, y1, x2, y2: integer);
  begin
    MoveToEx(DC, x1, y1, nil);
    LineTo(DC, x2, y2);
  end;
begin
  if (Leds and 1) <> 0 then            // Bit 1 ligado
  begin
    DrawLine(X + 1, Y,     X + 9, Y);
    DrawLine(X + 2, Y + 1, X + 9, Y + 1);
    DrawLine(X + 3, Y + 2, X + 8, Y + 2);
  end;
  if (Leds and 2) <> 0 then            // Bit 2 ligado
  begin
    DrawLine(X + 10, Y,     X + 18, Y);
    DrawLine(X + 10, Y + 1, X + 17, Y + 1);
    DrawLine(X + 11, Y + 2, X + 16, Y + 2);
  end;
  if (Leds and 4) <> 0 then            // Bit 3 ligado
  begin
    DrawLine(X    , Y + 1, X    , Y + 16);
    DrawLine(X + 1, Y + 2, X + 1, Y + 16);
    DrawLine(X + 2, Y + 3, X + 2, Y + 15);
  end;
  if (Leds and 8) <> 0 then            // Bit 4 ligado
  begin
    DrawLine(X + 8 , Y + 4, X + 8 , Y + 15);
    DrawLine(X + 9 , Y + 3, X + 9 , Y + 16);
    DrawLine(X + 10, Y + 4, X + 10, Y + 15);
  end;
  if (Leds and 16) <> 0 then           // Bit 5 ligado
  begin
    DrawLine(X + 16, Y + 3, X + 16, Y + 15);
    DrawLine(X + 17, Y + 2, X + 17, Y + 16);
    DrawLine(X + 18, Y + 1, X + 18, Y + 16);
  end;
  if (Leds and 32) <> 0 then           // Bit 6 ligado
  begin
    DrawLine(X + 4, Y + 15, X + 8, Y + 15);
    DrawLine(X + 3, Y + 16, X + 9, Y + 16);
    DrawLine(X + 4, Y + 17, X + 8, Y + 17);
  end;
  if (Leds and 64) <> 0 then           // Bit 7 ligado
  begin
    DrawLine(X + 11, Y + 15, X + 15, Y + 15);
    DrawLine(X + 10, Y + 16, X + 16, Y + 16);
    DrawLine(X + 11, Y + 17, X + 15, Y + 17);
  end;
  if (Leds and 128) <> 0 then          // Bit 8 ligado
  begin
    DrawLine(X    , Y + 17, X    , Y + 32);
    DrawLine(X + 1, Y + 17, X + 1, Y + 31);
    DrawLine(X + 2, Y + 18, X + 2, Y + 30);
  end;
  if (Leds and 256) <> 0 then          // Bit 9 ligado
  begin
    DrawLine(X + 8 , Y + 18, X + 8 , Y + 29);
    DrawLine(X + 9 , Y + 17, X + 9 , Y + 30);
    DrawLine(X + 10, Y + 18, X + 10, Y + 29);
  end;
  if (Leds and 512) <> 0 then          // Bit 10 ligado
  begin
    DrawLine(X + 16, Y + 18, X + 16, Y + 30);
    DrawLine(X + 17, Y + 17, X + 17, Y + 31);
    DrawLine(X + 18, Y + 17, X + 18, Y + 32);
  end;
  if (Leds and 1024) <> 0 then         // Bit 11 ligado
  begin
    DrawLine(X + 3, Y + 30, X + 8, Y + 30);
    DrawLine(X + 2, Y + 31, X + 9, Y + 31);
    DrawLine(X + 1, Y + 32, X + 9, Y + 32);
  end;
  if (Leds and 2048) <> 0 then         // Bit 12 ligado
  begin
    DrawLine(X + 11, Y + 30, X + 16, Y + 30);
    DrawLine(X + 10, Y + 31, X + 17, Y + 31);
    DrawLine(X + 10, Y + 32, X + 18, Y + 32);
  end;
  if (Leds and 4096) <> 0 then         // Bit 13 ligado
  begin
    DrawLine(X + 4, Y + 4, X + 4, Y + 10);
    DrawLine(X + 5, Y + 6, X + 5, Y + 12);
    DrawLine(X + 6, Y + 8, X + 6, Y + 14);
  end;
  if (Leds and 8192) <> 0 then         // Bit 14 ligado
  begin
    DrawLine(X + 12, Y + 8, X + 12, Y + 14);
    DrawLine(X + 13, Y + 6, X + 13, Y + 12);
    DrawLine(X + 14, Y + 4, X + 14, Y + 10);
  end;
  if (Leds and 16384) <> 0 then        // Bit 15 ligado
  begin
    DrawLine(X + 4, Y + 23, X + 4, Y + 29);
    DrawLine(X + 5, Y + 21, X + 5, Y + 27);
    DrawLine(X + 6, Y + 19, X + 6, Y + 25);
  end;
  if (Leds and 32768) <> 0 then        // Bit 16 ligado
  begin
    DrawLine(X + 12, Y + 19, X + 12, Y + 25);
    DrawLine(X + 13, Y + 21, X + 13, Y + 27);
    DrawLine(X + 14, Y + 23, X + 14, Y + 29);
  end;
end;

procedure TCoolLcd.DrawLCDHi(Leds: Integer; X: Integer; Y: Integer);
  procedure DrawLine(x1, y1, x2, y2: integer);
  begin
    MoveToEx(DC, x1, y1, nil);
    LineTo(DC, x2, y2);
  end;
begin
  if (Leds and 1) <> 0 then            // Bit 1 ligado
    DrawLine(X + 3, Y + 1, X + 8, Y + 1);
  if (Leds and 2) <> 0 then            // Bit 2 ligado
    DrawLine(X + 11, Y + 1, X + 16, Y + 1);
  if (Leds and 4) <> 0 then            // Bit 3 ligado
    DrawLine(X + 1, Y + 3, X + 1, Y + 15);
  if (Leds and 8) <> 0 then            // Bit 4 ligado
    DrawLine(X + 9, Y + 4, X + 9, Y + 15);
  if (Leds and 16) <> 0 then           // Bit 5 ligado
    DrawLine(X + 17, Y + 3, X + 17, Y + 15);
  if (Leds and 32) <> 0 then           // Bit 6 ligado
    DrawLine(X + 4, Y + 16, X + 8, Y + 16);
  if (Leds and 64) <> 0 then           // Bit 7 ligado
    DrawLine(X + 11, Y + 16, X + 15, Y + 16);
  if (Leds and 128) <> 0 then          // Bit 8 ligado
    DrawLine(X + 1, Y + 18, X + 1, Y + 30);
  if (Leds and 256) <> 0 then          // Bit 9 ligado
    DrawLine(X + 9, Y + 18, X + 9, Y + 29);
  if (Leds and 512) <> 0 then          // Bit 10 ligado
    DrawLine(X + 17, Y + 18, X + 17, Y + 30);
  if (Leds and 1024) <> 0 then         // Bit 11 ligado
    DrawLine(X + 3, Y + 31, X + 8, Y + 31);
  if (Leds and 2048) <> 0 then         // Bit 12 ligado
    DrawLine(X + 11, Y + 31, X + 16, Y + 31);
  if (Leds and 4096) <> 0 then         // Bit 13 ligado
  begin
    DrawLine(X + 4, Y + 5, X + 4, Y + 9);
    DrawLine(X + 5, Y + 7, X + 5, Y + 11);
    DrawLine(X + 6, Y + 9, X + 6, Y + 13);
  end;
  if (Leds and 8192) <> 0 then         // Bit 14 ligado
  begin
    DrawLine(X + 12, Y + 9, X + 12, Y + 13);
    DrawLine(X + 13, Y + 7, X + 13, Y + 11);
    DrawLine(X + 14, Y + 5, X + 14, Y + 9);
  end;
  if (Leds and 16384) <> 0 then        // Bit 15 ligado
  begin
    DrawLine(X + 4, Y + 24, X + 4, Y + 28);
    DrawLine(X + 5, Y + 22, X + 5, Y + 26);
    DrawLine(X + 6, Y + 20, X + 6, Y + 24);
  end;
  if (Leds and 32768) <> 0 then        // Bit 16 ligado
  begin
    DrawLine(X + 12, Y + 20, X + 12, Y + 24);
    DrawLine(X + 13, Y + 22, X + 13, Y + 26);
    DrawLine(X + 14, Y + 24, X + 14, Y + 28);
  end;
end;

// --- Funcoes de interface das propriedades -----------------------------

procedure TCoolLcd.SetColorMid(Value: TColor);
begin
  if FColorMid <> Value then
  begin
    FColorMid := Value;
    DeleteObject(PenMid);
    PenMid := CreatePen(PS_SOLID, 1, FColorMid);
    Invalidate
  end;
end;

procedure TCoolLcd.SetColorOff(Value: TColor);
begin
  if FColorOff <> Value then
  begin
    FColorOff := Value;
    DeleteObject(PenOff);
    PenOff := CreatePen(PS_SOLID, 1, FColorOff);
    Invalidate
  end;
end;

procedure TCoolLcd.SetColorOn(Value: TColor);
begin
  if FColorOn <> Value then
  begin
    FColorOn := Value;
    DeleteObject(PenOn);
    PenOn := CreatePen(PS_SOLID, 1, FColorOn);
    Invalidate
  end;
end;

// --- TDisplay ----------------------------------------------------------

constructor TDisplay.Create(AOwner: TComponent);
begin
  FColorOff := clGreen;
  FColorOn := clLime;
  FLedSize := 2;
  FInternational := True;

  BitmapRect := Rect(0, 0, MaxPlaces * CharWidth, CharHeight);
  CharBitmap := CreateBitmap(MaxPlaces * CharWidth, CharHeight, 1, 1, nil);
  CharFont := CreateFont(-MulDiv(8, GetDeviceCaps(GetDC(0), LOGPIXELSY), 72),
                  0, 0, 0, 0, 0, 0, 0, ANSI_CHARSET,
                  OUT_DEFAULT_PRECIS, CLIP_DEFAULT_PRECIS, DEFAULT_QUALITY,
                  DEFAULT_PITCH or FF_DONTCARE, PChar('Courier New'));
  BrushOff := CreateSolidBrush(FColorOff);
  BrushOn := CreateSolidBrush(FColorOn);

  DC := GetDC(0);
  TmpDC := CreateCompatibleDC(DC);
  ReleaseDC(0, DC);
  SelectObject(TmpDC, CharBitmap);
  SelectObject(TmpDC, CharFont);

  inherited Create(AOwner);
end;

destructor TDisplay.Destroy;
begin
  DeleteDC(TmpDC);
  DeleteObject(BrushOn);
  DeleteObject(BrushOff);
  DeleteObject(CharFont);
  DeleteObject(CharBitmap);
  inherited Destroy;
end;

procedure TDisplay.AdjustBounds;
begin
  if FAutoSize then
    SetBounds(Left,
              Top,
              Length(sValue) * CharWidth * (FLedSize + FSpacing) + FOffsetX * 2,
 (CharHeight - 3 * Byte(not FInternational)) * (FLedSize + FSpacing) + FOffsetY * 2);
end;

procedure TDisplay.Atualiza;
begin
  inherited Atualiza;
  case FAlignment of
    taLeftJustify : OffsetLeft := FOffsetX;
    taRightJustify: OffsetLeft :=  Width - Length(sValue) * CharWidth * (FLedSize + FSpacing) - FOffsetX;
  else
    OffsetLeft := (Width - Length(sValue) * CharWidth * (FLedSize + FSpacing)) div 2;
  end;

  ExtTextOut(TmpDC, 0, 0, ETO_CLIPPED or ETO_OPAQUE, @BitmapRect, PChar(sValue), Length(sValue), nil);
end;

procedure TDisplay.DrawChar(I: Byte);
var
  x, y: byte;
  t: integer;
begin
  t := OffsetLeft + (i - 1) * (CharWidth * (FLedSize + FSpacing));

  for y := 0 to CharHeight - (1 + 3 * Byte(not FInternational)) do
    for x := 0 to CharWidth - 1 do
      if GetPixel(TmpDC, (i - 1) * CharWidth + x, y + 3 * Byte(not FInternational)) = (clBlack and $00FFFFFF) then
        FillRect(DC, Rect(       t + x * (FLedSize + FSpacing),
                          FOffsetY + y * (FLedSize + FSpacing),
                                 t + x * (FLedSize + FSpacing) + FLedSize,
                          FOffsetY + y * (FLedSize + FSpacing) + FLedSize), BrushOn)
      else
        FillRect(DC, Rect(       t + x * (FLedSize + FSpacing),
                          FOffsetY + y * (FLedSize + FSpacing),
                                 t + x * (FLedSize + FSpacing) + FLedSize,
                          FOffsetY + y * (FLedSize + FSpacing) + FLedSize), BrushOff)
end;

// --- Funcoes de interface das propriedades -----------------------------

procedure TDisplay.SetColorOff(Value: TColor);
begin
  if FColorOff <> Value then
  begin
    FColorOff := Value;
    DeleteObject(BrushOff);
    BrushOff := CreateSolidBrush(FColorOff);
    Invalidate;
  end;
end;

procedure TDisplay.SetColorOn(Value: TColor);
begin
  if FColorOn <> Value then
  begin
    FColorOn := Value;
    DeleteObject(BrushOn);
    BrushOn := CreateSolidBrush(FColorOn);
    Invalidate;
  end;
end;

procedure TDisplay.SetLedSize(Value: Byte);
begin
  if FLedSize <> Value then
  begin
    FLedSize := Value;
    Atualiza;
    AdjustBounds;
    Invalidate;
  end;
end;

procedure TDisplay.SetInternational(Value: Boolean);
begin
  if FInternational <> Value then
  begin
    FInternational := Value;
    Atualiza;
    AdjustBounds;
    Invalidate;
  end;
end;

// --- Inicializacao da unit ---------------------------------------------

initialization
  InitializeCriticalSection(CriticalSection);

// --- Finalizacao da unit -----------------------------------------------

finalization
  DeleteCriticalSection(CriticalSection);

end.
