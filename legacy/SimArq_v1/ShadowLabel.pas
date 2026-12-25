unit ShadowLabel;

interface

uses
  Windows, Messages, SysUtils, Classes, Graphics, Controls, Forms, Dialogs,
  StdCtrls;

type
  { TShadowLabel }

  TShadowLabel = class(TGraphicControl)
  private
    FFocusControl: TWinControl;
    FAlignment: TAlignment;
    FAutoSize: Boolean;
    FLayout: TTextLayout;
    FWordWrap: Boolean;
    FShowAccelChar: Boolean;

    FActiveColor: TColor;
    FDown: Boolean;
    FDownClick: Boolean;
    FDownColor: TColor;
    FInClient: Boolean;
    FShadowColor: TColor;
    FShadowOffsetX: Integer;
    FShadowOffsetY: Integer;
    MouseInControl: Boolean;
    procedure AdjustBounds;
    procedure DoDrawText(var Rect: TRect; Flags: Word);
    function GetTransparent: Boolean;
    procedure SetAlignment(Value: TAlignment);
    procedure SetFocusControl(Value: TWinControl);
    procedure SetShowAccelChar(Value: Boolean);
    procedure SetTransparent(Value: Boolean);
    procedure SetLayout(Value: TTextLayout);
    procedure SetWordWrap(Value: Boolean);
    procedure CMTextChanged(var Message: TMessage); message CM_TEXTCHANGED;
    procedure CMFontChanged(var Message: TMessage); message CM_FONTCHANGED;
    procedure CMDialogChar(var Message: TCMDialogChar); message CM_DIALOGCHAR;

    procedure SetActiveColor(Value: TColor);
    procedure SetDownClick(Value: Boolean);
    procedure SetDownColor(Value: TColor);
    procedure SetShadowOffsetX(Value: Integer);
    procedure SetShadowOffsetY(Value: Integer);
    procedure SetShadowColor(Value: TColor);
    procedure CMMouseEnter(var Message: TMessage); message CM_MOUSEENTER;
    procedure CMMouseLeave(var Message: TMessage); message CM_MOUSELEAVE;
    procedure CMEnabledChanged(var Message: TMessage); message CM_ENABLEDCHANGED;
  protected
    function GetLabelText: string; virtual;
    procedure Loaded; override;
    procedure Notification(AComponent: TComponent; Operation: TOperation); override;
    procedure Paint; override;
    procedure SetAutoSize(Value: Boolean); virtual;
  public
    constructor Create(AOwner: TComponent); override;
    property Canvas;

    procedure MouseDown(Button: TMouseButton; Shift: TShiftState; X, Y: Integer); override;
    procedure MouseMove(Shift: TShiftState; X, Y: Integer); override;
    procedure MouseUp(Button: TMouseButton; Shift: TShiftState; X, Y: Integer); override;
    procedure Click; override;
  published
    property Alignment: TAlignment read FAlignment write SetAlignment default taLeftJustify;
    property AutoSize: Boolean read FAutoSize write SetAutoSize default True;
    property FocusControl: TWinControl read FFocusControl write SetFocusControl;
    property ShowAccelChar: Boolean read FShowAccelChar write SetShowAccelChar default True;
    property Transparent: Boolean read GetTransparent write SetTransparent default False;
    property Layout: TTextLayout read FLayout write SetLayout default tlTop;
    property WordWrap: Boolean read FWordWrap write SetWordWrap default False;

    property ActiveColor: TColor read FActiveColor write SetActiveColor default clHighlightText;
    property DownClick: Boolean read FDownClick write SetDownClick default True;
    property DownColor: TColor read FDownColor write SetDownColor default clHighlightText;
    property ShadowOffsetX: Integer read FShadowOffsetX write SetShadowOffsetX default 2;
    property ShadowOffsetY: Integer read FShadowOffsetY write SetShadowOffsetY default 2;
    property ShadowColor: TColor read FShadowColor write SetShadowColor default clBtnShadow;

    property Align;
    property Caption;
    property Color;
    property DragCursor;
    property DragMode;
    property Enabled;
    property Font;
    property ParentColor;
    property ParentFont;
    property ParentShowHint;
    property PopupMenu;
    property ShowHint;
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
  RegisterComponents('By FADC', [TShadowLabel]);
end;

// --- TShadowLabel ------------------------------------------------------

constructor TShadowLabel.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);
  ControlStyle := ControlStyle + [csOpaque, csReplicatable];
  FAlignment := taLeftJustify;
  FAutoSize := True;
  FShowAccelChar := True;

  FDown := False;
  FActiveColor := clHighlightText;
  FDownClick := True;
  FDownColor := clHighlightText;
  FShadowOffsetX := 2;
  FShadowOffsetY := 2;
  FShadowColor := clBtnShadow;
  
  Font.Color := clWindowText;
end;

function TShadowLabel.GetLabelText: string;
begin
  Result := Caption;
end;

procedure TShadowLabel.DoDrawText(var Rect: TRect; Flags: Word);
var
  Text: string;
begin
  Text := GetLabelText;
  if (Flags and DT_CALCRECT <> 0) and ((Text = '') or FShowAccelChar and
    (Text[1] = '&') and (Text[2] = #0)) then Text := Text + ' ';
  if not FShowAccelChar then Flags := Flags or DT_NOPREFIX;
  Canvas.Font := Font;
  if FDownClick and FDown and FInClient then
  begin
    OffsetRect(Rect, FShadowOffsetX, FShadowOffsetY);
    Canvas.Font.Color := FDownColor;
    DrawText(Canvas.Handle, PChar(Text), Length(Text), Rect, Flags);
  end
  else
  begin
    OffsetRect(Rect, FShadowOffsetX, FShadowOffsetY);
    Canvas.Font.Color := FShadowColor;
    DrawText(Canvas.Handle, PChar(Text), Length(Text), Rect, Flags);
    OffsetRect(Rect, -FShadowOffsetX, -FShadowOffsetY);
    if not MouseInControl then
      Canvas.Font.Color := Font.Color
    else
      Canvas.Font.Color := FActiveColor;
    DrawText(Canvas.Handle, PChar(Text), Length(Text), Rect, Flags);
  end;
end;

procedure TShadowLabel.Paint;
const
  Alignments: array[TAlignment] of Word = (DT_LEFT, DT_RIGHT, DT_CENTER);
  WordWraps: array[Boolean] of Word = (0, DT_WORDBREAK);
var
  Rect: TRect;
  DrawStyle: Integer;
begin
  with Canvas do
  begin
    if not Transparent then
    begin
      Brush.Color := Self.Color;
      Brush.Style := bsSolid;
      FillRect(ClientRect);
    end;
    Brush.Style := bsClear;
    Rect := ClientRect;
    DrawStyle := DT_EXPANDTABS or WordWraps[FWordWrap] or Alignments[FAlignment];
    if FLayout <> tlTop then
    begin
      DoDrawText(Rect, DrawStyle or DT_CALCRECT);
      if FLayout = tlBottom then OffsetRect(Rect, 0, Height - Rect.Bottom)
      else OffsetRect(Rect, 0, (Height - Rect.Bottom) div 2);
    end;
    DoDrawText(Rect, DrawStyle);
  end;
end;

procedure TShadowLabel.Loaded;
begin
  inherited Loaded;
  AdjustBounds;
end;

procedure TShadowLabel.AdjustBounds;
const
  WordWraps: array[Boolean] of Word = (0, DT_WORDBREAK);
var
  DC: HDC;
  X: Integer;
  Rect: TRect;
begin
  if not (csReading in ComponentState) and FAutoSize then
  begin
    Rect := ClientRect;
    DC := GetDC(0);
    Canvas.Handle := DC;
    DoDrawText(Rect, (DT_EXPANDTABS or DT_CALCRECT) or WordWraps[FWordWrap]);
    Canvas.Handle := 0;
    ReleaseDC(0, DC);
    X := Left;
    if FAlignment = taRightJustify then
      Inc(X, Width - Rect.Right);
    SetBounds(X, Top, Rect.Right + FShadowOffsetX, Rect.Bottom + FShadowOffsetY);
  end;
end;

procedure TShadowLabel.SetAlignment(Value: TAlignment);
begin
  if FAlignment <> Value then
  begin
    FAlignment := Value;
    Invalidate;
  end;
end;

procedure TShadowLabel.SetAutoSize(Value: Boolean);
begin
  if FAutoSize <> Value then
  begin
    FAutoSize := Value;
    AdjustBounds;
  end;
end;

function TShadowLabel.GetTransparent: Boolean;
begin
  Result := not (csOpaque in ControlStyle);
end;

procedure TShadowLabel.SetFocusControl(Value: TWinControl);
begin
  FFocusControl := Value;
  if Value <> nil then Value.FreeNotification(Self);
end;

procedure TShadowLabel.SetShowAccelChar(Value: Boolean);
begin
  if FShowAccelChar <> Value then
  begin
    FShowAccelChar := Value;
    Invalidate;
  end;
end;

procedure TShadowLabel.SetTransparent(Value: Boolean);
begin
  if Transparent <> Value then
  begin
    if Value then
      ControlStyle := ControlStyle - [csOpaque]
    else
      ControlStyle := ControlStyle + [csOpaque];
    Invalidate;
  end;
end;

procedure TShadowLabel.SetLayout(Value: TTextLayout);
begin
  if FLayout <> Value then
  begin
    FLayout := Value;
    Invalidate;
  end;
end;

procedure TShadowLabel.SetWordWrap(Value: Boolean);
begin
  if FWordWrap <> Value then
  begin
    FWordWrap := Value;
    AdjustBounds;
    Invalidate;
  end;
end;

procedure TShadowLabel.Notification(AComponent: TComponent;
  Operation: TOperation);
begin
  inherited Notification(AComponent, Operation);
  if (Operation = opRemove) and (AComponent = FFocusControl) then
    FFocusControl := nil;
end;

procedure TShadowLabel.CMTextChanged(var Message: TMessage);
begin
  Invalidate;
  AdjustBounds;
end;

procedure TShadowLabel.CMFontChanged(var Message: TMessage);
begin
  inherited;
  AdjustBounds;
end;

procedure TShadowLabel.CMDialogChar(var Message: TCMDialogChar);
begin
  if (FFocusControl <> nil) and Enabled and ShowAccelChar and
    IsAccel(Message.CharCode, Caption) then
    with FFocusControl do
      if CanFocus then
      begin
        SetFocus;
        Message.Result := 1;
      end;
end;

procedure TShadowLabel.SetActiveColor(Value: TColor);
begin
  if FActiveColor <> Value then
  begin
    FActiveColor := Value;
    Invalidate;
  end;
end;

procedure TShadowLabel.SetDownClick(Value: Boolean);
begin
  if FDownClick <> Value then
  begin
    FDownClick := Value;
    Invalidate;
  end;
end;

procedure TShadowLabel.SetDownColor(Value: TColor);
begin
  if FDownColor <> Value then
  begin
    FDownColor := Value;
    Invalidate;
  end;
end;

procedure TShadowLabel.SetShadowColor(Value: TColor);
begin
  if FShadowColor <> Value then
  begin
    FShadowColor := Value;
    Invalidate;
  end;
end;

procedure TShadowLabel.SetShadowOffsetX(Value: Integer);
begin
  if FShadowOffsetX <> Value then
  begin
    FShadowOffsetX := Value;
    AdjustBounds;
    Invalidate;
  end;
end;

procedure TShadowLabel.SetShadowOffsetY(Value: Integer);
begin
  if FShadowOffsetY <> Value then
  begin
    FShadowOffsetY := Value;
    AdjustBounds;
    Invalidate;
  end;
end;

procedure TShadowLabel.CMMouseEnter(var Message: TMessage);
begin
  MouseInControl := True;
  if Enabled then
    Invalidate;
end;

procedure TShadowLabel.CMMouseLeave(var Message: TMessage);
begin
  MouseInControl := False;
  if Enabled then
    Invalidate;
end;

procedure TShadowLabel.CMEnabledChanged(var Message: TMessage);
begin
  if not enabled then
  begin
    MouseInControl := False;
    FDown := False;
    Invalidate;
  end;
end;

procedure TShadowLabel.MouseDown(Button: TMouseButton; Shift: TShiftState; X, Y: Integer);
begin
  if FDownClick and (Button = mbLeft) and Enabled then
  begin
    FDown := True;
    Invalidate;
  end;
  inherited MouseDown(Button, Shift, X, Y);
end;

procedure TShadowLabel.MouseMove(Shift: TShiftState; X, Y: Integer);
begin
  FInClient := (X >= 0) and (X < ClientWidth) and (Y >= 0) and (Y <= ClientHeight);
  inherited MouseMove(Shift, X, Y);
end;

procedure TShadowLabel.MouseUp(Button: TMouseButton; Shift: TShiftState; X, Y: Integer);
begin
  if FDownClick and (Button = mbLeft) and Enabled then
  begin
    FDown := False;
    Invalidate;
  end;
  inherited MouseUp(Button, Shift, X, Y);
end;

procedure TShadowLabel.Click;
begin
  FDown := False;
  Invalidate;
  inherited Click;
end;

end.

