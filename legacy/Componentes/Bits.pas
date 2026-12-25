unit Bits;

interface

uses
  Windows, Messages, SysUtils, Classes, Graphics, Controls, Forms, Dialogs, Math;

type
  TBits = class(TGraphicControl)
  private
    FLeds: Byte;
    FOffset: Byte;
    FSize: Byte;
    FValue: Longint;
    procedure SetLeds(Value: Byte);
    procedure SetOffset(Value: Byte);
    procedure SetSize(Value: Byte);
    procedure SetValue(Value: Longint);
  protected
    procedure Paint; override;
  public
    constructor Create(AOwner: TComponent); override;
  published
    property Leds: Byte read FLeds write SetLeds default 8;
    property Offset: Byte read FOffset write SetOffset default 1;
    property Size: Byte read FSize write SetSize default 5;
    property Value: Longint read FValue write SetValue default 0;

    property DragCursor;
    property DragMode;
    property OnDragDrop;
    property OnDragOver;
    property OnEndDrag;
    property OnMouseDown;
    property OnMouseMove;
    property OnMouseUp;
  end;

procedure Register;

implementation

procedure Register;
begin
  RegisterComponents('By FADC', [TBits]);
end;

constructor TBits.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);
  FLeds := 8;
  FOffset := 1;
  FSize := 5;
  FValue := 0;
  Height := 5;
  Width := 47;
end;

procedure TBits.Paint;
var
  i: byte;
begin
  for i := 0 to FLeds - 1 do
  begin
    if (FValue and Trunc(IntPower(2, FLeds - i - 1))) <> 0 then
      Canvas.Brush.Color := clLime
    else
      Canvas.Brush.Color := clGreen;
    Canvas.Ellipse(i * (FSize + FOffset), 0, i * (FSize + FOffset) + FSize, FSize);
  end;
end;

procedure TBits.SetLeds(Value: Byte);
begin
  if FLeds <> Value then
  begin
    if Value > 31 then
      Value := 31;
    FLeds := Value;
    Invalidate;
  end;
end;

procedure TBits.SetOffset(Value: Byte);
begin
  if FOffset <> Value then
  begin
    FOffset := Value;
    Invalidate;
  end;
end;

procedure TBits.SetSize(Value: Byte);
begin
  if FSize <> Value then
  begin
    FSize := Value;
    Invalidate;
  end;
end;

procedure TBits.SetValue(Value: Longint);
begin
  if FValue <> Value then
  begin
    FValue := Value;
    Invalidate;
  end;
end;

end.
