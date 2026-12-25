unit Led;

{$R LedImg.res}

interface

uses
  Windows, Classes, Graphics, Controls, Consts;

type
  TLed = class(TGraphicControl)
  private
    FPicture: TPicture;
    FMask: TPicture;
    FLit: Boolean;
    procedure SetLit(Value: Boolean);
  protected
    procedure Paint; override;
  public
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;
  published
    property Align;
    property DragCursor;
    property DragMode;
    property Enabled;
    property Lit: Boolean read FLit write SetLit default True;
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
  RegisterComponents('By FADC', [TLed]);
end;

constructor TLed.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);
  ControlStyle := ControlStyle + [csReplicatable] - [csOpaque];

  FPicture := TPicture.Create;
  FMask := TPicture.Create;
  FPicture.Bitmap.LoadFromResourceName(HInstance,'IMGLEDON');
  FMask.Bitmap.LoadFromResourceName(HInstance,'IMGMASK');

  FLit := True;
  Height := 15;
  Width := 15;
end;

destructor TLed.Destroy;
begin
  FMask.Free;
  FPicture.Free;
  inherited Destroy;
end;

procedure TLed.Paint;
begin
  with inherited Canvas do
  begin
    // Combina a imagem do canvas e do bitmap com AND
    CopyMode := srcAnd;
    Draw(0, 0, FMask.Graphic);
    // Combina a imagem do canvas e do bitmap com OR
    CopyMode := srcPaint;
    Draw(0, 0, FPicture.Graphic);
  end;
end;

procedure TLed.SetLit(Value: Boolean);
begin
  if FLit <> Value then
  begin
    FLit := Value;
    if FLit then
      FPicture.Bitmap.LoadFromResourceName(HInstance,'IMGLEDON')
    else
      FPicture.Bitmap.LoadFromResourceName(HInstance,'IMGLEDOFF');
    Invalidate;                        // Redesenha o componente
  end;
end;

end.

