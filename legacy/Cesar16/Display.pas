unit Display;

interface

uses
  Windows, Messages, SysUtils, Classes, Graphics, Controls, Forms, Dialogs,
  CoolLcd, ExtCtrls;

type
  TDisplayForm = class(TForm)
    Bevel_1: TBevel;
    Bevel_2: TBevel;
    Bevel_3: TBevel;
    procedure FormCreate(Sender: TObject);
    procedure FormDestroy(Sender: TObject);
  private
    { Private declarations }
    procedure WMNCHitTest(var M: TWMNCHitTest); message WM_NCHitTest;
  public
    { Public declarations }
    aLCD: array[0..35] of TCoolLcd;
  end;

var
  DisplayForm: TDisplayForm;

implementation

uses Main, Cesar16, Programa, Dados;

{$R *.DFM}

procedure TDisplayForm.WMNCHitTest(var M: TWMNCHitTest);
begin
  inherited;
  if (M.Result = htClient) then
    M.Result := htCaption;
end;

{ --- Eventos do Delphi -------------------------------------------------- }

procedure TDisplayForm.FormCreate(Sender: TObject);
var
  i: integer;
begin
  Top := MainForm.Top + MainForm.Height + 2;
  Left := ProgramaForm.Left;

  for i := 0 to 35 do
  begin
    aLCD[i] := TCoolLcd.Create(Self);
    aLCD[i].Parent := Self;
    aLCD[i].Left := 4 + i * 20;
    aLCD[i].Top := 4;
    aLCD[i].Width := 21;
    aLCD[i].Value := ' ';
    aLCD[i].Places := 1;
    aLCD[i].Transparent := True;
  end;
end;

procedure TDisplayForm.FormDestroy(Sender: TObject);
var
  i: integer;
begin
  for i := 35 downto 0 do
    aLCD[i].Free;
end;

end.
