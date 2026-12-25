unit Sobre;

interface

uses
  Windows, Messages, SysUtils, Classes, Graphics, Controls, Forms, Dialogs,
  ExtCtrls, StdCtrls, ShadowLabel, ShellApi, Bits, Led, Buttons;

type
  TSobreForm = class(TForm)
    Panel: TPanel;
    LblAhmes: TLabel;
    LblVersao: TLabel;
    LblData: TLabel;
    LblAutores: TLabel;
    BtnOk: TButton;
    LblVer: TLabel;
    LblWin32: TLabel;
    SLWeber: TShadowLabel;
    SLTaisy: TShadowLabel;
    SLFabio: TShadowLabel;
    Timer: TTimer;
    Bits: TBits;
    ImgIcone: TImage;
    procedure FormActivate(Sender: TObject);
    procedure FormClose(Sender: TObject; var Action: TCloseAction);
    procedure TimerTimer(Sender: TObject);
    procedure SLClick(Sender: TObject);
    procedure BtnOkClick(Sender: TObject);
  private
    BitSobe: Boolean;
    CorSobe: Boolean;
  public
    { Public declarations }
  end;

var
  SobreForm: TSobreForm;

implementation

{$R *.DFM}

// --- Eventos do Delphi -------------------------------------------------

procedure TSobreForm.FormActivate(Sender: TObject);
begin
  Bits.Value := 1;
  BitSobe := True;
  CorSobe := True;
  Timer.Enabled := True;
end;

procedure TSobreForm.FormClose(Sender: TObject; var Action: TCloseAction);
begin
  Timer.Enabled := False;
end;

procedure TSobreForm.TimerTimer(Sender: TObject);
var
  B: Byte;
begin
  if BitSobe then
  begin
    Bits.Value := Bits.Value shl 1;
    BitSobe := (Bits.Value and 512) <> 512;
  end
  else
  begin
    Bits.Value := Bits.Value shr 1;
    BitSobe := (Bits.Value and 1) = 1;
  end;

  B := GetBValue(LblAhmes.Canvas.Font.Color);
  if CorSobe then
  begin
    inc(B, 10);
    CorSobe := B < 192;
  end
  else
  begin
    dec(B, 10);
    CorSobe := B < 64;
  end;

  // Reescreve o texto ao inves de trocar a cor para evitar o refresh
  LblAhmes.Canvas.Font.Color := RGB(0, 0, B);
  LblAhmes.Canvas.TextOut(0, 0, LblAhmes.Caption);
end;

procedure TSobreForm.SLClick(Sender: TObject);
var
  email: string;
begin
  case (Sender as TShadowLabel).Tag of
    1: email := 'mailto:weber@inf.ufrgs.br';
    2: email := 'mailto:taisy@inf.ufrgs.br';
    3: email := 'mailto:fdcastel@inf.ufrgs.br';
  end;
  ShellExecute(0, Nil, PChar(email), Nil, Nil, SW_NORMAL);
end;

procedure TSobreForm.BtnOkClick(Sender: TObject);
begin
  Close;
end;

end.
