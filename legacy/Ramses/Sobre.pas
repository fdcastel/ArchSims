unit Sobre;

interface

uses
  Windows, Messages, SysUtils, Classes, Graphics, Controls, Forms, Dialogs,
  ExtCtrls, StdCtrls, ShadowLabel, ShellApi;

type
  TSobreForm = class(TForm)
    Panel: TPanel;
    LblRamses: TLabel;
    LblVersao: TLabel;
    ImgIconRAMSES: TImage;
    LblData: TLabel;
    LblAutores: TLabel;
    SLWeber: TShadowLabel;
    SLTaisy: TShadowLabel;
    BtnOk: TButton;
    LblVer: TLabel;
    SLFabio: TShadowLabel;
    LblWin32: TLabel;
    procedure BtnOkClick(Sender: TObject);
    procedure SLClick(Sender: TObject);
  private
    { Private declarations }
  public
    { Public declarations }
  end;

var
  SobreForm: TSobreForm;

implementation

{$R *.DFM}

procedure TSobreForm.BtnOkClick(Sender: TObject);
begin
  Close;
end;

procedure TSobreForm.SLClick(Sender: TObject);
var
  email: string;
begin
  case (Sender as TShadowLabel).Tag of
    1: email := 'mailto:weber@inf.ufrgs.br';
    2: email := 'mailto:taisy@inf.ufrgs.br';
    3: email := 'mailto:fdcastel@aton.inf.ufrgs.br';
  end;
  ShellExecute(0, Nil, PChar(email), Nil, Nil, SW_NORMAL);
end;

end.
