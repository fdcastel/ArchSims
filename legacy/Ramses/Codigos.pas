unit Codigos;

interface

uses
  Windows, Messages, SysUtils, Classes, Graphics, Controls, Forms, Dialogs,
  StdCtrls, ExtCtrls;

type
  TCodigosForm = class(TForm)
    GrpRegs: TGroupBox;
    Label1: TLabel;
    Label2: TLabel;
    Label3: TLabel;
    Label7: TLabel;
    GrpModos: TGroupBox;
    Label4: TLabel;
    Label5: TLabel;
    Label6: TLabel;
    Label8: TLabel;
    Label9: TLabel;
    Label10: TLabel;
    Label11: TLabel;
    Label12: TLabel;
    LblNOP: TLabel;
    LblSTR: TLabel;
    LblLDR: TLabel;
    LblADD: TLabel;
    LblOR: TLabel;
    LblAND: TLabel;
    LblNOT: TLabel;
    LblSUB: TLabel;
    LblHLT: TLabel;
    LblC1: TLabel;
    LblC2: TLabel;
    LblC3: TLabel;
    LblC4: TLabel;
    LblC5: TLabel;
    LblC6: TLabel;
    LblC7: TLabel;
    LblC8: TLabel;
    LblC16: TLabel;
    Lblrend1: TLabel;
    Lblrend2: TLabel;
    Lblrend3: TLabel;
    Lblrend4: TLabel;
    Lblrend5: TLabel;
    Lblrend6: TLabel;
    LblC9: TLabel;
    LblJMP: TLabel;
    LblJN: TLabel;
    LblC10: TLabel;
    LblC11: TLabel;
    LblJZ: TLabel;
    LblC12: TLabel;
    LblJC: TLabel;
    LblC13: TLabel;
    LblJSR: TLabel;
    LblC14: TLabel;
    LblNEG: TLabel;
    LblC15: TLabel;
    LblSHR: TLabel;
    Lblr1: TLabel;
    Lblr2: TLabel;
    Lblr3: TLabel;
    Lblend1: TLabel;
    Lblend2: TLabel;
    Lblend3: TLabel;
    Lblend4: TLabel;
    Lblend5: TLabel;
    Bevel: TBevel;
    procedure FormCreate(Sender: TObject);
    procedure FormClose(Sender: TObject; var Action: TCloseAction);
  private
    { Private declarations }
  public
    { Public declarations }
  end;

var
  CodigosForm: TCodigosForm;

implementation

uses Main;

{$R *.DFM}

procedure TCodigosForm.FormCreate(Sender: TObject);
begin
  Left := MainForm.Left;
  Top := MainForm.Height + 2;
end;

procedure TCodigosForm.FormClose(Sender: TObject;
  var Action: TCloseAction);
begin
  MainForm.MnuVisualizarCodigos.Checked := False;
end;

end.
