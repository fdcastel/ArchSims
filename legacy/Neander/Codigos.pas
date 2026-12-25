unit Codigos;

interface

uses
  Windows, Messages, SysUtils, Classes, Graphics, Controls, Forms, Dialogs,
  ExtCtrls, StdCtrls;

type
  TCodigosForm = class(TForm)
    LblNOP: TLabel;
    LblSTA: TLabel;
    LblLDA: TLabel;
    LblADD: TLabel;
    LblOR: TLabel;
    LblAND: TLabel;
    LblNOT: TLabel;
    LblHLT: TLabel;
    LblC1: TLabel;
    LblC2: TLabel;
    LblC3: TLabel;
    LblC4: TLabel;
    LblC5: TLabel;
    LblC6: TLabel;
    LblC7: TLabel;
    LblC11: TLabel;
    LblEND1: TLabel;
    LblEND2: TLabel;
    LblEND3: TLabel;
    LblEND4: TLabel;
    LblEND5: TLabel;
    LblJMP: TLabel;
    LblC8: TLabel;
    LblEND6: TLabel;
    LblJN: TLabel;
    LblC9: TLabel;
    LblEND7: TLabel;
    LblJZ: TLabel;
    LblC10: TLabel;
    LblEND8: TLabel;
    Bevel1: TBevel;
    Bevel2: TBevel;
    procedure FormKeyDown(Sender: TObject; var Key: Word;
      Shift: TShiftState);
    procedure FormClose(Sender: TObject; var Action: TCloseAction);
  private
    { Private declarations }
  public
    { Public declarations }
  end;

var
  CodigosForm: TCodigosForm;

implementation

uses Programa, Dados, Main;

{$R *.DFM}

procedure TCodigosForm.FormKeyDown(Sender: TObject; var Key: Word; Shift: TShiftState);
begin
  if (ssCtrl in Shift) and (Key = vk_Tab) then
    ProgramaForm.Show;
end;

procedure TCodigosForm.FormClose(Sender: TObject; var Action: TCloseAction);
begin
  MainForm.MnuVisualizarCodigos.Checked := False;
end;

end.
