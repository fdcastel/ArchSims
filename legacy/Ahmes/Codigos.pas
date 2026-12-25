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
    LblSUB: TLabel;
    LblSHR: TLabel;
    LblSHL: TLabel;
    LblROR: TLabel;
    LblROL: TLabel;
    LblHLT: TLabel;
    LblC1: TLabel;
    LblC2: TLabel;
    LblC3: TLabel;
    LblC4: TLabel;
    LblC5: TLabel;
    LblC6: TLabel;
    LblC7: TLabel;
    LblC8: TLabel;
    LblC9: TLabel;
    LblC10: TLabel;
    LblC11: TLabel;
    LblC12: TLabel;
    LblC13: TLabel;
    LblEND1: TLabel;
    LblEND2: TLabel;
    LblEND3: TLabel;
    LblEND4: TLabel;
    LblEND5: TLabel;
    LblEND6: TLabel;
    LblJMP: TLabel;
    LblJN: TLabel;
    LblJP: TLabel;
    LblJV: TLabel;
    LblJNV: TLabel;
    LblJZ: TLabel;
    LblJNZ: TLabel;
    LblJC: TLabel;
    LblJNC: TLabel;
    LblJB: TLabel;
    LblJNB: TLabel;
    LblC14: TLabel;
    LblC15: TLabel;
    LblC16: TLabel;
    LblC17: TLabel;
    LblC18: TLabel;
    LblC19: TLabel;
    LblC20: TLabel;
    LblC21: TLabel;
    LblC22: TLabel;
    LblC23: TLabel;
    LblC24: TLabel;
    LblEND7: TLabel;
    LblEND8: TLabel;
    LblEND9: TLabel;
    LblEND10: TLabel;
    LblEND11: TLabel;
    LblEND13: TLabel;
    LblEND14: TLabel;
    LblEND15: TLabel;
    LblEND16: TLabel;
    LblEND12: TLabel;
    LblEND17: TLabel;
    BevelSplit: TBevel;
    Bevel1: TBevel;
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
