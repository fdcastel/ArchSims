unit SalvarTexto;

interface

uses
  Windows, Messages, SysUtils, Classes, Graphics, Controls, Forms, Dialogs,
  StdCtrls;

type
  TSalvarTextoForm = class(TForm)
    GrpPrograma: TGroupBox;
    LblInicioP: TLabel;
    LblFimP: TLabel;
    EditInicioP: TEdit;
    EditFimP: TEdit;
    GrpDados: TGroupBox;
    LblInicioD: TLabel;
    LblFimD: TLabel;
    EditInicioD: TEdit;
    EditFimD: TEdit;
    BtnOk: TButton;
    BtnCancel: TButton;
    LblInfo: TLabel;
    procedure FormShow(Sender: TObject);
    procedure FormCloseQuery(Sender: TObject; var CanClose: Boolean);
    procedure BtnCancelClick(Sender: TObject);
  private
    { Private declarations }
  public
    IniP, FimP, IniD, FimD: integer;
  end;

var
  SalvarTextoForm: TSalvarTextoForm;

implementation

uses Main;

{$R *.DFM}

procedure TSalvarTextoForm.FormShow(Sender: TObject);
begin
  IniP := 0;
  FimP := 127;
  IniD := 128;
  FimD := 255;

  EditInicioP.Text := CPU.IntToHexDec(IniP);
  EditFimP.Text := CPU.IntToHexDec(FimP);
  EditInicioD.Text := CPU.IntToHexDec(IniD);
  EditFimD.Text := CPU.IntToHexDec(FimD);

  LblInfo.Caption := '';
  EditInicioP.SetFocus;
end;

procedure TSalvarTextoForm.FormCloseQuery(Sender: TObject; var CanClose: Boolean);
begin
  try
    CanClose := False;
    IniP := CPU.HexDecToInt(EditInicioP.Text);
    if (0 <= IniP) and (IniP <= 255) then
    begin
      FimP := CPU.HexDecToInt(EditFimP.Text);
      if (0 <= FimP) and (FimP <= 255) then
      begin
        IniD := CPU.HexDecToInt(EditInicioD.Text);
        if (0 <= IniD) and (IniD <= 255) then
        begin
          FimD := CPU.HexDecToInt(EditFimD.Text);
          if (0 <= FimD) and (FimD <= 255) then
            CanClose := True
          else
          begin
            LblInfo.Caption := 'ERRO: Endereço final dos dados incorreto.';
            EditFimD.SetFocus;
          end;
        end
        else
        begin
          LblInfo.Caption := 'ERRO: Endereço inicial dos dados incorreto.';
          EditInicioD.SetFocus;
        end;
      end
      else
      begin
        LblInfo.Caption := 'ERRO: Endereço final do programa incorreto.';
        EditFimP.SetFocus;
      end;
    end
    else
    begin
      LblInfo.Caption := 'ERRO: Endereço inicial do programa incorreto.';
      EditInicioP.SetFocus;
    end;
  except
    CanClose := True;                  // Para Shutdown 
  end;
end;

procedure TSalvarTextoForm.BtnCancelClick(Sender: TObject);
begin
  FormShow(Sender);
end;

end.
