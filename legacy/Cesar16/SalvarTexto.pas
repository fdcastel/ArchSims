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

uses Cesar16;

{$R *.DFM}

procedure TSalvarTextoForm.FormShow(Sender: TObject);
begin
  IniP := 0;
  FimP := 1023;
  IniD := 65000;
  FimD := 65535;

  EditInicioP.Text := Formata(IniP);
  EditFimP.Text := Formata(FimP);
  EditInicioD.Text := Formata(IniD);
  EditFimD.Text := Formata(FimD);

  LblInfo.Caption := '';
  EditInicioP.SetFocus;
end;

procedure TSalvarTextoForm.FormCloseQuery(Sender: TObject; var CanClose: Boolean);
begin
  try
    CanClose := False;
    IniP := Valor(EditInicioP.Text);
    if (0 <= IniP) and (IniP <= 65535) then
    begin
      FimP := Valor(EditFimP.Text);
      if (0 <= FimP) and (FimP <= 65535) then
      begin
        IniD := Valor(EditInicioD.Text);
        if (0 <= IniD) and (IniD <= 65535) then
        begin
          FimD := Valor(EditFimD.Text);
          if (0 <= FimD) and (FimD <= 65535) then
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
      LblInfo.Caption := 'ERRO: Endereço incial do programa incorreto.';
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
