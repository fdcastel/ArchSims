program WNeander;

uses
  Forms,
  Main in 'Main.pas' {MainForm},
  Neander in 'Neander.pas',
  Codigos in 'Codigos.pas' {CodigosForm},
  Sobre in 'Sobre.pas' {SobreForm},
  Programa in 'Programa.pas' {ProgramaForm},
  Dados in 'Dados.pas' {DadosForm},
  SalvarTexto in 'SalvarTexto.pas' {SalvarTextoForm};

{$R *.RES}

begin
  Application.Initialize;
  Application.Title := 'Neander';
  Application.CreateForm(TMainForm, MainForm);
  Application.CreateForm(TCodigosForm, CodigosForm);
  Application.CreateForm(TSobreForm, SobreForm);
  Application.CreateForm(TProgramaForm, ProgramaForm);
  Application.CreateForm(TDadosForm, DadosForm);
  Application.CreateForm(TSalvarTextoForm, SalvarTextoForm);
  Application.Run;
end.
