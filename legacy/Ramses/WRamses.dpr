program WRamses;

uses
  Forms,
  Main in 'Main.pas' {MainForm},
  Ramses in 'Ramses.pas',
  Programa in 'Programa.pas' {ProgramaForm},
  Dados in 'Dados.pas' {DadosForm},
  Sobre in 'Sobre.pas' {SobreForm},
  Codigos in 'Codigos.pas' {CodigosForm},
  SalvarTexto in 'SalvarTexto.pas' {SalvarTextoForm};

{$R *.RES}

begin
  Application.Initialize;
  Application.Title := 'Ramses';
  Application.CreateForm(TMainForm, MainForm);
  Application.CreateForm(TProgramaForm, ProgramaForm);
  Application.CreateForm(TDadosForm, DadosForm);
  Application.CreateForm(TSobreForm, SobreForm);
  Application.CreateForm(TCodigosForm, CodigosForm);
  Application.CreateForm(TSalvarTextoForm, SalvarTextoForm);
  Application.Run;
end.
