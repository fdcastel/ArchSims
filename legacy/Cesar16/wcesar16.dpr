program WCesar16;

uses
  Forms,
  Cesar16 in 'Cesar16.pas',
  Dados in 'Dados.pas' {DadosForm},
  Main in 'Main.pas' {MainForm},
  Programa in 'Programa.pas' {ProgramaForm},
  Sobre in 'Sobre.pas' {SobreForm},
  Display in 'Display.pas' {DisplayForm},
  SalvarTexto in 'SalvarTexto.pas' {SalvarTextoForm};

{$R *.RES}

begin
  Application.Initialize;
  Application.Title := 'Cesar';
  Application.CreateForm(TMainForm, MainForm);
  Application.CreateForm(TDadosForm, DadosForm);
  Application.CreateForm(TProgramaForm, ProgramaForm);
  Application.CreateForm(TSobreForm, SobreForm);
  Application.CreateForm(TDisplayForm, DisplayForm);
  Application.CreateForm(TSalvarTextoForm, SalvarTextoForm);
  Application.Run;
end.
