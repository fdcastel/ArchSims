unit Sobre;

interface

uses
  Windows, Messages, SysUtils, Classes, Graphics, Controls, Forms, Dialogs,
  ExtCtrls, StdCtrls, ShadowLabel, ShellApi, Bits, Led, Buttons;

type
  TSobreForm = class(TForm)
    Panel: TPanel;
    LblNeander: TLabel;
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
    SBBenchmark: TSpeedButton;
    TimerBench: TTimer;
    ImgIcone: TImage;
    procedure FormActivate(Sender: TObject);
    procedure FormClose(Sender: TObject; var Action: TCloseAction);
    procedure TimerTimer(Sender: TObject);
    procedure TimerBenchTimer(Sender: TObject);
    procedure SLClick(Sender: TObject);
    procedure BtnOkClick(Sender: TObject);
    procedure SBBenchmarkClick(Sender: TObject);
    procedure ImgIconeMouseDown(Sender: TObject; Button: TMouseButton; Shift: TShiftState; X, Y: Integer);
  private
    BitSobe: Boolean;
    CorSobe: Boolean;
    procedure DoNothing;
  public
    { Public declarations }
  end;

var
  SobreForm: TSobreForm;

implementation

uses Main, Programa, Dados, Codigos, Neander;

{$R *.DFM}

procedure TSobreForm.DoNothing;
begin
end;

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
  if SBBenchmark.Visible then
  begin                                // Exibiu o botao de benchmark
    repeat
      ImgIcone.Left := ImgIcone.Left - 4;
      Application.ProcessMessages;
    until ImgIcone.Left = 16;
    SBBenchmark.Visible := False;

    if not MainForm.InformaAtivo then
    begin                              // Rodou o benchmark
      MainForm.InformaAtivo := True;
      CPU.OnMemoryChanged := MainForm.NeanderMemoryChanged;
      CPU.OnInterrupt := MainForm.NeanderInterrupt;
      CPU.OnStop := MainForm.NeanderStop;
      CPU.OnStart := MainForm.NeanderStart;

      CPU.Memoria.Apagar(0, 255);
    end;
  end;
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

  B := GetBValue(LblNeander.Canvas.Font.Color);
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
  LblNeander.Canvas.Font.Color := RGB(0, 0, B);
  LblNeander.Canvas.TextOut(0, 0, LblNeander.Caption);
end;

procedure TSobreForm.TimerBenchTimer(Sender: TObject);
begin
  CPU.Stop;
  TimerBench.Enabled := False;

  MainForm.StatusBar.Panels[0].Text := IntToStr(CPU.Instrucoes) + ' instruções em 5 segundos. Média = ' + IntToStr(CPU.Instrucoes div 5) + ' IPS';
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

procedure TSobreForm.SBBenchmarkClick(Sender: TObject);
begin
  CPU.Memoria.Apagar(0, 255);
  MainForm.MnuExecZerarPCClick(Sender);
  CPU.Memoria[254] := 128;

  CPU.OnMemoryChanged := DoNothing;
  CPU.OnStart := DoNothing;
  CPU.OnStop := DoNothing;
  CPU.OnInterrupt := DoNothing;

  MainForm.InformaAtivo := False;
  MainForm.StatusBar.Font.Style := MainForm.StatusBar.Font.Style - [fsBold];
  MainForm.StatusBar.Panels[0].Text := 'Benchmarking...';

  TimerBench.Interval := 5000;
  TimerBench.Enabled := True;
  CPU.Start;
end;

procedure TSobreForm.ImgIconeMouseDown(Sender: TObject; Button: TMouseButton; Shift: TShiftState; X, Y: Integer);
begin
  if (Shift = [ssCtrl, ssShift, ssRight]) and (not SBBenchmark.Visible) and
     (not CPU.Running) and (CPU.AC = 250) and (CPU.PC = 220) and
     (CPU.Base = bDecimal) and (not CodigosForm.Visible) and
     (not ProgramaForm.Visible) and (not DadosForm.Visible) then
  begin
    if Bits.Value = 1 then
      Bits.Value := 3
    else if Bits.Value = 3 then
      Bits.Value := 7
    else if Bits.Value = 7 then
      Bits.Value := 15
    else if Bits.Value = 15 then
      Bits.Value := 31
    else if Bits.Value = 31 then
    begin
      Timer.Enabled := False;
      SBBenchMark.Visible := True;
      repeat
        ImgIcone.Left := ImgIcone.Left + 4;
        Application.ProcessMessages;
      until ImgIcone.Left = 176;
    end;
  end;
end;

end.
