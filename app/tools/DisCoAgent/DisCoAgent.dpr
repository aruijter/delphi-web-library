program DisCoAgent;

uses
  Vcl.Forms,
  fMain in 'Forms\fMain.pas' {MainForm},
  DiscoAgent.Main in 'Units\DiscoAgent.Main.pas',
  DiscoAgent.Types in 'Units\DiscoAgent.Types.pas',
  DiscoAgent.Consts in 'Units\DiscoAgent.Consts.pas';

{$R *.res}

begin
  Application.Initialize;
  Application.MainFormOnTaskbar := True;
  Application.CreateForm(TMainForm, MainForm);
  Application.Run;
end.
