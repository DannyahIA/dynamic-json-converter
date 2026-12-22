{ Delphi-only VCL example. The library itself (../../src) is dual-compiler;
  only this form is VCL. Add ../../src to the project search path. }
program VclExample;

uses
  Vcl.Forms,
  MainForm in 'MainForm.pas' {FormMain};

{$R *.res}

begin
  Application.Initialize;
  Application.MainFormOnTaskbar := True;
  Application.CreateForm(TFormMain, FormMain);
  Application.Run;
end.
