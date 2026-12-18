program testlsp;

{$mode objfpc}{$H+}

uses
  Classes, consoletestrunner, Tests.Basic, Tests.DocumentSymbol,
  Tests.SublimeProfile, Tests.SymbolPersistence, Tests.WorkspaceSymbol,
  Tests.Diagnostic, Tests.ScanExamples, Tests.Streaming, Tests.WorkspaceFolders;

type

  { TMyTestRunner }

  TMyTestRunner = class(TTestRunner)
  protected
  // override the protected methods of TTestRunner to customize its behavior
  end;

var
  Application: TMyTestRunner;

begin
  DefaultFormat:=fPlain;
  DefaultRunAllTests:=True;
  Application := TMyTestRunner.Create(nil);
  Application.Initialize;
  Application.Title := 'FPCUnit Console test runner';
  Application.Run;
  Application.Free;
end.
