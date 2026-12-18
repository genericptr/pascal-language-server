{ Tests for the initialize request (TInitialize.Process).

  Usage:
    testlsp --suite=TTestInitialize
}
unit Tests.Initialize;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, fpcunit, testregistry, fpjson, jsonparser,
  CodeToolManager, LazFileUtils,
  LSP.Messages, LSP.Streaming, LSP.Basic, LSP.General,
  PasLS.General, PasLS.Settings;

type

  { TTestTransport
    Collects the diagnostics (log lines) the server sends. }

  TTestTransport = class(TMessageTransport)
  private
    FDiagnostics: TStringList;
  protected
    procedure DoSendMessage(aMessage: TJSONData); override;
    procedure DoSendDiagnostic(const aMessage: UTF8String); override;
  public
    constructor Create;
    destructor Destroy; override;
    property Diagnostics: TStringList read FDiagnostics;
  end;

  { TTestInitialize }

  TTestInitialize = class(TTestCase)
  private
    FRootDir: String;
    FCreated: TStringList;
    FTransport: TTestTransport;
    FSavedSettings: TServerSettings;
    procedure CreateFile(const aFileName, aContent: String);
    procedure Initialize(const aOptions: String);
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestRootMacroInFPCOptions;
    procedure TestRootMacroInProgram;
  end;

implementation

{ TTestTransport }

constructor TTestTransport.Create;
begin
  inherited Create;
  FDiagnostics := TStringList.Create;
end;

destructor TTestTransport.Destroy;
begin
  FDiagnostics.Free;
  inherited Destroy;
end;

procedure TTestTransport.DoSendMessage(aMessage: TJSONData);
begin
  // not needed by these tests
end;

procedure TTestTransport.DoSendDiagnostic(const aMessage: UTF8String);
begin
  FDiagnostics.Add(aMessage);
end;

{ TTestInitialize }

{ Creates aFileName (and its folder), to be deleted in TearDown }
procedure TTestInitialize.CreateFile(const aFileName, aContent: String);
var
  F: TextFile;
begin
  if not DirectoryExists(ExtractFileDir(aFileName)) then
    begin
      ForceDirectories(ExtractFileDir(aFileName));
      FCreated.Add(ExtractFileDir(aFileName));
    end;
  FCreated.Add(aFileName);
  AssignFile(F, aFileName);
  try
    Rewrite(F);
    Write(F, aContent);
  finally
    CloseFile(F);
  end;
end;

{ Runs the initialize request for the project folder FRootDir, with the
  initializationOptions aOptions (a JSON object's members) }
procedure TTestInitialize.Initialize(const aOptions: String);
var
  JSON: TJSONData;
  Params: TLSPInitializeParams;
  Request: TInitialize;
  Response: TInitializeResult;
begin
  // with a clientInfo.version: ShowConfigStatus reads it unconditionally
  JSON := GetJSON(
    '{"processId": null, "clientInfo": {"name": "testlsp", "version": "1"},' +
    ' "rootUri": "' + PathToURI(FRootDir) + '", "capabilities": {},' +
    ' "initializationOptions": {' + aOptions + '}}');
  Params := nil;
  Request := nil;
  Response := nil;
  try
    Params := specialize TLSPStreaming<TLSPInitializeParams>.ToObject(JSON);
    Request := TInitialize.Create(nil);
    Request.Transport := FTransport;
    Response := Request.Process(Params);
  finally
    Response.Free;
    Request.Free;
    Params.Free;
    JSON.Free;
  end;
end;

procedure TTestInitialize.SetUp;
begin
  inherited SetUp;
  // initialize changes the global settings: restore them in TearDown
  FSavedSettings := TServerSettings.Create;
  FSavedSettings.Assign(ServerSettings);
  FTransport := TTestTransport.Create;
  FCreated := TStringList.Create;
  // a folder per test: CodeTools caches what it found in a folder
  FRootDir := GetTempFileName('', 'pasls-' + TestName);
  ForceDirectories(FRootDir);
  // resolve symlinks (macOS: /var is /private/var), as the server's own paths are
  FRootDir := GetPhysicalFilename(FRootDir, pfeOriginal);
end;

procedure TTestInitialize.TearDown;
var
  I: Integer;
begin
  // delete the files and folders created, the last first
  for I := FCreated.Count - 1 downto 0 do
    if DirectoryExists(FCreated[I]) then
      RemoveDir(FCreated[I])
    else
      DeleteFile(FCreated[I]);
  RemoveDir(FRootDir);
  FCreated.Free;
  FTransport.Free;
  ServerSettings.Assign(FSavedSettings);
  FSavedSettings.Free;
  inherited TearDown;
end;

{ $(root) in fpcOptions must be expanded before the unit search path is built
  from them: a unit in $(root)/units has to be found }
procedure TTestInitialize.TestRootMacroInFPCOptions;
var
  UnitsDir, UnitPath, SearchedUnit, InFileName: String;
begin
  UnitsDir := FRootDir + PathDelim + 'units';
  CreateFile(UnitsDir + PathDelim + 'rootmacrounit.pas',
    'unit RootMacroUnit;' + LineEnding +
    'interface' + LineEnding +
    'implementation' + LineEnding +
    'end.' + LineEnding);

  Initialize('"fpcOptions": ["' + StringToJSONString('-Fu$(root)' + PathDelim + 'units') + '"],' +
    ' "documentSymbols": false, "workspaceSymbols": false');

  UnitPath := CodeToolBoss.GetUnitPathForDirectory(FRootDir);
  AssertTrue('Unit path has no unexpanded $(root): ' + UnitPath, Pos('$(root)', UnitPath) = 0);
  SearchedUnit := 'RootMacroUnit';
  InFileName := '';
  AssertEquals('Unit in $(root)/units is found',
    UnitsDir + PathDelim + 'rootmacrounit.pas',
    CodeToolBoss.DirectoryCachePool.FindUnitSourceInCompletePath(FRootDir, SearchedUnit, InFileName));
end;

{ $(root) in program must be expanded before the program's project is
  configured: the project's folder has to get its search path }
procedure TTestInitialize.TestRootMacroInProgram;
var
  AppDir, UnitPath: String;
begin
  AppDir := FRootDir + PathDelim + 'app';
  CreateFile(AppDir + PathDelim + 'rootmacro.lpr',
    'program RootMacro;' + LineEnding +
    'begin' + LineEnding +
    'end.' + LineEnding);
  CreateFile(AppDir + PathDelim + 'rootmacro.lpi',
    '<?xml version="1.0"?>' + LineEnding +
    '<CONFIG>' + LineEnding +
    '  <ProjectOptions/>' + LineEnding +
    '</CONFIG>' + LineEnding);

  Initialize('"program": "' + StringToJSONString('$(root)' + PathDelim + 'app' + PathDelim + 'rootmacro.lpr') + '",' +
    ' "documentSymbols": false, "workspaceSymbols": false');

  AssertEquals('program is expanded', AppDir + PathDelim + 'rootmacro.lpr', ServerSettings.&program);
  UnitPath := CodeToolBoss.GetUnitPathForDirectory(AppDir);
  AssertTrue('Project folder ' + AppDir + ' is in its unit path: ' + UnitPath, Pos(AppDir, UnitPath) > 0);
end;

initialization
  RegisterTest(TTestInitialize);

end.
