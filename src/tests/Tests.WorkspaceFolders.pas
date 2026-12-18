{ Tests for the workspace folders and root URI of the initialize request
  (TInitialize.Process).

  Usage:
    testlsp --suite=TTestWorkspaceFolders
}
unit Tests.WorkspaceFolders;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, fpcunit, testregistry, fpjson, jsonparser,
  LSP.Messages, LSP.Streaming, LSP.General,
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

  { TTestWorkspaceFolders }

  TTestWorkspaceFolders = class(TTestCase)
  private
    FTransport: TTestTransport;
    FSavedSettings: TServerSettings;
    procedure Initialize(const aParams: String);
    function LogContains(const aText: String): Boolean;
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestWorkspaceFolderWithoutPath;
    procedure TestRootUriWithoutPath;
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

{ TTestWorkspaceFolders }

{ Runs the initialize request with aParams (members of its params object,
  besides processId, clientInfo and capabilities) }
procedure TTestWorkspaceFolders.Initialize(const aParams: String);
var
  JSON: TJSONData;
  Params: TLSPInitializeParams;
  Request: TInitialize;
  Response: TInitializeResult;
begin
  // with a clientInfo.version: ShowConfigStatus reads it unconditionally
  JSON := GetJSON(
    '{"processId": null, "clientInfo": {"name": "testlsp", "version": "1"},' +
    ' "capabilities": {}, ' + aParams + '}');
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

function TTestWorkspaceFolders.LogContains(const aText: String): Boolean;
var
  Line: String;
begin
  Result := False;
  for Line in FTransport.Diagnostics do
    if Pos(aText, Line) > 0 then
      exit(True);
end;

procedure TTestWorkspaceFolders.SetUp;
begin
  inherited SetUp;
  // initialize changes the global settings: restore them in TearDown
  FSavedSettings := TServerSettings.Create;
  FSavedSettings.Assign(ServerSettings);
  FTransport := TTestTransport.Create;
end;

procedure TTestWorkspaceFolders.TearDown;
begin
  FTransport.Free;
  ServerSettings.Assign(FSavedSettings);
  FSavedSettings.Free;
  inherited TearDown;
end;

{ A workspace folder URI without a path (file://ws: ws is read as the host)
  is skipped with a log line, not scanned as the file system root.
  The root is excluded too, so that without the check the test fails
  instead of scanning the whole disk. }
procedure TTestWorkspaceFolders.TestWorkspaceFolderWithoutPath;
begin
  Initialize(
    '"workspaceFolders": [{"uri": "file://ws", "name": "ws"}],' +
    ' "initializationOptions": {"excludeWorkspaceFolders": ["' + StringToJSONString(PathDelim) + '"],' +
    ' "documentSymbols": false, "workspaceSymbols": false}');

  AssertTrue('Log says the folder is not scanned',
    LogContains('Workspace folder file://ws has no path: not scanned'));
end;

{ A root URI without a path gives no project directory, with a log line }
procedure TTestWorkspaceFolders.TestRootUriWithoutPath;
begin
  Initialize(
    '"rootUri": "file://ws",' +
    ' "initializationOptions": {"documentSymbols": false, "workspaceSymbols": false}');

  AssertTrue('Log says the root URI has no path',
    LogContains('RootURI file://ws has no path: no project directory'));
end;

initialization
  RegisterTest(TTestWorkspaceFolders);

end.
