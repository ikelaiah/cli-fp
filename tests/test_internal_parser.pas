unit Test_Internal_Parser;

{$mode objfpc}{$H+}{$J-}

interface

uses
  Classes, fpcunit, CLI.Interfaces;

type
  TParserTests = class(TTestCase)
  private
    FCommand: ICommand;
    FParams, FPositions, FTrace: TStringList;
    procedure Capture(const Text: string);
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure KeepsOrderedOccurrencesFromSelectedCommand;
    procedure VersionScanRespectsValueBoundaries;
    procedure SyntaxErrorKeepsOnlyParsedPrefix;
    procedure PasswordIsRedactedBeforeTracing;
  end;

implementation

uses
  testregistry, CLI.Command, CLI.Internal.Parser;

procedure TParserTests.SetUp;
var
  Cmd: TGroupCommand;
begin
  Cmd := TGroupCommand.Create('show', 'Show items');
  FCommand := Cmd;
  Cmd.AddStringParameter('-n', '--name', 'Name');
  Cmd.AddIntegerParameter('-c', '--count', 'Count');
  Cmd.AddPasswordParameter('-p', '--password', 'Password');
  FParams := TStringList.Create;
  FPositions := TStringList.Create;
  FTrace := TStringList.Create;
end;

procedure TParserTests.TearDown;
begin
  FTrace.Free;
  FPositions.Free;
  FParams.Free;
  FCommand := nil;
end;

procedure TParserTests.Capture(const Text: string);
begin
  FTrace.Add(Text);
end;

procedure TParserTests.KeepsOrderedOccurrencesFromSelectedCommand;
begin
  AssertEquals('', ParseOptions(FCommand,
    ['repo', 'show', '--name=A=B', '-n', 'Ada', '--name=', '-c', '-3'],
    2, FParams, FPositions));
  AssertEquals(4, FParams.Count);
  AssertEquals('--name=A=B', FParams[0]);
  AssertEquals('-n=Ada', FParams[1]);
  AssertEquals('--name=', FParams[2]);
  AssertEquals('-c=-3', FParams[3]);
end;

procedure TParserTests.VersionScanRespectsValueBoundaries;
begin
  AssertFalse(rqVersion = CommandRequest(FCommand, ['--name=--version'], 0));
  AssertTrue(rqVersion = CommandRequest(FCommand, ['-c', '-3', '-V'], 0));
  AssertTrue(rqVersion = CommandRequest(FCommand, ['--name', '--version'], 0));
  AssertTrue(rqVersion = CommandRequest(FCommand, ['--name=Ada', 'extra', '-v'], 0));
  AssertTrue(rqRun = CommandRequest(FCommand, ['--', '--help', '-v'], 0));
end;

procedure TParserTests.SyntaxErrorKeepsOnlyParsedPrefix;
begin
  FParams.Add('--name=old');
  AssertEquals('Short option "-n" takes a separate value; use "-n <value>"',
    ParseOptions(FCommand, ['-n', 'Ada', '-n=extra', '-c', '4'], 0, FParams, FPositions));
  AssertEquals(1, FParams.Count);
  AssertEquals('-n=Ada', FParams[0]);
end;

procedure TParserTests.PasswordIsRedactedBeforeTracing;
var
  Problem: string;
begin
  Problem := ParseOptions(FCommand, ['--password=dummy', '-p', 'dummy'],
    0, FParams, FPositions, @Capture);
  AssertEquals('', Problem);
  AssertEquals('--password=dummy', FParams[0]);
  AssertTrue(Pos('Processing argument 1:', FTrace.Text) > 0);
  AssertTrue(Pos('[REDACTED]', FTrace.Text) > 0);
  AssertEquals(0, Pos('dummy', FTrace.Text));

  Problem := ParseOptions(FCommand, ['-p=dummy'], 0, FParams, FPositions, @Capture);
  AssertEquals('Short option "-p" takes a separate value; use "-p <value>"', Problem);
  AssertEquals(0, Pos('dummy', FTrace.Text));
end;

initialization
  RegisterTest(TParserTests);

end.
