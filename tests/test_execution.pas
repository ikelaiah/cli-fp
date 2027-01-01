unit Test_Execution;

{$mode objfpc}{$H+}{$J-}

interface

uses
  Classes, fpcunit, CLI.Application, Test_Support;

type
  TExecutionTests = class(TTestCase)
  private
    FApp: TCLIApplication;
    FOutput: TStringList;
    FRoot, FChild: TRecordingCommand;
    function Invoke(const Args: array of string): Integer;
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure RepeatedCommandDropsOmittedValue;
    procedure NestedCommandAndRootKeepSeparateValues;
    procedure ValidationFailureDoesNotPoisonRetry;
    procedure ParseFailureDiscardsPartialValuesOnRetry;
    procedure HelpSkipsDispatchAndAllowsNextCommand;
  end;

implementation

uses
  testregistry, CLI.Command;

procedure TExecutionTests.SetUp;
var
  Group: TGroupCommand;
begin
  FOutput := TStringList.Create;
  FRoot := TRecordingCommand.Create('', 'Default action');
  FRoot.AddStringParameter('-n', '--name', 'Name');
  FApp := TCLIApplication.Create('tool', '1.0', FRoot);

  Group := TGroupCommand.Create('repo', 'Repository commands');
  FChild := TRecordingCommand.Create('show', 'Show repository');
  FChild.AddStringParameter('-n', '--name', 'Name');
  FChild.AddIntegerParameter('-c', '--count', 'Count');
  Group.AddSubCommand(FChild);
  FApp.RegisterCommand(Group);
end;

procedure TExecutionTests.TearDown;
begin
  FApp.Free;
  FOutput.Free;
end;

function TExecutionTests.Invoke(const Args: array of string): Integer;
begin
  FOutput.Clear;
  Result := FApp.TestExecuteAndCapture(MakeArgs(Args), FOutput);
end;

procedure TExecutionTests.RepeatedCommandDropsOmittedValue;
begin
  AssertEquals(0, Invoke(['repo', 'show', '--name=Ada']));
  AssertEquals('Ada', FChild.LastName);
  AssertEquals(0, Invoke(['repo', 'show']));
  AssertEquals(2, FChild.ExecuteCount);
  AssertEquals('', FChild.LastName);
end;

procedure TExecutionTests.NestedCommandAndRootKeepSeparateValues;
begin
  AssertEquals(0, Invoke(['repo', 'show', '-n', 'child']));
  AssertEquals('child', FChild.LastName);
  AssertEquals(0, Invoke([]));
  AssertEquals('', FRoot.LastName);
  AssertEquals(0, Invoke(['--name', 'root']));
  AssertEquals('root', FRoot.LastName);
  AssertEquals(0, Invoke(['repo', 'show']));
  AssertEquals('', FChild.LastName);
  AssertEquals(2, FRoot.ExecuteCount);
  AssertEquals(2, FChild.ExecuteCount);
end;

procedure TExecutionTests.ValidationFailureDoesNotPoisonRetry;
begin
  AssertEquals(1, Invoke(['repo', 'show', '-n', 'invalid', '--count', 'many']));
  AssertTrue(Pos('must be an integer', FOutput.Text) > 0);
  AssertEquals(0, FChild.ExecuteCount);
  AssertEquals(0, Invoke(['repo', 'show', '--count', '2']));
  AssertEquals(1, FChild.ExecuteCount);
  AssertEquals('', FChild.LastName);
end;

procedure TExecutionTests.ParseFailureDiscardsPartialValuesOnRetry;
begin
  AssertEquals(1, Invoke(['repo', 'show', '--name=partial', '-c=3']));
  AssertTrue(Pos('takes a separate value', FOutput.Text) > 0);
  AssertEquals(0, FChild.ExecuteCount);
  AssertEquals(0, Invoke(['repo', 'show']));
  AssertEquals(1, FChild.ExecuteCount);
  AssertEquals('', FChild.LastName);
end;

procedure TExecutionTests.HelpSkipsDispatchAndAllowsNextCommand;
begin
  AssertEquals(0, Invoke(['repo', 'show', '--name', 'first']));
  AssertEquals(0, Invoke(['--help']));
  AssertTrue(Pos('Usage:', FOutput.Text) > 0);
  AssertEquals(1, FChild.ExecuteCount);
  AssertEquals(0, FRoot.ExecuteCount);
  AssertEquals(0, Invoke(['--name', 'next']));
  AssertEquals(1, FRoot.ExecuteCount);
  AssertEquals('next', FRoot.LastName);
end;

initialization
  RegisterTest(TExecutionTests);

end.
