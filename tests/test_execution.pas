unit Test_Execution;

{$mode objfpc}{$H+}{$J-}

interface

uses
  Classes, fpcunit, CLI.Application, Test_Support;

type
  TExecutionTests = class(TTestCase)
  private
    FApp: TTestApplication;
    FOutput, FErrors: TStringList;
    FRoot, FChild: TRecordingCommand;
    function Invoke(const Args: array of string): Integer;
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure NestedRunKeepsContextAndStreamsSeparate;
    procedure HelpAliasesSkipValidationAtEveryScope;
    procedure ScriptWarningGoesToStderr;
    procedure RetainedContextOutlivesApplication;
    procedure HandlerExceptionAllowsRetry;
    procedure RepeatedCommandDropsOmittedValue;
    procedure NestedCommandAndRootKeepSeparateValues;
    procedure ValidationFailureDoesNotPoisonRetry;
    procedure ParseFailureDiscardsPartialValuesOnRetry;
    procedure HelpSkipsDispatchAndAllowsNextCommand;
  end;

implementation

uses
  SysUtils, testregistry, CLI.Interfaces, CLI.Command, CLI.Errors;

type
  TNestedRunCommand = class(TBaseCommand)
    App: TTestApplication;
    InnerOutput, InnerErrors: TStringList;
    function Execute(const Context: IExecutionContext): Integer; override;
  end;

  TFailingCommand = class(TBaseCommand)
    function Execute(const Context: IExecutionContext): Integer; override;
  end;

function TNestedRunCommand.Execute(const Context: IExecutionContext): Integer;
var
  Value: string;
begin
  Result := App.RunCaptured(['repo', 'show', '--name=inner', '--count=bad'],
    InnerOutput, InnerErrors);
  if (Result <> 1) or not Context.TryGetOption('--name', Value) or
     (Value <> 'outer') then
    Exit(2);
  raise Exception.Create('outer failure');
end;

procedure TExecutionTests.NestedRunKeepsContextAndStreamsSeparate;
var
  Cmd: TNestedRunCommand;
begin
  Cmd := TNestedRunCommand.Create('reenter', 'Invoke another command');
  Cmd.AddStringParameter('-n', '--name', 'Name');
  FApp.RegisterCommand(Cmd);
  Cmd.App := FApp;
  Cmd.InnerOutput := TStringList.Create;
  Cmd.InnerErrors := TStringList.Create;
  try
    FApp.DebugMode := True;
    AssertEquals(1, Invoke(['reenter', '--name=outer']));
    AssertTrue(Pos('outer', FOutput.Text) > 0);
    AssertEquals(0, Pos('inner', FOutput.Text));
    AssertTrue(Pos('outer failure', FErrors.Text) > 0);
    AssertEquals(0, Pos('integer', FErrors.Text));
    AssertTrue(Pos('inner', Cmd.InnerOutput.Text) > 0);
    AssertTrue(Pos('must be an integer', Cmd.InnerErrors.Text) > 0);
    AssertEquals(0, Pos('outer', Cmd.InnerErrors.Text));
    AssertEquals(0, FChild.ExecuteCount);
  finally
    Cmd.InnerErrors.Free;
    Cmd.InnerOutput.Free;
  end;
end;

procedure TExecutionTests.HelpAliasesSkipValidationAtEveryScope;
begin
  AssertEquals(0, Invoke(['-H']));
  AssertTrue(Pos('Usage:', FOutput.Text) > 0);
  AssertEquals(0, Invoke(['repo', '--HELP']));
  AssertTrue(Pos('Repository commands', FOutput.Text) > 0);
  AssertEquals(0, Invoke(['repo', 'show', '--count=bad', '--HeLp']));
  AssertTrue(Pos('Show repository', FOutput.Text) > 0);
  AssertEquals('', FErrors.Text);
  AssertEquals(0, FChild.ExecuteCount);
  AssertEquals(0, FRoot.ExecuteCount);
  AssertEquals(0, Invoke(['repo', 'show', '--help=false']));
  AssertTrue(Pos('Usage:', FOutput.Text) > 0);
  AssertEquals(0, FChild.ExecuteCount);
  AssertEquals(0, Invoke(['--name=--help']));
  AssertEquals('--help', FRoot.LastName);
end;

procedure TExecutionTests.ScriptWarningGoesToStderr;
begin
  AssertEquals(0, Invoke(['--completion-file', '.bashrc']));
  AssertEquals('#!/bin/bash', FOutput[0]);
  AssertEquals(0, Pos('Warning:', FOutput.Text));
  AssertTrue(Pos('Warning:', FErrors.Text) > 0);
  AssertEquals(0, Pos('#!/bin/bash', FErrors.Text));
  AssertEquals(0, Invoke(['--version']));
  AssertEquals('', FErrors.Text);
end;

function TFailingCommand.Execute(const Context: IExecutionContext): Integer;
begin
  Result := 0;
  raise ECommandExecutionException.Create('handler failure');
end;

procedure TExecutionTests.SetUp;
var
  Group: TGroupCommand;
begin
  FOutput := TStringList.Create;
  FErrors := TStringList.Create;
  FRoot := TRecordingCommand.Create('', 'Default action');
  FRoot.AddStringParameter('-n', '--name', 'Name');
  FApp := TTestApplication.Create('tool', '1.0', FRoot);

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
  FErrors.Free;
end;

function TExecutionTests.Invoke(const Args: array of string): Integer;
begin
  FOutput.Clear;
  FErrors.Clear;
  Result := FApp.RunCaptured(Args, FOutput, FErrors);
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
  AssertTrue(Pos('must be an integer', FErrors.Text) > 0);
  AssertEquals(0, FChild.ExecuteCount);
  AssertEquals(0, Invoke(['repo', 'show', '--count', '2']));
  AssertEquals(1, FChild.ExecuteCount);
  AssertEquals('', FChild.LastName);
end;

procedure TExecutionTests.ParseFailureDiscardsPartialValuesOnRetry;
begin
  AssertEquals(1, Invoke(['repo', 'show', '--name=partial', '-c=3']));
  AssertTrue(Pos('takes a separate value', FErrors.Text) > 0);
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

procedure TExecutionTests.RetainedContextOutlivesApplication;
var
  App: ICLIApplication;
  Saved: IExecutionContext;
  Value: string;
begin
  App := FApp;
  FApp := nil;  // App now owns the application
  AssertEquals(0, App.Run(['repo', 'show', '-n', 'Ada']));
  Saved := FChild.LastContext;
  AssertEquals(0, App.Run(['repo', 'show', '--name=Grace']));
  AssertEquals('Grace', FChild.LastName);
  App := nil;
  AssertTrue(Saved.TryGetOption('--NAME', Value));
  AssertEquals('Ada', Value);
  AssertEquals(0, Saved.ArgumentCount);
  try
    Saved.ArgumentAt(0);
    Fail('Expected an out-of-range argument error');
  except
    on E: ERangeError do AssertTrue(E.Message <> '');
  end;
end;

procedure TExecutionTests.HandlerExceptionAllowsRetry;
begin
  FApp.RegisterCommand(TFailingCommand.Create('fail', 'Raise an exception'));
  AssertEquals(1, Invoke(['fail']));
  AssertTrue(Pos('handler failure', FErrors.Text) > 0);
  AssertEquals(0, Invoke(['--name', 'next']));
  AssertEquals('next', FRoot.LastName);
end;

initialization
  RegisterTest(TExecutionTests);

end.
