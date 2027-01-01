unit Test_Commands;

{$mode objfpc}{$H+}{$J-}

interface

uses
  fpcunit;

type
  TCommandTests = class(TTestCase)
  published
    procedure Test_2_1_CreateCommand;
    procedure Test_2_2_CommandProperties;
    procedure Test_2_3_SubCommands;
    procedure Test_2_4_CommandExecution;
    procedure Test_2_5_CommandHierarchy;
    procedure Test_2_6_InterfaceOnlyCommandExecution;
    procedure Test_7_1_CreateApplicationWithRootCommand;
    procedure Test_7_2_ExecuteRootCommandWithoutArguments;
    procedure Test_7_3_ExecuteRootCommandWithParameters;
    procedure Test_7_4_NamedCommandTakesPrecedence;
    procedure Test_7_5_GlobalHelpDoesNotExecuteRoot;
    procedure Test_7_6_InvalidRootParameterDoesNotExecute;
    procedure Test_7_8_NoRootPreservesEmptyArgumentBehavior;
    procedure Test_9_5_InvalidSubcommandTrees;
    procedure Test_10_3_VersionFlagsAtAllScopes;
  end;

implementation

uses
  Classes, SysUtils, testregistry, CLI.Interfaces, CLI.Application, CLI.Command,
  Test_Support;

type
  { ICommand implementation that deliberately does not inherit TBaseCommand. }
  TInterfaceOnlyCommand = class(TInterfacedObject, ICommand)
  private
    FExecuteCount: Integer;
  public
    function GetArguments: specialize TArray<TArgumentSpec>;
    function GetName: string;
    function GetDescription: string;
    function GetParameters: specialize TArray<ICommandParameter>;
    function GetSubCommands: specialize TArray<ICommand>;
    function Execute(const Context: IExecutionContext): Integer;
    property ExecuteCount: Integer read FExecuteCount;
  end;

function TInterfaceOnlyCommand.GetArguments: specialize TArray<TArgumentSpec>;
begin
  Result := nil;
end;

function TInterfaceOnlyCommand.GetName: string;
begin
  Result := 'standalone';
end;

function TInterfaceOnlyCommand.GetDescription: string;
begin
  Result := 'Interface-only command';
end;

function TInterfaceOnlyCommand.GetParameters: specialize TArray<ICommandParameter>;
begin
  Result := nil;
end;

function TInterfaceOnlyCommand.GetSubCommands: specialize TArray<ICommand>;
begin
  Result := nil;
end;

function TInterfaceOnlyCommand.Execute(const Context: IExecutionContext): Integer;
begin
  Inc(FExecuteCount);
  if Context = nil then Exit(1);
  Result := 23;
end;

procedure TCommandTests.Test_2_1_CreateCommand;
var
  Cmd: TTestCommand;
begin
  Cmd := TTestCommand.Create('test', 'Test command');
  try
    AssertEquals('Command name should match', 'test', Cmd.Name);
    AssertEquals('Command description should match', 'Test command', Cmd.Description);
  finally
    Cmd.Free;
  end;
end;

procedure TCommandTests.Test_2_2_CommandProperties;
var
  Cmd: TTestCommand;
begin
  Cmd := TTestCommand.Create('test', 'Test command');
  try
    Cmd.AddStringParameter('-t', '--test', 'Test parameter', False, '');
    AssertEquals('Should have one parameter', 1, Length(Cmd.Parameters));
  finally
    Cmd.Free;
  end;
end;

procedure TCommandTests.Test_2_3_SubCommands;
var
  MainCmd, SubCmd: TTestCommand;
begin
  MainCmd := TTestCommand.Create('main', 'Main command');
  SubCmd := TTestCommand.Create('sub', 'Sub command');
  try
    MainCmd.AddSubCommand(SubCmd);
    AssertEquals('Should have one subcommand', 1, Length(MainCmd.SubCommands));
  finally
    MainCmd.Free;
  end;
end;

type
  TFakeContext = class(TInterfacedObject, IExecutionContext)
    function TryGetOption(const Flag: string; out Value: string): Boolean;
    function ArgumentCount: Integer;
    function ArgumentAt(Index: Integer): string;
  end;

function TFakeContext.TryGetOption(const Flag: string; out Value: string): Boolean;
begin
  Result := Flag = '--name';
  if Result then Value := 'Ada' else Value := '';
end;

function TFakeContext.ArgumentCount: Integer;
begin
  Result := 0;
end;

function TFakeContext.ArgumentAt(Index: Integer): string;
begin
  Result := '';
  raise ERangeError.Create('No arguments');
end;

procedure TCommandTests.Test_2_4_CommandExecution;
var
  Cmd: TRecordingCommand;
begin
  Cmd := TRecordingCommand.Create('test', 'Test command');
  try
    AssertEquals('Command should execute successfully', 0, Cmd.Execute(TFakeContext.Create));
    AssertEquals('Ada', Cmd.LastName);
  finally
    Cmd.Free;
  end;
end;

procedure TCommandTests.Test_2_5_CommandHierarchy;
var
  MainCmd, SubCmd1, SubCmd2: TTestCommand;
begin
  MainCmd := TTestCommand.Create('main', 'Main command');
  SubCmd1 := TTestCommand.Create('sub1', 'Sub command 1');
  SubCmd2 := TTestCommand.Create('sub2', 'Sub command 2');
  try
    MainCmd.AddSubCommand(SubCmd1);
    SubCmd1.AddSubCommand(SubCmd2);
    AssertEquals('Main should have one subcommand', 1, Length(MainCmd.SubCommands));
    AssertEquals('Sub1 should have one subcommand', 1, Length(SubCmd1.SubCommands));
  finally
    MainCmd.Free;
  end;
end;

procedure TCommandTests.Test_2_6_InterfaceOnlyCommandExecution;
var
  App: TCLIApplication;
  Cmd: TInterfaceOnlyCommand;
  Command: ICommand;
begin
  App := TCLIApplication.Create('TestApp', '1.3.2');
  Cmd := TInterfaceOnlyCommand.Create;
  Command := Cmd;
  try
    App.RegisterCommand(Command);
    AssertEquals('Interface-only command exit code should be returned', 23,
      App.Run(['standalone']));
    AssertEquals('Interface-only command should execute once', 1,
      Cmd.ExecuteCount);
  finally
    App.Free;
    Command := nil;
  end;
end;

procedure TCommandTests.Test_7_1_CreateApplicationWithRootCommand;
var
  Root: TRecordingCommand;
  App: ICLIApplication;
begin
  Root := TRecordingCommand.Create('', 'Default application action');
  App := CreateCLIApplication('TestApp', '1.3.0', Root);
  AssertNotNull('Application with root command should be created', App);
  AssertTrue('Application should retain the configured root command',
    Assigned((App as TCLIApplication).RootCommand));
end;

procedure TCommandTests.Test_7_2_ExecuteRootCommandWithoutArguments;
var
  Root: TRecordingCommand;
  App: TCLIApplication;
begin
  Root := TRecordingCommand.Create('', 'Default application action');
  App := TCLIApplication.Create('TestApp', '1.3.0', Root);
  try
    AssertEquals('Root execution should succeed', 0,
      App.Run([]));
    AssertEquals('Root command should execute once', 1, Root.ExecuteCount);
  finally
    App.Free;
  end;
end;

procedure TCommandTests.Test_7_3_ExecuteRootCommandWithParameters;
var
  Root: TRecordingCommand;
  App: TCLIApplication;
begin
  Root := TRecordingCommand.Create('', 'Default application action');
  Root.AddStringParameter('-n', '--name', 'Name to greet');
  App := TCLIApplication.Create('TestApp', '1.3.0', Root);
  try
    AssertEquals('Root execution with parameters should succeed', 0,
      App.Run(['--name', 'Gus']));
    AssertEquals('Root command should execute once', 1, Root.ExecuteCount);
    AssertEquals('Root command should receive its parameter', 'Gus',
      Root.LastName);
  finally
    App.Free;
  end;
end;

procedure TCommandTests.Test_7_4_NamedCommandTakesPrecedence;
var
  Root, Named: TRecordingCommand;
  App: TCLIApplication;
begin
  Root := TRecordingCommand.Create('', 'Default application action');
  Named := TRecordingCommand.Create('named', 'Named action');
  App := TCLIApplication.Create('TestApp', '1.3.0', Root);
  try
    App.RegisterCommand(Named);
    AssertEquals('Named command execution should succeed', 0,
      App.Run(['named']));
    AssertEquals('Root command should not execute', 0, Root.ExecuteCount);
    AssertEquals('Named command should execute once', 1, Named.ExecuteCount);
  finally
    App.Free;
  end;
end;

procedure TCommandTests.Test_7_5_GlobalHelpDoesNotExecuteRoot;
var
  Root: TRecordingCommand;
  App: TCLIApplication;
begin
  Root := TRecordingCommand.Create('', 'Default application action');
  App := TCLIApplication.Create('TestApp', '1.3.0', Root);
  try
    AssertEquals('Global help should succeed', 0,
      App.Run(['--help']));
    AssertEquals('Global help should not execute the root command', 0,
      Root.ExecuteCount);
  finally
    App.Free;
  end;
end;

procedure TCommandTests.Test_7_6_InvalidRootParameterDoesNotExecute;
var
  Root: TRecordingCommand;
  App: TCLIApplication;
begin
  Root := TRecordingCommand.Create('', 'Default application action');
  Root.AddIntegerParameter('-c', '--count', 'Number of runs');
  App := TCLIApplication.Create('TestApp', '1.3.0', Root);
  try
    AssertEquals('Invalid root parameter should fail', 1,
      App.Run(['--count', 'not-a-number']));
    AssertEquals('Invalid parameters should prevent root execution', 0,
      Root.ExecuteCount);
  finally
    App.Free;
  end;
end;

procedure TCommandTests.Test_7_8_NoRootPreservesEmptyArgumentBehavior;
var
  Cmd: TRecordingCommand;
  App: TCLIApplication;
begin
  App := TCLIApplication.Create('TestApp', '1.3.0');
  try
    Cmd := TRecordingCommand.Create('test', 'Named command');
    App.RegisterCommand(Cmd);
    AssertEquals('Empty execution without a root command should show help', 0,
      App.Run([]));
    AssertEquals(0, Cmd.ExecuteCount);
  finally
    App.Free;
  end;
end;

procedure TCommandTests.Test_9_5_InvalidSubcommandTrees;
var
  Parent, Child, Duplicate, Invalid: TTestCommand;
  NilCommand: ICommand;
  Raised: Boolean;
begin
  Parent := TTestCommand.Create('parent', 'Parent');
  Child := TTestCommand.Create('child', 'Child');
  Duplicate := TTestCommand.Create('CHILD', 'Duplicate child');
  Invalid := TTestCommand.Create('bad child', 'Invalid child');
  try
    NilCommand := nil;
    Raised := False;
    try
      Parent.AddSubCommand(NilCommand);
    except
      on E: Exception do Raised := Pos('cannot be nil', LowerCase(E.Message)) > 0;
    end;
    AssertTrue('Nil subcommands should be rejected', Raised);

    Raised := False;
    try
      Parent.AddSubCommand(Invalid);
    except
      on E: Exception do Raised := True;
    end;
    AssertTrue('Invalid subcommand names should be rejected', Raised);

    Raised := False;
    try
      Parent.AddSubCommand(Parent);
    except
      on E: Exception do Raised := Pos('cycle', LowerCase(E.Message)) > 0;
    end;
    AssertTrue('A command cannot be its own child', Raised);

    Parent.AddSubCommand(Child);
    Raised := False;
    try
      Parent.AddSubCommand(Duplicate);
    except
      on E: Exception do Raised := Pos('already defined', LowerCase(E.Message)) > 0;
    end;
    AssertTrue('Duplicate sibling subcommands should be rejected', Raised);

    Raised := False;
    try
      Child.AddSubCommand(Parent);
    except
      on E: Exception do Raised := Pos('cycle', LowerCase(E.Message)) > 0;
    end;
    AssertTrue('Indirect command cycles should be rejected', Raised);
  finally
    Parent.Free;
    Duplicate.Free;
    Invalid.Free;
  end;
end;

procedure TCommandTests.Test_10_3_VersionFlagsAtAllScopes;
var
  App: TCLIApplication;
  Cmd: TRecordingCommand;
  Output: TStringList;
  Candidates: TStringList;
begin
  App := TCLIApplication.Create('TestApp', '1.5.1');
  Cmd := TRecordingCommand.Create('test', 'Test command');
  Output := TStringList.Create;
  try
    App.RegisterCommand(Cmd);

    AssertEquals('Application-level long version should succeed', 0,
      App.TestExecuteAndCapture(MakeArgs(['--version']), Output));
    AssertTrue('Application-level long version should be reported',
      Pos('TestApp version 1.5.1', Output.Text) > 0);

    Output.Clear;
    AssertEquals('Application-level short version should succeed', 0,
      App.TestExecuteAndCapture(MakeArgs(['-v']), Output));
    AssertTrue('Application-level short version should be reported',
      Pos('TestApp version 1.5.1', Output.Text) > 0);

    Output.Clear;
    AssertEquals('Named-command long version should succeed', 0,
      App.TestExecuteAndCapture(MakeArgs(['test', '--version']), Output));
    AssertEquals('Handled named-command version must not execute', 0,
      Cmd.ExecuteCount);

    Output.Clear;
    AssertEquals('Named-command short version should succeed', 0,
      App.TestExecuteAndCapture(MakeArgs(['test', '-v']), Output));
    AssertEquals('Handled named-command short version must not execute', 0,
      Cmd.ExecuteCount);

    Candidates := App.TestComplete(MakeArgs(['test', '']));
    try
      AssertTrue('Named-command completion should include --version',
        Candidates.IndexOf('--version') >= 0);
      AssertTrue('Named-command completion should include -v',
        Candidates.IndexOf('-v') >= 0);
      AssertTrue('Named-command completion should retain --help',
        Candidates.IndexOf('--help') >= 0);
      AssertTrue('Named-command completion should retain -h',
        Candidates.IndexOf('-h') >= 0);
    finally
      Candidates.Free;
    end;
  finally
    Output.Free;
    App.Free;
  end;
end;

initialization
  RegisterTest(TCommandTests);

end.
