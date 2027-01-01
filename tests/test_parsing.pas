unit Test_Parsing;

{$mode objfpc}{$H+}{$J-}

interface

uses
  fpcunit;

type
  TParsingTests = class(TTestCase)
  published
    procedure Test_4_1_LongFormat;
    procedure Test_4_2_ShortFormat;
    procedure Test_4_3_EqualsSyntax;
    procedure Test_4_4_BooleanFlags;
    procedure Test_4_5_MultipleParameters;
    procedure Test_4_6_NegativeNumericValues;
    procedure Test_4_7_UnknownOptionStillFails;
    procedure Test_4_8_DebugOutputRedactsPasswords;
    procedure Test_8_2_FlagCaseInsensitiveLookup;
    procedure Test_9_6_PositionalArgumentsAndDuplicateOptions;
  end;

implementation

uses
  Classes, SysUtils, testregistry, CLI.Interfaces, CLI.Application, CLI.Command,
  Test_Support;

procedure TParsingTests.Test_4_1_LongFormat;
var
  Cmd: TTestCommand;
  App: TCLIApplication;
  Value: string;
begin
  Cmd := TTestCommand.Create('test', 'Test command');
  App := TCLIApplication.Create('TestApp', '1.0.0');
  try
    Cmd.AddStringParameter('-n', '--name', 'Name parameter');
    App.RegisterCommand(Cmd);
    App.CurrentCommand := Cmd;
    App.ParsedParams.Values['--name'] := 'test-value';
    Cmd.SetParsedParams(App.ParsedParams);

    // Test long format parameter
    AssertTrue('Should get parameter value', Cmd.TestGetParameterValue('--name', Value));
    AssertEquals('Parameter value should match', 'test-value', Value);
  finally
    App.Free;
  end;
end;

procedure TParsingTests.Test_4_2_ShortFormat;
var
  Cmd: TTestCommand;
  App: TCLIApplication;
  Value: string;
begin
  Cmd := TTestCommand.Create('test', 'Test command');
  App := TCLIApplication.Create('TestApp', '1.0.0');
  try
    Cmd.AddStringParameter('-n', '--name', 'Name parameter');
    App.RegisterCommand(Cmd);
    App.CurrentCommand := Cmd;
    App.ParsedParams.Values['-n'] := 'test-value';
    Cmd.SetParsedParams(App.ParsedParams);

    // Test short format parameter
    AssertTrue('Should get parameter value', Cmd.TestGetParameterValue('-n', Value));
    AssertEquals('Parameter value should match', 'test-value', Value);
  finally
    App.Free;
  end;
end;

procedure TParsingTests.Test_4_3_EqualsSyntax;
var
  Cmd: TTestCommand;
  App: TCLIApplication;
  Value: string;
begin
  Cmd := TTestCommand.Create('test', 'Test command');
  App := TCLIApplication.Create('TestApp', '1.0.0');
  try
    Cmd.AddStringParameter('-n', '--name', 'Name parameter');
    App.RegisterCommand(Cmd);
    App.CurrentCommand := Cmd;
    App.ParsedParams.Values['--name'] := 'test-value';
    Cmd.SetParsedParams(App.ParsedParams);

    // Test equals syntax (simulated since actual parsing happens in ParseCommandLine)
    AssertTrue('Should get parameter value', Cmd.TestGetParameterValue('--name', Value));
    AssertEquals('Parameter value should match', 'test-value', Value);
  finally
    App.Free;
  end;
end;

procedure TParsingTests.Test_4_4_BooleanFlags;
var
  Cmd: TTestCommand;
  App: TCLIApplication;
  Value: string;
begin
  Cmd := TTestCommand.Create('test', 'Test command');
  App := TCLIApplication.Create('TestApp', '1.0.0');
  try
    Cmd.AddFlag('-d', '--verbose', 'Verbose flag');
    App.RegisterCommand(Cmd);
    App.CurrentCommand := Cmd;
    Cmd.SetParsedParams(App.ParsedParams);

    // Test flag without value (should use default 'false')
    AssertTrue('Should get default value', Cmd.TestGetParameterValue('--verbose', Value));
    AssertEquals('Default value should be true', 'false', Value);

    // Test flag with explicit value
    App.ParsedParams.Values['--verbose'] := 'true';
    AssertTrue('Should get parameter value', Cmd.TestGetParameterValue('--verbose', Value));
    AssertEquals('Parameter value should be true', 'true', Value);
  finally
    App.Free;
  end;
end;

procedure TParsingTests.Test_4_5_MultipleParameters;
var
  Cmd: TTestCommand;
  App: TCLIApplication;
  Value: string;
begin
  Cmd := TTestCommand.Create('test', 'Test command');
  App := TCLIApplication.Create('TestApp', '1.0.0');
  try
    Cmd.AddStringParameter('-n', '--name', 'Name parameter');
    Cmd.AddIntegerParameter('-c', '--count', 'Count parameter');
    Cmd.AddFlag('-d', '--verbose', 'Verbose flag');
    App.RegisterCommand(Cmd);
    App.CurrentCommand := Cmd;

    // Test multiple parameters
    App.ParsedParams.Values['--name'] := 'test';
    App.ParsedParams.Values['--count'] := '42';
    App.ParsedParams.Values['--verbose'] := 'true';
    Cmd.SetParsedParams(App.ParsedParams);

    AssertTrue('Should get name value', Cmd.TestGetParameterValue('--name', Value));
    AssertEquals('Name value should match', 'test', Value);

    AssertTrue('Should get count value', Cmd.TestGetParameterValue('--count', Value));
    AssertEquals('Count value should match', '42', Value);

    AssertTrue('Should get verbose value', Cmd.TestGetParameterValue('--verbose', Value));
    AssertEquals('Verbose value should match', 'true', Value);
  finally
    App.Free;
  end;
end;

procedure TParsingTests.Test_4_6_NegativeNumericValues;
var
  Cmd: TRecordingCommand;
  App: TCLIApplication;
begin
  Cmd := TRecordingCommand.Create('measure', 'Measure a signed value');
  App := TCLIApplication.Create('TestApp', '1.3.3');
  try
    Cmd.AddIntegerParameter('-c', '--count', 'Signed count', True);
    Cmd.AddFloatParameter('-r', '--rate', 'Signed rate', True);
    App.RegisterCommand(Cmd);

    AssertEquals('Separated negative integer and float values should succeed', 0,
      App.TestExecute(MakeArgs(['measure', '--count', '-1', '--rate', '-2.5'])));
    AssertEquals('Separated negative integer should be retained', '-1',
      App.ParsedParams.Values['--count']);
    AssertEquals('Separated negative float should be retained', '-2.5',
      App.ParsedParams.Values['--rate']);

    AssertEquals('Equals-form negative integer and float values should succeed', 0,
      App.TestExecute(MakeArgs(['measure', '--count=-3', '--rate=-4.75'])));
    AssertEquals('Equals-form negative integer should be retained', '-3',
      App.ParsedParams.Values['--count']);
    AssertEquals('Equals-form negative float should be retained', '-4.75',
      App.ParsedParams.Values['--rate']);
  finally
    App.Free;
  end;
end;

procedure TParsingTests.Test_4_7_UnknownOptionStillFails;
var
  Cmd: TRecordingCommand;
  App: TCLIApplication;
begin
  Cmd := TRecordingCommand.Create('measure', 'Measure a signed value');
  App := TCLIApplication.Create('TestApp', '1.3.3');
  try
    Cmd.AddIntegerParameter('-c', '--count', 'Signed count', True);
    App.RegisterCommand(Cmd);
    AssertEquals('An unknown option must remain an error', 1,
      App.TestExecute(MakeArgs(['measure', '--count', '-1', '--unknown'])));
    AssertEquals('Unknown options must prevent command execution', 0,
      Cmd.ExecuteCount);
  finally
    App.Free;
  end;
end;

procedure TParsingTests.Test_4_8_DebugOutputRedactsPasswords;
var
  Cmd: TRecordingCommand;
  App: TCLIApplication;
  Output: TStringList;
begin
  Cmd := TRecordingCommand.Create('login', 'Authenticate a user');
  App := TCLIApplication.Create('TestApp', '1.3.3');
  Output := TStringList.Create;
  try
    Cmd.AddStringParameter('-u', '--user', 'User name', True);
    Cmd.AddPasswordParameter('-p', '--password', 'Password', True);
    App.RegisterCommand(Cmd);
    App.DebugMode := True;

    AssertEquals('Separated password execution should succeed', 0,
      App.TestExecuteAndCapture(MakeArgs([
        'login', '--user', 'visible-user', '--password', 'separated-secret'
      ]), Output));
    AssertTrue('Debug output should retain ordinary parameter values',
      Pos('visible-user', Output.Text) > 0);
    AssertTrue('Debug output should mark a redacted password',
      Pos('[REDACTED]', Output.Text) > 0);
    AssertEquals('Separated password must not appear in debug output', 0,
      Pos('separated-secret', Output.Text));

    Output.Clear;
    AssertEquals('Equals-form password execution should succeed', 0,
      App.TestExecuteAndCapture(MakeArgs([
        'login', '--user=visible-user', '--password=equals-secret'
      ]), Output));
    AssertTrue('Equals-form password should also be marked as redacted',
      Pos('--password=[REDACTED]', Output.Text) > 0);
    AssertEquals('Equals-form password must not appear in debug output', 0,
      Pos('equals-secret', Output.Text));
  finally
    Output.Free;
    App.Free;
  end;
end;

procedure TParsingTests.Test_8_2_FlagCaseInsensitiveLookup;
var
  App: TCLIApplication;
  Cmd: TRecordingCommand;
begin
  App := TCLIApplication.Create('TestApp', '1.4.2');
  Cmd := TRecordingCommand.Create('test', 'Test command');
  try
    Cmd.AddStringParameter('-n', '--name', 'Name', True);
    App.RegisterCommand(Cmd);
    AssertEquals('Exact-case flags should execute and provide their value', 0,
      App.TestExecute(MakeArgs(['test', '--name', 'Ada'])));
    AssertEquals('Exact-case flag value should be available to the command',
      'Ada', Cmd.LastName);
    AssertEquals('Different-case flags should match the public lookup rules', 0,
      App.TestExecute(MakeArgs(['test', '--NAME', 'Ada'])));
    AssertEquals('Case-insensitive flag lookup should provide the value',
      'Ada', Cmd.LastName);
  finally
    App.Free;
  end;
end;

procedure TParsingTests.Test_9_6_PositionalArgumentsAndDuplicateOptions;
var
  App: TCLIApplication;
  Cmd: TRecordingCommand;
begin
  App := TCLIApplication.Create('TestApp', '1.5.0');
  Cmd := TRecordingCommand.Create('test', 'Test command');
  try
    Cmd.AddStringParameter('-n', '--name', 'Name');
    App.RegisterCommand(Cmd);
    AssertEquals('Unexpected positional arguments should fail with exit code 1',
      1, App.TestExecute(MakeArgs(['test', 'foo'])));
    AssertEquals('Positional argument rejection should not execute the command',
      '', Cmd.LastName);
    AssertEquals('Duplicate options should use the last occurrence', 0,
      App.TestExecute(MakeArgs(['test', '--name', 'Alice', '--name', 'Bob'])));
    AssertEquals('Last option value should win', 'Bob', Cmd.LastName);
  finally
    App.Free;
  end;
end;

initialization
  RegisterTest(TParsingTests);

end.
