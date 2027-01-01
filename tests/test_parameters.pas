unit Test_Parameters;

{$mode objfpc}{$H+}{$J-}

interface

uses
  fpcunit;

type
  TParameterTests = class(TTestCase)
  published
    procedure Test_3_1_CreateParameter;
    procedure Test_3_2_RequiredParameter;
    procedure Test_3_3_DefaultValue;
    procedure Test_3_4_ParameterTypes;
    procedure Test_3_5_ParameterValidation;
    procedure Test_8_5_DateTimeValidationDoesNotChangeFormatSettings;
    procedure Test_9_3_InvalidParameterFlags;
    procedure Test_9_4_DuplicateParameterFlags;
    procedure Test_9_8_EnumValuesMayContainSpaces;
    procedure Test_10_1_DirectParameterLookupIsCaseInsensitive;
    procedure Test_12_2_BooleanParameterPresenceCompatibility;
  end;

implementation

uses
  Classes, SysUtils, testregistry, CLI.Interfaces, CLI.Application, CLI.Command,
  Test_Support, CLI.Parameter;

procedure TParameterTests.Test_3_1_CreateParameter;
var
  Param: ICommandParameter;
begin
  Param := CreateParameter('-t', '--test', 'Test parameter', False, ptString, '');
  AssertEquals('Short flag should match', '-t', Param.ShortFlag);
  AssertEquals('Long flag should match', '--test', Param.LongFlag);
  AssertEquals('Description should match', 'Test parameter', Param.Description);
  AssertEquals('Parameter type should be string', Ord(ptString), Ord(Param.ParamType));
end;

procedure TParameterTests.Test_3_2_RequiredParameter;
var
  Cmd: TTestCommand;
  App: TCLIApplication;
begin
  Cmd := TTestCommand.Create('test', 'Test command');
  App := TCLIApplication.Create('TestApp', '1.0.0');
  try
    Cmd.AddStringParameter('-r', '--required', 'Required parameter', True);
    App.RegisterCommand(Cmd);
    App.CurrentCommand := Cmd;

    // Test without providing required parameter
    AssertFalse('Should fail validation without required parameter', App.TestValidateCommand);

    // Test with required parameter
    App.ParsedParams.Values['--required'] := 'value';
    AssertTrue('Should pass validation with required parameter', App.TestValidateCommand);
  finally
    App.Free;
  end;
end;

procedure TParameterTests.Test_3_3_DefaultValue;
var
  Cmd: TTestCommand;
  App: TCLIApplication;
  Value: string;
begin
  Cmd := TTestCommand.Create('test', 'Test command');
  App := TCLIApplication.Create('TestApp', '1.0.0');
  try
    Cmd.AddStringParameter('-d', '--default', 'Parameter with default', False, 'default-value');
    App.RegisterCommand(Cmd);
    App.CurrentCommand := Cmd;
    Cmd.SetParsedParams(App.ParsedParams);

    // Test getting default value when not provided
    AssertTrue('Should get default value', Cmd.TestGetParameterValue('--default', Value));
    AssertEquals('Default value should match', 'default-value', Value);
  finally
    App.Free;
  end;
end;

procedure TParameterTests.Test_3_4_ParameterTypes;
var
  Cmd: TTestCommand;
begin
  Cmd := TTestCommand.Create('test', 'Test command');
  try
    // Test all parameter type helper methods
    Cmd.AddStringParameter('-s', '--string', 'String parameter');
    Cmd.AddIntegerParameter('-i', '--integer', 'Integer parameter');
    Cmd.AddFloatParameter('-f', '--float', 'Float parameter');
    Cmd.AddFlag('-b', '--bool', 'Boolean flag');
    Cmd.AddBooleanParameter('-x', '--explicit-bool', 'Boolean parameter', False, 'false');
    Cmd.AddUrlParameter('-u', '--url', 'URL parameter');
    Cmd.AddPathParameter('-p', '--path', 'Path parameter');
    Cmd.AddEnumParameter('-l', '--level', 'Log level', 'debug|info|warn|error');
    Cmd.AddDateTimeParameter('-d', '--date', 'Date parameter');
    Cmd.AddArrayParameter('-t', '--tags', 'Tag list');
    Cmd.AddPasswordParameter('-k', '--key', 'API key');

    AssertEquals('Should have 11 parameters', 11, Length(Cmd.Parameters));
    AssertEquals('String parameter type should match', Ord(ptString), Ord(Cmd.Parameters[0].ParamType));
    AssertEquals('Integer parameter type should match', Ord(ptInteger), Ord(Cmd.Parameters[1].ParamType));
    AssertEquals('Float parameter type should match', Ord(ptFloat), Ord(Cmd.Parameters[2].ParamType));
    AssertEquals('Boolean flag type should match', Ord(ptBoolean), Ord(Cmd.Parameters[3].ParamType));
    AssertEquals('Boolean parameter type should match', Ord(ptBoolean), Ord(Cmd.Parameters[4].ParamType));
    AssertEquals('URL parameter type should match', Ord(ptUrl), Ord(Cmd.Parameters[5].ParamType));
    AssertEquals('Path parameter type should match', Ord(ptPath), Ord(Cmd.Parameters[6].ParamType));
    AssertEquals('Enum parameter type should match', Ord(ptEnum), Ord(Cmd.Parameters[7].ParamType));
    AssertEquals('DateTime parameter type should match', Ord(ptDateTime), Ord(Cmd.Parameters[8].ParamType));
    AssertEquals('Array parameter type should match', Ord(ptArray), Ord(Cmd.Parameters[9].ParamType));
    AssertEquals('Password parameter type should match', Ord(ptPassword), Ord(Cmd.Parameters[10].ParamType));
  finally
    Cmd.Free;
  end;
end;

procedure TParameterTests.Test_3_5_ParameterValidation;
var
  Cmd: TTestCommand;
  App: TCLIApplication;
begin
  Cmd := TTestCommand.Create('test', 'Test command');
  App := TCLIApplication.Create('TestApp', '1.0.0');
  try
    // Add parameters of different types
    Cmd.AddIntegerParameter('-i', '--integer', 'Integer parameter');
    Cmd.AddFloatParameter('-f', '--float', 'Float parameter');
    Cmd.AddFlag('-b', '--bool', 'Boolean flag');
    Cmd.AddBooleanParameter('-x', '--explicit-bool', 'Boolean parameter', False, 'false');
    Cmd.AddUrlParameter('-u', '--url', 'URL parameter');
    Cmd.AddEnumParameter('-l', '--level', 'Log level', 'debug|info|warn|error');
    Cmd.AddDateTimeParameter('-d', '--date', 'Date parameter');
    Cmd.AddArrayParameter('-t', '--tags', 'Tag list');
    App.RegisterCommand(Cmd);
    App.CurrentCommand := Cmd;

    // Test integer validation
    App.ParsedParams.Values['--integer'] := 'not-a-number';
    AssertFalse('Should fail validation with invalid integer', App.TestValidateCommand);
    App.ParsedParams.Clear;
    App.ParsedParams.Values['--integer'] := '42';
    AssertTrue('Should pass validation with valid integer', App.TestValidateCommand);

    // Test float validation
    App.ParsedParams.Clear;
    App.ParsedParams.Values['--float'] := 'not-a-float';
    AssertFalse('Should fail validation with invalid float', App.TestValidateCommand);
    App.ParsedParams.Clear;
    App.ParsedParams.Values['--float'] := '3.14';
    AssertTrue('Should pass validation with valid float', App.TestValidateCommand);

    // Test boolean flag validation
    App.ParsedParams.Clear;
    App.ParsedParams.Values['--bool'] := 'not-a-bool';
    AssertFalse('Should fail validation with invalid boolean', App.TestValidateCommand);
    App.ParsedParams.Clear;
    App.ParsedParams.Values['--bool'] := 'true';
    AssertTrue('Should pass validation with valid boolean', App.TestValidateCommand);

    // Test explicit boolean validation
    App.ParsedParams.Clear;
    App.ParsedParams.Values['--explicit-bool'] := 'not-a-bool';
    AssertFalse('Should fail validation with invalid boolean', App.TestValidateCommand);
    App.ParsedParams.Clear;
    App.ParsedParams.Values['--explicit-bool'] := 'true';
    AssertTrue('Should pass validation with valid boolean', App.TestValidateCommand);

    // Test URL validation
    App.ParsedParams.Clear;
    App.ParsedParams.Values['--url'] := 'not-a-url';
    AssertFalse('Should fail validation with invalid URL', App.TestValidateCommand);
    App.ParsedParams.Clear;
    App.ParsedParams.Values['--url'] := 'https://example.com';
    AssertTrue('Should pass validation with valid URL', App.TestValidateCommand);

    // Test enum validation
    App.ParsedParams.Clear;
    App.ParsedParams.Values['--level'] := 'invalid-level';
    AssertFalse('Should fail validation with invalid enum value', App.TestValidateCommand);
    App.ParsedParams.Clear;
    App.ParsedParams.Values['--level'] := 'debug';
    AssertTrue('Should pass validation with valid enum value', App.TestValidateCommand);

    // Test datetime validation
    App.ParsedParams.Clear;
    App.ParsedParams.Values['--date'] := 'not-a-date';
    AssertFalse('Should fail validation with invalid datetime', App.TestValidateCommand);
    App.ParsedParams.Clear;
    App.ParsedParams.Values['--date'] := '2024-01-01 12:00';
    AssertTrue('Should pass validation with valid datetime', App.TestValidateCommand);

    // Test array validation
    App.ParsedParams.Clear;
    App.ParsedParams.Values['--tags'] := 'tag1,tag2,tag3';
    AssertTrue('Should pass validation with valid array', App.TestValidateCommand);
  finally
    App.Free;
  end;
end;

procedure TParameterTests.Test_8_5_DateTimeValidationDoesNotChangeFormatSettings;
var
  App: TCLIApplication;
  Cmd: TRecordingCommand;
  OriginalDateSeparator: Char;
  OriginalShortDateFormat, OriginalLongTimeFormat: string;
begin
  OriginalDateSeparator := FormatSettings.DateSeparator;
  OriginalShortDateFormat := FormatSettings.ShortDateFormat;
  OriginalLongTimeFormat := FormatSettings.LongTimeFormat;
  FormatSettings.DateSeparator := '.';
  FormatSettings.ShortDateFormat := 'dd.mm.yyyy';
  FormatSettings.LongTimeFormat := 'hh:nn';
  App := TCLIApplication.Create('TestApp', '1.4.2');
  Cmd := TRecordingCommand.Create('date', 'Validate a date');
  try
    Cmd.AddDateTimeParameter('-d', '--when', 'When to run', True);
    App.RegisterCommand(Cmd);
    AssertEquals('The documented date-time format should validate', 0,
      App.TestExecute(MakeArgs(['date', '--when=2024-01-01 12:00'])));
    AssertEquals('Date-time values with seconds should remain accepted', 0,
      App.TestExecute(MakeArgs(['date', '--when=2024-01-01 12:00:30'])));
    AssertEquals('Date separator should remain caller-owned', '.',
      FormatSettings.DateSeparator);
    AssertEquals('Short date format should remain caller-owned', 'dd.mm.yyyy',
      FormatSettings.ShortDateFormat);
    AssertEquals('Long time format should remain caller-owned', 'hh:nn',
      FormatSettings.LongTimeFormat);
  finally
    App.Free;
    FormatSettings.DateSeparator := OriginalDateSeparator;
    FormatSettings.ShortDateFormat := OriginalShortDateFormat;
    FormatSettings.LongTimeFormat := OriginalLongTimeFormat;
  end;
end;

procedure TParameterTests.Test_9_3_InvalidParameterFlags;
var
  Cmd: TTestCommand;
  Raised: Boolean;
begin
  Cmd := TTestCommand.Create('test', 'Test command');
  try
    Raised := False;
    try
      Cmd.AddStringParameter('-', '--name', 'Invalid short flag');
    except
      on E: Exception do Raised := True;
    end;
    AssertTrue('Bare short flags should be rejected', Raised);

    Raised := False;
    try
      Cmd.AddStringParameter('-n', '--', 'Invalid long flag');
    except
      on E: Exception do Raised := True;
    end;
    AssertTrue('Bare long flags should be rejected', Raised);

    Raised := False;
    try
      Cmd.AddStringParameter('-x', '--bad name', 'Whitespace in flag');
    except
      on E: Exception do Raised := True;
    end;
    AssertTrue('Whitespace in flags should be rejected', Raised);
  finally
    Cmd.Free;
  end;
end;

procedure TParameterTests.Test_9_4_DuplicateParameterFlags;
var
  Cmd: TTestCommand;
  Raised: Boolean;
begin
  Cmd := TTestCommand.Create('test', 'Test command');
  try
    Cmd.AddStringParameter('-n', '--name', 'Name');
    Raised := False;
    try
      Cmd.AddStringParameter('-N', '--other', 'Duplicate short flag');
    except
      on E: Exception do Raised := True;
    end;
    AssertTrue('Duplicate short flags should be case-insensitive', Raised);

    Raised := False;
    try
      Cmd.AddStringParameter('-o', '--NAME', 'Duplicate long flag');
    except
      on E: Exception do Raised := True;
    end;
    AssertTrue('Duplicate long flags should be case-insensitive', Raised);
  finally
    Cmd.Free;
  end;
end;

procedure TParameterTests.Test_9_8_EnumValuesMayContainSpaces;
var
  App: TCLIApplication;
  Cmd: TTestCommand;
begin
  App := TCLIApplication.Create('TestApp', '1.5.0');
  Cmd := TTestCommand.Create('test', 'Test command');
  try
    Cmd.AddEnumParameter('-m', '--mode', 'Mode', 'normal mode|fast mode');
    App.RegisterCommand(Cmd);
    AssertEquals('Enum values containing spaces should validate', 0,
      App.TestExecute(MakeArgs(['test', '--mode', 'normal mode'])));
  finally
    App.Free;
  end;
end;

procedure TParameterTests.Test_10_1_DirectParameterLookupIsCaseInsensitive;
var
  Cmd: TTestCommand;
  Parsed: TStringList;
  Value: string;
begin
  Cmd := TTestCommand.Create('test', 'Test command');
  Parsed := TStringList.Create;
  try
    Parsed.CaseSensitive := False;
    Parsed.Add('-n=Ada');
    Cmd.AddStringParameter('-n', '--name', 'Name');
    Cmd.SetParsedParams(Parsed);

    AssertTrue('Direct lookup should find an exact long flag',
      Cmd.TestGetParameterValue('--name', Value));
    AssertEquals('Exact long lookup should return its value', 'Ada', Value);
    AssertTrue('Direct lookup should ignore long flag case',
      Cmd.TestGetParameterValue('--NAME', Value));
    AssertEquals('Case-insensitive long lookup should return its value',
      'Ada', Value);
    AssertTrue('Direct lookup should ignore short flag case',
      Cmd.TestGetParameterValue('-N', Value));
    AssertEquals('Case-insensitive short lookup should return its value',
      'Ada', Value);

    Value := 'stale';
    AssertFalse('Missing direct lookup should return False',
      Cmd.TestGetParameterValue('--missing', Value));
    AssertEquals('Missing direct lookup should clear its output', '', Value);
  finally
    Parsed.Free;
    Cmd.Free;
  end;
end;

procedure TParameterTests.Test_12_2_BooleanParameterPresenceCompatibility;
var
  App: TCLIApplication;
  Cmd: TTestCommand;
  Value: string;
begin
  App := TCLIApplication.Create('TestApp', '1.5.3');
  Cmd := TTestCommand.Create('test', 'Test command');
  try
    Cmd.AddBooleanParameter('-b', '--bool', 'Boolean value', True, 'false');
    App.RegisterCommand(Cmd);

    AssertEquals('Bare Boolean presence remains accepted in 1.x', 0,
      App.TestExecute(MakeArgs(['test', '--bool'])));
    AssertTrue('Bare Boolean presence should have a value',
      Cmd.TestGetParameterValue('--bool', Value));
    AssertEquals('Bare Boolean presence normalizes to true', 'true', Value);

    AssertEquals('Explicit Boolean true remains accepted', 0,
      App.TestExecute(MakeArgs(['test', '--bool', 'true'])));
    AssertTrue('Explicit true should be available',
      Cmd.TestGetParameterValue('--bool', Value));
    AssertEquals('Explicit true remains true', 'true', Value);

    AssertEquals('Explicit Boolean false remains accepted', 0,
      App.TestExecute(MakeArgs(['test', '--bool', 'false'])));
    AssertTrue('Explicit false should be available',
      Cmd.TestGetParameterValue('--bool', Value));
    AssertEquals('Explicit false remains false', 'false', Value);
  finally
    App.Free;
  end;
end;

initialization
  RegisterTest(TParameterTests);

end.
