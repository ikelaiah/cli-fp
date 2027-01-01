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

    // Test without providing required parameter
    AssertEquals('Should fail validation without required parameter', 1, App.Run(['test']));

    // Test with required parameter
    AssertEquals('Should pass validation with required parameter', 0,
      App.Run(['test', '--required', 'value']));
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
    AssertEquals(0, App.Run(['test']));

    // Test getting default value when not provided
    AssertTrue('Should get default value', Cmd.LastContext.TryGetOption('--default', Value));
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

    // Test integer validation
    AssertEquals('Should fail validation with invalid integer', 1,
      App.Run(['test', '--integer', 'not-a-number']));
    AssertEquals('Should pass validation with valid integer', 0,
      App.Run(['test', '--integer', '42']));

    // Test float validation
    AssertEquals('Should fail validation with invalid float', 1,
      App.Run(['test', '--float', 'not-a-float']));
    AssertEquals('Should pass validation with valid float', 0,
      App.Run(['test', '--float', '3.14']));

    // Test boolean flag validation
    AssertEquals('Should fail validation with invalid boolean', 1,
      App.Run(['test', '--bool', 'not-a-bool']));
    AssertEquals('Should pass validation with valid boolean', 0,
      App.Run(['test', '--bool', 'true']));

    // Test explicit boolean validation
    AssertEquals('Should fail validation with invalid boolean', 1,
      App.Run(['test', '--explicit-bool', 'not-a-bool']));
    AssertEquals('Should pass validation with valid boolean', 0,
      App.Run(['test', '--explicit-bool', 'true']));

    // Test URL validation
    AssertEquals('Should fail validation with invalid URL', 1,
      App.Run(['test', '--url', 'not-a-url']));
    AssertEquals('Should pass validation with valid URL', 0,
      App.Run(['test', '--url', 'https://example.com']));

    // Test enum validation
    AssertEquals('Should fail validation with invalid enum value', 1,
      App.Run(['test', '--level', 'invalid-level']));
    AssertEquals('Should pass validation with valid enum value', 0,
      App.Run(['test', '--level', 'debug']));

    // Test datetime validation
    AssertEquals('Should fail validation with invalid datetime', 1,
      App.Run(['test', '--date', 'not-a-date']));
    AssertEquals('Should pass validation with valid datetime', 0,
      App.Run(['test', '--date', '2024-01-01 12:00']));

    // Test array validation
    AssertEquals('Should pass validation with valid array', 0,
      App.Run(['test', '--tags', 'tag1,tag2,tag3']));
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
      App.Run(['date', '--when=2024-01-01 12:00']));
    AssertEquals('Date-time values with seconds should remain accepted', 0,
      App.Run(['date', '--when=2024-01-01 12:00:30']));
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
      App.Run(['test', '--mode', 'normal mode']));
  finally
    App.Free;
  end;
end;

procedure TParameterTests.Test_10_1_DirectParameterLookupIsCaseInsensitive;
var
  Cmd: TTestCommand;
  App: TCLIApplication;
  Value: string;
begin
  Cmd := TTestCommand.Create('test', 'Test command');
  App := TCLIApplication.Create('TestApp', '2');
  try
    Cmd.AddStringParameter('-n', '--name', 'Name');
    App.RegisterCommand(Cmd);
    AssertEquals(0, App.Run(['test', '-n', 'Ada']));

    AssertTrue('Direct lookup should find an exact long flag',
      Cmd.LastContext.TryGetOption('--name', Value));
    AssertEquals('Exact long lookup should return its value', 'Ada', Value);
    AssertTrue('Direct lookup should ignore long flag case',
      Cmd.LastContext.TryGetOption('--NAME', Value));
    AssertEquals('Case-insensitive long lookup should return its value',
      'Ada', Value);
    AssertTrue('Direct lookup should ignore short flag case',
      Cmd.LastContext.TryGetOption('-N', Value));
    AssertEquals('Case-insensitive short lookup should return its value',
      'Ada', Value);

    Value := 'stale';
    AssertFalse('Missing direct lookup should return False',
      Cmd.LastContext.TryGetOption('--missing', Value));
    AssertEquals('Missing direct lookup should clear its output', '', Value);
  finally
    App.Free;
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
      App.Run(['test', '--bool']));
    AssertTrue('Bare Boolean presence should have a value',
      Cmd.LastContext.TryGetOption('--bool', Value));
    AssertEquals('Bare Boolean presence normalizes to true', 'true', Value);

    AssertEquals('Explicit Boolean true remains accepted', 0,
      App.Run(['test', '--bool', 'true']));
    AssertTrue('Explicit true should be available',
      Cmd.LastContext.TryGetOption('--bool', Value));
    AssertEquals('Explicit true remains true', 'true', Value);

    AssertEquals('Explicit Boolean false remains accepted', 0,
      App.Run(['test', '--bool', 'false']));
    AssertTrue('Explicit false should be available',
      Cmd.LastContext.TryGetOption('--bool', Value));
    AssertEquals('Explicit false remains false', 'false', Value);
  finally
    App.Free;
  end;
end;

initialization
  RegisterTest(TParameterTests);

end.
