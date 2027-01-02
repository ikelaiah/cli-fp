unit CodegenTestCase;

{$mode objfpc}{$H+}{$J-}

interface

uses
  Classes,
  SysUtils,
  FpcUnit,
  TestRegistry,
  CliFpGen.Model;

type
  TCodegenTests = class(TTestCase)
  private
    function NewValidSpec: TProjectSpec;
    function AddCommand(const Spec: TProjectSpec; const Name: string;
      const ParentPath: string = ''): TCommandSpec;
    procedure AssertValidationFails(const Spec: TProjectSpec;
      const ExpectedMessagePart: string);
    procedure AssertSpecLoadFails(const JsonText, ExpectedMessagePart: string);
  published
    procedure TestCommandNameSeparatorIsRejected;
    procedure TestGeneratedIdentifierCollisionIsRejected;
    procedure TestNestedGeneratedIdentifierCollisionIsRejected;
    procedure TestReservedWordAppNameProducesValidProgramIdentifier;
    procedure TestProgramFileCannotEscapeProject;
    procedure TestInvalidParameterKindReportsItsLocation;
    procedure TestInvalidRootParameterKindReportsItsLocation;
    procedure TestNonObjectParameterReportsItsLocation;
    procedure TestMalformedParameterDoesNotLeakOwnedSpecs;
    procedure TestRootCommandSpecRoundTrips;
    procedure TestGroupStatusFollowsChildren;
    procedure TestArgumentDefinitions;
    procedure TestMalformedArguments;
    procedure TestShortOnlyParameterIsAccepted;
    procedure TestLongOnlyParameterIsAccepted;
    procedure TestShortAndLongParameterIsAccepted;
    procedure TestParameterWithoutFlagsIsRejected;
    procedure TestMalformedFlagsAreRejected;
    procedure TestDuplicateParameterFlagsAreRejected;
    procedure TestEnumDefaultMatchesAllowedValuesCaseInsensitively;
    procedure TestEnumDefaultOutsideAllowedValuesIsRejected;
    procedure TestEnumWithoutAllowedValuesIsRejected;
    procedure TestEnumWithoutDefaultIsAccepted;
    procedure TestMalformedJsonFailsClearly;
    procedure TestMalformedManifestFailsClearly;
    procedure TestManifestRejectsNonStringGeneratedFile;
    procedure TestManifestRejectsUserOwnedCleanupTargets;
    procedure TestManifestCleansStaleGeneratedFile;
    procedure TestReservedGeneratedClassNamesAreDisambiguated;
    procedure TestProgramFileSerializationUsesPortableSlashes;
    procedure TestPascalStringRenderingEscapesControls;
    procedure TestBuiltInFlagsAreReservedAtEveryScope;
  end;

implementation

uses
  CliFpGen.Naming,
  CliFpGen.SpecIO,
  CliFpGen.Validate,
  CliFpGen.Renderer,
  CliFpGen.Manifest;

procedure TCodegenTests.TestBuiltInFlagsAreReservedAtEveryScope;
const
  Flags: array[0..7] of string = ('-v', '-V', '--version', '--VERSION',
    '-h', '-H', '--help', '--HELP');
var
  Spec: TProjectSpec;
  Cmd: TCommandSpec;
  Param: TParameterSpec;
  Scope, i: Integer;
begin
  for Scope := 0 to 2 do
    for i := Low(Flags) to High(Flags) do
    begin
      Spec := NewValidSpec;
      try
        Param := TParameterSpec.Create;
        if Length(Flags[i]) = 2 then
          Param.ShortFlag := Flags[i]
        else
          Param.LongFlag := Flags[i];
        Param.Description := 'Conflicting option';
        if Scope = 0 then
        begin
          Spec.HasRootCommand := True;
          Spec.RootCommand.Parameters.Add(Param);
        end
        else
        begin
          Cmd := AddCommand(Spec, 'run');
          if Scope = 2 then
            Cmd := AddCommand(Spec, 'child', 'run');
          Cmd.Parameters.Add(Param);
        end;
        AssertValidationFails(Spec, 'reserved');
      finally
        Spec.Free;
      end;
    end;
end;

procedure TCodegenTests.AssertSpecLoadFails(const JsonText,
  ExpectedMessagePart: string);
var
  SpecFile: string;
  Lines: TStringList;
  Spec: TProjectSpec;
  RaisedExpectedError: Boolean;
begin
  SpecFile := GetTempFileName(GetTempDir(False), 'cfg');
  Lines := TStringList.Create;
  try
    Lines.Text := JsonText;
    Lines.SaveToFile(SpecFile);
  finally
    Lines.Free;
  end;

  try
    RaisedExpectedError := False;
    Spec := nil;
    try
      Spec := LoadProjectSpec(SpecFile);
    except
      on E: Exception do
      begin
        RaisedExpectedError := True;
        AssertTrue(
          Format('Expected error containing "%s", got "%s"',
            [ExpectedMessagePart, E.Message]),
          Pos(LowerCase(ExpectedMessagePart), LowerCase(E.Message)) > 0
        );
      end;
    end;
    Spec.Free;
    AssertTrue('Expected spec loading to fail', RaisedExpectedError);
  finally
    DeleteFile(SpecFile);
  end;
end;

function TCodegenTests.NewValidSpec: TProjectSpec;
begin
  Result := TProjectSpec.Create;
  Result.AppName := 'demo';
  Result.AppVersion := '1.0.0';
  Result.ProgramFile := 'src/Demo.lpr';
end;

function TCodegenTests.AddCommand(const Spec: TProjectSpec;
  const Name: string; const ParentPath: string): TCommandSpec;
begin
  Result := TCommandSpec.Create;
  Result.Name := Name;
  Result.Description := 'Test command';
  Result.ParentPath := ParentPath;
  Spec.Commands.Add(Result);
end;

procedure TCodegenTests.AssertValidationFails(const Spec: TProjectSpec;
  const ExpectedMessagePart: string);
var
  RaisedExpectedError: Boolean;
begin
  RaisedExpectedError := False;
  try
    ValidateProjectSpec(Spec);
  except
    on E: Exception do
    begin
      RaisedExpectedError := True;
      AssertTrue(
        Format('Expected error containing "%s", got "%s"',
          [ExpectedMessagePart, E.Message]),
        Pos(LowerCase(ExpectedMessagePart), LowerCase(E.Message)) > 0
      );
    end;
  end;
  AssertTrue('Expected validation to fail', RaisedExpectedError);
end;

procedure TCodegenTests.TestCommandNameSeparatorIsRejected;
var
  Spec: TProjectSpec;
begin
  Spec := NewValidSpec;
  try
    AddCommand(Spec, 'repo/clone');
    AssertValidationFails(Spec, 'Invalid command name');
  finally
    Spec.Free;
  end;
end;

procedure TCodegenTests.TestGeneratedIdentifierCollisionIsRejected;
var
  Spec: TProjectSpec;
begin
  Spec := NewValidSpec;
  try
    AddCommand(Spec, 'foo-bar');
    AddCommand(Spec, 'foo_bar');
    AssertValidationFails(Spec, 'same Pascal identifier');
  finally
    Spec.Free;
  end;
end;

procedure TCodegenTests.TestNestedGeneratedIdentifierCollisionIsRejected;
var
  Spec: TProjectSpec;
begin
  Spec := NewValidSpec;
  try
    AddCommand(Spec, 'a');
    AddCommand(Spec, 'ab');
    AddCommand(Spec, 'bc', 'a');
    AddCommand(Spec, 'c', 'ab');
    AssertValidationFails(Spec, 'same Pascal identifier');
  finally
    Spec.Free;
  end;
end;

procedure TCodegenTests.TestReservedWordAppNameProducesValidProgramIdentifier;
begin
  AssertEquals('AppProgram', MakeProgramIdentifier('program'));
  AssertEquals('GoldenDemo', MakeProgramIdentifier('golden-demo'));
end;

procedure TCodegenTests.TestProgramFileCannotEscapeProject;
var
  Spec: TProjectSpec;
begin
  Spec := NewValidSpec;
  try
    Spec.ProgramFile := 'src/../outside/Demo.lpr';
    AssertValidationFails(Spec, 'must not escape');
  finally
    Spec.Free;
  end;
end;

procedure TCodegenTests.TestInvalidParameterKindReportsItsLocation;
begin
  AssertSpecLoadFails(
    '{"schemaVersion":1,"app":{"name":"demo","version":"1.0.0",' +
    '"programFile":"src/Demo.lpr"},"commands":[{"name":"run",' +
    '"description":"Run","parent":"","parameters":[{"kind":"string",' +
    '"short":"-n","long":"--name","description":"Name","required":false},' +
    '{"kind":"not-a-kind","short":"","long":"--bad",' +
    '"description":"Bad","required":false}]}]}',
    'commands[0].parameters[1]'
  );
end;

procedure TCodegenTests.TestInvalidRootParameterKindReportsItsLocation;
begin
  AssertSpecLoadFails(
    '{"schemaVersion":1,"app":{"name":"demo","version":"1.0.0",' +
    '"programFile":"src/Demo.lpr"},"rootCommand":{"description":"Run",' +
    '"parameters":[{"kind":"not-a-kind","short":"-x","long":"--bad",' +
    '"description":"Bad","required":false}]},"commands":[]}',
    'rootCommand.parameters[0]'
  );
end;

procedure TCodegenTests.TestNonObjectParameterReportsItsLocation;
begin
  AssertSpecLoadFails(
    '{"schemaVersion":1,"app":{"name":"demo","version":"1.0.0",' +
    '"programFile":"src/Demo.lpr"},"commands":[{"name":"run",' +
    '"description":"Run","parent":"","parameters":[42]}]}',
    'commands[0].parameters[0] must be an object'
  );
end;

procedure TCodegenTests.TestMalformedParameterDoesNotLeakOwnedSpecs;
const
  MalformedJson =
    '{"schemaVersion":1,"app":{"name":"demo","version":"1.0.0",' +
    '"programFile":"src/Demo.lpr"},"commands":[{"name":"run",' +
    '"description":"Run","parent":"","parameters":[{"kind":"string",' +
    '"short":"-n","long":"--name","description":"Name","required":false},' +
    '{"kind":"not-a-kind","short":"","long":"--bad",' +
    '"description":"Bad","required":false}]}]}';
var
  SpecFile: string;
  Lines: TStringList;
  Spec: TProjectSpec;
  BeforeStatus, AfterStatus: TFPCHeapStatus;
  i: Integer;
begin
  SpecFile := GetTempFileName(GetTempDir(False), 'cfg');
  Lines := TStringList.Create;
  try
    Lines.Text := MalformedJson;
    Lines.SaveToFile(SpecFile);
  finally
    Lines.Free;
  end;

  try
    // Warm up the JSON parser and exception path before measuring live blocks.
    for i := 1 to 10 do
    begin
      Spec := nil;
      try
        Spec := LoadProjectSpec(SpecFile);
      except
        on E: Exception do
          ;
      end;
      Spec.Free;
    end;

    BeforeStatus := GetFPCHeapStatus;
    for i := 1 to 100 do
    begin
      Spec := nil;
      try
        Spec := LoadProjectSpec(SpecFile);
      except
        on E: Exception do
          ;
      end;
      Spec.Free;
    end;
    AfterStatus := GetFPCHeapStatus;

    AssertTrue(
      Format('Malformed spec loads leaked memory: before=%d, after=%d',
        [BeforeStatus.CurrHeapUsed, AfterStatus.CurrHeapUsed]),
      AfterStatus.CurrHeapUsed <= BeforeStatus.CurrHeapUsed
    );
  finally
    DeleteFile(SpecFile);
  end;
end;

procedure TCodegenTests.TestMalformedArguments;
begin
  AssertSpecLoadFails('{"app":{},"rootCommand":{"arguments":{}}}', 'rootCommand.arguments');
  AssertSpecLoadFails('{"app":{},"commands":[{"arguments":[1]}]}', 'commands[0].arguments[0]');
end;

procedure TCodegenTests.TestArgumentDefinitions;
var
  Spec: TProjectSpec;
  Cmd: TCommandSpec;
  First, Last: TParameterSpec;
begin
  Spec := NewValidSpec;
  try
    Cmd := AddCommand(Spec, 'run');
    First := TParameterSpec.Create;
    Cmd.Arguments.Add(First);
    AssertValidationFails(Spec, 'empty argument');
    First.Name := 'mode';
    First.Kind := pkFlag;
    AssertValidationFails(Spec, 'flags');
    First.Kind := pkEnum;
    AssertValidationFails(Spec, 'choices');
    First.AllowedValues := 'a|b';
    Last := TParameterSpec.Create;
    Cmd.Arguments.Add(Last);
    Last.Name := 'MODE';
    AssertValidationFails(Spec, 'duplicate argument');
    Last.Name := 'target';
    Last.Required := True;
    AssertValidationFails(Spec, 'required argument');
    First.Required := True;
    First.Variadic := True;
    AssertValidationFails(Spec, 'variadic');
    First.Variadic := False;
    Last.AllowedValues := 'a|b';
    AssertValidationFails(Spec, 'only enum');
    Last.AllowedValues := '';
    ValidateProjectSpec(Spec);
    AddCommand(Spec, 'child', 'run');
    AssertValidationFails(Spec, 'parent command');
  finally
    Spec.Free;
  end;
end;

procedure TCodegenTests.TestGroupStatusFollowsChildren;
var
  Spec: TProjectSpec;
  Parent, Child: TCommandSpec;
begin
  Spec := NewValidSpec;
  try
    Child := AddCommand(Spec, 'show', 'repo');
    Parent := AddCommand(Spec, 'repo');
    ValidateProjectSpec(Spec);
    AssertTrue(Parent.IsGroup);
    AssertFalse(Child.IsGroup);
    Child.ParentPath := '';
    ValidateProjectSpec(Spec);
    AssertFalse(Parent.IsGroup);
  finally
    Spec.Free;
  end;
end;

procedure TCodegenTests.TestRootCommandSpecRoundTrips;
var
  Spec, Loaded: TProjectSpec;
  Param: TParameterSpec;
  SpecFile: string;
  Options: TWriteOptions;
begin
  Spec := NewValidSpec;
  SpecFile := GetTempFileName(GetTempDir(False), 'cfg');
  try
    Spec.HasRootCommand := True;
    Spec.RootCommand.Description := 'Default action';
    Param := TParameterSpec.Create;
    Param.Kind := pkString;
    Param.ShortFlag := '-n';
    Param.LongFlag := '--name';
    Param.Description := 'Name';
    Param.DefaultValue := 'World';
    Spec.RootCommand.Parameters.Add(Param);
    Param := TParameterSpec.Create;
    Param.Name := 'mode';
    Param.Kind := pkEnum;
    Param.Variadic := True;
    Param.AllowedValues := 'all|some';
    Spec.RootCommand.Arguments.Add(Param);

    Options.DryRun := False;
    Options.Force := True;
    SaveProjectSpec(Spec, SpecFile, Options);

    Loaded := LoadProjectSpec(SpecFile);
    try
      AssertTrue('Root command should remain enabled',
        Loaded.HasRootCommand);
      AssertEquals('Root description should round-trip',
        'Default action', Loaded.RootCommand.Description);
      AssertEquals('Root parameters should round-trip', 1,
        Loaded.RootCommand.Parameters.Count);
      AssertEquals('Root parameter flag should round-trip',
        '--name', Loaded.RootCommand.Parameters[0].LongFlag);
      AssertEquals(1, Loaded.RootCommand.Arguments.Count);
      Param := Loaded.RootCommand.Arguments[0];
      AssertEquals('mode', Param.Name);
      AssertTrue(Param.Variadic);
      AssertFalse(Param.Required);
      AssertEquals('all|some', Param.AllowedValues);
    finally
      Loaded.Free;
    end;
  finally
    Spec.Free;
    DeleteFile(SpecFile);
  end;
end;

procedure TCodegenTests.TestShortOnlyParameterIsAccepted;
var
  Spec: TProjectSpec;
  Cmd: TCommandSpec;
  Param: TParameterSpec;
begin
  Spec := NewValidSpec;
  try
    Cmd := AddCommand(Spec, 'run');
    Param := TParameterSpec.Create;
    Param.ShortFlag := '-d';
    Param.Description := 'Verbose output';
    Cmd.Parameters.Add(Param);
    ValidateProjectSpec(Spec);
  finally
    Spec.Free;
  end;
end;

procedure TCodegenTests.TestLongOnlyParameterIsAccepted;
var
  Spec: TProjectSpec;
  Cmd: TCommandSpec;
  Param: TParameterSpec;
begin
  Spec := NewValidSpec;
  try
    Cmd := AddCommand(Spec, 'run');
    Param := TParameterSpec.Create;
    Param.LongFlag := '--verbose';
    Param.Description := 'Verbose output';
    Cmd.Parameters.Add(Param);
    ValidateProjectSpec(Spec);
  finally
    Spec.Free;
  end;
end;

procedure TCodegenTests.TestShortAndLongParameterIsAccepted;
var
  Spec: TProjectSpec;
  Cmd: TCommandSpec;
  Param: TParameterSpec;
begin
  Spec := NewValidSpec;
  try
    Cmd := AddCommand(Spec, 'run');
    Param := TParameterSpec.Create;
    Param.ShortFlag := '-d';
    Param.LongFlag := '--verbose';
    Param.Description := 'Verbose output';
    Cmd.Parameters.Add(Param);
    ValidateProjectSpec(Spec);
  finally
    Spec.Free;
  end;
end;

procedure TCodegenTests.TestParameterWithoutFlagsIsRejected;
var
  Spec: TProjectSpec;
  Cmd: TCommandSpec;
  Param: TParameterSpec;
begin
  Spec := NewValidSpec;
  try
    Cmd := AddCommand(Spec, 'run');
    Param := TParameterSpec.Create;
    Param.Description := 'Missing flags';
    Cmd.Parameters.Add(Param);
    AssertValidationFails(Spec, 'must define a short or long flag');
  finally
    Spec.Free;
  end;
end;

procedure TCodegenTests.TestMalformedFlagsAreRejected;
var
  Spec: TProjectSpec;
  Cmd: TCommandSpec;
  Param: TParameterSpec;
begin
  Spec := NewValidSpec;
  try
    Cmd := AddCommand(Spec, 'run');
    Param := TParameterSpec.Create;
    Param.ShortFlag := '-';
    Param.LongFlag := '--name';
    Param.Description := 'Name';
    Cmd.Parameters.Add(Param);
    AssertValidationFails(Spec, 'invalid short flag');

    Spec.Free;
    Spec := NewValidSpec;
    Cmd := AddCommand(Spec, 'run');
    Param := TParameterSpec.Create;
    Param.ShortFlag := '-n';
    Param.LongFlag := '--';
    Param.Description := 'Name';
    Cmd.Parameters.Add(Param);
    AssertValidationFails(Spec, 'invalid long flag');
  finally
    Spec.Free;
  end;
end;

procedure TCodegenTests.TestDuplicateParameterFlagsAreRejected;
var
  Spec: TProjectSpec;
  Cmd: TCommandSpec;
  Param: TParameterSpec;
begin
  Spec := NewValidSpec;
  try
    Cmd := AddCommand(Spec, 'run');
    Param := TParameterSpec.Create;
    Param.ShortFlag := '-d';
    Param.LongFlag := '--verbose';
    Param.Description := 'Verbose output';
    Cmd.Parameters.Add(Param);
    Param := TParameterSpec.Create;
    Param.ShortFlag := '-q';
    Param.LongFlag := '--verbose';
    Param.Description := 'Quiet output';
    Cmd.Parameters.Add(Param);
    AssertValidationFails(Spec, 'duplicate parameter flag');
  finally
    Spec.Free;
  end;
end;

procedure TCodegenTests.TestEnumDefaultMatchesAllowedValuesCaseInsensitively;
var
  Spec: TProjectSpec;
  Cmd: TCommandSpec;
  Param: TParameterSpec;
begin
  Spec := NewValidSpec;
  try
    Cmd := AddCommand(Spec, 'run');
    Param := TParameterSpec.Create;
    Param.LongFlag := '--mode';
    Param.Description := 'Run mode';
    Param.Kind := pkEnum;
    Param.AllowedValues := '"normal mode"|fast mode';
    Param.DefaultValue := 'NORMAL MODE';
    Cmd.Parameters.Add(Param);
    ValidateProjectSpec(Spec);
  finally
    Spec.Free;
  end;
end;

procedure TCodegenTests.TestEnumDefaultOutsideAllowedValuesIsRejected;
var
  Spec: TProjectSpec;
  Cmd: TCommandSpec;
  Param: TParameterSpec;
begin
  Spec := NewValidSpec;
  try
    Cmd := AddCommand(Spec, 'run');
    Param := TParameterSpec.Create;
    Param.LongFlag := '--mode';
    Param.Description := 'Run mode';
    Param.Kind := pkEnum;
    Param.AllowedValues := 'debug|info';
    Param.DefaultValue := 'warn';
    Cmd.Parameters.Add(Param);
    AssertValidationFails(Spec, 'enum default "warn" is not one of allowedValues');
  finally
    Spec.Free;
  end;
end;

procedure TCodegenTests.TestEnumWithoutAllowedValuesIsRejected;
var
  Spec: TProjectSpec;
  Cmd: TCommandSpec;
  Param: TParameterSpec;
begin
  Spec := NewValidSpec;
  try
    Cmd := AddCommand(Spec, 'run');
    Param := TParameterSpec.Create;
    Param.LongFlag := '--mode';
    Param.Description := 'Run mode';
    Param.Kind := pkEnum;
    Cmd.Parameters.Add(Param);
    AssertValidationFails(Spec, 'requires allowedValues');
  finally
    Spec.Free;
  end;
end;

procedure TCodegenTests.TestEnumWithoutDefaultIsAccepted;
var
  Spec: TProjectSpec;
  Cmd: TCommandSpec;
  Param: TParameterSpec;
begin
  Spec := NewValidSpec;
  try
    Cmd := AddCommand(Spec, 'run');
    Param := TParameterSpec.Create;
    Param.LongFlag := '--mode';
    Param.Description := 'Run mode';
    Param.Kind := pkEnum;
    Param.AllowedValues := 'debug|info';
    Cmd.Parameters.Add(Param);
    ValidateProjectSpec(Spec);
  finally
    Spec.Free;
  end;
end;

procedure TCodegenTests.TestMalformedJsonFailsClearly;
begin
  AssertSpecLoadFails('{', 'Invalid project spec JSON');
end;

procedure TCodegenTests.TestMalformedManifestFailsClearly;
var
  ProjectDir, GeneratedDir, ManifestFile: string;
  Lines, Manifest: TStringList;
  RaisedExpectedError: Boolean;
begin
  ProjectDir := GetTempFileName(GetTempDir(False), 'mft');
  DeleteFile(ProjectDir);
  GeneratedDir := ProjectDir + DirectorySeparator + 'src' +
    DirectorySeparator + 'generated';
  ForceDirectories(GeneratedDir);
  ManifestFile := GeneratedDir + DirectorySeparator + '.clifp-manifest.json';
  Lines := TStringList.Create;
  try
    Lines.Text := '{';
    Lines.SaveToFile(ManifestFile);
  finally
    Lines.Free;
  end;

  RaisedExpectedError := False;
  Manifest := nil;
  try
    try
      Manifest := LoadGeneratedManifest(ProjectDir);
    except
      on E: Exception do
      begin
        RaisedExpectedError := True;
        AssertTrue('Expected corrupt manifest error to be explicit',
          Pos('invalid generated manifest json', LowerCase(E.Message)) > 0);
      end;
    end;
    AssertTrue('Expected corrupt manifest loading to fail', RaisedExpectedError);
  finally
    Manifest.Free;
    DeleteFile(ManifestFile);
    RemoveDir(GeneratedDir);
    RemoveDir(ExtractFileDir(GeneratedDir));
    RemoveDir(ProjectDir);
  end;
end;

procedure TCodegenTests.TestManifestRejectsNonStringGeneratedFile;
const
  InvalidValues: array[0..4] of string = ('42', 'true', 'null', '{}', '[]');
var
  ProjectDir, GeneratedDir, ManifestFile: string;
  Lines, Manifest: TStringList;
  RaisedExpectedError: Boolean;
  i: Integer;
begin
  ProjectDir := GetTempFileName(GetTempDir(False), 'mft');
  DeleteFile(ProjectDir);
  GeneratedDir := ProjectDir + DirectorySeparator + 'src' +
    DirectorySeparator + 'generated';
  ForceDirectories(GeneratedDir);
  ManifestFile := GeneratedDir + DirectorySeparator + '.clifp-manifest.json';
  try
    for i := Low(InvalidValues) to High(InvalidValues) do
    begin
      Lines := TStringList.Create;
      try
        Lines.Text := '{"generatedFiles":["src/generated/Registry.pas",' +
          InvalidValues[i] + ']}';
        Lines.SaveToFile(ManifestFile);
      finally
        Lines.Free;
      end;

      Manifest := nil;
      RaisedExpectedError := False;
      try
        try
          Manifest := LoadGeneratedManifest(ProjectDir);
        except
          on E: Exception do
          begin
            RaisedExpectedError := True;
            AssertTrue('Non-string manifest item should identify its location',
              Pos('generatedfiles[1] must be a string', LowerCase(E.Message)) > 0);
          end;
        end;
        AssertTrue('Non-string manifest item must be rejected', RaisedExpectedError);
      finally
        Manifest.Free;
      end;
    end;
  finally
    DeleteFile(ManifestFile);
    RemoveDir(GeneratedDir);
    RemoveDir(ExtractFileDir(GeneratedDir));
    RemoveDir(ProjectDir);
  end;
end;

procedure TCodegenTests.TestManifestRejectsUserOwnedCleanupTargets;
const
  ProtectedFiles: array[0..3] of string = (
    'clifp.json', 'README.md', '.git/config', 'src/UserOwned.pas');
var
  ProjectDir, FileName: string;
  Previous, Current, Lines: TStringList;
  Options: TWriteOptions;
  i: Integer;
  RaisedExpectedError: Boolean;
begin
  ProjectDir := GetTempFileName(GetTempDir(False), 'mft');
  DeleteFile(ProjectDir);
  ForceDirectories(ProjectDir);
  Options.DryRun := False;
  Options.Force := False;
  try
    for i := Low(ProtectedFiles) to High(ProtectedFiles) do
    begin
      FileName := ProjectDir + DirectorySeparator +
        StringReplace(ProtectedFiles[i], '/', DirectorySeparator, [rfReplaceAll]);
      ForceDirectories(ExtractFileDir(FileName));
      Lines := TStringList.Create;
      try
        Lines.Text := 'user-owned';
        Lines.SaveToFile(FileName);
      finally
        Lines.Free;
      end;

      Previous := TStringList.Create;
      Current := TStringList.Create;
      try
        Previous.Add(ProtectedFiles[i]);
        RaisedExpectedError := False;
        try
          CleanupStaleGeneratedFiles(ProjectDir, Previous, Current, Options);
        except
          on E: Exception do
          begin
            RaisedExpectedError := True;
            AssertTrue('Unsafe manifest path should explain the refusal',
              Pos('not generator-owned', LowerCase(E.Message)) > 0);
          end;
        end;
        AssertTrue('User-owned manifest target must be rejected', RaisedExpectedError);
        AssertTrue('Manifest cleanup deleted a user-owned file: ' + ProtectedFiles[i],
          FileExists(FileName));
      finally
        Previous.Free;
        Current.Free;
      end;
    end;
  finally
    DeleteFile(ProjectDir + DirectorySeparator + 'clifp.json');
    DeleteFile(ProjectDir + DirectorySeparator + 'README.md');
    DeleteFile(ProjectDir + DirectorySeparator + '.git' + DirectorySeparator + 'config');
    DeleteFile(ProjectDir + DirectorySeparator + 'src' + DirectorySeparator + 'UserOwned.pas');
    RemoveDir(ProjectDir + DirectorySeparator + '.git');
    RemoveDir(ProjectDir + DirectorySeparator + 'src');
    RemoveDir(ProjectDir);
  end;
end;

procedure TCodegenTests.TestManifestCleansStaleGeneratedFile;
var
  ProjectDir, GeneratedDir, StaleFile: string;
  Previous, Current, Lines: TStringList;
  Options: TWriteOptions;
begin
  ProjectDir := GetTempFileName(GetTempDir(False), 'mft');
  DeleteFile(ProjectDir);
  GeneratedDir := ProjectDir + DirectorySeparator + 'src' +
    DirectorySeparator + 'generated';
  ForceDirectories(GeneratedDir);
  StaleFile := GeneratedDir + DirectorySeparator + 'Stale.pas';
  Lines := TStringList.Create;
  try
    Lines.Text := 'unit Stale; interface implementation end.';
    Lines.SaveToFile(StaleFile);
  finally
    Lines.Free;
  end;
  Previous := TStringList.Create;
  Current := TStringList.Create;
  Options.DryRun := False;
  Options.Force := False;
  try
    Previous.Add('src/generated/Stale.pas');
    CleanupStaleGeneratedFiles(ProjectDir, Previous, Current, Options);
    AssertFalse('A stale generated file should be removed', FileExists(StaleFile));
  finally
    Previous.Free;
    Current.Free;
    RemoveDir(GeneratedDir);
    RemoveDir(ExtractFileDir(GeneratedDir));
    RemoveDir(ProjectDir);
  end;
end;

procedure TCodegenTests.TestReservedGeneratedClassNamesAreDisambiguated;
begin
  AssertEquals('Root command class should not collide with the root stub',
    'TGeneratedRootCommand', MakeCommandClassName('root'));
  AssertEquals('Base command class should not collide with its ancestor',
    'TGeneratedBaseCommand', MakeCommandClassName('base'));
  AssertEquals('Normal command class names remain stable',
    'TGreetCommand', MakeCommandClassName('greet'));
end;

procedure TCodegenTests.TestProgramFileSerializationUsesPortableSlashes;
var
  Spec, Loaded: TProjectSpec;
  SpecFile: string;
  Options: TWriteOptions;
  Lines: TStringList;
begin
  AssertEquals('New program paths should be platform-neutral',
    'src/Demo.lpr', MakeProgramFileRelPath('demo'));

  SpecFile := GetTempFileName(GetTempDir(False), 'cfg');
  Spec := NewValidSpec;
  try
    Spec.ProgramFile := 'src\PortableDemo.lpr';
    Options.DryRun := False;
    Options.Force := True;
    SaveProjectSpec(Spec, SpecFile, Options);

    Lines := TStringList.Create;
    try
      Lines.LoadFromFile(SpecFile);
      AssertTrue('Saved project spec should use forward slashes',
        Pos('src/PortableDemo.lpr', Lines.Text) > 0);
      AssertTrue('Saved project spec should not retain backslashes',
        Pos('src\PortableDemo.lpr', Lines.Text) = 0);
    finally
      Lines.Free;
    end;

    Loaded := LoadProjectSpec(SpecFile);
    try
      AssertEquals('Legacy backslash paths should load canonically',
        'src/PortableDemo.lpr', Loaded.ProgramFile);
    finally
      Loaded.Free;
    end;
  finally
    Spec.Free;
    DeleteFile(SpecFile);
  end;
end;

procedure TCodegenTests.TestPascalStringRenderingEscapesControls;
var
  Spec: TProjectSpec;
  Cmd: TCommandSpec;
  Rendered: string;
begin
  Spec := NewValidSpec;
  try
    Cmd := AddCommand(Spec, 'greet');
    Cmd.Description := 'O''Reilly' + #13#10 + 'second line';
    Rendered := RenderRegistryUnit(Spec);
    AssertTrue('Generated Pascal should escape apostrophes',
      Pos('O''''Reilly', Rendered) > 0);
    AssertTrue('Generated Pascal should encode newlines',
      Pos('#13 + #10', Rendered) > 0);
  finally
    Spec.Free;
  end;
end;

initialization
  RegisterTest(TCodegenTests);

end.
