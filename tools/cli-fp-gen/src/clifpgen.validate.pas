unit CliFpGen.Validate;

{$mode objfpc}{$H+}{$J-}

interface

uses
  Classes, SysUtils, CliFpGen.Model;

procedure ValidateProjectSpec(const Spec: TProjectSpec);

implementation

uses
  CliFpGen.Naming;

function StartsWith(const S, Prefix: string): Boolean;
begin
  Result := Copy(S, 1, Length(Prefix)) = Prefix;
end;

function IsAsciiAlphaNumeric(const C: Char): Boolean;
begin
  Result := C in ['A'..'Z', 'a'..'z', '0'..'9'];
end;

function IsValidLongFlag(const Flag: string): Boolean;
var
  i: Integer;
begin
  Result := (Length(Flag) >= 3) and (Copy(Flag, 1, 2) = '--') and
    IsAsciiAlphaNumeric(Flag[3]);
  if not Result then Exit;
  for i := 3 to Length(Flag) do
    if not (IsAsciiAlphaNumeric(Flag[i]) or (Flag[i] in ['-', '_'])) then
      Exit(False);
end;

function IsValidShortFlag(const Flag: string): Boolean;
begin
  Result := (Length(Flag) = 2) and (Flag[1] = '-') and
    (Flag[2] <> '-') and (Ord(Flag[2]) >= 33) and (Ord(Flag[2]) < 127) and
    not (Flag[2] in ['=']);
end;

function IsAllowedEnumValue(const Value, AllowedValues: string): Boolean;
var
  Values: TStringList;
  i: Integer;
begin
  Values := TStringList.Create;
  try
    // Keep parsing and comparison consistent with CLI.Internal.ParameterValues
    // and TCLIApplication.ValidateParameterValue in the runtime.
    Values.Delimiter := '|';
    Values.StrictDelimiter := True;
    Values.DelimitedText := AllowedValues;
    Result := False;
    for i := 0 to Values.Count - 1 do
      if SameText(Value, Values[i]) then
        Exit(True);
  finally
    Values.Free;
  end;
end;

function IsAbsoluteLikePath(const S: string): Boolean;
begin
  Result := (ExtractFileDrive(S) <> '') or
    ((S <> '') and ((S[1] = '/') or (S[1] = '\')));
end;

function ContainsParentTraversal(const S: string): Boolean;
var
  Parts: TStringList;
  i: Integer;
begin
  Result := False;
  Parts := TStringList.Create;
  try
    Parts.Delimiter := '/';
    Parts.StrictDelimiter := True;
    Parts.DelimitedText := S;
    for i := 0 to Parts.Count - 1 do
      if Trim(Parts[i]) = '..' then
        Exit(True);
  finally
    Parts.Free;
  end;
end;

procedure ValidateParameters(const CommandLabel: string;
  const Parameters: TParameterSpecList);
var
  SeenFlags: TStringList;
  Param: TParameterSpec;
  j: Integer;
begin
  SeenFlags := TStringList.Create;
  try
    SeenFlags.CaseSensitive := False;
    for j := 0 to Parameters.Count - 1 do
    begin
      Param := Parameters[j];

      if SameText(Param.ShortFlag, '-h') or SameText(Param.LongFlag, '--help') then
        raise Exception.CreateFmt(
          '%s: -h and --help are reserved for help requests', [CommandLabel]);

      if SameText(Param.ShortFlag, '-v') or SameText(Param.LongFlag, '--version') then
        raise Exception.CreateFmt(
          '%s: -v and --version are reserved for application version requests; use -d/--verbose or long-only --verbose',
          [CommandLabel]);

      if (Trim(Param.ShortFlag) = '') and (Trim(Param.LongFlag) = '') then
        raise Exception.CreateFmt('%s: parameter %d must define a short or long flag',
          [CommandLabel, j]);
      if (Trim(Param.LongFlag) <> '') and not IsValidLongFlag(Param.LongFlag) then
        raise Exception.CreateFmt('%s: invalid long flag "%s"',
          [CommandLabel, Param.LongFlag]);
      if (Trim(Param.ShortFlag) <> '') and not IsValidShortFlag(Param.ShortFlag) then
        raise Exception.CreateFmt('%s: invalid short flag "%s"',
          [CommandLabel, Param.ShortFlag]);

      if Trim(Param.Description) = '' then
        Param.Description := 'TODO: Describe ' + Param.LongFlag;

      if Param.Kind = pkFlag then
      begin
        Param.Required := False;
        if Param.DefaultValue = '' then
          Param.DefaultValue := 'false';
      end;

      if Param.Kind = pkEnum then
      begin
        if Trim(Param.AllowedValues) = '' then
          raise Exception.CreateFmt(
            '%s: enum parameter "%s" requires allowedValues',
            [CommandLabel, Param.LongFlag]);
        if (Param.DefaultValue <> '') and
          not IsAllowedEnumValue(Param.DefaultValue, Param.AllowedValues) then
          raise Exception.CreateFmt(
            '%s: enum default "%s" is not one of allowedValues (%s)',
            [CommandLabel, Param.DefaultValue, Param.AllowedValues]);
      end;

      if Trim(Param.LongFlag) <> '' then
      begin
        if SeenFlags.IndexOf(AnsiLowerCase(Param.LongFlag)) >= 0 then
          raise Exception.CreateFmt('%s: duplicate parameter flag "%s"',
            [CommandLabel, Param.LongFlag]);
        SeenFlags.Add(AnsiLowerCase(Param.LongFlag));
      end;

      if Trim(Param.ShortFlag) <> '' then
      begin
        if SeenFlags.IndexOf(AnsiLowerCase(Param.ShortFlag)) >= 0 then
          raise Exception.CreateFmt('%s: duplicate parameter flag "%s"',
            [CommandLabel, Param.ShortFlag]);
        SeenFlags.Add(AnsiLowerCase(Param.ShortFlag));
      end;
    end;
  finally
    SeenFlags.Free;
  end;
end;

procedure ValidateInputs(const LabelText: string; Cmd: TCommandSpec);
var
  i, j: Integer;
  Arg: TParameterSpec;
begin
  ValidateParameters(LabelText, Cmd.Parameters);
  for i := 0 to Cmd.Arguments.Count - 1 do
  begin
    Arg := Cmd.Arguments[i];
    if Trim(Arg.Name) = '' then raise Exception.Create(LabelText + ': empty argument name');
    for j := 0 to i - 1 do
      if SameText(Arg.Name, Cmd.Arguments[j].Name) then
        raise Exception.Create(LabelText + ': duplicate argument ' + Arg.Name);
    if Arg.Variadic and (i <> Cmd.Arguments.Count - 1) then
      raise Exception.Create(LabelText + ': variadic argument must be last');
    if (i > 0) and Arg.Required and not Cmd.Arguments[i-1].Required then
      raise Exception.Create(LabelText + ': required argument after optional argument');
    if (Arg.Kind = pkFlag) or (Arg.ShortFlag <> '') or (Arg.LongFlag <> '') or
      (Arg.DefaultValue <> '') then
      raise Exception.Create(LabelText + ': arguments cannot have flags or defaults');
    if Arg.Kind = pkEnum then
    begin
      if Trim(StringReplace(Arg.AllowedValues, '|', '', [rfReplaceAll])) = '' then
        raise Exception.Create(LabelText + ': enum argument requires choices');
    end
    else if Arg.AllowedValues <> '' then
      raise Exception.Create(LabelText + ': only enum arguments accept choices');
  end;
end;

procedure ValidateProjectSpec(const Spec: TProjectSpec);
var
  SeenPaths, SeenGeneratedNames: TStringList;
  i: Integer;
  Cmd: TCommandSpec;
  FullPath, ParentPath: string;
  GeneratedName: string;
  ConflictingCommand, Parent: TCommandSpec;
  ConflictIndex: Integer;
  ProgramFileNorm: string;
begin
  if Spec = nil then
    raise Exception.Create('Spec is nil');

  // TODO: when v2 is defined, add migration guidance to this error message
  if Spec.SchemaVersion <> 1 then
    raise Exception.CreateFmt(
      'Unsupported schemaVersion: %d (only v1 is supported). ' +
      'Check the cli-fp-gen documentation for migration instructions.',
      [Spec.SchemaVersion]);

  if Trim(Spec.AppName) = '' then
    raise Exception.Create('Spec app.name must not be empty');

  if Trim(Spec.ProgramFile) = '' then
    raise Exception.Create('Spec app.programFile must not be empty');

  ProgramFileNorm := NormalizePathSlashes(Trim(Spec.ProgramFile));
  if IsAbsoluteLikePath(ProgramFileNorm) then
    raise Exception.CreateFmt('Spec app.programFile must be project-relative: %s', [Spec.ProgramFile]);
  if ContainsParentTraversal(ProgramFileNorm) then
    raise Exception.CreateFmt('Spec app.programFile must not escape the project directory: %s', [Spec.ProgramFile]);
  if not StartsWith(AnsiLowerCase(ProgramFileNorm), 'src/') then
    raise Exception.CreateFmt('Spec app.programFile must live under src/: %s', [Spec.ProgramFile]);
  if LowerCase(ExtractFileExt(ProgramFileNorm)) <> '.lpr' then
    raise Exception.CreateFmt('Spec app.programFile must be an .lpr file: %s', [Spec.ProgramFile]);

  if Spec.HasRootCommand then
  begin
    if Trim(Spec.RootCommand.Description) = '' then
      Spec.RootCommand.Description := 'Default application command';
    ValidateInputs('Root command', Spec.RootCommand);
  end;

  SeenPaths := TStringList.Create;
  SeenGeneratedNames := TStringList.Create;
  try
    SeenPaths.CaseSensitive := False;
    SeenGeneratedNames.CaseSensitive := False;

    for i := 0 to Spec.Commands.Count - 1 do
    begin
      Cmd := Spec.Commands[i];
      Cmd.IsGroup := False;
      Cmd.Name := NormalizeCommandName(Cmd.Name);
      Cmd.ParentPath := NormalizeCommandPath(Cmd.ParentPath);

      if Cmd.Description = '' then
        Cmd.Description := 'TODO: Describe "' + Cmd.Name + '" command';

      if not IsValidCommandToken(Cmd.Name) then
        raise Exception.CreateFmt('Invalid command name "%s"', [Cmd.Name]);

      if Cmd.ParentPath <> '' then
      begin
        ParentPath := NormalizeCommandPath(Cmd.ParentPath);
        if ParentPath = '' then
          raise Exception.CreateFmt('Invalid parent path for command "%s"', [Cmd.Name]);
      end;

      FullPath := CommandFullPath(Cmd);
      if SeenPaths.IndexOf(AnsiLowerCase(FullPath)) >= 0 then
      begin
        if Cmd.ParentPath <> '' then
          raise Exception.CreateFmt(
            'Duplicate command name "%s" under parent "%s" (full path: "%s")',
            [Cmd.Name, Cmd.ParentPath, FullPath])
        else
          raise Exception.CreateFmt(
            'Duplicate root command name "%s"', [Cmd.Name]);
      end;
      SeenPaths.AddObject(AnsiLowerCase(FullPath), Cmd);

      GeneratedName := MakeCommandUnitName(Spec.AppName, FullPath);
      ConflictIndex := SeenGeneratedNames.IndexOf(GeneratedName);
      if ConflictIndex >= 0 then
      begin
        ConflictingCommand := TCommandSpec(SeenGeneratedNames.Objects[ConflictIndex]);
        raise Exception.CreateFmt(
          'Commands "%s" and "%s" generate the same Pascal identifier "%s"; ' +
          'rename one of the commands',
          [CommandFullPath(ConflictingCommand), FullPath, GeneratedName]);
      end;
      SeenGeneratedNames.AddObject(GeneratedName, Cmd);

      ValidateInputs('Command "' + FullPath + '"', Cmd);
    end;

    for i := 0 to Spec.Commands.Count - 1 do
    begin
      Cmd := Spec.Commands[i];
      if Cmd.ParentPath <> '' then
      begin
        ConflictIndex := SeenPaths.IndexOf(AnsiLowerCase(Cmd.ParentPath));
        if ConflictIndex < 0 then
          raise Exception.CreateFmt(
            'Command "%s" references missing parent "%s"',
            [CommandFullPath(Cmd), Cmd.ParentPath]
          );
        Parent := TCommandSpec(SeenPaths.Objects[ConflictIndex]);
        Parent.IsGroup := True;
        if Parent.Arguments.Count > 0 then
          raise Exception.Create('Parent command cannot declare arguments: ' + Cmd.ParentPath);
      end;
    end;
  finally
    SeenGeneratedNames.Free;
    SeenPaths.Free;
  end;
end;

end.
