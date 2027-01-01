unit CliFpGen.SpecIO;

{$mode objfpc}{$H+}{$J-}

interface

uses
  Classes, SysUtils, fpjson, jsonparser,
  CliFpGen.Model;

function LoadProjectSpec(const SpecFile: string): TProjectSpec;
procedure SaveProjectSpec(const Spec: TProjectSpec; const SpecFile: string; const Options: TWriteOptions);

implementation

uses
  CliFpGen.Filesystem, CliFpGen.Naming;

function RequireObjectField(const Obj: TJSONObject; const Name: string): TJSONObject;
begin
  if (Obj = nil) or (Obj.Find(Name) = nil) or not (Obj.Objects[Name] is TJSONObject) then
    raise Exception.CreateFmt('Invalid spec: missing object field "%s"', [Name]);
  Result := Obj.Objects[Name];
end;

function LoadParameterSpec(const ParamObj: TJSONObject;
  const Location: string; IsArgument: Boolean): TParameterSpec;
var
  ParamKind: TParameterKind;
begin
  Result := TParameterSpec.Create;
  try
    Result.ShortFlag := ParamObj.Get('short', '');
    Result.LongFlag := ParamObj.Get('long', '');
    Result.Description := ParamObj.Get('description', '');
    if not TryParseParameterKind(ParamObj.Get('kind', 'string'), ParamKind) then
      raise Exception.CreateFmt('Invalid parameter kind in %s', [Location]);
    Result.Kind := ParamKind;
    Result.Required := ParamObj.Get('required', IsArgument);
    if IsArgument then
    begin
      Result.Name := ParamObj.Get('name', '');
      Result.Variadic := ParamObj.Get('variadic', False);
    end;
    Result.DefaultValue := ParamObj.Get('default', '');
    Result.AllowedValues := ParamObj.Get('allowedValues', '');
  except
    Result.Free;
    Result := nil;
    raise;
  end;
end;

procedure LoadParameters(const OwnerObj: TJSONObject;
  const Location, Key: string; const Parameters: TParameterSpecList);
var
  ParamArray: TJSONArray;
  ParamObj: TJSONObject;
  Param: TParameterSpec;
  ParamLocation: string;
  j: Integer;
begin
  if OwnerObj.Find(Key) = nil then
    Exit;
  if not (OwnerObj.Find(Key) is TJSONArray) then
    raise Exception.CreateFmt('Invalid spec: %s.%s must be an array',
      [Location, Key]);

  ParamArray := TJSONArray(OwnerObj.Find(Key));
  for j := 0 to ParamArray.Count - 1 do
  begin
    ParamLocation := Format('%s.%s[%d]', [Location, Key, j]);
    if not (ParamArray.Items[j] is TJSONObject) then
      raise Exception.CreateFmt('Invalid spec: %s must be an object',
        [ParamLocation]);
    ParamObj := TJSONObject(ParamArray.Items[j]);
    Param := LoadParameterSpec(ParamObj, ParamLocation, Key = 'arguments');
    try
      // Parameters is owning; clear the local only after Add succeeds.
      Parameters.Add(Param);
      Param := nil;
    finally
      Param.Free;
    end;
  end;
end;

procedure LoadInputs(Owner: TJSONObject; const Location: string; Cmd: TCommandSpec);
begin
  LoadParameters(Owner, Location, 'parameters', Cmd.Parameters);
  LoadParameters(Owner, Location, 'arguments', Cmd.Arguments);
end;

function LoadCommandSpec(const CmdObj: TJSONObject;
  const CommandIndex: Integer): TCommandSpec;
begin
  Result := TCommandSpec.Create;
  try
    Result.Name := CmdObj.Get('name', '');
    Result.Description := CmdObj.Get('description', '');
    Result.ParentPath := CmdObj.Get('parent', '');
    LoadInputs(CmdObj, Format('commands[%d]', [CommandIndex]), Result);
  except
    Result.Free;
    Result := nil;
    raise;
  end;
end;

function LoadProjectSpec(const SpecFile: string): TProjectSpec;
var
  Root: TJSONData;
  RootObj, AppObj, RootCommandObj: TJSONObject;
  CmdArray: TJSONArray;
  i: Integer;
  CmdObj: TJSONObject;
  Cmd: TCommandSpec;
  JsonText: string;
begin
  if not FileExists(SpecFile) then
    raise Exception.CreateFmt('Spec file not found: %s', [SpecFile]);

  JsonText := ReadTextFileStrict(SpecFile);
  try
    Root := GetJSON(JsonText);
  except
    on E: Exception do
      raise Exception.CreateFmt('Invalid project spec JSON in %s: %s',
        [SpecFile, E.Message]);
  end;
  try
    if not (Root is TJSONObject) then
      raise Exception.Create('Invalid spec: root must be a JSON object');
    RootObj := TJSONObject(Root);

    Result := TProjectSpec.Create;
    try
      Result.SchemaVersion := RootObj.Get('schemaVersion', 1);

      AppObj := RequireObjectField(RootObj, 'app');
      Result.AppName := AppObj.Get('name', '');
      Result.AppVersion := AppObj.Get('version', '0.1.0');
      Result.ProgramFile := NormalizePathSlashes(AppObj.Get('programFile', ''));

      if RootObj.Find('rootCommand') <> nil then
      begin
        if not (RootObj.Find('rootCommand') is TJSONObject) then
          raise Exception.Create(
            'Invalid spec: rootCommand must be an object');
        RootCommandObj := TJSONObject(RootObj.Find('rootCommand'));
        Result.HasRootCommand := True;
        Result.RootCommand.Description :=
          RootCommandObj.Get('description', '');
        LoadInputs(RootCommandObj, 'rootCommand', Result.RootCommand);
      end;

      if RootObj.Find('commands') <> nil then
      begin
        if not (RootObj.Find('commands') is TJSONArray) then
          raise Exception.Create('Invalid spec: commands must be an array');
        CmdArray := RootObj.Arrays['commands'];
        for i := 0 to CmdArray.Count - 1 do
        begin
          if not (CmdArray.Items[i] is TJSONObject) then
            raise Exception.CreateFmt('Invalid spec: commands[%d] must be an object', [i]);
          CmdObj := TJSONObject(CmdArray.Items[i]);
          Cmd := LoadCommandSpec(CmdObj, i);
          try
            // Commands is owning; clear the local only after Add succeeds.
            Result.Commands.Add(Cmd);
            Cmd := nil;
          finally
            Cmd.Free;
          end;
        end;
      end;
    except
      Result.Free;
      raise;
    end;
  finally
    Root.Free;
  end;
end;

procedure SaveInputs(Owner: TJSONObject; Cmd: TCommandSpec);

  procedure SaveList(const Key: string; Items: TParameterSpecList);
  var
    Arr: TJSONArray;
    Obj: TJSONObject;
    Param: TParameterSpec;
  begin
    Arr := TJSONArray.Create;
    Owner.Add(Key, Arr);
    for Param in Items do
    begin
      Obj := TJSONObject.Create;
      Arr.Add(Obj);
      Obj.Add('kind', ParameterKindToString(Param.Kind));
      if Key = 'arguments' then
      begin
        Obj.Add('name', Param.Name);
        Obj.Add('variadic', Param.Variadic);
      end
      else
      begin
        Obj.Add('short', Param.ShortFlag);
        Obj.Add('long', Param.LongFlag);
      end;
      Obj.Add('description', Param.Description);
      Obj.Add('required', Param.Required);
      if Key = 'parameters' then Obj.Add('default', Param.DefaultValue);
      Obj.Add('allowedValues', Param.AllowedValues);
    end;
  end;

begin
  SaveList('parameters', Cmd.Parameters);
  if Cmd.Arguments.Count > 0 then SaveList('arguments', Cmd.Arguments);
end;

procedure SaveProjectSpec(const Spec: TProjectSpec; const SpecFile: string; const Options: TWriteOptions);
var
  RootObj, AppObj, RootCommandObj, CmdObj: TJSONObject;
  CmdArray: TJSONArray;
  i: Integer;
  Cmd: TCommandSpec;
begin
  RootObj := TJSONObject.Create;
  try
    RootObj.Add('schemaVersion', Spec.SchemaVersion);

    AppObj := TJSONObject.Create;
    AppObj.Add('name', Spec.AppName);
    AppObj.Add('version', Spec.AppVersion);
    AppObj.Add('programFile', NormalizePathSlashes(Spec.ProgramFile));
    RootObj.Add('app', AppObj);

    if Spec.HasRootCommand then
    begin
      RootCommandObj := TJSONObject.Create;
      RootCommandObj.Add('description', Spec.RootCommand.Description);
      SaveInputs(RootCommandObj, Spec.RootCommand);
      RootObj.Add('rootCommand', RootCommandObj);
    end;

    CmdArray := TJSONArray.Create;
    for i := 0 to Spec.Commands.Count - 1 do
    begin
      Cmd := Spec.Commands[i];
      CmdObj := TJSONObject.Create;
      CmdObj.Add('name', Cmd.Name);
      CmdObj.Add('description', Cmd.Description);
      if Trim(Cmd.ParentPath) <> '' then
        CmdObj.Add('parent', Cmd.ParentPath)
      else
        CmdObj.Add('parent', '');

      SaveInputs(CmdObj, Cmd);
      CmdArray.Add(CmdObj);
    end;
    RootObj.Add('commands', CmdArray);

    WriteManagedTextFile(SpecFile, RootObj.FormatJSON([], 2) + LineEnding, wkGenerated, Options);
  finally
    RootObj.Free;
  end;
end;

end.
