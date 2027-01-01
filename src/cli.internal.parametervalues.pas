unit CLI.Internal.ParameterValues;

{$mode objfpc}{$H+}{$J-}

interface

uses
  Classes, SysUtils, CLI.Interfaces;

function FindParameterByFlag(const Parameters: array of ICommandParameter;
  const Flag: string): ICommandParameter; overload;
function FindParameterByFlag(const Command: ICommand;
  const Flag: string): ICommandParameter; overload;
function SplitAllowedValues(const AllowedValues: string): TStringList;
{ Return a validated snapshot, or nil and the first diagnostic. }
function BuildContext(const Command: ICommand; const Parsed: TStrings;
  out Problem: string): IExecutionContext;
function TryGetParameterValue(const Param: ICommandParameter;
  const ParsedParams: TStrings; out Value: string): Boolean;
{ Returns the flag that best identifies Param in messages: long, else short. }
function DisplayFlag(const Param: ICommandParameter): string;

{ Explains why Value is invalid for Param, or returns an empty string when it
  is valid. }
function ParameterValueError(const Param: ICommandParameter;
  const Value: string): string;

function RedactParameterValue(const Command: ICommand; const Flag,
  Value: string): string;
function RedactArgument(const Command: ICommand;
  const Argument: string): string;

implementation

uses
  StrUtils;

function SplitAllowedValues(const AllowedValues: string): TStringList;
begin
  Result := TStringList.Create;
  Result.Delimiter := '|';
  Result.StrictDelimiter := True;
  Result.DelimitedText := AllowedValues;
end;

function FindParameterByFlag(const Parameters: array of ICommandParameter;
  const Flag: string): ICommandParameter;
var
  Param: ICommandParameter;
begin
  Result := nil;
  for Param in Parameters do
    if SameText(Param.LongFlag, Flag) or SameText(Param.ShortFlag, Flag) then
      Exit(Param);
end;

function FindParameterByFlag(const Command: ICommand;
  const Flag: string): ICommandParameter;
begin
  if not Assigned(Command) then
    Exit(nil);
  Result := FindParameterByFlag(Command.Parameters, Flag);
end;

function TryGetParameterValue(const Param: ICommandParameter;
  const ParsedParams: TStrings; out Value: string): Boolean;
var
  Index: Integer;
begin
  Value := '';
  Result := False;
  if not Assigned(Param) or not Assigned(ParsedParams) then
    Exit;

  // The parser preserves occurrence order across both aliases. Compare
  // explicitly so custom parameter receivers need not configure TStrings.
  Index := ParsedParams.Count - 1;
  while Index >= 0 do
  begin
    if ((Param.LongFlag <> '') and
        SameText(ParsedParams.Names[Index], Param.LongFlag)) or
       ((Param.ShortFlag <> '') and
        SameText(ParsedParams.Names[Index], Param.ShortFlag)) then
      Break;
    Dec(Index);
  end;

  if Index <> -1 then
  begin
    Value := ParsedParams.ValueFromIndex[Index];
    if Param.ParamType = ptBoolean then
    begin
      if Value = '' then
        Value := 'true';
      Exit(True);
    end;
    if Value <> '' then
      Exit(True);
  end;

  if Param.DefaultValue <> '' then
  begin
    Value := Param.DefaultValue;
    Exit(True);
  end;

  if Param.ParamType = ptBoolean then
    Value := 'false';
end;

function DisplayFlag(const Param: ICommandParameter): string;
begin
  if Param.LongFlag <> '' then
    Result := Param.LongFlag
  else
    Result := Param.ShortFlag;
end;

function IsAllowedValue(const AllowedValues, Value: string): Boolean;
var
  Allowed: TStringList;
  Candidate: string;
begin
  if AllowedValues = '' then
    Exit(True);
  Allowed := SplitAllowedValues(AllowedValues);
  try
    Result := False;
    for Candidate in Allowed do
      if SameText(Candidate, Value) then
        Exit(True);
  finally
    Allowed.Free;
  end;
end;

function IsSupportedUrl(const Value: string): Boolean;
begin
  Result := StartsStr('http://', Value) or StartsStr('https://', Value) or
    StartsStr('git://', Value) or StartsStr('ssh://', Value);
end;

function IsDateTime(const Value: string): Boolean;
var
  Settings: TFormatSettings;
  Parsed: TDateTime;
begin
  // A local copy keeps the caller's FormatSettings unchanged.
  Settings := DefaultFormatSettings;
  Settings.DateSeparator := '-';
  Settings.ShortDateFormat := 'yyyy-mm-dd';
  Settings.LongTimeFormat := 'HH:nn';
  Result := TryStrToDateTime(Value, Parsed, Settings);
end;

function ParameterValueError(const Param: ICommandParameter;
  const Value: string): string;
var
  Valid: Boolean;
  Expected: string;
  IntValue: Integer;
  FloatValue: Double;
begin
  Valid := True;
  Expected := '';
  case Param.ParamType of
    ptInteger:
      begin
        Valid := TryStrToInt(Value, IntValue);
        Expected := 'an integer';
      end;
    ptFloat:
      begin
        Valid := TryStrToFloat(Value, FloatValue);
        Expected := 'a float';
      end;
    ptBoolean:
      begin
        Valid := SameText(Value, 'true') or SameText(Value, 'false');
        Expected := '"true" or "false"';
      end;
    ptUrl:
      begin
        Valid := IsSupportedUrl(Value);
        Expected := 'a valid URL starting with http://, https://, git://, or ssh://';
      end;
    ptEnum:
      begin
        Valid := IsAllowedValue(Param.AllowedValues, Value);
        if not Valid then
          Expected := 'one of: ' +
            StringReplace(Param.AllowedValues, '|', ', ', [rfReplaceAll]);
      end;
    ptDateTime:
      begin
        Valid := IsDateTime(Value);
        Expected := 'in format YYYY-MM-DD HH:MM';
      end;
    // ptString, ptPath, ptArray and ptPassword accept any text
  end;

  if Valid then
    Result := ''
  else
    Result := Format('Parameter "%s" must be %s', [DisplayFlag(Param), Expected]);
end;

function RedactParameterValue(const Command: ICommand; const Flag,
  Value: string): string;
var
  Param: ICommandParameter;
begin
  Param := FindParameterByFlag(Command, Flag);
  if Assigned(Param) and (Param.ParamType = ptPassword) then
    Result := '[REDACTED]'
  else
    Result := Value;
end;

function RedactArgument(const Command: ICommand;
  const Argument: string): string;
var
  SeparatorPos: Integer;
  Flag: string;
  Param: ICommandParameter;
begin
  Result := Argument;
  SeparatorPos := Pos('=', Argument);
  if SeparatorPos = 0 then
    Exit;

  Flag := Copy(Argument, 1, SeparatorPos - 1);
  Param := FindParameterByFlag(Command, Flag);
  if Assigned(Param) and (Param.ParamType = ptPassword) then
    Result := Flag + '=[REDACTED]';
end;

type
  TResolvedOption = record
    ShortFlag, LongFlag, Value: string;
    HasValue: Boolean;
  end;

  TExecutionContext = class(TInterfacedObject, IExecutionContext)
  private
    FOptions: array of TResolvedOption;
  public
    function TryGetOption(const Flag: string; out Value: string): Boolean;
    function ArgumentCount: Integer;
    function ArgumentAt(Index: Integer): string;
  end;

function TExecutionContext.TryGetOption(const Flag: string;
  out Value: string): Boolean;
var
  Option: TResolvedOption;
begin
  Value := '';
  if Flag <> '' then
    for Option in FOptions do
      if SameText(Flag, Option.LongFlag) or SameText(Flag, Option.ShortFlag) then
      begin
        Value := Option.Value;
        Exit(Option.HasValue);
      end;
  Result := False;
end;

function TExecutionContext.ArgumentCount: Integer;
begin
  Result := 0;
end;

function TExecutionContext.ArgumentAt(Index: Integer): string;
begin
  Result := '';
  raise ERangeError.CreateFmt('Argument index %d out of range', [Index]);
end;

function BuildContext(const Command: ICommand; const Parsed: TStrings;
  out Problem: string): IExecutionContext;
var
  Params: specialize TArray<ICommandParameter>;
  Param: ICommandParameter;
  Options: array of TResolvedOption;
  Context: TExecutionContext;
  i: Integer;
begin
  Result := nil;
  Problem := '';
  Params := Command.Parameters;
  SetLength(Options, Length(Params));
  for i := 0 to High(Params) do
  begin
    Param := Params[i];
    with Options[i] do
    begin
      LongFlag := Param.LongFlag;
      ShortFlag := Param.ShortFlag;
      HasValue := TryGetParameterValue(Param, Parsed, Value);
      if HasValue then
        Problem := ParameterValueError(Param, Value)
      else if Param.Required then
        Problem := 'Required parameter "' + DisplayFlag(Param) + '" not provided';
    end;
    if Problem <> '' then
      Exit;
  end;
  Context := TExecutionContext.Create;
  Context.FOptions := Options;
  Result := Context;
end;

end.
