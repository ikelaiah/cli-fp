unit CLI.Internal.Parser;

{$mode objfpc}{$H+}{$J-}

interface

uses
  Classes, CLI.Interfaces;

type
  TParserTrace = procedure(const Text: string) of object;

{ StartIndex is one-based, like TCLIApplication.ArgumentAt. }
function HasVersionOption(const Command: ICommand; const Args: array of string;
  StartIndex: Integer): Boolean;

{ Replace Params with ordered occurrences. Return an empty string on success
  or a diagnostic on failure, retaining the successfully parsed prefix. }
function ParseOptions(const Command: ICommand; const Args: array of string;
  StartIndex: Integer; Params: TStrings; Trace: TParserTrace = nil): string;

implementation

uses
  SysUtils, StrUtils, CLI.Internal.ParameterValues;

function IsNegativeNumericValue(const Command: ICommand;
  const Flag, Candidate: string): Boolean;
var
  Param: ICommandParameter;
  IntValue: Integer;
  FloatValue: Double;
begin
  Result := False;
  Param := FindParameterByFlag(Command, Flag);
  if not Assigned(Param) then
    Exit;
  case Param.ParamType of
    ptInteger: Result := TryStrToInt(Candidate, IntValue);
    ptFloat: Result := TryStrToFloat(Candidate, FloatValue);
  end;
end;

{ Both passes advance the same zero-based cursor over a flag and its value. }
procedure ReadOption(const Command: ICommand; const Args: array of string;
  var Index: Integer; out Flag, Value: string);
var
  Separator: Integer;
begin
  Flag := Args[Index];
  Inc(Index);
  Value := '';
  Separator := Pos('=', Flag);
  if StartsStr('--', Flag) and (Separator > 0) then
  begin
    Value := Copy(Flag, Separator + 1, Length(Flag));
    Flag := Copy(Flag, 1, Separator - 1);
  end
  else if (Index <= High(Args)) and
    (not StartsStr('-', Args[Index]) or
     IsNegativeNumericValue(Command, Flag, Args[Index])) then
  begin
    Value := Args[Index];
    Inc(Index);
  end;
end;

function HasVersionOption(const Command: ICommand; const Args: array of string;
  StartIndex: Integer): Boolean;
var
  Index: Integer;
  Flag, Value: string;
begin
  Result := False;
  Index := StartIndex - 1;
  while Index <= High(Args) do
  begin
    if not StartsStr('-', Args[Index]) then
      Exit;
    ReadOption(Command, Args, Index, Flag, Value);
    if SameText(Flag, '-v') or SameText(Flag, '--version') then
      Exit(True);
  end;
end;

function ParseOptions(const Command: ICommand; const Args: array of string;
  StartIndex: Integer; Params: TStrings; Trace: TParserTrace): string;
var
  Index: Integer;
  Flag, Value: string;
begin
  Result := '';
  Params.Clear;
  Index := StartIndex - 1;
  if Assigned(Trace) then
    Trace('Parsing command line...');

  while Index <= High(Args) do
  begin
    Flag := Args[Index];
    if Assigned(Trace) then
      Trace('Processing argument ' + IntToStr(Index + 1) + ': ' +
        RedactArgument(Command, Flag));

    if not StartsStr('-', Flag) then
      Exit('Unexpected positional argument "' + Flag + '"');

    if not StartsStr('--', Flag) and (Pos('=', Flag) > 0) then
    begin
      // Name only the flag: the rest may be a password.
      Flag := Copy(Flag, 1, Pos('=', Flag) - 1);
      Exit('Short option "' + Flag + '" takes a separate value; use "' +
        Flag + ' <value>"');
    end;

    ReadOption(Command, Args, Index, Flag, Value);
    Params.Add(Flag + '=' + Value);
    if Assigned(Trace) then
      Trace('  Added: ' + Flag + ' = ' +
        RedactParameterValue(Command, Flag, Value));
  end;

  if Assigned(Trace) then
  begin
    Trace('Parsed parameters:');
    for Index := 0 to Params.Count - 1 do
      Trace('  ' + Params.Names[Index] + ' = ' +
        RedactParameterValue(Command, Params.Names[Index],
          Params.ValueFromIndex[Index]));
  end;
end;

end.
