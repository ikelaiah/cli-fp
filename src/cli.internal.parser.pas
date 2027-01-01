unit CLI.Internal.Parser;

{$mode objfpc}{$H+}{$J-}

interface

uses
  Classes, CLI.Interfaces;

type
  TParserTrace = procedure(const Text: string) of object;

  TTokenKind = (tkOption, tkArgument, tkTerminator);
  TRequest = (rqRun, rqHelp, rqVersion);

{ Index is zero-based. A separate option value advances the same cursor. }
function ReadToken(const Command: ICommand; const Args: array of string;
  var Index: Integer; var Literal: Boolean; out Flag, Value: string): TTokenKind;

function CommandRequest(const Command: ICommand; const Args: array of string;
  StartIndex: Integer): TRequest;

{ Replace Params with ordered occurrences. Return an empty string on success
  or a diagnostic on failure, retaining the successfully parsed prefix. }
function ParseOptions(const Command: ICommand; const Args: array of string;
  StartIndex: Integer; Params, Positions: TStrings; Trace: TParserTrace = nil): string;

implementation

uses
  SysUtils, StrUtils, CLI.Internal.ParameterValues, CLI.Validation;

function TakesValue(const Command: ICommand; const Flag, Candidate: string): Boolean;
var
  Param: ICommandParameter;
  IntValue: Integer;
  FloatValue: Double;
begin
  Param := FindParameterByFlag(Command, Flag);
  Result := not StartsStr('-', Candidate);
  if not Assigned(Param) then Exit;
  case Param.ParamType of
    ptBoolean: Result := Result and (Length(Command.Arguments) = 0);
    ptInteger: Result := Result or TryStrToInt(Candidate, IntValue);
    ptFloat: Result := Result or TryStrToFloat(Candidate, FloatValue);
  end;
end;

function ReadToken(const Command: ICommand; const Args: array of string;
  var Index: Integer; var Literal: Boolean; out Flag, Value: string): TTokenKind;
var
  Separator: Integer;
begin
  Flag := Args[Index];
  Inc(Index);
  Value := '';
  if Literal or not StartsStr('-', Flag) then
    Exit(tkArgument);
  if Flag = '--' then
  begin
    Literal := True;
    Exit(tkTerminator);
  end;
  Result := tkOption;
  Separator := Pos('=', Flag);
  if StartsStr('--', Flag) and (Separator > 0) then
  begin
    Value := Copy(Flag, Separator + 1, Length(Flag));
    Flag := Copy(Flag, 1, Separator - 1);
  end
  else if (Index <= High(Args)) and TakesValue(Command, Flag, Args[Index]) then
  begin
    Value := Args[Index];
    Inc(Index);
  end;
end;

function CommandRequest(const Command: ICommand; const Args: array of string;
  StartIndex: Integer): TRequest;
var
  Index: Integer;
  Literal: Boolean;
  Flag, Value: string;
begin
  Result := rqRun;
  Index := StartIndex - 1;
  Literal := False;
  while Index <= High(Args) do
    case ReadToken(Command, Args, Index, Literal, Flag, Value) of
      tkTerminator: Break;
      tkOption:
        begin
          if SameText(Flag, '-v') or SameText(Flag, '--version') then Exit(rqVersion);
          if IsHelpFlag(Flag) then Result := rqHelp;
        end;
    end;
end;

function ParseOptions(const Command: ICommand; const Args: array of string;
  StartIndex: Integer; Params, Positions: TStrings; Trace: TParserTrace): string;
var
  Index, Start: Integer;
  Flag, Value: string;
  Literal: Boolean;
begin
  Result := '';
  Literal := False;
  Positions.Clear;
  Params.Clear;
  Index := StartIndex - 1;
  if Assigned(Trace) then
    Trace('Parsing command line...');

  while Index <= High(Args) do
  begin
    Start := Index;
    case ReadToken(Command, Args, Index, Literal, Flag, Value) of
      tkTerminator: Continue;
      tkArgument:
        begin
          Positions.Add(Flag);
          Continue;
        end;
    end;
    if Assigned(Trace) then
      Trace('Processing argument ' + IntToStr(Start + 1) + ': ' +
        RedactArgument(Command, Args[Start]));

    if not StartsStr('--', Flag) and (Pos('=', Flag) > 0) then
    begin
      // Name only the flag: the rest may be a password.
      Flag := Copy(Flag, 1, Pos('=', Flag) - 1);
      Exit('Short option "' + Flag + '" takes a separate value; use "' +
        Flag + ' <value>"');
    end;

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
