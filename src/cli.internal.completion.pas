unit CLI.Internal.Completion;

{$mode objfpc}{$H+}{$J-}

interface

uses
  Classes, CLI.Interfaces;

function CompleteCLI(const Tokens: array of string;
  const RootCommand: ICommand;
  const Commands: specialize TArray<ICommand>): TStringList;

implementation

uses
  SysUtils, StrUtils, CLI.Internal.Commands, CLI.Internal.ParameterValues;

const
  CD_NOFILE = 4;

type
  TCLICompletionEngine = class
  private
    FRootCommand: ICommand;
    FCommands: specialize TArray<ICommand>;
    procedure AddParameterValues(const Suggestions: TStrings;
      const Param: ICommandParameter; var Directive: Integer);
    function ResolveCommand(const Tokens: array of string;
      out Command: ICommand; out ParameterIndex: Integer): Boolean;
    procedure CompleteFlag(const Tokens: array of string;
      const Command: ICommand; const Suggestions: TStrings;
      var Directive: Integer);
    procedure CompleteValueOrPosition(const Tokens: array of string;
      const Command: ICommand; const ParameterIndex: Integer;
      const Suggestions: TStrings; var Directive: Integer);
  public
    constructor Create(const RootCommand: ICommand;
      const Commands: specialize TArray<ICommand>);
    function Complete(const Tokens: array of string): TStringList;
  end;

constructor TCLICompletionEngine.Create(const RootCommand: ICommand;
  const Commands: specialize TArray<ICommand>);
begin
  inherited Create;
  FRootCommand := RootCommand;
  // The application already supplied a snapshot. Keep it read-only.
  FCommands := Commands;
end;

procedure TCLICompletionEngine.AddParameterValues(const Suggestions: TStrings;
  const Param: ICommandParameter; var Directive: Integer);
var
  Values: TStringList;
  i: Integer;
begin
  if not Assigned(Param) then
    Exit;
  if Param.ParamType = ptBoolean then
  begin
    Suggestions.Add('true');
    Suggestions.Add('false');
  end
  else if Param.ParamType = ptEnum then
  begin
    Values := SplitAllowedValues(Param.AllowedValues);
    try
      for i := 0 to Values.Count - 1 do
        Suggestions.Add(Values[i]);
    finally
      Values.Free;
    end;
  end
  else
    Exit;
  Directive := Directive or CD_NOFILE;
end;

function TCLICompletionEngine.ResolveCommand(const Tokens: array of string;
  out Command: ICommand; out ParameterIndex: Integer): Boolean;
var
  SubCommand: ICommand;
begin
  if StartsStr('-', Tokens[0]) then
  begin
    Command := FRootCommand;
    ParameterIndex := 0;
  end
  else
  begin
    Command := FindCommandByName(FCommands, Tokens[0]);
    ParameterIndex := 1;
  end;

  Result := Assigned(Command);
  if not Result then
    Exit;

  while (ParameterIndex < Length(Tokens)) and
    not StartsStr('-', Tokens[ParameterIndex]) do
  begin
    SubCommand := FindCommandByName(Command.SubCommands, Tokens[ParameterIndex]);
    if not Assigned(SubCommand) then
      Break;
    Command := SubCommand;
    Inc(ParameterIndex);
  end;
end;

procedure TCLICompletionEngine.CompleteFlag(const Tokens: array of string;
  const Command: ICommand; const Suggestions: TStrings;
  var Directive: Integer);
var
  Current: string;
  Param: ICommandParameter;
begin
  Current := Tokens[High(Tokens)];
  Param := FindParameterByFlag(Command, Current);
  if Assigned(Param) and
    (Param.ParamType in [ptBoolean, ptEnum]) then
    AddParameterValues(Suggestions, Param, Directive)
  else if Command = FRootCommand then
    AddOptionFlags(Suggestions, Command, RootFlags, Current)
  else
    AddOptionFlags(Suggestions, Command, CommandFlags, Current);
end;

procedure TCLICompletionEngine.CompleteValueOrPosition(
  const Tokens: array of string; const Command: ICommand;
  const ParameterIndex: Integer; const Suggestions: TStrings;
  var Directive: Integer);
var
  i, PositionalCount, LastIndex: Integer;
  Param: ICommandParameter;
  SubCommand: ICommand;
begin
  LastIndex := High(Tokens);
  if (Length(Tokens) >= 2) and StartsStr('-', Tokens[LastIndex - 1]) and
    not StartsStr('-', Tokens[LastIndex]) then
  begin
    Param := FindParameterByFlag(Command, Tokens[LastIndex - 1]);
    AddParameterValues(Suggestions, Param, Directive);
    Exit;
  end;

  PositionalCount := 0;
  i := ParameterIndex;
  while i <= LastIndex - Ord(Tokens[LastIndex] <> '') do
  begin
    if not StartsStr('-', Tokens[i]) and (Tokens[i] <> '') then
      Inc(PositionalCount);
    if StartsStr('-', Tokens[i]) and (i + 1 <= LastIndex) and
      not StartsStr('-', Tokens[i + 1]) then
      Inc(i);
    Inc(i);
  end;

  if PositionalCount <> 0 then
    Exit;
  for SubCommand in Command.SubCommands do
    Suggestions.Add(SubCommand.Name);
  AddOptionFlags(Suggestions, Command, CommandFlags);
end;

function TCLICompletionEngine.Complete(
  const Tokens: array of string): TStringList;
var
  Command: ICommand;
  ParameterIndex, Directive: Integer;
  Current: string;
begin
  Result := TStringList.Create;
  Result.Duplicates := dupIgnore;
  Result.Sorted := False;
  Directive := 0;

  if Length(Tokens) = 0 then
  begin
    for Command in FCommands do
      Result.Add(Command.Name);
    Result.Add(':' + IntToStr(Directive));
    Exit;
  end;

  if StartsStr('-', Tokens[0]) and not Assigned(FRootCommand) then
  begin
    AddOptionFlags(Result, nil, RootFlags, Tokens[0]);
    Result.Add(':' + IntToStr(Directive));
    Exit;
  end;

  if not ResolveCommand(Tokens, Command, ParameterIndex) then
  begin
    Current := Tokens[0];
    for Command in FCommands do
      if StartsStr(LowerCase(Current), LowerCase(Command.Name)) then
        Result.Add(Command.Name);
    Result.Add(':' + IntToStr(Directive));
    Exit;
  end;

  Current := Tokens[High(Tokens)];
  if (Current <> '') and StartsStr('-', Current) then
    CompleteFlag(Tokens, Command, Result, Directive)
  else
    CompleteValueOrPosition(Tokens, Command, ParameterIndex, Result,
      Directive);
  Result.Add(':' + IntToStr(Directive));
end;

function CompleteCLI(const Tokens: array of string;
  const RootCommand: ICommand;
  const Commands: specialize TArray<ICommand>): TStringList;
var
  Engine: TCLICompletionEngine;
begin
  Engine := TCLICompletionEngine.Create(RootCommand, Commands);
  try
    Result := Engine.Complete(Tokens);
  finally
    Engine.Free;
  end;
end;

end.
