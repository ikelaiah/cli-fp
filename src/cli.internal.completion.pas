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
  SysUtils, StrUtils, CLI.Internal.Commands, CLI.Internal.Parser, CLI.Internal.ParameterValues;

const
  CD_NOFILE = 4;

procedure AddValues(Suggestions: TStrings; Kind: TParameterType;
  const Choices, Prefix: string; var Directive: Integer);
var
  Values: TStringList;
  Candidate: string;
begin
  if Kind = ptBoolean then Values := SplitAllowedValues('true|false')
  else if Kind = ptEnum then Values := SplitAllowedValues(Choices)
  else Exit;
  try
    for Candidate in Values do
      if StartsText(Prefix, Candidate) then Suggestions.Add(Candidate);
  finally
    Values.Free;
  end;
  Directive := CD_NOFILE;
end;

{ Resolve only complete words. The final token may be a partial command. }
function ResolvePrefix(const Tokens: array of string; const Root: ICommand;
  const Commands: array of ICommand; out Index: Integer): ICommand;
var
  Child: ICommand;
begin
  Index := 0;
  if (Length(Commands) = 0) or
    ((Length(Tokens) > 0) and StartsStr('-', Tokens[0])) then Exit(Root);
  if High(Tokens) < 1 then Exit(nil);
  Result := FindCommandByName(Commands, Tokens[0]);
  Index := 1;
  while Assigned(Result) and (Index < High(Tokens)) and
    not StartsStr('-', Tokens[Index]) do
  begin
    Child := FindCommandByName(Result.SubCommands, Tokens[Index]);
    if not Assigned(Child) then Break;
    Result := Child;
    Inc(Index);
  end;
end;

procedure Suggest(const Tokens: array of string; const RootCommand: ICommand;
  const Commands: array of ICommand; Suggestions: TStrings; var Directive: Integer);
var
  Command, Child: ICommand;
  Param: ICommandParameter;
  Slots: specialize TArray<TArgumentSpec>;
  Current, Flag, Value: string;
  i, Slot, Last: Integer;
  Literal: Boolean;
begin
  Last := High(Tokens);
  Current := '';
  if Last >= 0 then Current := Tokens[Last];
  Command := ResolvePrefix(Tokens, RootCommand, Commands, i);
  if not Assigned(Command) then
  begin
    if Last > 0 then Exit;
    if StartsStr('-', Current) then
      AddOptionFlags(Suggestions, nil, RootFlags, Current)
    else
      for Child in Commands do
        if StartsText(Current, Child.Name) then Suggestions.Add(Child.Name);
    Exit;
  end;

  // Read the completed prefix. An option may consume the partial token.
  Literal := False;
  Slots := Command.Arguments;
  Slot := 0;
  while i < Last do
    case ReadToken(Command, Tokens, i, Literal, Flag, Value) of
      tkArgument:
        if (Slot > High(Slots)) or not Slots[Slot].Variadic then Inc(Slot);
      tkOption:
        if i > Last then
        begin
          Param := FindParameterByFlag(Command, Flag);
          if Assigned(Param) then
            AddValues(Suggestions, Param.ParamType, Param.AllowedValues, Current, Directive);
          Exit;
        end;
    end;

  if not Literal and StartsStr('-', Current) then
  begin
    Param := FindParameterByFlag(Command, Current);
    if Assigned(Param) and (Param.ParamType in [ptBoolean, ptEnum]) and
      ((Param.ParamType <> ptBoolean) or (Length(Slots) = 0)) then
      AddValues(Suggestions, Param.ParamType, Param.AllowedValues, '', Directive)
    else if Command = RootCommand then
      AddOptionFlags(Suggestions, Command, RootFlags, Current)
    else
      AddOptionFlags(Suggestions, Command, CommandFlags, Current);
    Exit;
  end;

  if Slot <= High(Slots) then
    AddValues(Suggestions, Slots[Slot].ParamType, Slots[Slot].AllowedValues,
      Current, Directive);
  if Literal or (Slot > 0) or (Directive <> 0) then Exit;
  for Child in Command.SubCommands do
    if StartsText(Current, Child.Name) then Suggestions.Add(Child.Name);
  if Current = '' then AddOptionFlags(Suggestions, Command, CommandFlags);
end;

function CompleteCLI(const Tokens: array of string;
  const RootCommand: ICommand;
  const Commands: specialize TArray<ICommand>): TStringList;
var
  Directive: Integer;
begin
  Result := TStringList.Create;
  try
    Directive := 0;
    Suggest(Tokens, RootCommand, Commands, Result, Directive);
    Result.Add(':' + IntToStr(Directive));
  except
    Result.Free;
    raise;
  end;
end;

end.
