unit CLI.Internal.Commands;

{$mode objfpc}{$H+}{$J-}

{ Ordered command metadata shared by dispatch, validation and completion. }

interface

uses
  Classes, CLI.Interfaces;

const
  RootFlags: array[0..6] of string = ('--help', '--help-complete',
    '--version', '--completion-file', '--completion-file-pwsh', '-h', '-v');
  CommandFlags: array[0..3] of string = ('--help', '-h', '--version', '-v');

function FindCommandByName(const Commands: array of ICommand;
  const Name: string): ICommand;
function CommandNames(const Commands: array of ICommand): specialize TArray<string>;
procedure AddOptionFlags(const Dest: TStrings; const Command: ICommand;
  const GlobalFlags: array of string; const Prefix: string = '');

implementation

uses
  SysUtils, StrUtils;

function FindCommandByName(const Commands: array of ICommand;
  const Name: string): ICommand;
var
  Cmd: ICommand;
begin
  for Cmd in Commands do
    if SameText(Cmd.Name, Name) then
      Exit(Cmd);
  Result := nil;
end;

function CommandNames(const Commands: array of ICommand): specialize TArray<string>;
var
  i: Integer;
begin
  Result := nil;
  SetLength(Result, Length(Commands));
  for i := 0 to High(Commands) do
    Result[i] := Commands[i].Name;
end;

procedure AddOptionFlags(const Dest: TStrings; const Command: ICommand;
  const GlobalFlags: array of string; const Prefix: string);
var
  Param: ICommandParameter;
  Flag, LowerPrefix: string;

  procedure AddAlias(const Alias: string);
  begin
    if (Alias <> '') and
      ((Prefix = '') or StartsStr(LowerPrefix, LowerCase(Alias))) then
      Dest.Add(Alias);
  end;

begin
  LowerPrefix := LowerCase(Prefix);
  if Assigned(Command) then
    for Param in Command.Parameters do
    begin
      AddAlias(Param.LongFlag);
      AddAlias(Param.ShortFlag);
    end;
  for Flag in GlobalFlags do
    if (Prefix = '') or StartsText(Prefix, Flag) then
      Dest.Add(Flag);
end;

end.
