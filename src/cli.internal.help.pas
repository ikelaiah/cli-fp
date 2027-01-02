unit CLI.Internal.Help;

{$mode objfpc}{$H+}{$J-}

{ Renders every help screen. Each list is a two-column table whose width is
  measured from its own rows, so descriptions always line up. }

interface

uses
  SysUtils, StrUtils, Math, CLI.Interfaces, CLI.Console;

type
  TCommandArray = specialize TArray<ICommand>;

  THelpRow = record
    Caption: string;
    Description: string;
  end;
  THelpRows = array of THelpRow;

  TCLIHelpRenderer = class
  private
    FName: string;
    FVersion: string;
    FExecutableName: string;
    FRootCommand: ICommand;
    FCommands: TCommandArray;
    FWriter: TCLIWriter;
    procedure WriteLine(const Text: string = '');
    procedure WriteHeading(const Text: string);
    procedure WriteRows(const Rows: THelpRows; const RowIndent: string);
    procedure WriteSection(const Heading: string; const Rows: THelpRows);
    procedure WriteVersion;
    procedure WriteUsage(const Forms: array of string);
    procedure WriteParagraph(const Text: string);
    procedure WriteFooter(const UsagePath: string);
    procedure ShowCompleteCommand(const Command: ICommand;
      const ParentPath: string);
  public
    constructor Create(const AName, AVersion, AExecutableName: string;
      const ARootCommand: ICommand; const ACommands: TCommandArray;
      const AWriter: TCLIWriter);
    procedure ShowGeneral;
    procedure ShowCommand(const Command: ICommand; const CommandPath: string);
    procedure ShowComplete;
  end;

implementation

const
  Indent = '  ';
  ColumnGap = 2;
  { Longer captions put their description on the next line instead of pushing
    every other description to the right. }
  MaxCaptionWidth = 32;

procedure AddRow(var Rows: THelpRows; const Caption, Description: string);
begin
  SetLength(Rows, Length(Rows) + 1);
  Rows[High(Rows)].Caption := Caption;
  Rows[High(Rows)].Description := Description;
end;

function MeasureCaptions(const Rows: THelpRows): Integer;
var
  Row: THelpRow;
begin
  Result := 0;
  for Row in Rows do
    if Length(Row.Caption) <= MaxCaptionWidth then
      Result := Max(Result, Length(Row.Caption));
end;

function ValuePlaceholder(const ParamType: TParameterType): string;
begin
  case ParamType of
    ptString: Result := ' <text>';
    ptInteger: Result := ' <integer>';
    ptFloat: Result := ' <number>';
    ptPath: Result := ' <path>';
    ptEnum: Result := ' <choice>';
    ptDateTime: Result := ' <datetime>';
    ptArray: Result := ' <list>';
    ptPassword: Result := ' <secret>';
    ptUrl: Result := ' <url>';
  else
    Result := '';  // Boolean flags need no value
  end;
end;

{ Long-only flags are indented to line up under "-x, --long". }
function FlagCaption(const Param: ICommandParameter): string;
begin
  if Param.ShortFlag = '' then
    Result := '    ' + Param.LongFlag
  else if Param.LongFlag = '' then
    Result := Param.ShortFlag
  else
    Result := Param.ShortFlag + ', ' + Param.LongFlag;
  Result := Result + ValuePlaceholder(Param.ParamType);
end;

procedure AddHint(var Hints: string; const Hint: string);
begin
  if Hints <> '' then
    Hints := Hints + '; ';
  Hints := Hints + Hint;
end;

{ Appends what the reader must know to pass a valid value, in one bracket:
  "Log level (one of: debug, info; default: info)". }
function ParameterDescription(const Param: ICommandParameter): string;
var
  Hints: string;
  IsOffByDefault: Boolean;
begin
  Hints := '';
  if Param.Required then
    AddHint(Hints, 'required');
  case Param.ParamType of
    ptEnum:
      if Param.AllowedValues <> '' then
        AddHint(Hints, 'one of: ' +
          StringReplace(Param.AllowedValues, '|', ', ', [rfReplaceAll]));
    ptDateTime: AddHint(Hints, 'format: YYYY-MM-DD HH:MM');
    ptArray: AddHint(Hints, 'comma-separated');
  end;
  IsOffByDefault := (Param.ParamType = ptBoolean) and
    SameText(Param.DefaultValue, 'false');
  if (Param.DefaultValue <> '') and not IsOffByDefault then
    AddHint(Hints, 'default: ' + Param.DefaultValue);

  Result := Param.Description;
  if Hints <> '' then
    Result := Trim(Result + ' (' + Hints + ')');
end;

function ArgumentCaption(const Slot: TArgumentSpec): string;
begin
  if Slot.Required then Result := '<' + Slot.Name + '>'
  else Result := '[' + Slot.Name + ']';
  if Slot.Variadic then Result := Result + '...';
end;

function ArgumentUsage(const Command: ICommand): string;
var
  Slot: TArgumentSpec;
begin
  Result := '';
  for Slot in Command.Arguments do
    Result := Result + ' ' + ArgumentCaption(Slot);
end;

function ArgumentRows(const Command: ICommand): THelpRows;
var
  Slot: TArgumentSpec;
  Details: string;
begin
  Result := nil;
  for Slot in Command.Arguments do
  begin
    Details := Slot.Description;
    if Slot.ParamType = ptEnum then
      Details := Trim(Details + ' (one of: ' +
        StringReplace(Slot.AllowedValues, '|', ', ', [rfReplaceAll]) + ')');
    AddRow(Result, ArgumentCaption(Slot), Details);
  end;
end;

function ParameterRows(const Parameters: array of ICommandParameter): THelpRows;
var
  Param: ICommandParameter;
begin
  Result := nil;
  for Param in Parameters do
    AddRow(Result, FlagCaption(Param), ParameterDescription(Param));
end;

function CommandRows(const Commands: array of ICommand): THelpRows;
var
  Command: ICommand;
begin
  Result := nil;
  for Command in Commands do
    AddRow(Result, Command.Name, Command.Description);
end;

function CommandOptionRows: THelpRows;
begin
  Result := nil;
  AddRow(Result, '-h, --help', 'Show this help message');
  AddRow(Result, '-v, --version', 'Show version information');
end;

function GlobalOptionRows: THelpRows;
begin
  Result := CommandOptionRows;
  AddRow(Result, '    --help-complete',
    'Show the full reference for every command');
  AddRow(Result, '    --completion-file',
    'Print a Bash completion script');
  AddRow(Result, '    --completion-file-pwsh',
    'Print a PowerShell completion script');
end;

{ TCLIHelpRenderer }

constructor TCLIHelpRenderer.Create(const AName, AVersion,
  AExecutableName: string; const ARootCommand: ICommand;
  const ACommands: TCommandArray; const AWriter: TCLIWriter);
begin
  inherited Create;
  FName := AName;
  FVersion := AVersion;
  FExecutableName := AExecutableName;
  FRootCommand := ARootCommand;
  FCommands := Copy(ACommands);
  FWriter := AWriter;
end;

procedure TCLIHelpRenderer.WriteLine(const Text: string);
begin
  FWriter(Text, ccWhite, False);
end;

procedure TCLIHelpRenderer.WriteHeading(const Text: string);
begin
  FWriter(Text, ccCyan, True);
end;

procedure TCLIHelpRenderer.WriteRows(const Rows: THelpRows;
  const RowIndent: string);
var
  Row: THelpRow;
  DescriptionColumn: Integer;
begin
  DescriptionColumn := MeasureCaptions(Rows) + ColumnGap;
  for Row in Rows do
    if Length(Row.Caption) + ColumnGap > DescriptionColumn then
    begin
      WriteLine(RowIndent + Row.Caption);
      WriteLine(RowIndent + StringOfChar(' ', DescriptionColumn) +
        Row.Description);
    end
    else
      WriteLine(RowIndent + PadRight(Row.Caption, DescriptionColumn) +
        Row.Description);
end;

{ Writes a heading and its rows, followed by a blank line. }
procedure TCLIHelpRenderer.WriteSection(const Heading: string;
  const Rows: THelpRows);
begin
  if Length(Rows) = 0 then
    Exit;
  WriteHeading(Heading);
  WriteRows(Rows, Indent);
  WriteLine;
end;

procedure TCLIHelpRenderer.WriteVersion;
begin
  WriteLine(FName + ' version ' + FVersion);
  WriteLine;
end;

{ Writes "Usage: a" and lines up any alternative forms beneath it. }
procedure TCLIHelpRenderer.WriteUsage(const Forms: array of string);
const
  Prefix = 'Usage: ';
var
  i: Integer;
begin
  for i := 0 to High(Forms) do
    if i = 0 then
      WriteLine(Prefix + Forms[i])
    else
      WriteLine(StringOfChar(' ', Length(Prefix)) + Forms[i]);
  WriteLine;
end;

procedure TCLIHelpRenderer.WriteParagraph(const Text: string);
begin
  if Text = '' then
    Exit;
  WriteLine(Text);
  WriteLine;
end;

procedure TCLIHelpRenderer.WriteFooter(const UsagePath: string);
begin
  WriteLine('Run "' + UsagePath + ' <command> --help" for details about a command.');
end;

procedure TCLIHelpRenderer.ShowGeneral;
var
  CommandForm: string;
begin
  WriteVersion;
  CommandForm := FExecutableName + ' <command> [options]';
  if not Assigned(FRootCommand) then
    WriteUsage([CommandForm])
  else if Length(FCommands) = 0 then
    WriteUsage([FExecutableName + ' [options]' + ArgumentUsage(FRootCommand)])
  else
    WriteUsage([FExecutableName + ' [options]' + ArgumentUsage(FRootCommand), CommandForm]);

  if Assigned(FRootCommand) then
  begin
    WriteParagraph(FRootCommand.Description);
    WriteSection('Arguments:', ArgumentRows(FRootCommand));
    WriteSection('Options:', ParameterRows(FRootCommand.Parameters));
  end;
  WriteSection('Commands:', CommandRows(FCommands));
  WriteSection('Global options:', GlobalOptionRows);

  if Length(FCommands) > 0 then
    WriteFooter(FExecutableName);
end;

procedure TCLIHelpRenderer.ShowCommand(const Command: ICommand;
  const CommandPath: string);
var
  CommandPrefix: string;
begin
  CommandPrefix := FExecutableName + ' ' + CommandPath;
  if Length(Command.SubCommands) > 0 then
    WriteUsage([CommandPrefix + ' <command> [options]'])
  else
    WriteUsage([CommandPrefix + ' [options]' + ArgumentUsage(Command)]);
  WriteParagraph(Command.Description);

  WriteSection('Commands:', CommandRows(Command.SubCommands));
  WriteSection('Arguments:', ArgumentRows(Command));
  WriteSection('Options:', ParameterRows(Command.Parameters));
  WriteSection('Global options:', CommandOptionRows);

  if Length(Command.SubCommands) > 0 then
    WriteFooter(CommandPrefix);
end;

{ Lists each command under its full path, such as "repo remote add". }
procedure TCLIHelpRenderer.ShowCompleteCommand(const Command: ICommand;
  const ParentPath: string);
var
  Path: string;
  SubCommand: ICommand;
begin
  Path := ParentPath + Command.Name;
  WriteLine;
  if Command.Description = '' then
    WriteLine(Indent + Path)
  else
    WriteLine(Indent + Path + ' - ' + Command.Description);
  WriteRows(ArgumentRows(Command), Indent + Indent);
  WriteRows(ParameterRows(Command.Parameters), Indent + Indent);
  for SubCommand in Command.SubCommands do
    ShowCompleteCommand(SubCommand, Path + ' ');
end;

procedure TCLIHelpRenderer.ShowComplete;
var
  Command: ICommand;
begin
  WriteVersion;
  if Assigned(FRootCommand) and (FRootCommand.Description <> '') then
    WriteParagraph(FRootCommand.Description)
  else
    WriteParagraph('Complete reference for all commands and options.');

  if Assigned(FRootCommand) then
  begin
    WriteSection('Arguments:', ArgumentRows(FRootCommand));
    WriteSection('Options:', ParameterRows(FRootCommand.Parameters));
  end;
  WriteSection('Global options:', GlobalOptionRows);

  if Length(FCommands) = 0 then
    Exit;
  WriteHeading('Commands:');
  for Command in FCommands do
    ShowCompleteCommand(Command, '');
end;

end.
