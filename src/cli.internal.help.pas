unit CLI.Internal.Help;

{$mode objfpc}{$H+}{$J-}

{ Renders every help screen. Each list is a two-column table whose width is
  measured from its own rows, so descriptions always line up. }

interface

uses
  SysUtils, StrUtils, Math, CLI.Interfaces, CLI.Console;

type
  TCommandArray = specialize TArray<ICommand>;
  TCLIHelpWriter = procedure(const Text: string; const Color: TConsoleColor;
    const UseColor: Boolean) of object;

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
    FWriter: TCLIHelpWriter;
    procedure WriteLine(const Text: string = '');
    procedure WriteHeading(const Text: string);
    procedure WriteRows(const Rows: THelpRows; const RowIndent: string);
    procedure WriteSection(const Heading: string; const Rows: THelpRows);
    procedure WriteVersion;
    procedure ShowCompleteCommand(const Command: ICommand;
      const ParentPath: string);
  public
    constructor Create(const AName, AVersion, AExecutableName: string;
      const ARootCommand: ICommand; const ACommands: TCommandArray;
      const AWriter: TCLIHelpWriter);
    procedure ShowGeneral;
    procedure ShowCommand(const Description: string;
      const Parameters: array of ICommandParameter;
      const SubCommands: array of ICommand; const CommandPath: string);
    procedure ShowComplete;
    procedure ShowBrief;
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

function ParameterDescription(const Param: ICommandParameter): string;
var
  IsOffByDefault: Boolean;
begin
  Result := Param.Description;
  if Param.Required then
    Result := Result + ' (required)';
  IsOffByDefault := (Param.ParamType = ptBoolean) and
    SameText(Param.DefaultValue, 'false');
  if (Param.DefaultValue <> '') and not IsOffByDefault then
    Result := Result + ' (default: ' + Param.DefaultValue + ')';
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
  AddRow(Result, '-h, --help', 'Show command help');
  AddRow(Result, '-v, --version', 'Show application version information');
end;

function GlobalOptionRows: THelpRows;
begin
  Result := nil;
  AddRow(Result, '-h, --help', 'Show this help message');
  AddRow(Result, '-v, --version', 'Show version information');
  AddRow(Result, '    --help-complete',
    'Show complete reference for all commands');
  AddRow(Result, '    --completion-file',
    'Output Bash completion script (redirect to a file)');
  AddRow(Result, '    --completion-file-pwsh',
    'Output PowerShell completion script (redirect to a .ps1 file)');
end;

{ TCLIHelpRenderer }

constructor TCLIHelpRenderer.Create(const AName, AVersion,
  AExecutableName: string; const ARootCommand: ICommand;
  const ACommands: TCommandArray; const AWriter: TCLIHelpWriter);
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

procedure TCLIHelpRenderer.ShowGeneral;
begin
  WriteVersion;
  WriteHeading('Usage:');
  if Assigned(FRootCommand) then
    WriteLine(Indent + FExecutableName + ' [options]');
  if not Assigned(FRootCommand) or (Length(FCommands) > 0) then
    WriteLine(Indent + FExecutableName + ' <command> [options]');
  WriteLine;

  if Assigned(FRootCommand) then
  begin
    if FRootCommand.Description <> '' then
    begin
      WriteLine(FRootCommand.Description);
      WriteLine;
    end;
    WriteSection('Options:', ParameterRows(FRootCommand.Parameters));
  end;

  WriteSection('Commands:', CommandRows(FCommands));
  WriteSection('Global Options:', GlobalOptionRows);

  if Length(FCommands) > 0 then
    WriteLine('Run "' + FExecutableName +
      ' <command> --help" for details about a command.');
end;

procedure TCLIHelpRenderer.ShowCommand(const Description: string;
  const Parameters: array of ICommandParameter;
  const SubCommands: array of ICommand; const CommandPath: string);
var
  UsagePath: string;
begin
  UsagePath := FExecutableName + ' ' + CommandPath;
  if Length(SubCommands) > 0 then
    UsagePath := UsagePath + ' <command>';

  WriteLine('Usage: ' + UsagePath + ' [options]');
  WriteLine;
  if Description <> '' then
  begin
    WriteLine(Description);
    WriteLine;
  end;

  WriteSection('Commands:', CommandRows(SubCommands));
  WriteSection('Options:', ParameterRows(Parameters));
  WriteSection('Built-in options:', CommandOptionRows);

  if Length(SubCommands) > 0 then
    WriteLine('Run "' + UsagePath + ' --help" for details about a command.');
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
  WriteLine(Indent + Path + ' - ' + Command.Description);
  WriteRows(ParameterRows(Command.Parameters), Indent + Indent);
  for SubCommand in Command.SubCommands do
    ShowCompleteCommand(SubCommand, Path + ' ');
end;

procedure TCLIHelpRenderer.ShowComplete;
var
  Command: ICommand;
begin
  WriteVersion;
  WriteHeading('DESCRIPTION');
  if Assigned(FRootCommand) and (FRootCommand.Description <> '') then
    WriteLine(Indent + FRootCommand.Description)
  else
    WriteLine(Indent + 'Complete reference for all commands and options');
  WriteLine;

  if Assigned(FRootCommand) then
    WriteSection('ROOT OPTIONS', ParameterRows(FRootCommand.Parameters));
  WriteSection('GLOBAL OPTIONS', GlobalOptionRows);

  if Length(FCommands) = 0 then
    Exit;
  WriteHeading('COMMANDS');
  for Command in FCommands do
    ShowCompleteCommand(Command, '');
end;

procedure TCLIHelpRenderer.ShowBrief;
begin
  if Assigned(FRootCommand) then
  begin
    WriteLine('Usage: ' + FExecutableName + ' [options]');
    if Length(FCommands) > 0 then
      WriteLine('       ' + FExecutableName + ' <command> [options]');
  end
  else
    WriteLine('Usage: ' + FExecutableName + ' <command> [options]');
  WriteLine;
  WriteSection('Commands:', CommandRows(FCommands));
  WriteLine('Use --help for more information.');
end;

end.
