unit Test_Output;

{$mode objfpc}{$H+}{$J-}

{ Covers what people read in the terminal: help layout, errors, and spinners. }

interface

uses
  {$IFDEF WINDOWS}Windows, {$ENDIF}Classes, SysUtils, fpcunit, testregistry,
  CLI.Application, Test_Support, CLI.Command, CLI.Interfaces, CLI.Progress,
  CLI.Console;

type
  TSilentCommand = class(TBaseCommand)
  public
    Executions: Integer;
    function Execute(const Context: IExecutionContext): Integer; override;
  end;

  TOutputTests = class(TTestCase)
  private
    FApp: TTestApplication;
    FOutput, FErrors: TStringList;
    function RunTool(const Args: array of string): Integer;
    { Adds "repo remote add" and returns the last command. }
    function AddRemoteGroup: TSilentCommand;
    function Messages: string;
    procedure AssertShows(const Expected: string);
    procedure AssertHides(const Unexpected: string);
    { Returns the column at which Text starts on the line containing it. }
    function ColumnOf(const Text: string): Integer;
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure LongFlagsKeepAColumnGap;
    procedure DescriptionsShareOneColumn;
    procedure OversizedCaptionUsesItsOwnLine;
    procedure FalseFlagDefaultIsHidden;
    procedure HintsShareOneBracket;
    procedure UsageOmitsWindowsExtension;
    procedure GroupUsageShowsCommandPlaceholder;
    procedure CompleteHelpListsFullPaths;
    procedure ErrorsPointToHelpInsteadOfPrintingIt;
    procedure TyposGetASuggestion;
    procedure UnrelatedWordsGetNoSuggestion;
    procedure UnknownCommandListsChoices;
    procedure ShortOnlyOptionIsNamedInErrors;
    procedure EnumErrorListsChoicesInDeclarationOrder;
    procedure RootOnlyAppReportsPositionalArgument;
    procedure ShortEqualsFormIsRejected;
    procedure ShortEqualsFormNeverPrintsItsValue;
    procedure GroupWithoutArgumentsShowsHelp;
    procedure GroupRejectsUnknownOptions;
    procedure GroupAcceptsItsOwnOptions;
    procedure GroupRejectsMalformedOptions;
    procedure NestedErrorsNameTheFullPath;
    procedure NestedGroupShowsHelp;
    procedure NestedGroupRejectsUnknownOptions;
    procedure NestedGroupRunsItsSubcommands;
    procedure RedirectedSpinnerWritesUtf8;
    procedure RedirectedTextWritesUtf8;
    {$IFDEF WINDOWS}
    procedure ConsoleSpinnerIgnoresCodePages;
    procedure ConsoleTextIgnoresCodePages;
    procedure ConsoleTextKeepsItsOrder;
    procedure ConsoleTextDecodesOtherEncodings;
    procedure ConsoleErrorsIgnoreCodePages;
    procedure ConsoleCaptionsIgnoreCodePages;
    procedure LongConsoleTextIsComplete;
    {$ENDIF}
  end;

implementation

function TSilentCommand.Execute(const Context: IExecutionContext): Integer;
begin
  Inc(Executions);
  Result := 0;
end;

procedure TOutputTests.SetUp;
var
  Repo, Clone: TSilentCommand;
begin
  FOutput := TStringList.Create;
  FErrors := TStringList.Create;
  FApp := TTestApplication.Create('Tool', '1.0.0');
  Repo := TSilentCommand.Create('repo', 'Repository commands');
  Clone := TSilentCommand.Create('clone', 'Clone a repository');
  Clone.AddUrlParameter('-u', '--url', 'Source', True);
  Clone.AddStringParameter('', '--configuration-file', 'Settings');
  Clone.AddFlag('-q', '--quiet', 'Say less');
  Clone.AddIntegerParameter('-j', '', 'Jobs');
  Repo.AddSubCommand(Clone);
  FApp.RegisterCommand(Repo);
end;

procedure TOutputTests.TearDown;
begin
  FApp.Free;
  FOutput.Free;
  FErrors.Free;
end;

function TOutputTests.RunTool(const Args: array of string): Integer;
begin
  FOutput.Clear;
  FErrors.Clear;
  Result := FApp.RunCaptured(Args, FOutput, FErrors);
  if Result = 0 then
    AssertEquals('Unexpected stderr', '', FErrors.Text)
  else if not FApp.DebugMode then
    AssertEquals('Unexpected stdout', '', FOutput.Text);
end;

function TOutputTests.AddRemoteGroup: TSilentCommand;
var
  Remote: TGroupCommand;
begin
  Remote := TGroupCommand.Create('remote', 'Remote commands');
  Result := TSilentCommand.Create('add', 'Add a remote');
  Remote.AddSubCommand(Result);
  (FApp.Commands[0] as TSilentCommand).AddSubCommand(Remote);
end;

function TOutputTests.Messages: string;
begin
  Result := FOutput.Text + FErrors.Text;
end;

procedure TOutputTests.AssertShows(const Expected: string);
begin
  AssertTrue('Expected "' + Expected + '" in:' + LineEnding + Messages,
    Pos(Expected, Messages) > 0);
end;

procedure TOutputTests.AssertHides(const Unexpected: string);
begin
  AssertEquals('Did not expect "' + Unexpected + '" in:' + LineEnding +
    Messages, 0, Pos(Unexpected, Messages));
end;

function TOutputTests.ColumnOf(const Text: string): Integer;
var
  Line: string;
begin
  Result := 0;
  for Line in FOutput do
  begin
    Result := Pos(Text, Line);
    if Result > 0 then
      Exit;
  end;
  Fail('Missing text: ' + Text);
end;

procedure TOutputTests.LongFlagsKeepAColumnGap;
begin
  RunTool(['repo', 'clone', '--help']);
  AssertShows('--configuration-file <text>  Settings');
end;

procedure TOutputTests.DescriptionsShareOneColumn;
begin
  RunTool(['repo', 'clone', '--help']);
  AssertEquals(ColumnOf('Settings'), ColumnOf('Source'));
  AssertEquals(ColumnOf('Settings'), ColumnOf('Say less'));
  AssertEquals(ColumnOf('Settings'), ColumnOf('Jobs'));

  RunTool(['--help']);
  AssertEquals(ColumnOf('Show this help message'),
    ColumnOf('Print a PowerShell completion script'));
end;

procedure TOutputTests.OversizedCaptionUsesItsOwnLine;
var
  Cmd: TSilentCommand;
begin
  Cmd := TSilentCommand.Create('wide', 'Wide options');
  Cmd.AddFlag('', '--an-option-name-that-is-really-very-long', 'Wrapped');
  Cmd.AddFlag('-s', '--small', 'Inline');
  FApp.RegisterCommand(Cmd);
  RunTool(['wide', '--help']);
  AssertShows('really-very-long' + LineEnding);
  AssertEquals(ColumnOf('Inline'), ColumnOf('Wrapped'));
end;

procedure TOutputTests.FalseFlagDefaultIsHidden;
begin
  RunTool(['repo', 'clone', '--help']);
  AssertHides('default: false');
end;

procedure TOutputTests.HintsShareOneBracket;
var
  Cmd: TSilentCommand;
begin
  Cmd := TSilentCommand.Create('log', 'Logging');
  Cmd.AddEnumParameter('-l', '--level', 'Log level', 'debug|info', False, 'info');
  Cmd.AddArrayParameter('-t', '--tags', 'Tags', True);
  Cmd.AddDateTimeParameter('-s', '--since', 'Start');
  FApp.RegisterCommand(Cmd);
  RunTool(['log', '--help']);
  AssertShows('Log level (one of: debug, info; default: info)');
  AssertShows('Tags (required; comma-separated)');
  AssertShows('Start (format: YYYY-MM-DD HH:MM)');
  AssertEquals('The description itself stays as written', 'Log level',
    Cmd.Parameters[0].Description);

  RunTool(['repo', 'clone', '--help']);
  AssertShows('Source (required)');
  AssertHides(')' + ' (');
end;

procedure TOutputTests.UsageOmitsWindowsExtension;
begin
  RunTool(['--help']);
  AssertShows('Usage: ' + ChangeFileExt(ExtractFileName(ParamStr(0)), '') +
    ' <command> [options]');
  {$IFDEF WINDOWS}
  AssertHides('.exe');
  {$ENDIF}
end;

procedure TOutputTests.GroupUsageShowsCommandPlaceholder;
begin
  RunTool(['repo', '--help']);
  AssertShows('repo <command> [options]');
end;

procedure TOutputTests.CompleteHelpListsFullPaths;
begin
  RunTool(['--help-complete']);
  AssertShows('  repo - Repository commands');
  AssertShows('  repo clone - Clone a repository');
end;

procedure TOutputTests.ErrorsPointToHelpInsteadOfPrintingIt;
begin
  AssertEquals(1, RunTool(['repo', 'clone']));
  AssertShows('Error: Required parameter "--url" not provided');
  AssertShows('repo clone --help" for usage.');
  AssertHides('Options:');
end;

procedure TOutputTests.TyposGetASuggestion;
begin
  AssertEquals(1, RunTool(['rep']));
  AssertShows('Did you mean "repo"?');
  AssertEquals('Swapped letters count as one typo', 1, RunTool(['repo', 'clnoe']));
  AssertShows('Did you mean "clone"?');
  AssertEquals(1, RunTool(['repo', 'clone', '--ulr', 'x']));
  AssertShows('Did you mean "--url"?');
  AssertEquals(1, RunTool(['repo', 'clone', '--quite']));
  AssertShows('Did you mean "--quiet"?');
end;

procedure TOutputTests.UnrelatedWordsGetNoSuggestion;
begin
  AssertEquals(1, RunTool(['deploy']));
  AssertHides('Did you mean');
end;

procedure TOutputTests.UnknownCommandListsChoices;
begin
  AssertEquals(1, RunTool(['deploy']));
  AssertShows('Error: Unknown command "deploy"');
  AssertShows('Available commands: repo');
  AssertShows('--help" for usage.');
  AssertHides('Usage:');

  AssertEquals(1, RunTool(['--quiet']));
  AssertShows('Error: No command specified');
  AssertShows('Available commands: repo');
end;

procedure TOutputTests.ShortOnlyOptionIsNamedInErrors;
begin
  AssertEquals(1, RunTool(['repo', 'clone', '--url', 'https://x', '-j', 'many']));
  AssertShows('Error: Parameter "-j" must be an integer');
end;

procedure TOutputTests.EnumErrorListsChoicesInDeclarationOrder;
var
  Cmd: TSilentCommand;
begin
  Cmd := TSilentCommand.Create('build', 'Build project');
  Cmd.AddEnumParameter('-m', '--mode', 'Mode', 'normal mode|fast mode');
  FApp.RegisterCommand(Cmd);

  AssertEquals(0, RunTool(['build', '-m', 'FAST MODE']));
  AssertEquals(1, RunTool(['build', '--mode=slow']));
  AssertShows('Error: Parameter "--mode" must be one of: normal mode, fast mode');
  AssertEquals(1, Cmd.Executions);
end;

procedure TOutputTests.RootOnlyAppReportsPositionalArgument;
begin
  FApp.Free;
  FApp := TTestApplication.Create('Tool', '1.0.0',
    TSilentCommand.Create('', 'Default action'));
  AssertEquals(1, RunTool(['Ada']));
  AssertShows('Error: Unexpected positional argument at position 1');
  AssertHides('Commands:');
  AssertHides('Ada --help');
end;

procedure TOutputTests.ShortEqualsFormIsRejected;
var
  Cmd: TSilentCommand;
begin
  Cmd := TSilentCommand.Create('greet', 'Greet');
  Cmd.AddStringParameter('-n', '--name', 'Name');
  FApp.RegisterCommand(Cmd);
  AssertEquals(1, RunTool(['greet', '-n=Ada']));
  AssertShows('Error: Short option "-n" takes a separate value');
  AssertEquals('Rejected input must not execute', 0, Cmd.Executions);
  AssertEquals(0, RunTool(['greet', '-n', 'key=value']));
  AssertEquals(0, RunTool(['greet', '--name=Ada']));
end;

procedure TOutputTests.ShortEqualsFormNeverPrintsItsValue;
var
  Cmd: TSilentCommand;
begin
  Cmd := TSilentCommand.Create('login', 'Log in');
  Cmd.AddPasswordParameter('-p', '--password', 'Password');
  FApp.RegisterCommand(Cmd);
  FApp.DebugMode := True;
  AssertEquals(1, RunTool(['login', '-p=hunter2']));
  AssertTrue(Pos('-p=[REDACTED]', FOutput.Text) > 0);
  AssertTrue(Pos('Short option "-p"', FErrors.Text) > 0);
  AssertHides('hunter2');
end;

procedure TOutputTests.GroupWithoutArgumentsShowsHelp;
var
  Group: TSilentCommand;
begin
  AssertEquals(0, RunTool(['repo']));
  AssertShows('repo <command> [options]');

  Group := TSilentCommand.Create('team', 'Team commands');
  Group.AddStringParameter('-n', '--name', 'Team name', True);
  Group.AddSubCommand(TSilentCommand.Create('list', 'List teams'));
  FApp.RegisterCommand(Group);
  AssertEquals('Help does not need required options', 0, RunTool(['team']));
  AssertShows('team <command> [options]');
  AssertEquals('Groups only show help', 0, Group.Executions);
end;

procedure TOutputTests.GroupRejectsUnknownOptions;
begin
  AssertEquals(1, RunTool(['repo', '--bogus']));
  AssertShows('Error: Unknown parameter "--bogus"');
  AssertShows('repo --help" for usage.');
  AssertHides('Usage:');

  AssertEquals('Help wins over an unknown option', 0,
    RunTool(['repo', '--bogus', '--help']));
  AssertEquals('Version wins over an unknown option', 0,
    RunTool(['repo', '--bogus', '--version']));
end;

procedure TOutputTests.GroupAcceptsItsOwnOptions;
var
  Group: TSilentCommand;
begin
  Group := TSilentCommand.Create('team', 'Team commands');
  Group.AddFlag('-q', '--quiet', 'Say less');
  Group.AddSubCommand(TSilentCommand.Create('list', 'List teams'));
  FApp.RegisterCommand(Group);
  AssertEquals(0, RunTool(['team', '--quiet']));
  AssertShows('team <command> [options]');
  AssertEquals(1, RunTool(['team', '--quite']));
  AssertShows('Did you mean "--quiet"?');
end;

procedure TOutputTests.GroupRejectsMalformedOptions;
begin
  AssertEquals(1, RunTool(['repo', '-x=1']));
  AssertShows('Error: Short option "-x" takes a separate value');
end;

procedure TOutputTests.NestedErrorsNameTheFullPath;
var
  Team, Member: TSilentCommand;
begin
  Team := TSilentCommand.Create('team', 'Team commands');
  Member := TSilentCommand.Create('member', 'Member commands');
  Member.AddSubCommand(TSilentCommand.Create('list', 'List members'));
  Team.AddSubCommand(Member);
  FApp.RegisterCommand(Team);
  AssertEquals(1, RunTool(['team', 'member', 'stray']));
  AssertShows('Unknown subcommand "stray" for team member');
end;

procedure TOutputTests.NestedGroupShowsHelp;
begin
  AddRemoteGroup;
  AssertEquals(0, RunTool(['repo', 'remote']));
  AssertShows('repo remote <command> [options]');
  AssertShows('Remote commands');
  AssertShows('Add a remote');
end;

procedure TOutputTests.NestedGroupRejectsUnknownOptions;
begin
  AddRemoteGroup;
  AssertEquals(1, RunTool(['repo', 'remote', '--bogus']));
  AssertShows('Unknown parameter "--bogus"');
end;

procedure TOutputTests.NestedGroupRunsItsSubcommands;
var
  Add: TSilentCommand;
begin
  Add := AddRemoteGroup;
  AssertEquals(0, RunTool(['repo', 'remote', 'add']));
  AssertEquals(1, Add.Executions);
end;

procedure TOutputTests.RedirectedSpinnerWritesUtf8;
const
  DotsFrame = #$E2#$A0#$8B;
var
  Spinner: IProgressIndicator;
  SavedOutput: Text;
  FileName: string;
begin
  FileName := GetTempFileName(GetTempDir, 'cli-fp-spinner-');
  SavedOutput := Output;
  AssignFile(Output, FileName);
  Rewrite(Output);
  try
    Spinner := CreateSpinner(ssDots);
    Spinner.Start;
    Spinner.Update(0, 'Working');
    Spinner.Stop;
  finally
    Close(Output);
    Output := SavedOutput;
  end;
  try
    FOutput.LoadFromFile(FileName);
    AssertShows(DotsFrame + ' Working');
  finally
    DeleteFile(FileName);
  end;
end;

procedure TOutputTests.RedirectedTextWritesUtf8;
const
  Cross = #$E2#$9C#$98;
var
  SavedOutput: Text;
  FileName: string;
begin
  FileName := GetTempFileName(GetTempDir, 'cli-fp-text-');
  SavedOutput := Output;
  AssignFile(Output, FileName);
  Rewrite(Output);
  try
    TConsole.Write(Cross);
    TConsole.WriteLn(' Failed');
  finally
    Close(Output);
    Output := SavedOutput;
  end;
  try
    FOutput.LoadFromFile(FileName);
    AssertEquals(1, FOutput.Count);
    AssertEquals(Cross + ' Failed', FOutput[0]);
  finally
    DeleteFile(FileName);
  end;
end;

{$IFDEF WINDOWS}
procedure TOutputTests.ConsoleSpinnerIgnoresCodePages;
const
  FirstFrames: array[TSpinnerStyle] of Word =
    ($280B, Ord('-'), $25D0, $25F0, $2190, $2801, $258F);
  LegacyCodePage = 437;
var
  Style: TSpinnerStyle;
  Spinner: IProgressIndicator;
  Screen, SavedHandle: THandle;
  Security: TSecurityAttributes;
  SavedCodePage: TSystemCodePage;
  Origin: TCoord;
  Shown: array[0..2] of WideChar;
  Count: DWORD;
begin
  Security := Default(TSecurityAttributes);
  Security.nLength := SizeOf(Security);
  Screen := CreateConsoleScreenBuffer(GENERIC_READ or GENERIC_WRITE, 0, Security,
    CONSOLE_TEXTMODE_BUFFER, nil);
  if Screen = INVALID_HANDLE_VALUE then
    Ignore('Needs a console');
  Flush(Output);
  SavedHandle := TTextRec(Output).Handle;
  SavedCodePage := GetTextCodePage(Output);
  try
    Origin.X := 0;
    Origin.Y := 0;
    for Style := Low(TSpinnerStyle) to High(TSpinnerStyle) do
    begin
      SetConsoleCursorPosition(Screen, Origin);
      TTextRec(Output).Handle := Screen;
      SetTextCodePage(Output, LegacyCodePage);
      Spinner := CreateSpinner(Style);
      Spinner.Start;
      Spinner.Update(0, 'x');
      Flush(Output);
      TTextRec(Output).Handle := SavedHandle;
      SetTextCodePage(Output, SavedCodePage);

      ReadConsoleOutputCharacterW(Screen, @Shown[0], Length(Shown), Origin, Count);
      AssertEquals('Symbol', FirstFrames[Style], Ord(Shown[0]));
      AssertEquals('Caption follows the symbol', 'x', string(Shown[2]));
    end;
  finally
    TTextRec(Output).Handle := SavedHandle;
    SetTextCodePage(Output, SavedCodePage);
    CloseHandle(Screen);
  end;
end;

type
  { Points a stream at a hidden console that uses a legacy code page. }
  TLegacyConsole = class
  private
    FStream: ^Text;
    FScreen, FSavedHandle: THandle;
    FSavedCodePage: TSystemCodePage;
  public
    constructor Create(var Stream: Text);
    destructor Destroy; override;
    function Shown(const Count: Integer): UnicodeString;
  end;

constructor TLegacyConsole.Create(var Stream: Text);
const
  LegacyCodePage = 437;
var
  Security: TSecurityAttributes;
  Size: TCoord;
begin
  Security := Default(TSecurityAttributes);
  Security.nLength := SizeOf(Security);
  FScreen := CreateConsoleScreenBuffer(GENERIC_READ or GENERIC_WRITE, 0,
    Security, CONSOLE_TEXTMODE_BUFFER, nil);
  if FScreen = INVALID_HANDLE_VALUE then
    raise EIgnoredTest.Create('Needs a console');
  Size.X := 120;
  Size.Y := 120;
  SetConsoleScreenBufferSize(FScreen, Size);
  Flush(Stream);
  FStream := @Stream;
  FSavedHandle := TTextRec(Stream).Handle;
  FSavedCodePage := GetTextCodePage(Stream);
  TTextRec(Stream).Handle := FScreen;
  SetTextCodePage(Stream, LegacyCodePage);
end;

destructor TLegacyConsole.Destroy;
begin
  if FStream <> nil then
  begin
    Flush(FStream^);
    TTextRec(FStream^).Handle := FSavedHandle;
    SetTextCodePage(FStream^, FSavedCodePage);
    CloseHandle(FScreen);
  end;
  inherited Destroy;
end;

{ Returns the first Count characters on the console. }
function TLegacyConsole.Shown(const Count: Integer): UnicodeString;
var
  Origin: TCoord;
  Done: DWORD;
begin
  Flush(FStream^);
  Origin.X := 0;
  Origin.Y := 0;
  Result := '';
  SetLength(Result, Count);
  ReadConsoleOutputCharacterW(FScreen, @Result[1], Count, Origin, Done);
end;

procedure TOutputTests.ConsoleTextIgnoresCodePages;
var
  Console: TLegacyConsole;
begin
  Console := TLegacyConsole.Create(Output);
  try
    TConsole.WriteLn(#$E2#$9C#$98' '#$E2#$96#$BA);
    AssertTrue(Console.Shown(4) = #$2718' '#$25BA' ');
  finally
    Console.Free;
  end;
end;

procedure TOutputTests.ConsoleTextKeepsItsOrder;
var
  Console: TLegacyConsole;
begin
  Console := TLegacyConsole.Create(Output);
  try
    TConsole.Write('a');
    TConsole.Write(#$E2#$9C#$98);
    TConsole.Write('b');
    AssertTrue(Console.Shown(3) = 'a'#$2718'b');
  finally
    Console.Free;
  end;
end;

procedure TOutputTests.ConsoleTextDecodesOtherEncodings;
var
  Console: TLegacyConsole;
  Tagged: RawByteString;
  Value: string;
begin
  Tagged := 'caf'#$E9;
  SetCodePage(Tagged, 1252, False);
  Value := Tagged;
  Console := TLegacyConsole.Create(Output);
  try
    TConsole.Write(Value);
    AssertTrue(Console.Shown(4) = 'caf'#$00E9);
  finally
    Console.Free;
  end;
end;

procedure TOutputTests.ConsoleErrorsIgnoreCodePages;
var
  Console: TLegacyConsole;
begin
  Console := TLegacyConsole.Create(StdErr);
  try
    TConsole.WriteErrorLn(#$E2#$9C#$98'x');
    AssertTrue(Console.Shown(2) = #$2718'x');
  finally
    Console.Free;
  end;
end;

procedure TOutputTests.ConsoleCaptionsIgnoreCodePages;
var
  Console: TLegacyConsole;
  Bar: IProgressIndicator;
begin
  Console := TLegacyConsole.Create(Output);
  try
    Bar := CreateProgressBar(100, 2);
    Bar.Start;
    Bar.Update(50, #$E2#$9C#$98);
    AssertTrue(Console.Shown(11) = '[= ]  50% '#$2718);
  finally
    Console.Free;
  end;
end;

procedure TOutputTests.LongConsoleTextIsComplete;
const
  Cross = #$E2#$9C#$98;
  Columns = 8100;  // More than one console write
var
  Console: TLegacyConsole;
  Value: string;
  Shown: UnicodeString;
  i: Integer;
begin
  Value := '';
  for i := 1 to Columns do
    Value := Value + Cross;
  Console := TLegacyConsole.Create(Output);
  try
    TConsole.Write(Value);
    Shown := Console.Shown(Columns);
    for i := 1 to Columns do
      if Shown[i] <> #$2718 then
        Fail('Missing symbol at ' + IntToStr(i));
  finally
    Console.Free;
  end;
end;
{$ENDIF}

initialization
  RegisterTest(TOutputTests);
end.
