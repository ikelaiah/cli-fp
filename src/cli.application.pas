unit CLI.Application;

{$mode objfpc}{$H+}{$J-}

{ This unit implements the core CLI application functionality.
  It owns application setup, command selection, parsing coordination,
  dispatch, help orchestration, and completion orchestration. Shell-script
  rendering is delegated to CLI.Internal.CompletionScripts. }

interface

uses
  Classes, SysUtils, Generics.Collections, Generics.Defaults, CLI.Interfaces,
  CLI.Console, CLI.Internal.Help;

type
  { List type for storing registered commands }
  TCommandList = specialize TList<ICommand>;

  { Completion protocol and legacy callback types }
  TStringArray = array of string;

  { Legacy callback signatures retained for 1.x source compatibility. }
  TFlagValueCompletionFunc = function (Args: TStringArray; ToComplete: string): TStringArray;
  TPositionalCompletionFunc = function (Args: TStringArray; ToComplete: string): TStringArray;

  { Legacy callback records retained for 1.x source compatibility. }
  TFlagCompletionEntry = record
    Key: string;
    Callback: TFlagValueCompletionFunc;
  end;
  TFlagCompletionList = array of TFlagCompletionEntry;

  TPosCompletionEntry = record
    Key: string;
    Callback: TPositionalCompletionFunc;
  end;
  TPosCompletionList = array of TPosCompletionEntry;

  { TCLIApplication - Main application class that implements ICLIApplication
    Handles:
    - Command registration and management
    - Command-line parsing
    - Parameter validation
    - Help and completion orchestration
    - Command dispatch }
  TCLIApplication = class(TInterfacedObject, ICLIApplication)
  private
    FName: string;              // Application name
    FVersion: string;           // Application version
    FRootCommand: ICommand;     // Optional command executed without a name
    FCommands: TCommandList;    // List of registered commands
    FDebugMode: Boolean;
    function CommandSnapshot: specialize TArray<ICommand>;
    function DoComplete(const Tokens: TStringArray): TStringList;
  public
    { Creates a new CLI application instance
      @param AName Application name
      @param AVersion Application version }
    constructor Create(const AName, AVersion: string;
      const ARootCommand: ICommand = nil);

    { Cleans up application resources }
    destructor Destroy; override;

    { Registers a new command with the application
      @param Command The command to register
      @raises Exception if command with same name exists }
    procedure RegisterCommand(const Command: ICommand);

    { Executes the application
      Parses command line, validates parameters, and runs command
      @returns Integer exit code (0 for success, non-zero for error) }
    function Execute: Integer;
    { Runs one invocation. Args excludes the executable name. }
    function Run(const Args: array of string): Integer;

    { Debug mode flag - enables detailed output when true }
    property DebugMode: Boolean read FDebugMode write FDebugMode;

    { Application version string }
    property Version: string read FVersion;

    { Optional command executed when no named command is supplied }
    property RootCommand: ICommand read FRootCommand;

    { Returns a snapshot of the registered commands. }
    property Commands: specialize TArray<ICommand> read CommandSnapshot;

    { Deprecated no-op callback registration retained for 1.x source
      compatibility. Built-in metadata completion is unaffected. }
    procedure RegisterFlagValueCompletion(const CommandPath, FlagName: string;
      Func: TFlagValueCompletionFunc);
      deprecated 'Custom completion callbacks are non-functional and will be removed in v2.0.0';
    procedure RegisterPositionalCompletion(const CommandPath: string;
      ArgIndex: Integer; Func: TPositionalCompletionFunc);
      deprecated 'Custom completion callbacks are non-functional and will be removed in v2.0.0';

    {$IFDEF CLI_FP_TESTING}
    function TestComplete(const Tokens: TStringArray): TStringList;
    { Captures output from the normal execution path for framework tests only. }
    function TestExecuteAndCapture(const Args: TStringArray;
      const Output: TStrings): Integer;
    {$ENDIF}
  end;

const
  { Completion directive bits (Cobra-like) }
  CD_ERROR = 1;
  CD_NOSPACE = 2;
  CD_NOFILE = 4;
  CD_KEEPORDER = 8;

{ Helper function to create a new CLI application instance
  @param Name Application name
  @param Version Application version
  @returns ICLIApplication interface to the new instance }
function CreateCLIApplication(const Name, Version: string): ICLIApplication; overload;

{ Creates an application with an optional executable root command.
  The root command's name is not part of the command line. }
function CreateCLIApplication(const Name, Version: string;
  const RootCommand: ICommand): ICLIApplication; overload;

implementation

uses
  StrUtils, CLI.Command, CLI.Internal.Parser, CLI.Internal.ParameterValues, CLI.Internal.Completion,
  CLI.Internal.Commands, CLI.Internal.CompletionScripts, CLI.Internal.Text, CLI.Validation;

type
  { Each Run owns one invocation, including its parser storage and output. }
  TInvocation = class
  private
    FApp: TCLIApplication;
    FCurrentCommand: ICommand;  // Currently executing command
    FParsedParams: TStringList; // Parsed command-line parameters
    FParamStartIndex: Integer;  // Index where command parameters start
    FArguments: TStringArray;   // Current arguments, excluding the executable
    {$IFDEF CLI_FP_TESTING}
    FOutputCapture: TStrings;
    function CaptureOutput(const Text: string): Boolean;
    {$ENDIF}

    { Writes help output to the console, or to the active test capture. }
    procedure WriteOutput(const Text: string); overload;
    procedure WriteOutput(const Text: string; const Color: TConsoleColor); overload;
    procedure WriteHelpLine(const Text: string; const Color: TConsoleColor;
      const UseColor: Boolean);

    { Writes one line to stderr, or to the active test capture. }
    procedure WriteErrorOutput(const Text: string); overload;
    procedure WriteErrorOutput(const Text: string; const Color: TConsoleColor); overload;

    { Reports a usage problem. }
    procedure WriteError(const Text: string);

    { Suggests the candidate closest to a mistyped word, when there is one. }
    procedure WriteSuggestion(const Typed: string;
      const Candidates: array of string);

    { Lists the names a mistyped command could have been. }
    procedure WriteAvailable(const Kind: string; const Names: array of string);

    { Points to the help screen that explains the selected command. }
    procedure WriteHelpHint;

    { Returns the typed command path, such as "repo clone". }
    function CurrentCommandPath: string;

    function CreateHelpRenderer(const Writer: TCLIHelpWriter): TCLIHelpRenderer;

    { Parses command-line arguments into FParsedParams
      Handles both --param=value and -p value formats }
    function ParseCommandLine: Boolean;
    procedure WriteParserTrace(const Text: string);
    function HandleCurrentCommandVersion: Boolean;

    { Returns the current number of arguments. }
    function ArgumentCount: Integer;

    { Returns a one-based argument, or an empty string when out of range. }
    function ArgumentAt(const Index: Integer): string;

    { Executes using the arguments already stored in FArguments. }
    function ExecuteArguments: Integer;

    { Handles requests that do not select or execute a command. }
    function HandleGlobalRequest: Boolean;

    { Selects the root or named command and resolves its subcommand path. }
    function SelectCurrentCommand: Boolean;

    { Shows command help when it was requested. }
    function HandleCurrentCommandHelp: Boolean;

    { True when a top-level command has subcommands, so running it alone only
      shows help }
    function CurrentCommandIsGroup: Boolean;

    { Parses, validates, and executes FCurrentCommand. }
    function ExecuteCurrentCommand: Integer;

    { Shows general help with command list and global options }
    procedure ShowHelp;

    { Shows application version }
    procedure ShowVersion;

    { Shows detailed help for a specific command
      @param Command The command to show help for }
    procedure ShowCommandHelp(const Command: ICommand);

    { Finds a command by name
      @param Name The command name to find
      @returns ICommand if found, nil if not found }
    function FindCommand(const Name: string): ICommand;

    { Reports the first parsed option the current command does not define
      @returns True if every option is known }
    function OptionsAreKnown: Boolean;

    { Shows complete help for all commands. }
    procedure ShowCompleteHelp;

    { Gets list of valid parameter flags for current command
      @returns TStringList containing all valid flags }
    function GetValidParameterFlags: TStringList;

    { Hidden completion entrypoint handler (invoked when first arg is '__complete') }
    procedure HandleCompletion;

  public
    constructor Create(App: TCLIApplication; const Args: array of string);
    destructor Destroy; override;
  end;

constructor TCLIApplication.Create(const AName, AVersion: string;
  const ARootCommand: ICommand);
begin
  inherited Create;
  FName := AName;
  FVersion := AVersion;
  FRootCommand := ARootCommand;
  if Assigned(FRootCommand) then
    ValidateCommandTree(FRootCommand, 'Root command', True);
  FCommands := TCommandList.Create;
end;

constructor TInvocation.Create(App: TCLIApplication; const Args: array of string);
var
  i: Integer;
begin
  inherited Create;
  FApp := App;
  FParsedParams := TStringList.Create;
  SetLength(FArguments, Length(Args));
  for i := 0 to High(Args) do
    FArguments[i] := Args[i];
end;

destructor TInvocation.Destroy;
begin
  FParsedParams.Free;
  inherited;
end;

{$IFDEF CLI_FP_TESTING}
function TInvocation.CaptureOutput(const Text: string): Boolean;
begin
  Result := Assigned(FOutputCapture);
  if Result then
    FOutputCapture.Add(SanitizeTerminalText(Text));
end;
{$ENDIF}

procedure TInvocation.WriteOutput(const Text: string);
begin
  {$IFDEF CLI_FP_TESTING}
  if CaptureOutput(Text) then
    Exit;
  {$ENDIF}
  TConsole.WriteLn(Text);
end;

procedure TInvocation.WriteOutput(const Text: string;
  const Color: TConsoleColor);
begin
  {$IFDEF CLI_FP_TESTING}
  if CaptureOutput(Text) then
    Exit;
  {$ENDIF}
  TConsole.WriteLn(Text, Color);
end;

procedure TInvocation.WriteHelpLine(const Text: string;
  const Color: TConsoleColor; const UseColor: Boolean);
begin
  if UseColor then
    WriteOutput(Text, Color)
  else
    WriteOutput(Text);
end;

function TCLIApplication.CommandSnapshot: specialize TArray<ICommand>;
var
  i: Integer;
begin
  Result := nil;
  SetLength(Result, FCommands.Count);
  for i := 0 to FCommands.Count - 1 do
    Result[i] := FCommands[i];
end;

procedure TInvocation.WriteErrorOutput(const Text: string);
begin
  {$IFDEF CLI_FP_TESTING}
  if CaptureOutput(Text) then
    Exit;
  {$ENDIF}
  TConsole.WriteErrorLn(Text);
end;

procedure TInvocation.WriteErrorOutput(const Text: string;
  const Color: TConsoleColor);
begin
  {$IFDEF CLI_FP_TESTING}
  if CaptureOutput(Text) then
    Exit;
  {$ENDIF}
  TConsole.WriteErrorLn(Text, Color);
end;

procedure TInvocation.WriteError(const Text: string);
begin
  WriteErrorOutput('Error: ' + Text, ccRed);
end;

procedure TInvocation.WriteSuggestion(const Typed: string;
  const Candidates: array of string);
var
  Suggestion: string;
begin
  Suggestion := ClosestMatch(Typed, Candidates);
  if Suggestion <> '' then
    WriteErrorOutput('Did you mean "' + Suggestion + '"?', ccYellow);
end;

procedure TInvocation.WriteAvailable(const Kind: string;
  const Names: array of string);
begin
  if Length(Names) > 0 then
    WriteErrorOutput('Available ' + Kind + ': ' + string.Join(', ', Names));
end;

procedure TInvocation.WriteHelpHint;
var
  HelpCommand: string;
begin
  HelpCommand := ProgramName;
  if Assigned(FCurrentCommand) and (FCurrentCommand <> FApp.FRootCommand) then
    HelpCommand := HelpCommand + ' ' + CurrentCommandPath;
  WriteErrorOutput('Run "' + HelpCommand + ' --help" for usage.');
end;

function TInvocation.CurrentCommandPath: string;
var
  i: Integer;
begin
  Result := '';
  for i := 1 to FParamStartIndex - 1 do
    Result := Trim(Result + ' ' + ArgumentAt(i));
end;

function TInvocation.CreateHelpRenderer(
  const Writer: TCLIHelpWriter): TCLIHelpRenderer;
begin
  Result := TCLIHelpRenderer.Create(FApp.FName, FApp.FVersion, ProgramName, FApp.FRootCommand,
    FApp.CommandSnapshot, Writer);
end;

destructor TCLIApplication.Destroy;
begin
  FCommands.Free;
  inherited;
end;

procedure TCLIApplication.RegisterCommand(const Command: ICommand);
var
  i: Integer;
begin
  if not Assigned(Command) then
    raise EArgumentNilException.Create('Registered command cannot be nil');
  ValidateCommandTree(Command, 'Registered command');
  // Check for duplicate command names
  for i := 0 to FCommands.Count - 1 do
    if SameText(FCommands[i].Name, Command.Name) then
      raise EArgumentException.CreateFmt('Command "%s" is already registered', [Command.Name]);

  FCommands.Add(Command);
end;

function TCLIApplication.Execute: Integer;
var
  Args: TStringArray;
  i: Integer;
begin
  SetLength(Args, ParamCount);
  for i := 1 to ParamCount do
    Args[i - 1] := ParamStr(i);
  Result := Run(Args);
end;

function TCLIApplication.Run(const Args: array of string): Integer;
var
  Invocation: TInvocation;
begin
  Invocation := TInvocation.Create(Self, Args);
  try
    Result := Invocation.ExecuteArguments;
  finally
    Invocation.Free;
  end;
end;

function TInvocation.ArgumentCount: Integer;
begin
  Result := Length(FArguments);
end;

function TInvocation.ArgumentAt(const Index: Integer): string;
begin
  if (Index < 1) or (Index > ArgumentCount) then
    Exit('');
  Result := FArguments[Index - 1];
end;

{ Handles completion, help, version, and shell-script requests. }
function TInvocation.HandleGlobalRequest: Boolean;

  procedure WriteScript(const Script: TCompletionScript);
  var
    Line: TCompletionScriptLine;
  begin
    for Line in Script do
      if Line.CaptureThroughApplication then
        WriteOutput(Line.Text)
      else
        TConsole.WriteLn(Line.Text);
  end;

begin
  Result := True;

  if ArgumentAt(1) = '__complete' then
  begin
    HandleCompletion;
    Exit;
  end;

  if (ArgumentCount >= 1) and
    ((ArgumentAt(1) = '-h') or (ArgumentAt(1) = '--help')) then
  begin
    ShowHelp;
    Exit;
  end;

  if (ArgumentCount >= 1) and (ArgumentAt(1) = '--help-complete') then
  begin
    ShowCompleteHelp;
    Exit;
  end;

  if (ArgumentCount >= 1) and
    (SameText(ArgumentAt(1), '-v') or SameText(ArgumentAt(1), '--version')) then
  begin
    ShowVersion;
    Exit;
  end;

  if ArgumentAt(1) = '--completion-file' then
  begin
    if (ArgumentCount > 1) and
      ((Pos('.bashrc', LowerCase(ArgumentAt(2))) > 0) or
       (Pos('.bash_profile', LowerCase(ArgumentAt(2))) > 0)) then
    begin
      TConsole.WriteErrorLn('Warning: Do NOT write completion scripts directly to .bashrc or .bash_profile! Source them instead to avoid polluting your shell config.', ccYellow);
      TConsole.WriteErrorLn('Example:');
      TConsole.WriteErrorLn('  ./'+ExtractFileName(ParamStr(0))+' --completion-file > myapp-completion.sh');
      TConsole.WriteErrorLn('  echo "source $(pwd)/myapp-completion.sh" >> ~/.bashrc');
      TConsole.WriteErrorLn('');
    end;
    WriteScript(RenderBashCompletionScript(FApp.FName, FApp.CommandSnapshot, FApp.FRootCommand,
      ExtractFileName(ParamStr(0)), ParamStr(0), FApp.FDebugMode));
    Exit;
  end;

  if ArgumentAt(1) = '--completion-file-pwsh' then
  begin
    TConsole.WriteLn('# Usage: ./' + ExtractFileName(ParamStr(0)) + ' --completion-file-pwsh > myapp-completion.ps1');
    TConsole.WriteLn('# Then in PowerShell:');
    TConsole.WriteLn('#   . ./myapp-completion.ps1');
    TConsole.WriteLn('# To make it permanent, add the above line to your $PROFILE');
    WriteScript(RenderPowerShellCompletionScript(ExtractFileName(ParamStr(0)),
      ParamStr(0)));
    Exit;
  end;

  Result := False;
end;

function TInvocation.SelectCurrentCommand: Boolean;
var
  CmdName, SubCmdName: string;
  SubCmd: ICommand;
  Children: specialize TArray<ICommand>;
  Names: specialize TArray<string>;
  i: Integer;
begin
  Result := False;
  CmdName := ArgumentAt(1);

  if StartsStr('-', CmdName) then
  begin
    if not Assigned(FApp.FRootCommand) then
    begin
      WriteError('No command specified');
      WriteAvailable('commands', CommandNames(FApp.CommandSnapshot));
      WriteHelpHint;
      Exit;
    end;
    FCurrentCommand := FApp.FRootCommand;
    FParamStartIndex := 1;
    Exit(True);
  end;

  FCurrentCommand := FindCommand(CmdName);
  if not Assigned(FCurrentCommand) then
  begin
    if FApp.FCommands.Count = 0 then
      WriteError('Unexpected positional argument "' + CmdName + '"')
    else
    begin
      WriteError('Unknown command "' + CmdName + '"');
      Names := CommandNames(FApp.CommandSnapshot);
      WriteSuggestion(CmdName, Names);
      WriteAvailable('commands', Names);
    end;
    WriteHelpHint;
    Exit;
  end;

  i := 2;
  while (i <= ArgumentCount) and not StartsStr('-', ArgumentAt(i)) do
  begin
    SubCmdName := ArgumentAt(i);
    Children := FCurrentCommand.SubCommands;
    if Length(Children) = 0 then
    begin
      WriteError('Unexpected positional argument "' + SubCmdName + '"');
      WriteHelpHint;
      Exit;
    end;
    SubCmd := FindCommandByName(Children, SubCmdName);
    if not Assigned(SubCmd) then
    begin
      WriteError('Unknown subcommand "' + SubCmdName + '" for ' +
        CurrentCommandPath);
      Names := CommandNames(Children);
      WriteSuggestion(SubCmdName, Names);
      WriteAvailable('subcommands', Names);
      WriteHelpHint;
      Exit;
    end;

    FCurrentCommand := SubCmd;
    Inc(FParamStartIndex);
    Inc(i);
  end;
  Result := True;
end;

function TInvocation.HandleCurrentCommandHelp: Boolean;
var
  i: Integer;
begin
  Result := True;
  for i := FParamStartIndex to ArgumentCount do
    if (ArgumentAt(i) = '-h') or (ArgumentAt(i) = '--help') then
    begin
      if FCurrentCommand = FApp.FRootCommand then
        ShowHelp
      else
        ShowCommandHelp(FCurrentCommand);
      Exit;
    end;
  Result := False;
end;

function TInvocation.CurrentCommandIsGroup: Boolean;
begin
  Result := (FCurrentCommand <> FApp.FRootCommand) and
    (Length(FCurrentCommand.SubCommands) > 0) and (FParamStartIndex = 2);
end;

function TInvocation.ExecuteArguments: Integer;
begin
  Result := 0;
  FParamStartIndex := 2;

  if ArgumentCount = 0 then
  begin
    if not Assigned(FApp.FRootCommand) then
    begin
      ShowHelp;
      Exit;
    end;
    FCurrentCommand := FApp.FRootCommand;
    FParamStartIndex := 1;
    Exit(ExecuteCurrentCommand);
  end;

  if HandleGlobalRequest then
    Exit;
  if not SelectCurrentCommand then
    Exit(1);
  if HandleCurrentCommandVersion then
    Exit;
  if HandleCurrentCommandHelp then
    Exit;
  Result := ExecuteCurrentCommand;
end;

{ Parses, validates, and executes the selected command. }
function TInvocation.ExecuteCurrentCommand: Integer;
var
  Context: IExecutionContext;
  Problem: string;
begin
  if not ParseCommandLine then
    Exit(1);

  if not OptionsAreKnown then
    Exit(1);
  if CurrentCommandIsGroup then
  begin
    ShowCommandHelp(FCurrentCommand);
    Exit(0);
  end;

  Context := BuildContext(FCurrentCommand, FParsedParams, Problem);
  if not Assigned(Context) then
  begin
    WriteError(Problem);
    WriteHelpHint;
    Exit(1);
  end;
  if FCurrentCommand is TGroupCommand then
  begin
    ShowCommandHelp(FCurrentCommand);
    Exit(0);
  end;

  try
    Result := FCurrentCommand.Execute(Context);
  except
    on E: Exception do
    begin
      WriteErrorOutput('Error executing command: ' + E.Message, ccRed);
      Result := 1;
    end;
  end;
end;

function TInvocation.HandleCurrentCommandVersion: Boolean;
begin
  Result := HasVersionOption(FCurrentCommand, FArguments, FParamStartIndex);
  if Result then
    ShowVersion;
end;

procedure TInvocation.WriteParserTrace(const Text: string);
begin
  WriteOutput(Text, ccCyan);
end;

function TInvocation.ParseCommandLine: Boolean;
var
  Trace: TParserTrace;
  Problem: string;
begin
  Trace := nil;
  if FApp.FDebugMode then
    Trace := @WriteParserTrace;
  Problem := ParseOptions(FCurrentCommand, FArguments, FParamStartIndex,
    FParsedParams, Trace);
  Result := Problem = '';
  if not Result then
  begin
    WriteError(Problem);
    WriteHelpHint;
  end;
end;

function TInvocation.FindCommand(const Name: string): ICommand;
var
  i: Integer;
begin
  Result := nil;
  for i := 0 to FApp.FCommands.Count - 1 do
    if SameText(FApp.FCommands[i].Name, Name) then
      Exit(FApp.FCommands[i]);
end;

function TInvocation.GetValidParameterFlags: TStringList;
begin
  Result := TStringList.Create;
  Result.CaseSensitive := False;
  AddOptionFlags(Result, FCurrentCommand, CommandFlags);
end;

function TInvocation.OptionsAreKnown: Boolean;
var
  ValidFlags: TStringList;
  i: Integer;
  Flag: string;
begin
  Result := True;
  if FParsedParams.Count = 0 then
    Exit;
  ValidFlags := GetValidParameterFlags;
  try
    for i := 0 to FParsedParams.Count - 1 do
    begin
      Flag := FParsedParams.Names[i];
      if (Flag <> '') and (ValidFlags.IndexOf(Flag) = -1) then
      begin
        WriteError('Unknown parameter "' + Flag + '"');
        WriteSuggestion(Flag, ValidFlags.ToStringArray);
        WriteHelpHint;
        Exit(False);
      end;
    end;
  finally
    ValidFlags.Free;
  end;
end;

procedure TInvocation.ShowHelp;
var
  Renderer: TCLIHelpRenderer;
begin
  Renderer := CreateHelpRenderer(@WriteHelpLine);
  try
    Renderer.ShowGeneral;
  finally
    Renderer.Free;
  end;
end;

procedure TInvocation.ShowCommandHelp(const Command: ICommand);
var
  Renderer: TCLIHelpRenderer;
begin
  Renderer := CreateHelpRenderer(@WriteHelpLine);
  try
    Renderer.ShowCommand(Command.Description, Command.Parameters,
      Command.SubCommands, CurrentCommandPath);
  finally
    Renderer.Free;
  end;
end;

procedure TInvocation.ShowVersion;
begin
  WriteOutput(FApp.FName + ' version ' + FApp.FVersion);
end;

procedure TInvocation.ShowCompleteHelp;
var
  Renderer: TCLIHelpRenderer;
begin
  Renderer := CreateHelpRenderer(@WriteHelpLine);
  try
    Renderer.ShowComplete;
  finally
    Renderer.Free;
  end;
end;

function CreateCLIApplication(const Name, Version: string): ICLIApplication;
begin
  Result := TCLIApplication.Create(Name, Version);
end;

function CreateCLIApplication(const Name, Version: string;
  const RootCommand: ICommand): ICLIApplication;
begin
  Result := TCLIApplication.Create(Name, Version, RootCommand);
end;

{$push}{$warn 5024 off}  // Deprecated no-ops ignore their parameters
procedure TCLIApplication.RegisterFlagValueCompletion(const CommandPath, FlagName: string; Func: TFlagValueCompletionFunc);
begin
  // Deprecated no-op retained for 1.x source compatibility.
end;

procedure TCLIApplication.RegisterPositionalCompletion(const CommandPath: string; ArgIndex: Integer; Func: TPositionalCompletionFunc);
begin
  // Deprecated no-op retained for 1.x source compatibility.
end;
{$pop}

function TCLIApplication.DoComplete(const Tokens: TStringArray): TStringList;
begin
  Result := CompleteCLI(Tokens, FRootCommand, CommandSnapshot);
end;

procedure TInvocation.HandleCompletion;
var
  i: Integer;
  Tokens: TStringArray;
  outList: TStringList;
begin
  // Build tokens after the hidden __complete argument.
  Tokens := nil;
  SetLength(Tokens, ArgumentCount - 1);
  for i := 0 to ArgumentCount - 2 do
    Tokens[i] := ArgumentAt(i + 2);

  outList := FApp.DoComplete(Tokens);
  try
    for i := 0 to outList.Count - 1 do
      TConsole.WriteLn(outList[i]);
  finally
    outList.Free;
  end;
end;

{$IFDEF CLI_FP_TESTING}
function TCLIApplication.TestComplete(const Tokens: TStringArray): TStringList;
begin
  Result := DoComplete(Tokens);
end;

function TCLIApplication.TestExecuteAndCapture(const Args: TStringArray;
  const Output: TStrings): Integer;
var
  Invocation: TInvocation;
begin
  if not Assigned(Output) then
    raise EArgumentNilException.Create('Output capture cannot be nil');

  Invocation := TInvocation.Create(Self, Args);
  try
    Invocation.FOutputCapture := Output;
    Result := Invocation.ExecuteArguments;
  finally
    Invocation.Free;
  end;
end;
{$ENDIF}

end.
