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
    FCurrentCommand: ICommand;  // Currently executing command
    FParsedParams: TStringList; // Parsed command-line parameters
    FParamStartIndex: Integer;  // Index where command parameters start
    FDebugMode: Boolean;        // Debug output flag
    FArguments: TStringArray;   // Current arguments, excluding the executable
    {$IFDEF CLI_FP_TESTING}
    FOutputCapture: TStrings;   // Exists only in framework test builds
    {$ENDIF}

    { Writes help output to the console, or to the active test capture. }
    procedure WriteOutput(const Text: string); overload;
    procedure WriteOutput(const Text: string; const Color: TConsoleColor); overload;
    procedure WriteHelpLine(const Text: string; const Color: TConsoleColor;
      const UseColor: Boolean);
    function CommandSnapshot: specialize TArray<ICommand>;

    { Writes one line to stderr, or to the active test capture. }
    procedure WriteErrorOutput(const Text: string); overload;
    procedure WriteErrorOutput(const Text: string; const Color: TConsoleColor); overload;
    procedure WriteErrorHelpLine(const Text: string; const Color: TConsoleColor;
      const UseColor: Boolean);

    { Reports a usage problem. }
    procedure WriteError(const Text: string);

    { Suggests the candidate closest to a mistyped word, when there is one. }
    procedure WriteSuggestion(const Typed: string;
      const Candidates: array of string);

    { Points to the help screen that explains the selected command. }
    procedure WriteHelpHint;

    { Returns the typed command path, such as "repo clone". }
    function CurrentCommandPath: string;

    function CreateHelpRenderer(const Writer: TCLIHelpWriter): TCLIHelpRenderer;

    { Parses command-line arguments into FParsedParams
      Handles both --param=value and -p value formats }
    function ParseCommandLine: Boolean;
    procedure ReadOption(var Index: Integer; out Flag, Value: string);
    function HandleCurrentCommandVersion: Boolean;

    { Loads the process command line into FArguments. }
    procedure LoadProcessArguments;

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

    { Validates current command parameters
      Checks required parameters and unknown flags
      @returns True if validation passes, False otherwise }
    function ValidateCommand: Boolean;
    
    { Gets parameter value for a command parameter
      @param Param The parameter to get value for
      @param Value Output parameter that receives the value
      @returns True if parameter has value, False otherwise }
    function GetParameterValue(const Param: ICommandParameter; out Value: string): Boolean;

    { Returns True when Candidate is a signed numeric value accepted by Param. }
    function IsNegativeNumericValue(const Param: string;
      const Candidate: string): Boolean;

    { Shows complete help for all commands. }
    procedure ShowCompleteHelp;
    
    { Gets the list of registered commands
      @returns TCommandList containing all registered commands }
    function GetCommands: TCommandList;
    
    { Shows brief help on stderr when errors occur }
    procedure ShowBriefHelp;
    
    { Gets list of valid parameter flags for current command
      @returns TStringList containing all valid flags }
    function GetValidParameterFlags: TStringList;
    
    { Outputs a Bash completion script for the application }
    procedure OutputBashCompletionScript;
    
    { Outputs a PowerShell completion script for the application }
    procedure OutputPowerShellCompletionScript;

    { Hidden completion entrypoint handler (invoked when first arg is '__complete') }
    procedure HandleCompletion;

    { Internal completion implementation }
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
    
    { Debug mode flag - enables detailed output when true }
    property DebugMode: Boolean read FDebugMode write FDebugMode;
    
    { Application version string }
    property Version: string read FVersion;

    { Optional command executed when no named command is supplied }
    property RootCommand: ICommand read FRootCommand;
    
    { List of registered commands }
    property Commands: TCommandList read GetCommands;
    
    { For testing purposes }
    property ParsedParams: TStringList read FParsedParams;
    property CurrentCommand: ICommand read FCurrentCommand write FCurrentCommand;

    { Deprecated no-op callback registration retained for 1.x source
      compatibility. Built-in metadata completion is unaffected. }
    procedure RegisterFlagValueCompletion(const CommandPath, FlagName: string;
      Func: TFlagValueCompletionFunc);
      deprecated 'Custom completion callbacks are non-functional and will be removed in v2.0.0';
    procedure RegisterPositionalCompletion(const CommandPath: string;
      ArgIndex: Integer; Func: TPositionalCompletionFunc);
      deprecated 'Custom completion callbacks are non-functional and will be removed in v2.0.0';
    
    { For testing validation }
    function TestValidateCommand: Boolean;

    { For testing completions: returns list of lines (candidates + final ":<directive>") }
    function TestComplete(const Tokens: TStringArray): TStringList;

    { For testing execution without changing the process command line. }
    function TestExecute(const Args: TStringArray): Integer;

    {$IFDEF CLI_FP_TESTING}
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
  StrUtils, CLI.Internal.ParameterValues, CLI.Internal.Completion,
  CLI.Internal.CompletionScripts, CLI.Internal.Text, CLI.Validation;

{ Constructor: Initializes a new CLI application instance
  @param AName The name of the application
  @param AVersion The version string
  Note: Creates empty command list and parameter storage }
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
  FParsedParams := TStringList.Create;
  FParsedParams.CaseSensitive := False; // Parameter lookup is case-insensitive
  FParamStartIndex := 2;                // Skip program name and command name
  FDebugMode := False;                  // Debug output disabled by default
  {$IFDEF CLI_FP_TESTING}
  FOutputCapture := nil;
  {$ENDIF}
  SetLength(FArguments, 0);
end;

procedure TCLIApplication.WriteOutput(const Text: string);
begin
  {$IFDEF CLI_FP_TESTING}
  if Assigned(FOutputCapture) then
  begin
    FOutputCapture.Add(SanitizeTerminalText(Text));
    Exit;
  end;
  {$ENDIF}
  TConsole.WriteLn(SanitizeTerminalText(Text));
end;

procedure TCLIApplication.WriteOutput(const Text: string;
  const Color: TConsoleColor);
begin
  {$IFDEF CLI_FP_TESTING}
  if Assigned(FOutputCapture) then
  begin
    FOutputCapture.Add(SanitizeTerminalText(Text));
    Exit;
  end;
  {$ENDIF}
  TConsole.WriteLn(SanitizeTerminalText(Text), Color);
end;

procedure TCLIApplication.WriteHelpLine(const Text: string;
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

procedure TCLIApplication.WriteErrorOutput(const Text: string);
begin
  {$IFDEF CLI_FP_TESTING}
  if Assigned(FOutputCapture) then
  begin
    FOutputCapture.Add(SanitizeTerminalText(Text));
    Exit;
  end;
  {$ENDIF}
  TConsole.WriteErrorLn(Text);
end;

procedure TCLIApplication.WriteErrorOutput(const Text: string;
  const Color: TConsoleColor);
begin
  {$IFDEF CLI_FP_TESTING}
  if Assigned(FOutputCapture) then
  begin
    FOutputCapture.Add(SanitizeTerminalText(Text));
    Exit;
  end;
  {$ENDIF}
  TConsole.WriteErrorLn(Text, Color);
end;

procedure TCLIApplication.WriteErrorHelpLine(const Text: string;
  const Color: TConsoleColor; const UseColor: Boolean);
begin
  if UseColor then
    WriteErrorOutput(Text, Color)
  else
    WriteErrorOutput(Text);
end;

procedure TCLIApplication.WriteError(const Text: string);
begin
  WriteErrorOutput('Error: ' + Text, ccRed);
end;

procedure TCLIApplication.WriteSuggestion(const Typed: string;
  const Candidates: array of string);
var
  Suggestion: string;
begin
  Suggestion := ClosestMatch(Typed, Candidates);
  if Suggestion <> '' then
    WriteErrorOutput('Did you mean "' + Suggestion + '"?', ccYellow);
end;

procedure TCLIApplication.WriteHelpHint;
var
  HelpCommand: string;
begin
  HelpCommand := ExtractFileName(ParamStr(0));
  if FCurrentCommand <> FRootCommand then
    HelpCommand := HelpCommand + ' ' + CurrentCommandPath;
  WriteErrorOutput('Run "' + HelpCommand + ' --help" for usage.');
end;

function TCLIApplication.CurrentCommandPath: string;
var
  i: Integer;
begin
  Result := '';
  for i := 1 to FParamStartIndex - 1 do
    Result := Trim(Result + ' ' + ArgumentAt(i));
end;

function TCLIApplication.CreateHelpRenderer(
  const Writer: TCLIHelpWriter): TCLIHelpRenderer;
begin
  Result := TCLIHelpRenderer.Create(FName, FVersion,
    ExtractFileName(ParamStr(0)), FRootCommand, CommandSnapshot, Writer);
end;

{ Returns the names of Commands, in order. }
function CommandNames(const Commands: array of ICommand): TStringArray;
var
  i: Integer;
begin
  Result := nil;
  SetLength(Result, Length(Commands));
  for i := 0 to High(Commands) do
    Result[i] := Commands[i].Name;
end;

{ Destructor: Cleans up application resources
  Note: Ensures proper cleanup of command list and parameter storage }
destructor TCLIApplication.Destroy;
begin
  FCurrentCommand := nil;  // Release current command reference
  FRootCommand := nil;     // Release optional root command reference
  FCommands.Free;         // Free command list
  FParsedParams.Free;     // Free parameter storage
  inherited;
end;

{ RegisterCommand: Adds a new command to the application
  @param Command The command to register
  @raises Exception if a command with the same name already exists
  Note: Command names are case-insensitive for comparison }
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

{ Loads the process arguments without the executable name. }
procedure TCLIApplication.LoadProcessArguments;
var
  i: Integer;
begin
  SetLength(FArguments, ParamCount);
  for i := 1 to ParamCount do
    FArguments[i - 1] := ParamStr(i);
end;

function TCLIApplication.ArgumentCount: Integer;
begin
  Result := Length(FArguments);
end;

function TCLIApplication.ArgumentAt(const Index: Integer): string;
begin
  if (Index < 1) or (Index > ArgumentCount) then
    Exit('');
  Result := FArguments[Index - 1];
end;

function TCLIApplication.Execute: Integer;
begin
  LoadProcessArguments;
  Result := ExecuteArguments;
end;

{ Handles completion, help, version, and shell-script requests. }
function TCLIApplication.HandleGlobalRequest: Boolean;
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
      TConsole.WriteErrorLn('⚠️  Warning: Do NOT write completion scripts directly to .bashrc or .bash_profile! Source them instead to avoid polluting your shell config.', ccYellow);
      TConsole.WriteErrorLn('Example:');
      TConsole.WriteErrorLn('  ./'+ExtractFileName(ParamStr(0))+' --completion-file > myapp-completion.sh');
      TConsole.WriteErrorLn('  echo "source $(pwd)/myapp-completion.sh" >> ~/.bashrc');
      TConsole.WriteErrorLn('');
    end;
    OutputBashCompletionScript;
    Exit;
  end;

  if ArgumentAt(1) = '--completion-file-pwsh' then
  begin
    TConsole.WriteLn('# Usage: ./' + ExtractFileName(ParamStr(0)) + ' --completion-file-pwsh > myapp-completion.ps1');
    TConsole.WriteLn('# Then in PowerShell:');
    TConsole.WriteLn('#   . ./myapp-completion.ps1');
    TConsole.WriteLn('# To make it permanent, add the above line to your $PROFILE');
    OutputPowerShellCompletionScript;
    Exit;
  end;

  Result := False;
end;

function TCLIApplication.SelectCurrentCommand: Boolean;
var
  CmdName, SubCmdName: string;
  CurrentCmd, SubCmd, Cmd: ICommand;
  i: Integer;
begin
  Result := False;
  CmdName := ArgumentAt(1);

  if StartsStr('-', CmdName) then
  begin
    if not Assigned(FRootCommand) then
    begin
      WriteError('No command specified');
      ShowBriefHelp;
      Exit;
    end;
    FCurrentCommand := FRootCommand;
    FParamStartIndex := 1;
    Exit(True);
  end;

  CurrentCmd := FindCommand(CmdName);
  if not Assigned(CurrentCmd) then
  begin
    if FCommands.Count = 0 then
      WriteError('Unexpected positional argument "' + CmdName + '"')
    else
    begin
      WriteError('Unknown command "' + CmdName + '"');
      WriteSuggestion(CmdName, CommandNames(CommandSnapshot));
    end;
    WriteErrorOutput('');
    ShowBriefHelp;
    Exit;
  end;

  FCurrentCommand := CurrentCmd;
  i := 2;
  while (i <= ArgumentCount) and not StartsStr('-', ArgumentAt(i)) do
  begin
    SubCmdName := ArgumentAt(i);
    if Length(CurrentCmd.SubCommands) = 0 then
    begin
      WriteError('Unexpected positional argument "' + SubCmdName + '"');
      WriteHelpHint;
      Exit;
    end;
    SubCmd := nil;
    for Cmd in CurrentCmd.SubCommands do
      if SameText(Cmd.Name, SubCmdName) then
      begin
        SubCmd := Cmd;
        Break;
      end;

    if not Assigned(SubCmd) then
    begin
      WriteError('Unknown subcommand "' + SubCmdName + '" for ' +
        CurrentCommandPath);
      WriteSuggestion(SubCmdName, CommandNames(CurrentCmd.SubCommands));
      WriteErrorOutput('Available subcommands: ' +
        string.Join(', ', CommandNames(CurrentCmd.SubCommands)));
      WriteHelpHint;
      Exit;
    end;

    CurrentCmd := SubCmd;
    FCurrentCommand := SubCmd;
    Inc(FParamStartIndex);
    Inc(i);
  end;
  Result := True;
end;

function TCLIApplication.HandleCurrentCommandHelp: Boolean;
var
  i: Integer;
begin
  Result := True;
  for i := FParamStartIndex to ArgumentCount do
    if (ArgumentAt(i) = '-h') or (ArgumentAt(i) = '--help') then
    begin
      if FCurrentCommand = FRootCommand then
        ShowHelp
      else
        ShowCommandHelp(FCurrentCommand);
      Exit;
    end;
  Result := False;
end;

function TCLIApplication.CurrentCommandIsGroup: Boolean;
begin
  Result := (FCurrentCommand <> FRootCommand) and
    (Length(FCurrentCommand.SubCommands) > 0) and (FParamStartIndex = 2);
end;

function TCLIApplication.ExecuteArguments: Integer;
begin
  Result := 0;
  FCurrentCommand := nil;
  FParsedParams.Clear;
  FParamStartIndex := 2;

  if ArgumentCount = 0 then
  begin
    if not Assigned(FRootCommand) then
    begin
      ShowHelp;
      Exit;
    end;
    FCurrentCommand := FRootCommand;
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
function TCLIApplication.ExecuteCurrentCommand: Integer;
var
  ParameterReceiver: ICommandParameterReceiver;
begin
  if not ParseCommandLine then
    Exit(1);

  if CurrentCommandIsGroup then
  begin
    if not OptionsAreKnown then
      Exit(1);
    ShowCommandHelp(FCurrentCommand);
    Exit(0);
  end;

  if Supports(FCurrentCommand, ICommandParameterReceiver, ParameterReceiver) then
    ParameterReceiver.SetParsedParams(FParsedParams);

  if not ValidateCommand then
    Exit(1);

  try
    Result := FCurrentCommand.Execute;
  except
    on E: Exception do
    begin
      WriteErrorOutput('Error executing command: ' + E.Message, ccRed);
      Result := 1;
    end;
  end;
end;

{ Read one option using the same token boundaries for version requests and
  normal parsing. Equals syntax is supported only for long options. }
procedure TCLIApplication.ReadOption(var Index: Integer; out Flag, Value: string);
var
  Separator: Integer;
begin
  Flag := ArgumentAt(Index);
  Value := '';
  Separator := Pos('=', Flag);
  if StartsStr('--', Flag) and (Separator > 0) then
  begin
    Value := Copy(Flag, Separator + 1, Length(Flag));
    Flag := Copy(Flag, 1, Separator - 1);
  end
  else if (Index < ArgumentCount) and
    (not StartsStr('-', ArgumentAt(Index + 1)) or
     IsNegativeNumericValue(Flag, ArgumentAt(Index + 1))) then
  begin
    Inc(Index);
    Value := ArgumentAt(Index);
  end;
  Inc(Index);
end;

function TCLIApplication.HandleCurrentCommandVersion: Boolean;
var
  Index: Integer;
  Flag, Value: string;
begin
  Result := False;
  Index := FParamStartIndex;
  while Index <= ArgumentCount do
  begin
    if not StartsStr('-', ArgumentAt(Index)) then
      Exit;
    ReadOption(Index, Flag, Value);
    if SameText(Flag, '-v') or SameText(Flag, '--version') then
    begin
      ShowVersion;
      Exit(True);
    end;
  end;
end;

{ ParseCommandLine: Processes command line arguments into an ordered value list
  Handles:
  - Long format (--param=value)
  - Long format with space (--param value)
  - Short format (-p value)
  - Boolean flags (--flag)
  Note: Updates FParsedParams with parsed values }
function TCLIApplication.ParseCommandLine: Boolean;
var
  i: Integer;
  Param, Value: string;
begin
  Result := True;
  FParsedParams.Clear;
  i := FParamStartIndex; // Start after program name and command name(s)

  if FDebugMode then
    WriteOutput('Parsing command line...', ccCyan);

  while i <= ArgumentCount do
  begin
    Param := ArgumentAt(i);
    if FDebugMode then
      WriteOutput('Processing argument ' + IntToStr(i) + ': ' +
        RedactArgument(FCurrentCommand, Param), ccCyan);

    if not StartsStr('-', Param) then
    begin
      WriteError('Unexpected positional argument "' + Param + '"');
      WriteHelpHint;
      Exit(False);
    end;

    if not StartsStr('--', Param) and (Pos('=', Param) > 0) then
    begin
      // Name only the flag: the rest may be a password.
      Param := Copy(Param, 1, Pos('=', Param) - 1);
      WriteError('Short option "' + Param + '" takes a separate value; use "' +
        Param + ' <value>"');
      WriteHelpHint;
      Exit(False);
    end;

    ReadOption(i, Param, Value);
    // Keep every occurrence, including empty values, in command-line order.
    FParsedParams.Add(Param + '=' + Value);
    if FDebugMode then
      WriteOutput('  Added: ' + Param + ' = ' +
        RedactParameterValue(FCurrentCommand, Param, Value), ccCyan);
  end;

  if FDebugMode then
  begin
    WriteOutput('Parsed parameters:', ccCyan);
    for i := 0 to FParsedParams.Count - 1 do
    begin
      WriteOutput('  ' + FParsedParams.Names[i] + ' = ' +
        RedactParameterValue(FCurrentCommand, FParsedParams.Names[i],
          FParsedParams.ValueFromIndex[i]),
        ccCyan);
    end;
  end;
end;

function TCLIApplication.IsNegativeNumericValue(const Param: string;
  const Candidate: string): Boolean;
var
  CommandParam: ICommandParameter;
  IntValue: Integer;
  FloatValue: Double;
begin
  Result := False;
  if not StartsStr('-', Candidate) then
    Exit;

  CommandParam := FindParameterByFlag(FCurrentCommand, Param);
  if not Assigned(CommandParam) then
    Exit;

  case CommandParam.ParamType of
    ptInteger:
      Result := TryStrToInt(Candidate, IntValue);
    ptFloat:
      Result := TryStrToFloat(Candidate, FloatValue);
  end;
end;

{ FindCommand: Searches for a command by name
  @param Name The command name to find
  @returns ICommand if found, nil if not found
  Note: Command names are case-insensitive }
function TCLIApplication.FindCommand(const Name: string): ICommand;
var
  i: Integer;
begin
  Result := nil;
  for i := 0 to FCommands.Count - 1 do
    if SameText(FCommands[i].Name, Name) then
      Exit(FCommands[i]);
end;

{ GetValidParameterFlags: Creates list of valid parameter flags
  @returns TStringList containing all valid parameter flags
  Note: Includes both command-specific and global flags }
function TCLIApplication.GetValidParameterFlags: TStringList;
var
  Param: ICommandParameter;
begin
  Result := TStringList.Create;
  Result.CaseSensitive := False;
  
  // Add command-specific parameter flags
  for Param in FCurrentCommand.Parameters do
  begin
    if Param.LongFlag <> '' then
      Result.Add(Param.LongFlag);
    if Param.ShortFlag <> '' then
      Result.Add(Param.ShortFlag);
  end;
  
  // Add global flags
  Result.Add('--help');
  Result.Add('-h');
  Result.Add('--version');
  Result.Add('-v');
end;

function TCLIApplication.OptionsAreKnown: Boolean;
var
  ValidFlags: TStringList;
  i: Integer;
  Flag: string;
begin
  Result := True;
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

{ ValidateCommand: Checks if all parameters are valid
  Verifies:
  - All parameters are recognized
  - Required parameters are provided
  - Parameter values are present when needed
  @returns True if validation passes, False if any check fails }
function TCLIApplication.ValidateCommand: Boolean;
var
  Param: ICommandParameter;
  Value: string;
  HasValue: Boolean;
  Problem: string;
begin
  Result := OptionsAreKnown;
  if not Result then
    Exit;

  for Param in FCurrentCommand.Parameters do
  begin
    // Check both long and short flags
    HasValue := GetParameterValue(Param, Value);

    if Param.Required and not HasValue then
    begin
      WriteError('Required parameter "' + DisplayFlag(Param) + '" not provided');
      WriteHelpHint;
      Exit(False);
    end;

    if HasValue then
      Problem := ParameterValueError(Param, Value)
    else
      Problem := '';
    if Problem <> '' then
    begin
      WriteError(Problem);
      WriteHelpHint;
      Exit(False);
    end;
  end;
end;

{ GetParameterValue: Retrieves value for a parameter
  @param Param The parameter to get value for
  @param Value Output parameter that receives the value
  @returns True if parameter has value (provided or default), False otherwise
  Note: Checks both long and short forms of the parameter }
function TCLIApplication.GetParameterValue(const Param: ICommandParameter; 
  out Value: string): Boolean;
begin
  Value := '';
  Result := TryGetParameterValue(Param, FParsedParams, Value);
end;

{ ShowHelp: Displays general application help
  Shows:
  - Application name and version
  - Basic usage
  - Available commands
  - Global options }
procedure TCLIApplication.ShowHelp;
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

{ ShowCommandHelp: Displays detailed help for a specific command
  @param Command The command to show help for
  Shows:
  - Command usage
  - Description
  - Available subcommands
  - Command parameters
  - Parameter defaults }
procedure TCLIApplication.ShowCommandHelp(const Command: ICommand);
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

{ ShowVersion: Displays application version }
procedure TCLIApplication.ShowVersion;
begin
  WriteOutput(FName + ' version ' + FVersion);
end;

{ ShowCompleteHelp: Displays complete help for all commands
  Shows:
  - Full application description
  - Global options
  - All commands with full details
  - All subcommands recursively
  - All parameters with defaults }
procedure TCLIApplication.ShowCompleteHelp;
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

{ GetCommands: Returns the list of registered commands
  @returns TCommandList containing all registered commands
  Note: Returns direct reference to command list }
function TCLIApplication.GetCommands: TCommandList;
begin
  Result := FCommands;
end;

{ ShowBriefHelp: Displays brief help for error cases
  Shows:
  - Basic usage
  - Available commands
  - Help command reminder }
procedure TCLIApplication.ShowBriefHelp;
var
  Renderer: TCLIHelpRenderer;
begin
  Renderer := CreateHelpRenderer(@WriteErrorHelpLine);
  try
    Renderer.ShowBrief;
  finally
    Renderer.Free;
  end;
end;

{ CreateCLIApplication: Factory function to create new CLI application
  @param Name Application name
  @param Version Application version string
  @returns ICLIApplication interface to new application instance }
function CreateCLIApplication(const Name, Version: string): ICLIApplication;
begin
  Result := TCLIApplication.Create(Name, Version);
end;

function CreateCLIApplication(const Name, Version: string;
  const RootCommand: ICommand): ICLIApplication;
begin
  Result := TCLIApplication.Create(Name, Version, RootCommand);
end;

{ TestValidateCommand: Public wrapper for ValidateCommand for testing }
function TCLIApplication.TestValidateCommand: Boolean;
begin
  Result := ValidateCommand;
end;

{ RegisterFlagValueCompletion: Retained no-op for 1.x source compatibility. }
procedure TCLIApplication.RegisterFlagValueCompletion(const CommandPath, FlagName: string; Func: TFlagValueCompletionFunc);
begin
  // Deprecated no-op retained for 1.x source compatibility.
end;

{ RegisterPositionalCompletion: Retained no-op for 1.x source compatibility. }
procedure TCLIApplication.RegisterPositionalCompletion(const CommandPath: string; ArgIndex: Integer; Func: TPositionalCompletionFunc);
begin
  // Deprecated no-op retained for 1.x source compatibility.
end;

function TCLIApplication.DoComplete(const Tokens: TStringArray): TStringList;
begin
  Result := CompleteCLI(Tokens, FRootCommand, CommandSnapshot);
end;

procedure TCLIApplication.HandleCompletion;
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

  outList := DoComplete(Tokens);
  try
    for i := 0 to outList.Count - 1 do
      TConsole.WriteLn(outList[i]);
  finally
    outList.Free;
  end;
end;

{ TestComplete: helper for unit tests. Returns a list of candidates with final directive line }
function TCLIApplication.TestComplete(const Tokens: TStringArray): TStringList;
begin
  Result := DoComplete(Tokens);
end;

function TCLIApplication.TestExecute(const Args: TStringArray): Integer;
var
  i: Integer;
begin
  SetLength(FArguments, Length(Args));
  for i := 0 to Length(Args) - 1 do
    FArguments[i] := Args[i];
  Result := ExecuteArguments;
end;

{$IFDEF CLI_FP_TESTING}
function TCLIApplication.TestExecuteAndCapture(const Args: TStringArray;
  const Output: TStrings): Integer;
begin
  if not Assigned(Output) then
    raise EArgumentNilException.Create('Output capture cannot be nil');

  FOutputCapture := Output;
  try
    Result := TestExecute(Args);
  finally
    FOutputCapture := nil;
  end;
end;
{$ENDIF}

{ OutputBashCompletionScript: Outputs a Bash completion script for the application }
procedure TCLIApplication.OutputBashCompletionScript;
var
  Script: TCompletionScript;
  Line: TCompletionScriptLine;
begin
  Script := RenderBashCompletionScript(FName, CommandSnapshot, FRootCommand,
    ExtractFileName(ParamStr(0)), ParamStr(0), FDebugMode);
  for Line in Script do
    if Line.CaptureThroughApplication then
      WriteOutput(Line.Text)
    else
      TConsole.WriteLn(Line.Text);
end;

{ OutputPowerShellCompletionScript: Outputs a PowerShell completion script for the application }
procedure TCLIApplication.OutputPowerShellCompletionScript;
var
  Script: TCompletionScript;
  Line: TCompletionScriptLine;
begin
  Script := RenderPowerShellCompletionScript(ExtractFileName(ParamStr(0)),
    ParamStr(0));
  for Line in Script do
    if Line.CaptureThroughApplication then
      WriteOutput(Line.Text)
    else
      TConsole.WriteLn(Line.Text);
end;
end.
