unit CLI.Command;

{$mode objfpc}{$H+}{$J-}

{ This unit implements the base command functionality.
  It provides the foundation for creating CLI commands with parameters
  and subcommands. All concrete commands should inherit from TBaseCommand. }

interface

uses
  SysUtils, CLI.Interfaces, CLI.Parameter;

type
  { Command definitions are reusable across invocations. }
  TBaseCommand = class(TInterfacedObject, ICommand)
  private
    FName: string;              // Command name used in CLI
    FDescription: string;       // Command description for help
    FParameters: array of ICommandParameter;    // Command parameters
    FArguments: specialize TArray<TArgumentSpec>;
    FSubCommands: array of ICommand;           // Nested subcommands
  protected
    { Gets the command name
      @returns String containing command name as used in CLI }
    function GetName: string;
    
    { Gets the command description
      @returns String containing command description for help text }
    function GetDescription: string;
    
    { Gets array of command parameters
      @returns Array of ICommandParameter containing all parameters }
    function GetParameters: specialize TArray<ICommandParameter>;
    
    { Gets array of subcommands
      @returns Array of ICommand containing all subcommands }
    function GetSubCommands: specialize TArray<ICommand>;
    
    function GetArguments: specialize TArray<TArgumentSpec>;
  public
    { Creates new command instance
      @param AName Command name as used in CLI
      @param ADescription Command description for help text }
    constructor Create(const AName, ADescription: string);

    { Updates the command description after construction.
      Used by generated registration code so spec metadata stays authoritative. }
    procedure UpdateDescription(const ADescription: string);
    
    { Cleans up command resources }
    destructor Destroy; override;
    
    { Adds a parameter to the command
      @param Parameter The parameter to add }
    procedure AddParameter(const Parameter: ICommandParameter);
    
    { Adds a parameter to the command with direct values
      @param ShortFlag Short form flag (e.g., '-n')
      @param LongFlag Long form flag (e.g., '--name')
      @param Description Parameter description for help
      @param Required Whether parameter is required
      @param ParamType Parameter data type
      @param DefaultValue Default value if not provided
      @param AllowedValues Pipe-separated list of allowed values (e.g., 'debug|info|warn|error') }
    procedure AddParameter(const ShortFlag, LongFlag, Description: string;
      Required: Boolean; ParamType: TParameterType; const DefaultValue: string = '';
      const AllowedValues: string = '');
    
    { Helper: Adds a string parameter
      @param ShortFlag Short form flag (e.g., '-n')
      @param LongFlag Long form flag (e.g., '--name')
      @param Description Parameter description
      @param Required Whether parameter is required
      @param DefaultValue Default value if not provided }
    procedure AddStringParameter(const ShortFlag, LongFlag, Description: string;
      Required: Boolean = False; const DefaultValue: string = '');
    
    { Helper: Adds an integer parameter
      @param ShortFlag Short form flag (e.g., '-n')
      @param LongFlag Long form flag (e.g., '--count')
      @param Description Parameter description
      @param Required Whether parameter is required
      @param DefaultValue Default value if not provided }
    procedure AddIntegerParameter(const ShortFlag, LongFlag, Description: string;
      Required: Boolean = False; const DefaultValue: string = '');
    
    { Helper: Adds a boolean flag parameter
      @param ShortFlag Short form flag (e.g., '-d'; -v is reserved)
      @param LongFlag Long form flag (e.g., '--verbose')
      @param Description Parameter description
      @param DefaultValue Default value if not provided }
    procedure AddFlag(const ShortFlag, LongFlag, Description: string;
      const DefaultValue: string = 'false');
    
    { Helper: Adds a Boolean parameter; bare presence is accepted as true
      @param ShortFlag Short form flag (e.g., '-c')
      @param LongFlag Long form flag (e.g., '--colorful')
      @param Description Parameter description
      @param Required Whether parameter is required
      @param DefaultValue Default value if not provided }
    procedure AddBooleanParameter(const ShortFlag, LongFlag, Description: string;
      Required: Boolean; const DefaultValue: string);
    
    { Helper: Adds a float parameter
      @param ShortFlag Short form flag (e.g., '-r')
      @param LongFlag Long form flag (e.g., '--rate')
      @param Description Parameter description
      @param Required Whether parameter is required
      @param DefaultValue Default value if not provided }
    procedure AddFloatParameter(const ShortFlag, LongFlag, Description: string;
      Required: Boolean = False; const DefaultValue: string = '');
    
    { Helper: Adds a file or directory path parameter
      @param ShortFlag Short form flag (e.g., '-i')
      @param LongFlag Long form flag (e.g., '--input')
      @param Description Parameter description
      @param Required Whether parameter is required
      @param DefaultValue Default value if not provided }
    procedure AddPathParameter(const ShortFlag, LongFlag, Description: string;
      Required: Boolean = False; const DefaultValue: string = '');
    
    { Helper: Adds an enumerated value parameter
      @param ShortFlag Short form flag (e.g., '-l')
      @param LongFlag Long form flag (e.g., '--log-level')
      @param Description Parameter description
      @param AllowedValues Pipe-separated list of allowed values (e.g., 'debug|info|warn|error')
      @param Required Whether parameter is required
      @param DefaultValue Default value if not provided }
    procedure AddEnumParameter(const ShortFlag, LongFlag, Description, AllowedValues: string;
      Required: Boolean = False; const DefaultValue: string = '');
    
    { Helper: Adds a date/time parameter
      @param ShortFlag Short form flag (e.g., '-d')
      @param LongFlag Long form flag (e.g., '--date')
      @param Description Parameter description
      @param Required Whether parameter is required
      @param DefaultValue Default value if not provided (format: YYYY-MM-DD HH:MM) }
    procedure AddDateTimeParameter(const ShortFlag, LongFlag, Description: string;
      Required: Boolean = False; const DefaultValue: string = '');
    
    { Helper: Adds an array parameter for comma-separated values
      @param ShortFlag Short form flag (e.g., '-t')
      @param LongFlag Long form flag (e.g., '--tags')
      @param Description Parameter description
      @param Required Whether parameter is required
      @param DefaultValue Default value if not provided (comma-separated) }
    procedure AddArrayParameter(const ShortFlag, LongFlag, Description: string;
      Required: Boolean = False; const DefaultValue: string = '');
    
    { Helper: Adds a password parameter (stored as a string; callers must
      avoid exposing the value in their own output or logs)
      @param ShortFlag Short form flag (e.g., '-k')
      @param LongFlag Long form flag (e.g., '--api-key')
      @param Description Parameter description
      @param Required Whether parameter is required }
    procedure AddPasswordParameter(const ShortFlag, LongFlag, Description: string;
      Required: Boolean = False);
    
    { Helper: Adds a URL parameter with format validation
      @param ShortFlag Short form flag (e.g., '-u')
      @param LongFlag Long form flag (e.g., '--url')
      @param Description Parameter description
      @param Required Whether parameter is required
      @param DefaultValue Default value if not provided }
    procedure AddUrlParameter(const ShortFlag, LongFlag, Description: string;
      Required: Boolean = False; const DefaultValue: string = '');
    
    procedure AddArgument(const Name, Description: string;
      ParamType: TParameterType = ptString; Required: Boolean = True;
      Variadic: Boolean = False; const AllowedValues: string = '');

    { Adds a subcommand to this command
      @param Command The subcommand to add }
    procedure AddSubCommand(const Command: ICommand);
    
    { Executes the command - must be implemented by concrete classes
      @returns Integer exit code (0 for success, non-zero for error) }
    function Execute(const Context: IExecutionContext): Integer; virtual; abstract;
    
    { Command name as used in CLI }
    property Name: string read GetName;
    
    { Command description for help text }
    property Description: string read GetDescription;
    
    { Array of command parameters }
    property Parameters: specialize TArray<ICommandParameter> read GetParameters;
    
    property Arguments: specialize TArray<TArgumentSpec> read GetArguments;
    property SubCommands: specialize TArray<ICommand> read GetSubCommands;
  end;

  { TGroupCommand - A command that only holds subcommands
    Running it alone shows its help, at any depth. }
  TGroupCommand = class(TBaseCommand)
  public
    { The application renders help for this group before dispatch. }
    function Execute(const Context: IExecutionContext): Integer; override;
  end;

implementation

uses
  CLI.Validation;

constructor TBaseCommand.Create(const AName, ADescription: string);
begin
  inherited Create;
  FName := AName;
  FDescription := ADescription;
  SetLength(FParameters, 0);
  SetLength(FSubCommands, 0);
end;

procedure TBaseCommand.UpdateDescription(const ADescription: string);
begin
  FDescription := ADescription;
end;

destructor TBaseCommand.Destroy;
begin
  SetLength(FParameters, 0);
  SetLength(FSubCommands, 0);
  inherited;
end;

function TBaseCommand.GetName: string;
begin
  Result := FName;
end;

function TBaseCommand.GetDescription: string;
begin
  Result := FDescription;
end;

function TBaseCommand.GetParameters: specialize TArray<ICommandParameter>;
begin
  Result := FParameters;
end;

function TBaseCommand.GetSubCommands: specialize TArray<ICommand>;
begin
  Result := FSubCommands;
end;

procedure TBaseCommand.AddParameter(const Parameter: ICommandParameter);
var
  Existing: ICommandParameter;
begin
  ValidateParameterDefinition(Parameter, 'Command');
  for Existing in FParameters do
  begin
    if (Parameter.LongFlag <> '') and SameText(Existing.LongFlag, Parameter.LongFlag) then
      raise EArgumentException.CreateFmt(
        'Command parameter long flag "%s" is already defined', [Parameter.LongFlag]);
    if (Parameter.ShortFlag <> '') and SameText(Existing.ShortFlag, Parameter.ShortFlag) then
      raise EArgumentException.CreateFmt(
        'Command parameter short flag "%s" is already defined', [Parameter.ShortFlag]);
  end;
  SetLength(FParameters, Length(FParameters) + 1);
  FParameters[High(FParameters)] := Parameter;
end;

procedure TBaseCommand.AddParameter(const ShortFlag, LongFlag, Description: string;
  Required: Boolean; ParamType: TParameterType; const DefaultValue: string = '';
  const AllowedValues: string = '');
var
  Param: ICommandParameter;
begin
  Param := TCommandParameter.Create(ShortFlag, LongFlag, Description, Required,
    ParamType, DefaultValue, AllowedValues);
  AddParameter(Param);
end;

procedure TBaseCommand.AddStringParameter(const ShortFlag, LongFlag, Description: string;
  Required: Boolean = False; const DefaultValue: string = '');
begin
  AddParameter(ShortFlag, LongFlag, Description, Required, ptString, DefaultValue);
end;

procedure TBaseCommand.AddIntegerParameter(const ShortFlag, LongFlag, Description: string;
  Required: Boolean = False; const DefaultValue: string = '');
begin
  AddParameter(ShortFlag, LongFlag, Description, Required, ptInteger, DefaultValue);
end;

procedure TBaseCommand.AddFlag(const ShortFlag, LongFlag, Description: string;
  const DefaultValue: string = 'false');
begin
  AddParameter(ShortFlag, LongFlag, Description, False, ptBoolean, DefaultValue);
end;

{ Adds a Boolean parameter with caller-selected requiredness and default.
  Bare presence is accepted as true for 1.x compatibility. }
procedure TBaseCommand.AddBooleanParameter(const ShortFlag, LongFlag, Description: string;
  Required: Boolean; const DefaultValue: string);
begin
  AddParameter(ShortFlag, LongFlag, Description, Required, ptBoolean, DefaultValue);
end;

procedure TBaseCommand.AddFloatParameter(const ShortFlag, LongFlag, Description: string;
  Required: Boolean = False; const DefaultValue: string = '');
begin
  AddParameter(ShortFlag, LongFlag, Description, Required, ptFloat, DefaultValue);
end;

procedure TBaseCommand.AddPathParameter(const ShortFlag, LongFlag, Description: string;
  Required: Boolean = False; const DefaultValue: string = '');
begin
  AddParameter(ShortFlag, LongFlag, Description, Required, ptPath, DefaultValue);
end;

procedure TBaseCommand.AddEnumParameter(const ShortFlag, LongFlag, Description, AllowedValues: string;
  Required: Boolean = False; const DefaultValue: string = '');
begin
  AddParameter(ShortFlag, LongFlag, Description, Required, ptEnum, DefaultValue, AllowedValues);
end;

procedure TBaseCommand.AddDateTimeParameter(const ShortFlag, LongFlag, Description: string;
  Required: Boolean = False; const DefaultValue: string = '');
begin
  AddParameter(ShortFlag, LongFlag, Description, Required, ptDateTime, DefaultValue);
end;

procedure TBaseCommand.AddArrayParameter(const ShortFlag, LongFlag, Description: string;
  Required: Boolean = False; const DefaultValue: string = '');
begin
  AddParameter(ShortFlag, LongFlag, Description, Required, ptArray, DefaultValue);
end;

procedure TBaseCommand.AddPasswordParameter(const ShortFlag, LongFlag, Description: string;
  Required: Boolean = False);
begin
  AddParameter(ShortFlag, LongFlag, Description, Required, ptPassword, '');
end;

procedure TBaseCommand.AddUrlParameter(const ShortFlag, LongFlag, Description: string;
  Required: Boolean = False; const DefaultValue: string = '');
begin
  AddParameter(ShortFlag, LongFlag, Description, Required, ptUrl, DefaultValue);
end;

procedure TBaseCommand.AddSubCommand(const Command: ICommand);
var
  Existing: ICommand;
begin
  if not Assigned(Command) then
    raise EArgumentNilException.Create('Subcommand cannot be nil');
  ValidateArguments(FArguments, True);
  ValidateCommandName(Command.Name, 'Subcommand');
  ValidateCommandTree(Command, 'Subcommand');
  if CommandTreeContainsName(Command, Name) then
    raise EArgumentException.CreateFmt(
      'Cannot add command "%s" as a child of "%s": command tree cycle detected',
      [Command.Name, Name]);
  for Existing in FSubCommands do
    if SameText(Existing.Name, Command.Name) then
      raise EArgumentException.CreateFmt(
        'Subcommand "%s" is already defined under "%s"',
        [Command.Name, Name]);
  SetLength(FSubCommands, Length(FSubCommands) + 1);
  FSubCommands[High(FSubCommands)] := Command;
end;

procedure TBaseCommand.AddArgument(const Name, Description: string;
  ParamType: TParameterType; Required, Variadic: Boolean; const AllowedValues: string);
var
  Slot: TArgumentSpec;
  Slots: specialize TArray<TArgumentSpec>;
begin
  Slot.Name := Name;
  Slot.Description := Description;
  Slot.ParamType := ParamType;
  Slot.Required := Required;
  Slot.Variadic := Variadic;
  Slot.AllowedValues := AllowedValues;
  Slots := Concat(FArguments, [Slot]);
  ValidateArguments(Slots, Length(FSubCommands) > 0, High(Slots));
  FArguments := Slots;
end;

function TBaseCommand.GetArguments: specialize TArray<TArgumentSpec>;
begin
  Result := Copy(FArguments);
end;

function TGroupCommand.Execute(const Context: IExecutionContext): Integer;
begin
  // The application renders group help with the invocation's command path.
  Result := 0;
end;

end.
