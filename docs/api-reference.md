# cli-fp API reference

[How do I...?](how-to.md) · [Commands](commands.md) · [Options](options.md) ·
[Current limitations](limitations.md)

Use this page to look up the current public, application-facing API. For a
complete program, start with [your first CLI](getting-started.md). The public
units in [`src/`](https://github.com/ikelaiah/cli-fp/tree/main/src) are the
authoritative declarations. Signature blocks below are API declarations;
application code is always labelled as a program-setup fragment and names its
variables or states the command pattern it depends on.

## Units to use

| Unit | Use it for |
| --- | --- |
| `CLI.Interfaces` | `ICommand`, `ICLIApplication`, parameter and progress interfaces |
| `CLI.Application` | Application factory, concrete debugging/completion support |
| `CLI.Command` | `TBaseCommand`, `TGroupCommand`, and parameter registration helpers |
| `CLI.Parameter` | Low-level `ICommandParameter` construction |
| `CLI.Console` | Coloured terminal output and cursor control |
| `CLI.Progress` | Spinners and progress bars |
| `CLI.Errors` | Optional application exception types |
| `CLI.Validation` | Supported definition-validation helpers; registration normally calls them for you |

## Application

### Create and run

```pascal
function CreateCLIApplication(const Name, Version: string): ICLIApplication; overload;
function CreateCLIApplication(const Name, Version: string;
  const RootCommand: ICommand): ICLIApplication; overload;
```

Use the two-argument overload for a command-first application. Use the
three-argument overload when an unnamed root command should run for
`myapp [options]`.
The factory constructs the application; it does not parse process arguments.
`Name` is display metadata, not a compiler output filename. Invoke the actual
binary produced by FPC; parsing and dispatch happen when you call `App.Execute`.

The following **program-setup fragment** needs `CLI.Interfaces` and
`CLI.Application`. It assumes `TRootCommand` is a declared `TBaseCommand`
descendant with an overridden `Execute`; `Root` is the instance passed to the
factory.

```pascal
var
  App: ICLIApplication;
  Root: TRootCommand;
begin
  Root := TRootCommand.Create('', 'Run the default action');
  App := CreateCLIApplication('myapp', '1.0.0', Root);
  Halt(App.Execute);
end.
```

`ICLIApplication` exposes:

```pascal
procedure RegisterCommand(const Command: ICommand);
function Execute: Integer;
function Run(const Args: array of string): Integer;
```

`Execute` parses and validates arguments, services built-in requests, and
returns the selected command's exit code. It passes the process arguments
to `Run`. For embedded use, call `App.Run(['greet', '--name=Ada'])` directly.

### Concrete application features

`TCLIApplication` also exposes `DebugMode`, `Version`, `RootCommand`, and a
`Commands` array snapshot. Register commands through `RegisterCommand`.

## Commands

### `TBaseCommand`

```pascal
{ Public members }
constructor Create(const AName, ADescription: string);
function Execute(const Context: IExecutionContext): Integer; virtual; abstract;
procedure AddSubCommand(const Command: ICommand);
procedure AddArgument(const Name, Description: string;
  ParamType: TParameterType = ptString; Required: Boolean = True;
  Variadic: Boolean = False; const AllowedValues: string = '');
```

Subclass `TBaseCommand`, override `Execute`, register options during setup,
and return `0` on success. Use an empty `AName` for a root command.

### IExecutionContext

```pascal
function TryGetOption(const Flag: string; out Value: string): Boolean;
function ArgumentCount: Integer;
function ArgumentAt(Index: Integer): string;
```

Each dispatch receives a read-only snapshot. It remains valid after the
application is freed. Retaining it also retains any passwords. `ArgumentCount`
counts supplied positional values in order. `ArgumentAt` takes a zero-based
index and raises `ERangeError` outside that range. See the
[copy example](commands.md#positional-arguments).

`Context.TryGetOption` accepts either registered flag and returns a string.
Lookup is case-insensitive and uses the last occurrence across both aliases.
The Boolean return indicates an available value or non-empty default, not
whether the user supplied the option. After parsing:

| Case | Return | Output string |
| --- | --- | --- |
| Non-empty supplied value | `True` | Supplied value |
| Omitted option with a non-empty default | `True` | Default |
| Empty non-Boolean value with a non-empty default | `True` | Default |
| Omitted/empty non-Boolean without a default | `False` | `''` |
| Bare Boolean or `--bool=` | `True` | `'true'` |
| Omitted Boolean without a default | `False` | `'false'` |
| Unknown flag | `False` | `''` |

An omitted `AddFlag` normally returns `True` with `'false'` because its default
is non-empty. Requiredness and type validation use this same lookup contract.
Use `TGroupCommand` for a help-only group.

Date/time text uses `YYYY-MM-DD HH:MM`. Arrays retain their raw comma-separated
text. Convert or split these values in the command that owns their application meaning.

### `TGroupCommand`

```pascal
Repo := TGroupCommand.Create('repo', 'Repository operations');
Repo.AddSubCommand(Clone);
```

A `TBaseCommand` that holds subcommands. Run alone, at any depth, it shows its
help and returns 0. Create it directly; no subclass is needed.

### Register parameters

| Purpose | Signature |
| --- | --- |
| Generic parameter | `AddParameter(ShortFlag, LongFlag, Description, Required, ParamType, DefaultValue, AllowedValues)` |
| String | `AddStringParameter(ShortFlag, LongFlag, Description, Required = False, DefaultValue = '')` |
| Integer | `AddIntegerParameter(ShortFlag, LongFlag, Description, Required = False, DefaultValue = '')` |
| Float | `AddFloatParameter(ShortFlag, LongFlag, Description, Required = False, DefaultValue = '')` |
| Presence flag | `AddFlag(ShortFlag, LongFlag, Description, DefaultValue = 'false')` |
| Explicit Boolean | `AddBooleanParameter(ShortFlag, LongFlag, Description, Required, DefaultValue)` |
| Path | `AddPathParameter(ShortFlag, LongFlag, Description, Required = False, DefaultValue = '')` |
| Enum | `AddEnumParameter(ShortFlag, LongFlag, Description, AllowedValues, Required = False, DefaultValue = '')` |
| Date/time | `AddDateTimeParameter(ShortFlag, LongFlag, Description, Required = False, DefaultValue = '')` |
| Comma-separated items | `AddArrayParameter(ShortFlag, LongFlag, Description, Required = False, DefaultValue = '')` |
| Password | `AddPasswordParameter(ShortFlag, LongFlag, Description, Required = False)` |
| URL | `AddUrlParameter(ShortFlag, LongFlag, Description, Required = False, DefaultValue = '')` |

All parameters use `string` flag and description arguments. `AllowedValues` is
a pipe-separated string, such as `debug|info|warn`. See [options](options.md)
for validation behavior and [How do I...?](how-to.md) for minimal examples.

`AddFlag` and `AddBooleanParameter` both register `ptBoolean`, accept explicit
false, and interpret bare presence as true. `AddFlag` always sets
`Required=False` and its default argument is `'false'`; `AddBooleanParameter`
requires explicit `Required` and `DefaultValue` arguments. Float validation
and conversion use the process locale through `TryStrToFloat`.

### Parameter kinds

`TParameterType` contains `ptString`, `ptInteger`, `ptFloat`, `ptBoolean`,
`ptPath`, `ptEnum`, `ptDateTime`, `ptArray`, `ptPassword`, and `ptUrl`.

The canonical date/time text is `YYYY-MM-DD HH:MM`; existing v1.x values with
seconds remain accepted for compatibility.

`ICommandParameter` exposes `ShortFlag`, `LongFlag`, `Description`, `Required`,
`ParamType`, `DefaultValue`, and `AllowedValues`. For lower-level registration,
use:

```pascal
function CreateParameter(const ShortFlag, LongFlag, Description: string;
  Required: Boolean; ParamType: TParameterType;
  const DefaultValue: string = ''; const AllowedValues: string = ''): ICommandParameter;
```

Then pass the result to `AddParameter(const Parameter: ICommandParameter)`.

## Command contracts

`ICommand` is the minimal command contract:

```pascal
function GetName: string;
function GetDescription: string;
function GetParameters: specialize TArray<ICommandParameter>;
function GetArguments: specialize TArray<TArgumentSpec>;
function GetSubCommands: specialize TArray<ICommand>;
function Execute(const Context: IExecutionContext): Integer;
```

Direct implementations receive the same context as `TBaseCommand` descendants.
Return a snapshot of the ordered `TArgumentSpec` records from `GetArguments`,
or `nil` for no slots. Each field matches an `AddArgument` parameter.
Names must be non-empty and unique ignoring case. Required slots precede
optional ones. Only the last slot can be variadic. Supply a non-empty
pipe-separated `AllowedValues` list only for `ptEnum`.

## Terminal output

### `TConsole`

```pascal
class procedure Write(const Text: string); overload;
class procedure Write(const Text: string; const FgColor: TConsoleColor); overload;
class procedure WriteLn(const Text: string); overload;
class procedure WriteLn(const Text: string; const FgColor: TConsoleColor); overload;
class procedure WriteErrorLn(const Text: string); overload;
class procedure WriteErrorLn(const Text: string; const FgColor: TConsoleColor); overload;
```

`WriteErrorLn` writes to stderr and restores the previous colour.

For cursor-oriented terminal work, `TConsole` also provides foreground and
background colour setters, `ResetColors`, `ClearLine`, cursor movement, and
save/restore cursor methods. `TConsoleColor` offers standard and bright colour
values, including `ccGreen`, `ccYellow`, and `ccRed`.
Coloured `Write` and `WriteLn` calls reset to default colours, not arbitrary previous colour state.
Colour is off when the stream is redirected or `NO_COLOR` is non-empty;
an empty `NO_COLOR` value alone does not disable colour.

## Progress

```pascal
function CreateSpinner(const Style: TSpinnerStyle = ssLine): IProgressIndicator;
function CreateProgressBar(const Total: Integer;
  const Width: Integer = 10): IProgressIndicator;
```

`IProgressIndicator` has `Start`, `Stop`, and
`Update(const Progress: Integer; const ACaption: string = '')`. Spinner styles
are `ssDots`, `ssLine`, `ssCircle`, `ssSquare`, `ssArrow`, `ssBounce`, and
`ssBar`. Use `Update` repeatedly during work, then call `Stop` in `finally`.

## Errors and built-in requests

`CLI.Errors` provides public 1.x compatibility types (`ECLIException` and
related classes) for applications that choose to use them. It is not the
general runtime-error contract: definition checks can raise standard `SysUtils`
argument exceptions and command-line validation normally reports an error on
stderr and returns a non-zero exit code. Catch the concrete exception types your own
application introduces, or broader `Exception` only where useful recovery or
context is possible.

Applications receive `-h`/`--help`, `--help-complete`, and `-v`/`--version`.
Since alpha.2, registering `-h`, `--help` or any case variant raises
`EArgumentException`. These flags request help at every command level.
Since v1.6.1, `-v`/`--version` are reserved case-insensitively throughout command
trees. Used as options, they print the application version, return 0, and skip
validation/dispatch at root, named and nested scopes. An equals-form value such
as `--name=--version` remains a value. Conflicting definitions now raise a
developer-facing exception; migrate verbose aliases to `-d` or long-only
`--verbose`. `-V` is also reserved because matching is case-insensitive.
When it is the first argument, `--completion-file` prints a Bash script and
`--completion-file-pwsh` prints a PowerShell script. See
[shell completion](completion.md) for usage.

Definitions are validated when commands are registered or parameters are
added. Invalid names, flags, duplicate siblings/options, nil commands, and
command-tree cycles raise developer-facing exceptions. The parser rejects
missing, invalid or excess positional arguments with exit code `1`.

## Supporting validation

`CLI.Validation` exposes `ValidateCommandName`,
`ValidateParameterDefinition`, `ValidateCommandTree`, and
`CommandTreeContainsName`. They are supported library helpers for advanced
integration and tests; normal application setup should use `TBaseCommand` and
`RegisterCommand`, which enforce these definition checks automatically.
