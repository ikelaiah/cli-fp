# Commands and subcommands

[Start here](getting-started.md) · [How do I...?](how-to.md) ·
[Options](options.md) · [Limitations](limitations.md)

A command is an object you define by subclassing
`TBaseCommand`. The object owns its registered options; the application owns
the command tree and calls the selected object's `Execute` method.

```text
TBaseCommand
  └── your command class (for example, TGreetCommand)
      ├── Execute
      └── options registered on its instance
your command instance
  └── registered with ICLIApplication
```

Choose the smallest shape that matches how people invoke the program.

| Shape | Invocation | Use it when |
| --- | --- | --- |
| Root command | `hello --name Ada` | The program has one default action. |
| Named command | `tool greet --name Ada` | The program is a small toolbox. |
| Nested command | `tool repo clone --url …` | Actions have useful groups, like Git. |

## Root command

An unnamed descendant is the default action. This complete **command pattern**
defines `TRootCommand`; its empty name is supplied when the instance is made.

```pascal
uses
  CLI.Interfaces, CLI.Command;

type
  TRootCommand = class(TBaseCommand)
  public
    function Execute(const Context: IExecutionContext): Integer; override;
  end;

function TRootCommand.Execute(const Context: IExecutionContext): Integer;
begin
  WriteLn('Running the default action');
  Result := 0;
end;
```

This **program-setup fragment** needs `CLI.Interfaces` and `CLI.Application`.
It creates the `Root` object, registers its option on that object, and passes
the object to the three-argument factory:

```pascal
var
  App: ICLIApplication;
  Root: TRootCommand;
begin
  Root := TRootCommand.Create('', 'Run the default action');
  Root.AddFlag('-d', '--verbose', 'Show detailed output');
  App := CreateCLIApplication('hello', '1.0.0', Root);
  Halt(App.Execute);
end.
```

The root's `Execute` runs for `hello [options]`. Its options only belong to
the root action; they are not global options inherited by named commands.

## Named command

A named descendant is a separately selectable action. This complete
**command pattern** defines the `TGreetCommand` class and its `Execute` method:

```pascal
uses
  CLI.Interfaces, CLI.Command;

type
  TGreetCommand = class(TBaseCommand)
  public
    function Execute(const Context: IExecutionContext): Integer; override;
  end;

function TGreetCommand.Execute(const Context: IExecutionContext): Integer;
begin
  WriteLn('Hello from greet');
  Result := 0;
end;
```

This **program-setup fragment** creates the `Greet` instance, gives that
instance its `--name` option, and registers it with `App`. It needs
`CLI.Interfaces` and `CLI.Application`:

```pascal
var
  App: ICLIApplication;
  Greet: TGreetCommand;
begin
  App := CreateCLIApplication('tool', '1.0.0');
  Greet := TGreetCommand.Create('greet', 'Print a greeting');
  Greet.AddStringParameter('-n', '--name', 'Name to greet', False, 'World');
  App.RegisterCommand(Greet);
  Halt(App.Execute);
end.
```

This accepts `tool greet --name Ada`. With no root command, `tool` by itself
shows application help instead of running an action.

## Subcommand

A nested CLI has a parent command object and a child command object. The parent
is a `TGroupCommand`, which shows its own help when run alone, so only the child
needs a class:

```pascal
uses
  CLI.Interfaces, CLI.Command;

type
  TCloneCommand = class(TBaseCommand)
  public
    function Execute(const Context: IExecutionContext): Integer; override;
  end;

function TCloneCommand.Execute(const Context: IExecutionContext): Integer;
begin
  WriteLn('Cloning a repository');
  Result := 0;
end;
```

This **program-setup fragment** builds `tool repo clone`. It needs
`CLI.Interfaces` and `CLI.Application`; `Clone`, not `Repo`, owns `--url`:

```pascal
var
  App: ICLIApplication;
  Repo: TGroupCommand;
  Clone: TCloneCommand;
begin
  App := CreateCLIApplication('tool', '1.0.0');
  Repo := TGroupCommand.Create('repo', 'Repository operations');
  Clone := TCloneCommand.Create('clone', 'Clone a repository');
  Clone.AddUrlParameter('-u', '--url', 'Repository URL', True);
  Repo.AddSubCommand(Clone);
  App.RegisterCommand(Repo);
  Halt(App.Execute);
end.
```

This accepts `tool repo clone --url https://example.com/project.git`, and
`tool repo` lists the subcommands. Groups can hold other groups. A group
does not receive options from its children. For a runnable nested example, see
[SubCommandDemo](https://github.com/ikelaiah/cli-fp/tree/main/examples/SubCommandDemo).

## Help and exit codes

`tool --help` shows application help. `tool greet --help` shows the selected
command. `-v`/`--version` print the application version at root, named, and
nested scopes (`tool repo clone -v`), return 0, and skip command execution.
Help and version flags are reserved case-insensitively. For example, `-H`
requests help and `-V` requests the version.
Use `--name=--version` when that text is an option value. This intentionally
corrects the pre-v1.6.1 named-command rejection and conflicting registrations.
Errors go to stderr and help goes to stdout.
Return `0` from
a command's `Execute` for success and a non-zero
integer for an application failure; the setup fragments use `Halt(App.Execute)`
to forward that result to the shell. The application owns registered commands
through its interfaces, so do not manually free them.

See [How do I return a non-zero exit code?](how-to.md#how-do-i-return-a-non-zero-exit-code)
for a focused method pattern.

## Positional arguments

Declare arguments in input order on a root or a leaf command. This example
prints a copy plan. It leaves the files untouched.

```pascal
uses
  SysUtils, CLI.Interfaces, CLI.Command;

type
  TCopyCommand = class(TBaseCommand)
  public
    function Execute(const Context: IExecutionContext): Integer; override;
  end;

function TCopyCommand.Execute(const Context: IExecutionContext): Integer;
var
  Quiet: string;
begin
  Context.TryGetOption('--quiet', Quiet);
  if not SameText(Quiet, 'true') then
    WriteLn(Context.ArgumentAt(0), ' -> ', Context.ArgumentAt(1));
  Result := 0;
end;
```

Add `CLI.Application` to the program's uses list and register the command.

```pascal
var
  App: ICLIApplication;
  Cmd: TCopyCommand;
begin
  App := CreateCLIApplication('tool', '1.0.0');
  Cmd := TCopyCommand.Create('copy', 'Preview a copy');
  Cmd.AddArgument('source', 'File to copy', ptPath);
  Cmd.AddArgument('target', 'Destination', ptPath);
  Cmd.AddFlag('-q', '--quiet', 'Suppress output');
  App.RegisterCommand(Cmd);
  Halt(App.Execute);
end.
```

| Invocation | Result |
| --- | --- |
| `tool copy a b` | Prints `a -> b` |
| `tool copy a -q b` | Quiet mode, no output |
| `tool copy --quiet false b` | Quiet mode, with `false` as the source |
| `tool copy --quiet=false a b` | Prints `a -> b` |
| `tool copy -- --help --` | Prints `--help -> --` |
| `tool copy a` | Missing target, exit code 1 |

The first standalone `--` ends command, option, help and version recognition.
Every following token is literal. Use it before a negative positional number
or a filename beginning with a dash. Use `--name=--` for an option value of
`--`. A non-Boolean option takes the next plain word, even if that leaves
a required argument missing.

A root-only program accepts a leading word. If you also registered named
commands, that word must name a command. Use `tool -- word` to pass it to
the root. A parent with subcommands cannot declare positional arguments.

Arguments are required by default. Use `Cmd.AddArgument('file', 'Inputs',
ptPath, False, True)` for zero or more files at the end. Use `True, True`
for one or more. Optional arguments consume values from left to right.
Each variadic value occupies its own index. Iterate from zero through
`Context.ArgumentCount - 1`. An explicit empty string counts as one value.

## Migrating from 1.x

1. Import `CLI.Interfaces` wherever you declare a handler. Change both its
   declaration and implementation to
   `function Execute(const Context: IExecutionContext): Integer` and keep
   `override` on the declaration. Startup still calls `App.Execute`.
2. Replace `GetParameterValue('--name', Value)` with
   `Context.TryGetOption('--name', Value)`. Remove `ICommandParameterReceiver`
   and `SetParsedParams`. Direct `ICommand` implementations also need
   `function GetArguments: specialize TArray<TArgumentSpec>` returning `nil`
   for commands without positional arguments. Rebuild all units together because interface IDs changed.
3. Replace `TestExecute` and manual validation using `TestValidateCommand`
   with calls such as `App.Run(['greet', '--name=Ada'])`. Omit the executable.
   Assert the exit code and handler results. The application no longer exposes
   `CurrentCommand` or `ParsedParams`. Register commands with `RegisterCommand`
   and use `Length(App.Commands)` to inspect the concrete application's snapshot.
4. For generated projects, [upgrade the user-owned units](codegen.md#upgrade-a-generated-1x-project).
   Even a leaf stub from v1.10.0 can contain a call to the removed `ShowHelp`.

### Check existing scripts

| What to check | Behaviour in v2 |
| --- | --- |
| Help aliases | Rename user options such as `-H` before registration. `-h` and `--help` are reserved in every letter case. After command selection, `--help=false` also displays help. Omit it to run the command. |
| Standalone `--` | Ends option processing. A trailing `--` can now allow a valid command to run. A following `--help` is literal input. Use `--name=--` to pass the delimiter as an option value. |
| Unexpected arguments | Errors identify the position instead of printing the supplied value. Check the exit status before relying on diagnostic text. |
| Direct `__complete` calls | Commands and enum choices are filtered by prefix. For example, typing `f` with choices `normal` and `formal` returns only `formal` before the directive. |
| Boolean defaults | `TryGetOption` reports whether a value resolved. An omitted `AddFlag` normally resolves to the string `false`. Compare the string with `true` before enabling an action. |

For a worked comparison of v1.10.0 and v2, see the
[BB10 MultiTool migration check](https://github.com/ikelaiah/cli-fp/blob/main/tests/migration/README.md).

### Upgrading from alpha.3 to beta.1

Keep your command declarations and handlers. Rebuild the executable, then
[regenerate and reload your shell completion scripts](completion.md).
The Bash script no longer declares a global `tree` variable. Both shells
preserve enum values that look like completion directives.

### Upgrading from alpha.1

- Rename user options that match `-h` or `--help` in any letter case. Update
  both command definitions and generator specs. For example, use `--host`
  without a short alias if `-H` previously meant host.
- Delete calls to `RegisterFlagValueCompletion` and
  `RegisterPositionalCompletion` and remove their callback and registry
  declarations. The methods never provided candidates. Declare Boolean or
  enum options to use built-in value completion.
- Remove `CLI_FP_TESTING` from build flags. Replace `TestComplete` with a
  `__complete` request, for example `tool __complete greet --n`. Replace
  `TestExecuteAndCapture` with process-level tests that check stdout, stderr
  and the exit code separately. Use `App.Run` for in-process dispatch tests.
