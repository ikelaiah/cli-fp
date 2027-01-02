# ADR-003 — Give each command invocation its own execution context

**Status** Accepted for v2.0 in [#67](https://github.com/ikelaiah/cli-fp/pull/67).
Alpha.1 implements context and dispatch. Alpha.2 isolates output, removes
legacy hooks and reserves help flags. Alpha.3 implements positional slots and the terminator.
See the [1.x execution flow](https://github.com/ikelaiah/cli-fp/blob/v1.10.0/docs/technical-docs.md#execution-flow).

## Decision

Pass a read-only, reference-counted `IExecutionContext` to every command.
Keep command definitions reusable. Make the application responsible for
selection, validation and dispatch, as in [ADR-001](ADR-001-application-facade-and-completion-scripts.md).

In 1.x [TCLIApplication](../../src/cli.application.pas) hands a mutable list
to a command before validation. [TBaseCommand](../../src/cli.command.pas)
keeps a borrowed reference. The next call clears that same list, even when
it only displays help. After the application is freed the reference can
dangle. A command test has to reproduce the application's setup to read a
value. Adding positional values to that list would spread the same lifetime
problem to a second kind of input.

## What a caller writes

The proposed replacement for the [quick start](../../examples/QuickStartDemo/QuickStartDemo.lpr)
keeps application startup and registration intact. A command that needs no
input can ignore the argument.

```pascal
program Hello;
{$mode objfpc}{$H+}{$J-}
uses CLI.Interfaces, CLI.Application, CLI.Command;

type
  THelloCommand = class(TBaseCommand)
  public
    function Execute(const Context: IExecutionContext): Integer; override;
  end;

function THelloCommand.Execute(const Context: IExecutionContext): Integer;
var
  PersonName: string;
begin
  if not Context.TryGetOption('--name', PersonName) then
    PersonName := 'World';
  WriteLn('Hello, ', PersonName, '!');
  Result := 0;
end;

var
  App: ICLIApplication;
  Main: THelloCommand;
begin
  Main := THelloCommand.Create('', 'Print a greeting');
  Main.AddStringParameter('-n', '--name', 'Name to greet');
  App := CreateCLIApplication('hello', '1.0.0', Main);
  Halt(App.Execute);
end.
```

### Public contracts

Add this interface in [CLI.Interfaces](../../src/cli.interfaces.pas).
The sketch omits interface GUIDs. Assign fresh GUIDs to new interfaces and
to interfaces whose method tables change. Rebuild consumers together.

```pascal
type
  IExecutionContext = interface
    function TryGetOption(const Flag: string; out Value: string): Boolean;
    function ArgumentCount: Integer;
    function ArgumentAt(Index: Integer): string;
  end;
```

- Change `ICommand.Execute` and the abstract method on `TBaseCommand` to
  `function Execute(const Context: IExecutionContext): Integer`. Apply the
  same signature to direct `ICommand` implementations.
- Keep `ICLIApplication.Execute: Integer` for process arguments. Add
  `function Run(const Args: array of string): Integer` for embedded use.
  `App.Run(['--name', 'Ada'])` excludes the executable. `Execute` reads the
  process arguments once and calls the same path. A call returns an exit
  code. Only the caller decides whether to halt.
- `TryGetOption` returns the effective value, including a non-empty default.
  Match aliases case-insensitively. The last occurrence across both aliases
  wins. An empty non-Boolean falls back to its default. A bare Boolean is
  true. Preserve the 1.x missing Boolean result of false with the string
  `'false'` when there is no default. Unknown flags and other missing values
  return false and clear the output. No separate presence API initially.
- Arguments are zero-based in input order. An omitted trailing optional
  argument contributes no element. An explicitly supplied empty string
  counts as an element and undergoes type validation. An invalid index
  raises `ERangeError` even when compiler range checking is off.

### Who owns what

| Lifetime | Owner | Data |
| --- | --- | --- |
| Application | `TCLIApplication` | Identity, root, registered command interfaces and configuration |
| One call to `Run` | Local invocation state | Input tokens, selected command and path, cursor, parsed occurrences, diagnostics and output destinations |
| Until its last interface reference is released | Context implementation | Copied effective flag aliases and values, plus ordered argument strings |

1. Create invocation state on entry. Keep the selected path here for help
   and diagnostics. Only `Execute` reads process arguments. Pass the path
   to help rendering, including nested group help, instead of rebuilding
   it from `ParamStr` inside a command.
2. Handle global requests and resolve the command. Help, version and
   completion finish without constructing a context or invoking user code.
   Keep the 1.x top-level group shortcut and nested group validation order.
   Route built-in group help through the application renderer. A nested
   `TGroupCommand` still validates its own options before showing help.
   A custom nested parent can still execute its own handler.
3. Parse into local storage. Resolve defaults and aliases once using
   [CLI.Internal.ParameterValues](../../src/cli.internal.parametervalues.pas).
   Validate those same effective values. On failure report the first
   diagnostic and usage hint to stderr, return 1 and skip dispatch.
4. On success pass a non-nil context to the selected command. Return its
   integer result unchanged. Preserve the command exception boundary,
   reporting the exception to stderr and returning 1.
5. Release local resources on every exit, including exceptions. The context
   holds no command, application, mutable parser list or output callback.
   Copy data out of mutable arrays before exposing the context. A retained
   interface remains valid after another call or application destruction.
   Retaining it also retains any passwords, so avoid caching contexts.

For framework output, pass an internal writer into the invocation. The
production writer uses `TConsole`. Tests can supply a recorder for each
stream without storing a capture list on the application. A handler that
writes directly to the console still needs a subprocess test for its output.

Keep framework debug traces redacted. Do not print raw positional values
in debug output or diagnostics. Registration must finish before execution.
Invocation isolation does not make user commands or shared terminal I/O
thread-safe.

## Positional arguments and the option terminator

Declare slots on a root or leaf in the order users supply them. Add a
`TArgumentSpec` record with `Name`, `Description`, `ParamType`, `Required`,
`Variadic` and `AllowedValues` fields to `CLI.Interfaces`. Expose definitions
through `ICommand.GetArguments: specialize TArray<TArgumentSpec>` and its
read-only `Arguments` property. Return a copy from `TBaseCommand`. A direct
implementation without slots returns nil.

On `TBaseCommand`, propose this registration method.

```pascal
procedure AddArgument(const Name, Description: string;
  ParamType: TParameterType = ptString; Required: Boolean = True;
  Variadic: Boolean = False; const AllowedValues: string = '');
```

For example, a file copy command declares two required paths.

```pascal
CopyCmd.AddArgument('source', 'File to copy', ptPath);
CopyCmd.AddArgument('target', 'Destination', ptPath);
CopyCmd.AddFlag('-q', '--quiet', 'Suppress output');
```

Generate `tool copy [options] <source> <target>` from that metadata.
Use `[target]` for an optional slot and `<file>...` for a required variadic
tail. Reject duplicate names ignoring case, empty names, required slots
after optional slots, and a variadic slot anywhere except last. Require a non-empty choice list for
`ptEnum` and reject choices on other types. Required
variadics consume at least one token. Optional slots consume greedily.
Reject slots on named parents with children. A root can coexist with
registered named commands under the selection rules below.

### Parsing rules

Keep [ADR-002](ADR-002-option-parsing.md)'s shared token reader. Extend it
to distinguish options, values, positional tokens and the first standalone
`--`. The version and help scans must respect those same boundaries.
Completion uses the reader on the completed prefix and tolerates a partial
last token. Keep all three consumers on the same grammar.

1. Resolve a leading named command and its subcommands before reading leaf
   arguments. A leading option or `--` selects the root if present, subject
   to existing global requests. With named commands registered, an unknown
   initial word stays an unknown command. Use `tool -- word` to force a
   root argument. With only a root, a plain word starts its arguments.
   An option or terminator before a named command without a root is a
   usage error unless it is a global request.
2. Before `--`, allow options between arguments. Long options accept
   `--flag=value`. Keep separate short-option values and typed negative
   numeric option values. A non-Boolean option consumes a following
   non-option token even if that leaves a required slot empty.
3. Resolve the Boolean ambiguity explicitly. On commands with positional
   slots, a bare flag consumes no following word. Use `--quiet=false`
   for an explicit value. A short-only Boolean on such a command supports
   bare presence only. On commands without slots keep 1.x separate Boolean
   values, including `--quiet false`.
4. The first standalone `--` ends option and command recognition. Discard
   it and keep every remaining token literally, including another `--`,
   `-h` or `--version`. It cannot serve as a separate option value.
   Use `--name=--` for a literal option value. Use the terminator before
   dash-prefixed positional values, including negative numbers.
5. Before the terminator keep first-token global requests and command
   version precedence over command help. Reserve `-h` and `--help` at
   registration alongside the version flags, including case variants.
   Reject invalid definitions with argument exceptions. Keep `CLI.Errors`
   for callers that raise typed exceptions. Usage failures remain exit codes.

Validate options first, then bind slots left to right. Report the first
missing, invalid or excess argument by name or position. Factor the existing
type checks into one value validator used by options and arguments. Keep
option defaults and alias resolution outside that validator. A variadic
slot validates each token individually. Completion suggests the next slot's
enum choices or permits file completion for paths. After `--` suppress flag
and command suggestions. Preserve the trailing completion directive.

| Invocation | Expected outcome |
| --- | --- |
| `tool copy a -q b` | Arguments `a`, `b` and quiet true |
| `tool copy --quiet false b` | Arguments `false`, `b` and quiet true |
| `tool copy --quiet=false a b` | Arguments `a`, `b` and quiet false |
| `tool copy -- --help --` | Literal arguments `--help`, `--` |
| `tool copy a --version` | Version only, exit 0 |
| `tool copy a -- --version` | Arguments `a`, `--version` |
| `tool copy a` | Missing target, exit 1, no dispatch |
| `tool copy a b c` | Unexpected third argument, exit 1, no dispatch |
| `tool repo clnoe` | Unknown subcommand and existing suggestion |

## Migration and delivery

| 1.x dependency | v2 migration |
| --- | --- |
| Parameterless command override | Add `CLI.Interfaces` in the interface uses list and change both the declaration and implementation of `Execute`. Application startup still calls `App.Execute`. |
| `GetParameterValue`, `ICommandParameterReceiver`, `SetParsedParams` | Use `Context.TryGetOption` in the handler. Remove receiver implementations and list ownership code. |
| `ParsedParams`, writable `CurrentCommand`, mutable `Commands` | Remove execution-state access. Register through `RegisterCommand`. Expose a read-only command snapshot for inspection. |
| `TestExecute`, `TestValidateCommand` | Use `Run` for integration tests and direct validator tests for individual rules. |
| `TestExecuteAndCapture`, `TestComplete` | Put capture fixtures in test support. Assert actual streams with subprocess tests and exercise completion via `__complete`. |
| `TBaseCommand.ShowHelp` reading process arguments | Use `TGroupCommand` for help-only parents. For manual help, pass an explicit path to the renderer. |
| Deprecated completion registrations and callback types | Remove the no-op calls and types. Describe supported choices through parameter metadata. |
| User flags named `-h` or `--help` | Rename them before upgrading. |

Update both root and named stub templates in the
[generator renderer](../../tools/cli-fp-gen/src/clifpgen.renderer.pas).
Generate `TGroupCommand` for help-only parents and remove the
`ShowHelp` branch from new leaf stubs. For existing nested commands that
implement their own behaviour, preserve their overrides.
Normal regeneration [preserves user command files](../codegen.md#know-which-files-you-own).
Run a dry run, regenerate wiring and migrate existing overrides by hand.
Keep generator and runtime majors aligned. Add optional argument metadata
to the spec with an empty default for older projects. Validate it with the
same rules and test generated registration, help and completion.

### Implementation order and acceptance tests

1. **Context and dispatch.** Introduce the context and `Run` together.
   Migrate all in-tree overrides, examples, generator templates, golden
   files and runnable documentation in the same buildable change. Test a
   command directly with a small fake implementing the three context
   methods. Include a direct `ICommand` implementation returning 23.
2. **Isolation and cleanup.** Port the [execution tests](../../tests/test_execution.pas).
   Retain context A, run B with other values, destroy the application and
   assert A is unchanged. Check success after parse errors, validation
   failures, exceptions and early help. Verify separate stdout and stderr,
   password redaction, heap tracing and group help with synthetic arguments.
   Remove test hooks and deprecated callbacks once their consumers migrate.
3. **Slots and terminator.** Start with empty argument metadata in step 1.
   Add registration, parsing, validation, help, completion and generator
   support together. Turn the table above into integration cases. Cover
   root disambiguation, optional and variadic slots, invalid definitions,
   enum completion, aliases, defaults and legacy Boolean behaviour.
4. **Release qualification.** Run the [Linux and Windows workflows](../../.github/workflows/tests.yml),
   compile every example and the Lazarus package, verify documentation
   recipes and migrate a generated 1.x project with edited stubs intact.
   Publish a migration guide before the stable release.

Keep the 1.10.x maintenance line available while v2 is under development.
A context property on a reusable command would preserve hidden state.
Maintaining two execution signatures would require two dispatch paths.
The proposed source break gives all commands one explicit contract.
