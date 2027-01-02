# Technical documentation

[Documentation home](../README.md) · [How do I...?](how-to.md) ·
[API reference](api-reference.md) · [Limitations](limitations.md)

For people changing cli-fp itself. To build a CLI, start with
[your first program](getting-started.md). Signatures live in the
[API reference](api-reference.md) and in [`src/`](https://github.com/ikelaiah/cli-fp/tree/main/src).

## Architecture

![Your program uses the public units, which delegate to internal units](images/architecture.svg)

| Unit | Owns |
| --- | --- |
| `CLI.Interfaces` | Contracts shared by every other unit |
| `CLI.Application` | Command selection, parsing coordination, dispatch, error output |
| `CLI.Command` | `TBaseCommand`: option registration; `TGroupCommand`: help-only groups |
| `CLI.Parameter` | Immutable option definition |
| `CLI.Validation` | Checks on names, flags, and command trees at registration |
| `CLI.Console` | Colour, cursor movement, text sanitising on write |
| `CLI.Progress` | Spinner and progress bar |
| `CLI.Errors` | Optional typed exceptions for application handlers |
| `CLI.Internal.Help` | Every help screen |
| `CLI.Internal.Parser` | Option boundaries, version detection and ordered option parsing |
| `CLI.Internal.ParameterValues` | Validated execution contexts, value lookup, password redaction |
| `CLI.Internal.Commands` | Command lookup, ordered names and option flags shared by dispatch and completion |
| `CLI.Internal.Completion` | Completion candidates |
| `CLI.Internal.CompletionScripts` | Bash and PowerShell script text |
| `CLI.Internal.Text` | Text sanitising and typo suggestions |

Internal units may change in any release. `TCLIApplication` stays the one
facade; see
[ADR-001](https://github.com/ikelaiah/cli-fp/blob/main/docs/decisions/ADR-001-application-facade-and-completion-scripts.md).

## Execution flow

![Select a command, read options, validate, then run Execute](images/how-it-works.svg)

### Entry and command selection

`TCLIApplication.Execute` passes the process arguments, excluding the executable,
to `Run`. Each call creates a private `TInvocation` with its own token array,
selected path, cursor and parsed options. The application retains the command
tree and configuration. A `finally` block frees the invocation on every exit.

| Input, in order of precedence | What happens |
| --- | --- |
| No arguments | Run the root command through `ExecuteCurrentCommand` if present. Otherwise show help and return 0. |
| A global request in the first argument | `HandleGlobalRequest` handles help, complete help, version, completion queries or shell script output and returns control without dispatch. The application returns 0. |
| Another leading option | `SelectCurrentCommand` selects the root and starts parsing at argument 1. Without a root, selection fails with 1. |
| A command name | Walk the subcommand names up to the first option. Each subcommand advances the option start index. Words after a leaf are positional. A root without named commands accepts a leading word. Otherwise use `--` to force root input. |

Dispatch and parsing use zero-based indexes. The first option or positional
value starts at index 0 for a root, 1 for a named command and 2 for a direct
child. Debug traces still number arguments from 1.

After selection, `CommandRequest` scans up to the first standalone `--`.
Version takes precedence over help. Either ends the call before validation.
For example, `SubCommandDemo repo clone --help` shows help even though
`--url` is required.

`TInvocation.ShowHelp` owns the renderer for general, command and complete
help. Keep screen formatting in `CLI.Internal.Help`.

### Parsing and dispatch

`ExecuteCurrentCommand` proceeds in this order.

1. `ParseCommandLine` records every option occurrence, including empty
   values, in command-line order. It collects positional tokens separately.
   A syntax error returns 1.
2. `OptionsAreKnown` checks aliases against the selected command. It builds
   a suggestion list only for the first unknown flag. A named top-level parent with
   no selected child shows help and returns 0 before required-value checks.
3. `BuildContext` resolves each parameter once, checks required values and
   validates the effective strings. `ArgumentError` checks positional values
   from left to right. The first error returns 1 without dispatch.
4. A nested `TGroupCommand` shows help for the selected path after validation.
   Other handlers receive the snapshot through `ICommand.Execute(Context)`.
   The application returns the handler's exit code. An exception from the
   handler produces a diagnostic on stderr and returns 1.

### Parsed values and lifetime

The context owns its flag aliases and values. It holds no references to the
command, application or parser list. A retained interface stays valid after
later calls and application destruction. Avoid caching it when options may
contain passwords.

Two shared helpers keep the behaviour consistent.

- `ReadToken` determines boundaries for requests, parsing and completion.
  It preserves every token after `--` and skips positional values in traces.
  A separate token starting with `-` counts as a value only for a negative
  number on an integer or float option. Only long options accept `=value`.
- `TryGetParameterValue` searches backwards across both aliases without
  regard to case. The last occurrence wins. An empty Boolean flag means
  true. For other types an empty value falls back to a non-empty default
  or counts as missing.

## Validation

`ValueError` returns the reason a value is invalid, or an empty
string. `TInvocation` adds the `Error:` prefix and the help hint, on stderr.

| Type | Accepted |
| --- | --- |
| `ptInteger`, `ptFloat` | `TryStrToInt`, `TryStrToFloat` (process locale) |
| `ptBoolean` | `true` or `false`, any case |
| `ptEnum` | One of the pipe-separated values, any case |
| `ptUrl` | Starts with `http://`, `https://`, `git://`, or `ssh://` |
| `ptDateTime` | `YYYY-MM-DD HH:MM`; seconds are tolerated |
| `ptString`, `ptPath`, `ptArray`, `ptPassword` | Any text |

Date parsing uses a local `TFormatSettings` copy and never changes the global
one. Parser and validation failures write to stderr and return `1`; they do not
raise `CLI.Errors` types. Invalid definitions raise `SysUtils` argument
exceptions at registration.

## Completion

1. The generated shell function calls `tool __complete <tokens…>`.
2. `CompleteCLI` resolves the command, then offers the part being typed:
   subcommands, flags, or a Boolean/enum value.
3. Output is one candidate per line, then a directive line such as `:4`.
4. The shell function turns those lines into completions.

```text
$ tool __complete repo init --bare ""
true
false
:4
```

| Directive bit | Meaning | Used by |
| --- | --- | --- |
| `1` | Error | Reserved |
| `2` | No trailing space | PowerShell result type |
| `4` | No file completion | Boolean and enum values |
| `8` | Keep order | Reserved |

Bash permits default shell completion when the directive is zero and no
candidate matches. The engine leaves filesystem lookup to the shell. The script renderer returns plain lines. The invocation
sends the script to stdout and any shell configuration warning to stderr.

## Console

- **Windows:** colours use the console API. At start-up `CLI.Console` enables
  ANSI sequences for cursor control and restores the original mode on exit.
- **Unix-like:** colours and cursor control use ANSI sequences.
- Colour and cursor control are off when output is redirected or `NO_COLOR` is
  set to a non-empty value.

## Tests

| Suite | Covers |
| --- | --- |
| `tests/test_arguments.pas` | Positional registration, binding, help, completion and literal tokens |
| `tests/test_application.pas` | Application setup and registration |
| `tests/test_commands.pas` | Command trees, root commands and dispatch |
| `tests/test_execution.pas` | Repeated calls, command isolation and recovery after errors |
| `tests/test_parameters.pas` | Definitions, lookup and value validation |
| `tests/test_parsing.pas` | Application-level option syntax, aliases and debug redaction |
| `tests/test_internal_parser.pas` | Direct parser checks for token boundaries, occurrence order, syntax errors and redaction |
| `tests/test_help.pas` | Help requests and examples |
| `tests/test_terminal.pas` | Console colours, sanitising and progress |
| `tests/test_suggestions.pas` | Typo thresholds, transpositions and tie order |
| `tests/test_output.pas` | Help layout and error messages |
| `tests/test_completion_scripts.pas` | Candidates and rendered scripts |
| `tests/test_release_161.pas` | Version flags and alias ordering |
| `tests/docs/verify-recipes.cjs` | Markdown programs and README output |

`Run` passes two console writers to `RunWithWriters`. Each invocation borrows
them until the call returns. The test subclass in `tests/test_support.pas`
supplies separate recorders and exercises completion through `__complete`.
Debug traces go to stdout even on parse errors. Diagnostics go to stderr.
Process tests cover actual streams, including direct writes by handlers.

The Linux test script enables range, overflow and heap checks. It sets
`HEAPTRC=haltonnotreleased` so outstanding allocations fail the suite.

## Generator maintenance

This section is for maintainers of `cli-fp-gen`; application authors should use
the [generator guide](codegen.md).

The generator separates command-line dispatch (`CliFpGen.App`), project
operations (`CliFpGen.Generate`), the in-memory model (`CliFpGen.Model`), JSON
I/O (`CliFpGen.SpecIO`), validation (`CliFpGen.Validate`), naming
(`CliFpGen.Naming`), rendering (`CliFpGen.Renderer`), managed filesystem work
(`CliFpGen.Filesystem`), and generated-file tracking (`CliFpGen.Manifest`).

Validate the specification before rendering. Each validation pass resets
`IsGroup` and marks parents as it resolves child paths. This derived flag
stays out of JSON. `RenderCommandUnit` returns the source and unit name
for roots, groups and leaves. Groups inherit their help handler.

When adding a parameter kind, update the model mappings, semantic validation,
renderer, JSON load/save paths, golden fixture and expected output, focused
tests, and the application-facing supported-kind list. Run all scripts in
`tests/codegen/` plus `tests/codegen/run_all_tests.ps1`; the compile smoke test
confirms that generated calls match the framework source.

`TProjectSpec` owns its root-command specification and named commands, and
each command owns its parameters. Construct parsed objects completely before
transferring ownership; free a partially constructed object in the same routine
if parsing raises. Manifest cleanup must remain conservative: no stale file
may be deleted through a Unix symbolic link or Windows reparse point.
