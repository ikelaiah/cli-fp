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
| `CLI.Command` | `TBaseCommand`: option registration and value lookup; `TGroupCommand`: help-only groups |
| `CLI.Parameter` | Immutable option definition |
| `CLI.Validation` | Checks on names, flags, and command trees at registration |
| `CLI.Console` | Colour, cursor movement, text sanitising on write |
| `CLI.Progress` | Spinner and progress bar |
| `CLI.Errors` | Exception types kept for 1.x source compatibility |
| `CLI.Internal.Help` | Every help screen |
| `CLI.Internal.Parser` | Option boundaries, version detection and ordered option parsing |
| `CLI.Internal.ParameterValues` | Value lookup, value validation, password redaction |
| `CLI.Internal.Completion` | Completion candidates |
| `CLI.Internal.CompletionScripts` | Bash and PowerShell script text |
| `CLI.Internal.Text` | Text sanitising and typo suggestions |

Internal units may change in any release. `TCLIApplication` stays the one
facade; see
[ADR-001](https://github.com/ikelaiah/cli-fp/blob/main/docs/decisions/ADR-001-application-facade-and-completion-scripts.md).

## Execution flow

![Select a command, read options, validate, then run Execute](images/how-it-works.svg)

`TCLIApplication.ExecuteArguments` runs these steps in order:

1. No arguments: run the root command, or show help when there is none.
2. `HandleGlobalRequest`: help, version, and completion as the first argument.
3. `SelectCurrentCommand`: a leading option selects the root command; otherwise
   walk the command and subcommand names.
4. `HandleCurrentCommandVersion`, then `HandleCurrentCommandHelp`.
5. `ParseCommandLine`: record each option occurrence in order.
6. `ValidateCommand`: unknown flags, required options, then value types.
7. `FCurrentCommand.Execute`; an exception is reported and returns `1`.

Rules worth knowing before changing the parser:

- `ReadOption` is the only place that decides token boundaries, so version
  detection and parsing always agree.
- `TryGetParameterValue` scans backwards across both aliases, so the last
  occurrence wins for validation and for commands.
- A value that starts with `-` is consumed only when it is a negative number
  for an integer or float option.
- A command receives parsed values only if it implements
  `ICommandParameterReceiver`, as `TBaseCommand` does.

## Validation

`ParameterValueError` returns the reason a value is invalid, or an empty
string. `TCLIApplication` adds the `Error:` prefix and the help hint, on stderr.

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

Bash reads the directive but does not act on it. The engine offers no
filesystem candidates. `RegisterFlagValueCompletion` and
`RegisterPositionalCompletion` are deprecated no-ops, kept for 1.x source
compatibility and removed in v2.0.0.

## Console

- **Windows:** colours use the console API. At start-up `CLI.Console` enables
  ANSI sequences for cursor control and restores the original mode on exit.
- **Unix-like:** colours and cursor control use ANSI sequences.
- Colour and cursor control are off when output is redirected or `NO_COLOR` is
  set to a non-empty value.

## Tests

| Suite | Covers |
| --- | --- |
| `tests/test_application.pas` | Application setup and registration |
| `tests/test_commands.pas` | Command trees, root commands and dispatch |
| `tests/test_execution.pas` | Repeated calls, command isolation and recovery after errors |
| `tests/test_parameters.pas` | Definitions, lookup and value validation |
| `tests/test_parsing.pas` | Application-level option syntax, aliases and debug redaction |
| `tests/test_internal_parser.pas` | Direct parser checks for token boundaries, occurrence order, syntax errors and redaction |
| `tests/test_help.pas` | Help requests and examples |
| `tests/test_terminal.pas` | Console colours, sanitising and progress |
| `tests/test_output.pas` | Help layout and error messages |
| `tests/test_completion_scripts.pas` | Candidates and rendered scripts |
| `tests/test_release_161.pas` | Version flags and alias ordering |
| `tests/docs/verify-recipes.cjs` | Markdown programs and README output |

Output capture exists only in builds compiled with `CLI_FP_TESTING`.

## Generator maintenance

This section is for maintainers of `cli-fp-gen`; application authors should use
the [generator guide](codegen.md).

The generator separates command-line dispatch (`CliFpGen.App`), project
operations (`CliFpGen.Generate`), the in-memory model (`CliFpGen.Model`), JSON
I/O (`CliFpGen.SpecIO`), validation (`CliFpGen.Validate`), naming
(`CliFpGen.Naming`), rendering (`CliFpGen.Renderer`), managed filesystem work
(`CliFpGen.Filesystem`), and generated-file tracking (`CliFpGen.Manifest`).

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
