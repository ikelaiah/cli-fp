# Changelog

All notable changes to this project will be documented in this file.

The format is based on [Keep a Changelog](https://keepachangelog.com/en/1.0.0/),
and this project adheres to [Semantic Versioning](https://semver.org/spec/v2.0.0.html).

## [Unreleased]

## [2.0.0-rc.1] - 2027-01-02

### Release candidate

- v2.0.0-rc.1 keeps the beta.3 runtime and generator unchanged. The
  [1.x migration guide](docs/commands.md#migrating-from-1x) now covers
  case-insensitive help, literal arguments and completion filtering.
- Added an optional [offline migration check](tests/migration/README.md)
  using the raw command tree from BB10 MultiTool.

## [2.0.0-beta.3] - 2027-01-02

### Changed

- Beta.3 keeps the public Pascal API and generated project format unchanged.
  Dispatch and parsing share zero-based argument indexes. All help screens
  share one renderer lifecycle.
- The generator identifies groups during parent validation and writes root,
  group and leaf command units through one template.
- Bash and PowerShell CI now check Boolean suggestions using the generated
  scripts. Retired duplicate manual probes and the old Bash debug renderer.

## [2.0.0-beta.2] - 2027-01-02

### Changed

- Beta.2 resolves aliases with a simpler reverse scan and builds the list
  of suggested flags only for unknown options. The public API is unchanged.
- The [generator migration guide](docs/codegen.md#upgrade-a-generated-1x-project)
  covers edited handlers and obsolete help calls in v1.10.0 stubs.

### Fixed

- SubCommandDemo now reports a regular repository when `--bare` is omitted
  or set to `false`.

## [2.0.0-beta.1] - 2027-01-02

### Changed

- The v2.0.0-beta.1 Bash script asks the executable for completions without
  copying the command tree into a global shell variable. The public Pascal
  API is unchanged from alpha.3.

### Fixed

- Bash and PowerShell retain enum values such as `:4` that look like the
  final completion directive. Regenerate and reload both scripts to upgrade.
- The documentation build includes v2 prereleases in the version selector
  and keeps v1.10.0 as the default landing page.

## [2.0.0-alpha.3] - 2027-01-02

### Added

- v2.0.0-alpha.3 supports [positional arguments](docs/commands.md#positional-arguments)
  on roots and leaves, including optional arguments, variadic tails and
  literal values after `--`. Help, completion and `cli-fp-gen` read the same
  definitions. Existing specifications can omit `arguments`.

### Changed

- With positional definitions, a bare Boolean flag leaves the next word
  for the command. Use `--quiet=false` to supply a value. Commands without
  positional definitions keep separate Boolean values.
- Excess arguments are reported by position. Parser traces omit positional
  values. Bash completion debug messages no longer print input words.

## [2.0.0-alpha.2] - 2027-01-01

### Changed

- **Breaking for v2.0.0-alpha.2** — The runtime and generator reserve `-h`
  and `--help` at every command level. Case variants such as `-H` now request
  help. Rename conflicting options before upgrading.
- Framework output and diagnostics use separate writers for each invocation.
  The Linux framework suite now fails on memory leaks.

### Removed

- Deprecated completion registration methods, callback types and registry
  records. Built-in shell completion continues to use command metadata.
- Test-only methods and the `CLI_FP_TESTING` build switch. See the
  [migration guide](docs/commands.md#migrating-from-1x).

### Fixed

- PowerShell completion scripts now print their usage header once.

## [2.0.0-alpha.1] - 2027-01-01

### Changed

- **Breaking for v2.0.0-alpha.1** — Commands receive a read-only
  `IExecutionContext` with validated option values. Use `App.Run` for explicit
  arguments. Each call owns its parser state. See the [migration guide](docs/commands.md#migrating-from-1x).
- The generator creates context-aware handlers and uses `TGroupCommand` for
  help-only parents. Existing user stubs still require manual migration.

## [1.10.0] - 2027-01-01

### Changed

- Typo suggestions now keep three rows of edit costs and skip candidates
  that cannot improve the match. The spelling threshold and tie order stay
  the same.
- Command dispatch and completion share flag and command lookup. Version
  detection and option parsing share a token reader. Terminal output and
  parameter validation avoid redundant work.

### Maintenance

- Split the framework tests by responsibility and added regression tests
  for repeated execution, error recovery, completion and suggestions.
- Documented the command lifecycle and [maintenance guidelines](MAINTAINING.md).
  The public 1.x API and runtime dependencies are unchanged.

## [1.9.2] - 2026-12-28

### Documentation

- Readers can switch between Classic, Paper, E-ink and Glassmorphic in the documentation header. Classic remains the default.

## [1.9.1] - 2026-12-28

### Documentation

- Build the [versioned documentation](https://ikelaiah.github.io/cli-fp/1.9.1/) with DocSprout 1.21.3. The version selector retains all 17 previous releases back to v1.4.0. Command parsing and help output are unchanged.

## [1.9.0] - 2026-12-09

### Changed

- Help screens share one layout: `Usage:` on one line, then `Commands:`,
  `Options:`, and `Global options:`. `--help-complete` uses the same headings.
- Option hints share one bracket, such as `(required; default: main)`. Enum
  choices, date format, and list format come from the type, so
  `AddEnumParameter`, `AddDateTimeParameter`, `AddArrayParameter`, and
  `AddUrlParameter` no longer append text to `Description`.
- Usage lines and hints show the program name without `.exe` on Windows.
- Unknown or missing commands list the available commands and point to
  `--help`, like other usage errors, instead of printing a usage summary.
- Enum errors list choices as `one of: debug, info, warn`.

## [1.8.0] - 2026-12-02

### Added

- `TGroupCommand`, a command that shows its help when run alone, at any depth.
  Use it instead of writing a class for each command group.

## [1.7.2] - 2026-12-01

### Fixed

- Unicode text printed with `TConsole`, and Unicode progress captions, appeared
  as garbage or `?` in most Windows consoles.

## [1.7.1] - 2026-12-01

### Fixed

- A top-level group ignored unknown or malformed options: `repo --bogus` showed
  help and returned 0. It now reports the error and returns 1. `repo` alone
  still shows help and returns 0.
- Unknown-subcommand errors below a nested group name the full path.
- Unicode spinners printed garbage or `?` in Windows consoles unless the whole
  system used UTF-8. All styles now show the right symbols.
- The `.bashrc` completion warning no longer starts with a symbol that Windows
  code pages cannot show.

### Added

- `TProgressIndicator.WriteContent`, a protected virtual method.

## [1.7.0] - 2026-12-01

### Added

- "Did you mean" suggestions for mistyped commands, subcommands, and options.
- Value placeholders in help, such as `--url <url>`.
- `TConsole.WriteErrorLn`, plain and coloured, writes a line to stderr.

### Changed

- **Framework errors now go to stderr instead of stdout.** Scripts that read
  error text must capture stderr. Help, version, and completion output stay on
  stdout; exit codes are unchanged.
- Help columns are measured, so descriptions always line up. Defaults appear
  inline, `false` flag defaults are hidden, and groups show `<command>` in
  their usage line.
- `--help-complete` lists every command under its full path.
- Usage errors name the `--help` command to run instead of printing the whole
  help screen.

### Fixed

- `-n=Ada` was stored as `Ada=`. It is now rejected with a clear message. With
  `DebugMode` on, this form also printed password values.
- Errors about options with only a short flag showed an empty name.
- A stray word given to a root-only application was reported as an unknown
  command above an empty command list.
- `ClearLine` and cursor movement printed raw escape codes in classic Windows
  consoles. The original console mode is restored on exit.

### Documentation

- Replaced Mermaid and ASCII diagrams, which the site showed as source, with
  SVG diagrams.
- Reduced the technical documentation and roadmap to current information.
- README sample output is checked against the real program in CI.

## [1.6.2] - 2026-09-21

### Documentation / Maintenance

- Switched documentation publishing from DocKit-FP v1.0.0 to DocSprout
  v1.1.1, the rebranded continuation of the same builder. The site
  configuration is now `docs/docsprout.json`, and the historical release-tag
  Pages workflow is `.github/workflows/docsprout-pages.yml`.
- Pointed published-page links to the intentionally unlisted completion
  archive and ADR-001 at their GitHub sources, so `docsprout audit --strict`
  reports no findings.

## [1.6.1] - 2026-09-15

### Fixed

- Reserved `-v` and `--version` case-insensitively throughout root, named and
  nested commands. Version requests print the application version and return
  success without validation or command execution. Parsing-aware detection
  preserves option values such as `--name=--version`.
- Repeated options now resolve to their last occurrence across short/long
  aliases, case variants, and supported long equals forms. Validation and
  command lookup agree; negative numeric values and password redaction remain
  supported.

### Compatibility correction

- Registrations/specifications that use `-v`, `-V`, or `--version` (including
  other case variants) for user options now fail with a clear definition error.
  Migrate verbosity to `-d`/`--verbose` or long-only `--verbose`. Named-command
  version requests previously rejected by the framework now succeed. Help,
  completion, examples and generator fixtures follow the corrected contract.
- The generator's own `init --version <value>` still sets generated application
  metadata; it is distinct from the generated application's version request.

### Documentation and qualification

- Corrected the beginner clone/build/run paths, metadata/factory explanation,
  duplicate How-To registration instructions and option-table collisions.
- Clarified Boolean defaults/requiredness, lookup return/output cases, default
  colour reset, non-empty `NO_COLOR`, float locale dependence, and Pascal
  identifier versus filesystem casing.
- Added required Linux and Windows checks that compile current Markdown
  snippets and execute documented build/run recipes with output/exit checks.
  Historical documentation is preserved.

## [1.6.0] - 2026-09-14

### Changed

- Moved Bash and PowerShell completion-script construction and shell quoting
  to internal `CLI.Internal.CompletionScripts`, while retaining the public
  `TCLIApplication` façade, completion flags, and output-capture behaviour.
- Grouped completion behaviour in a focused FPCUnit suite. Full deterministic
  Bash and PowerShell renderings now characterize generated script lines and
  their existing output routing.
- Made generated completion scripts required CI contracts: Linux compiles a
  fixture and syntax-checks Bash output; Windows compiles the same fixture and
  parses PowerShell output.
- Isolated generated-project compile output in the generator suites and made
  source-artifact leakage a direct test failure.

### Documentation

- Recorded the retained application-facade boundary in ADR-001 and clarified
  that `CLI.Errors` remains public 1.x compatibility API rather than the
  general parser/runtime error contract.

## [1.5.4] - 2026-09-13

### Fixed

- Generator specifications now accept valid short-only parameters and reject
  non-empty enum defaults that are not among `allowedValues`, using the same
  case-insensitive comparison as the runtime.
- ErrorHandlingDemo now demonstrates a deterministic validation failure with
  one coherent return-value error-handling path.
- LongRunningOpDemo now relies on declared framework defaults, uses its input
  and output paths in the simulated operation, and removes an unused date
  filter.

### Changed

- Corrected current generator, completion, API, example-binary, and project
  guidance; historical release, PR, completion, and test-output records now
  live under `docs/archive/` with working links and explicit historical labels.
- Removed redundant example-specific ignore rules while retaining generic
  compiler and Lazarus artifact protection.

## [1.5.3] - 2026-09-12

### Fixed

- Generator stale cleanup now treats manifests as input rather than proof of ownership: it refuses user files and deletes only generated artifacts or a marker-bearing generated program file, while retaining escape and link/reparse-point protection.
- Manifest entries must be JSON strings; malformed values fail explicitly.
- Generated `root` and `base` command classes are collision-safe, and project specifications serialize portable `/` program paths while accepting legacy backslashes.
- Enum completion and validation share quote-aware pipe splitting.
- The Lazarus package now includes `CLI.Internal.Text` and `CLI.Validation`.

### Documentation

- Documented the existing 1.x Boolean presence compatibility and the actual scope of `ECLIException`.

## [1.5.2] - 2026-09-12

### Fixed

- Progress captions now use the same terminal-text sanitization as normal
  console output, removing caller-provided NUL and ESC characters while
  retaining the renderer's carriage-return redraw behavior.
- Corrected portable path construction and runnable usage guidance in the
  LongRunningOpDemo and ErrorHandlingDemo examples.
- Added the standard `{$J-}` compiler-safety directive to ProgressDemo.
- Corrected the current completion documentation link and made
  `example-bin/README.md` consistent with the repository's source-only binary
  policy.

## [1.5.1] - 2026-09-12

### Fixed

- `TBaseCommand.GetParameterValue` now honors documented case-insensitive
  lookup for long and short flags while retaining deterministic misses.
- Completion no longer emits empty suggestions for short-only or long-only
  parameters.
- Named-command `--version`/`-v` are rejected as command options; the
  application-level version request remains supported.

### Documentation

- Current command-model wording now describes normal cli-fp 1.x applications
  without tying the model to v1.4.x.
- The API reference labels `GetParameterValue` as a protected member for
  command descendants and current completion guidance matches runtime behavior.

## [1.5.0] - 2026-09-11

### Added

- Early validation for command names, parameter flags, duplicate definitions,
  nil commands, and cyclic command trees.
- Regression coverage for malformed definitions, parser edge cases, output
  hardening, and generator metadata.

### Changed

- Unexpected positional arguments now fail with exit code `1`; the `--`
  terminator remains intentionally unsupported.
- Duplicate options retain explicit v1.x last-occurrence-wins behavior.
- Option lookup and duplicate detection are consistently case-insensitive.
- Date/time help and validation advertise the canonical `YYYY-MM-DD HH:MM`
  format while retaining compatibility with values containing seconds.

### Fixed

- Missing parameter values now deterministically return `False` and an empty
  output string.
- Enum values containing spaces are parsed literally.
- Empty flags are excluded from lookup and completion suggestions.
- Progress widths are bounded, spinner updates no longer sleep, and coloured
  output restores terminal state safely.

### Security

- Terminal ESC/NUL characters are sanitized from rendered output.
- Bash/PowerShell completion metadata is quoted, and generated Pascal strings
  safely encode apostrophes and control characters.
- Generator JSON and manifest corruption now fails clearly without being
  treated as empty configuration.

### Documentation

- Added beginner setup guidance for FPC, empty-folder use, `-Fu`, Lazarus,
  ownership, root commands, PowerShell, and Linux casing.
- Updated limitations, API, terminal, generator, roadmap, and versioned docs
  metadata for v1.5.0.

## [1.4.3] - 2026-09-11

### Documentation / Maintenance

- Switched GitHub Pages to DocKit historical/versioned publishing, so readers
  can select documentation built from each supported immutable release source.
- Added the release manifest and a tag-triggered DocKit v1.0.0 Pages workflow.
- Recorded that the earlier single-version Pages architecture is superseded.

## [1.4.2] - 2026-09-10

### Fixed

- Progress bars now safely handle zero totals and clamp their visual range.
- Completion responses consistently end with their directive, including empty
  and command-prefix requests.
- Generated Bash and PowerShell completion scripts safely quote executable
  values; PowerShell generation emits one preamble.
- Date/time validation now uses local format settings and no longer changes
  process-wide formatting state.

### Documentation / Maintenance

- Corrected the DebugMode setup recipe so the application executes.
- Removed obsolete tracked Pascal backup files.

## [1.4.1] - 2026-09-09

### Documentation

- Corrected the reader-facing class-based command model: published recipes now
  distinguish command descendants, their option-owning instances, and the
  application registration that dispatches `Execute`.
- Reworked root, named, nested, option, terminal, progress, exit-code, and
  debug examples so each has declarations or explicit fragment context.
- Labelled public-reference signatures and technical implementation excerpts
  by scope; no runtime API, parser, or generator behavior changed.

## [1.4.0] - 2026-09-09

### Documentation

- Reorganized the published documentation around a first CLI, task-oriented
  How-To recipes, focused learning guides, a current-limitations page, and
  intent-oriented DocKit navigation.
- Added `QuickStartDemo`, which is compiled by the existing cross-platform
  example cleanup smoke checks so the homepage and getting-started code remain
  executable documentation.
- Separated normal generator usage from generator-maintainer detail and made
  current completion guidance easier to find.
- Kept `user-manual.md` as a concise compatibility landing page for existing
  links while moving repeated tutorial material to focused pages.

### Changed

- Replanned the roadmap: the simple callback API and typed argument access
  move to v1.5.0; application-core boundary work moves to v1.6.0. No runtime
  API changes are included in v1.4.0.

## [1.3.3] - 2026-08-14

### Fixed

- Cleanup scripts now remove only generated example build artifacts and retain
  tracked completion scripts, documentation, and other repository files.
- Registered integer and float options now accept separated negative values,
  such as `--count -1` and `--rate -2.5`, in addition to equals syntax.
- Debug output now redacts values supplied to registered password parameters
  in both separated and equals forms.

### Changed

- Split help rendering, completion calculation, and parameter-value handling
  into focused internal units while preserving the existing public facade.
- Decomposed application dispatch into smaller command-selection, global-
  request, help, and execution stages.
- Removed unreachable private completion callback paths and unused temporary
  allocations. Deprecated public 1.x compatibility methods remain unchanged.

### Testing

- Replaced placeholder help tests with assertions against generated general,
  command, complete, and subcommand help output, including usage,
  descriptions, required options, and defaults.
- Added Linux and Windows cleanup smoke checks that compile all seven canonical
  examples, run cleanup, and verify tracked files remain intact.
- CI now runs the seven-example build and cleanup smoke check on both Windows
  and Linux.
- Framework test runners now force an isolated rebuild so stale compiler units
  cannot bypass test-only defines or change whether the suite compiles.
- Added password-redaction and broader completion characterization coverage.

## [1.3.2] - 2026-07-30

### Fixed

- Removed the hidden `ICommand`-to-`TBaseCommand` downcast during execution.
  Commands that implement `ICommand` directly can now execute without an
  invalid type-cast failure.
- Added the optional `ICommandParameterReceiver` capability used by
  `TBaseCommand` to receive framework-parsed parameter values without making
  it a requirement of the base `ICommand` contract.

### Deprecated

- Marked `TCLIApplication.RegisterFlagValueCompletion()` and
  `RegisterPositionalCompletion()` as deprecated. These methods remain
  source-compatible no-op stubs for the 1.x line and are planned for removal
  in v2.0.0.

### Changed

- Added regression coverage for executing a command that implements
  `ICommand` without inheriting from `TBaseCommand`.
- Updated the README badge and Lazarus package metadata to `1.3.2`.

## [1.3.1] - 2026-07-28

### Documentation

- Reworked the README around a five-minute generated CLI, a concise Free
  Pascal primer, accurate help scopes, and clearer framework capabilities.
- Added a documentation landing page with learning paths, an examples map,
  repository orientation, and a distinction between current guides and
  historical release records.
- Streamlined the user manual entrance, removed duplicated quick-reference
  material from the learning path, and clarified root-command, help, and
  parameter terminology.
- Expanded the code-generator guide with a cross-platform first build and an
  explanation of how generated Pascal units fit together.
- Clarified CI-tested platforms separately from expected but currently
  untested Unix targets.

### Changed

- Updated the README badge and Lazarus package metadata to `1.3.1`.

## [1.3.0] - 2026-07-28

### Added

- Added optional root commands through a backward-compatible
  `CreateCLIApplication(Name, Version, RootCommand)` overload. Root commands
  execute without a command name and use the existing parameter validation and
  error-handling pipeline.
- Added root-command help and dynamic/static completion support, including
  boolean and enum value completion.
- Added `RootCommandDemo`, demonstrating root parameters alongside a named
  command.
- Added optional schema-v1 `rootCommand` support to `cli-fp-gen`, including a
  protected user-owned root implementation stub and generated application
  wiring.

### Changed

- General and complete help now show root descriptions and options when a root
  command is configured.
- Application argument handling is internally testable without modifying the
  process command line, and execution state is reset between runs.
- Lazarus package metadata and the README version badge now target `1.3.0`.

### Fixed

- Password parameter help no longer claims that values are automatically
  masked; applications receive raw strings and remain responsible for keeping
  them out of output and logs.
- Corrected copy/paste API examples and the case-sensitive generated-program
  filename in Linux build instructions.

### Testing

- Added focused framework coverage for root creation, no-argument execution,
  parameter parsing, named-command precedence, global-option precedence,
  validation, and completion.
- Extended generator unit, golden-output, and compile-smoke coverage for
  root-command specifications and generated applications.

## [1.2.0] - 2026-07-27

### Added

- Added `cli-fp-gen`, a standalone scaffold generator for creating `cli-fp`
  applications from a versioned `clifp.json` project specification.
- Added `init`, `generate`, `add command`, and `remove command` workflows,
  including nested commands, cascade removal, dry-run previews, and controlled
  force-overwrite behavior.
- Added generated application entry points, command registries, parameter
  registration for every supported parameter kind, and user-owned command
  stubs.
- Added a generated-file manifest for safe stale-file cleanup when generated
  paths change.
- Added full generator documentation from the main README, including project
  layout, file ownership, build instructions, and local verification commands.

### Fixed

- `cli-fp-gen`: Schema version mismatch error message now includes a prompt to check the migration documentation, making it actionable when a future `schemaVersion` is encountered.
- `cli-fp-gen`: `init` now protects an existing `clifp.json` unless `--force` is supplied.
- `cli-fp-gen`: Command names containing path separators are rejected instead of being silently rewritten.
- `cli-fp-gen`: Commands that collapse to the same generated Pascal identifier are rejected with a targeted error.
- `cli-fp-gen`: Reserved Pascal words used as application names now produce valid program identifiers.
- `cli-fp-gen`: Manifest cleanup now uses platform-appropriate path casing and refuses similarly named sibling directories on case-sensitive filesystems.
- `cli-fp-gen`: Manifest cleanup now refuses stale-file paths that traverse Unix symbolic links or Windows reparse points, including directory junctions.
- `cli-fp-gen`: Malformed project specifications now release partially constructed commands and parameters safely.
- Boolean parameter lookups now report defaults as available values, matching the public API contract.

### Improved

- Duplicate command names under the same parent now produce a targeted error
  naming the conflicting sibling and parent.
- `--dry-run` help text now includes example output so file operations are clear
  before execution.
- `cli-fp-gen`: Command-name validation preserves invalid input so diagnostics can report the original name.
- `cli-fp-gen`: `MakeProgramFileRelPath` is documented to note that the generated `.lpr` filename uses PascalCase, which must be matched exactly in build scripts on case-sensitive filesystems (Linux/macOS).

### Testing

- Added a Windows PowerShell verification path for `cli-fp-gen` in `tests/codegen/run_all_tests.ps1`.
- Added focused FPCUnit coverage for generator naming, validation, malformed-spec error handling, and exception-safe ownership.
- GitHub Actions now runs the framework suite plus generator unit, golden-output, lifecycle, ownership, path-safety, and generated-app compile checks on Linux and Windows.
- Added Unix symbolic-link and Windows directory-junction regression tests for manifest cleanup.
- Code generator documentation now includes both the Bash test scripts and the PowerShell verification command.

## [1.1.6] - 2026-02-21

### Added

- Progress indicator captions:
  - New `Update(const Progress: Integer; const ACaption: string = '')` API for inline status text (single supported caption style)

### Improved

- Progress line rendering now tracks previous output length and clears trailing characters correctly when status text changes length.
- Spinner and progress bar now render optional caption text in a single managed line, so callers do not need to manually blank stale text.

### Updated

- `examples/ProgressDemo/ProgressDemo.lpr` now demonstrates inline caption updates via `Update(..., ACaption)`.
- README updated for version `1.1.6` and caption feature usage.

## [1.1.5] - 2025-12-29

### Added

- **Shell Completion Enhancements**
  - Hidden `__complete` entrypoint for dynamic shell completion support (Cobra-style)
  - Automatic value completion for boolean parameters (`true`/`false`)
  - Automatic value completion for enum parameters (from allowed values list)
  - `TestComplete()` method for programmatic completion testing
  - Completion directive system (`CD_ERROR`, `CD_NOSPACE`, `CD_NOFILE`, `CD_KEEPORDER`) for shell integration

- **Comprehensive Documentation**
  - Complete Bash completion documentation in
    `docs/archive/completion-testing/`:
    - User guide with "commands first" design principle explained (BASH_COMPLETION_GUIDE.md)
    - 30 manual test cases with full verification results (BASH_COMPLETION_TESTS.md)
    - Test analysis and summary documents
    - File organization documentation
  - Complete PowerShell completion documentation:
    - User guide with PowerShell-specific TAB cycling behavior (PS_COMPLETION_GUIDE.md)
    - 30 manual test cases with results (PS_COMPLETION_TESTS.md)
    - Technical analysis proving 100% pass rate (PS_COMPLETION_SUMMARY.md)
  - Professional metadata headers (dates, versions, status) added to all test documentation

### Improved

- Bash completion script now properly handles empty token detection for value completion
- Bash completion script fixed to avoid duplicate empty arguments when completing new words
- Completion scripts now use process substitution for better performance and reliability

### Fixed

- **Root-level flag completion bug**: Flags starting with `-` at root level (e.g., `./app --h[TAB]`, `./app -[TAB]`) now complete correctly
  - Modified `src/cli.application.pas` lines 1095-1110 in `DoComplete()` function
  - Added check for `-` prefix before attempting command matching
  - All global flags (`--help`, `--version`, `--completion-file`, etc.) now complete at root level
- Bash completion script generation: fixed quote escaping in `sed` command (was `\"$d\"`, now `'$d'`)
- Bash completion argument building: changed loop from `i<=cword` to `i<cword` to prevent duplicate tokens
- Bash completion now correctly distinguishes between completing a new word vs. completing a partial word
- PowerShell completion: Fixed empty string argument passing limitation (PowerShell doesn't pass empty strings as separate args)
- Completion logic: Added special handling for when last token is a complete flag (for PowerShell compatibility)
- Completion logic: Empty tokens are now properly excluded from positional argument counting
- Completion logic: Flags are now suggested alongside subcommands when completing a new word after a command

### Changed

- Removed 4 redundant/test examples for improved project clarity:
  - Removed `examples/BooleanTest/` (test file, not a demo)
  - Removed `examples/TestFlags/` (test file, not a demo)
  - Removed `examples/MyApp/` (redundant with SimpleDemo)
  - Removed `examples/MyGit/` (redundant with SubCommandDemo)
- Reorganized completion-related files for better maintainability:
  - Moved all documentation to `docs/archive/completion-testing/` (8 files)
  - Moved all test scripts to `tests/completion-tests/` (15 files)
  - `example-bin/` now contains only executables and completion scripts
  - Added README.md files to each directory for navigation

### Technical

- Added type definitions for completion callbacks: `TFlagValueCompletionFunc`, `TPositionalCompletionFunc`
- Added completion registry structures: `TFlagCompletionEntry`, `TPosCompletionEntry`, `TFlagCompletionList`, `TPosCompletionList`
- Completion callback registration methods exist but are currently stubbed due to FPC function pointer storage limitations
- `DoComplete()` function implements full Cobra-style completion logic for commands, subcommands, flags, and values

### Known Limitations

- Custom completion callbacks (`RegisterFlagValueCompletion()`, `RegisterPositionalCompletion()`) are not yet functional due to FPC 3.2.2 limitations with function pointer storage in dynamic arrays
- These methods are stubbed with TODO comments pending FPC improvements

### Testing

- **Bash Completion: 30/30 tests pass (100%)** ✅
  - Tested on Bash 4.4.23 via Git Bash (Windows)
  - All root-level, command, subcommand, and flag completions verified
  - Multi-level command structures working correctly
  - Full test documentation:
    `docs/archive/completion-testing/BASH_COMPLETION_TESTS.md`

- **PowerShell Completion: 30/30 tests pass (100%)** ✅
  - Tested on PowerShell 7.5.4 (Windows)
  - All completion features working as designed
  - Initial 26/30 "failures" analyzed and confirmed as expected behavior
  - Full test documentation:
    `docs/archive/completion-testing/PS_COMPLETION_TESTS.md`
  - Technical analysis:
    `docs/archive/completion-testing/PS_COMPLETION_SUMMARY.md`

- **All built-in completion features thoroughly verified:**
  - Commands and subcommands
  - Flags (short and long forms)
  - Boolean values (`true`/`false`)
  - Enum values (from allowed values)
  - Context-aware suggestions
  - Multi-level command structures

## [1.1.4] - 2025-06-28

### Added
- Global `--completion-file` option to output an advanced Bash completion script reflecting the full command/subcommand/flag tree.
- Global `--completion-file-pwsh` option to output a robust, context-aware PowerShell completion script for your CLI.
- Safety warning if user attempts to write completion script directly to `.bashrc` (with usage guidance for safe sourcing).
- Documentation and usage examples for both Bash and PowerShell completion features in the README and user manual.

### Improved
- Help system: `-h`/`--help` now show general help if no command is specified, matching modern CLI conventions.
- Bash and PowerShell completion script generators now output scripts that fully reflect the CLI structure, including all commands, subcommands, and flags.

### Changed
- Bash completion script (`--completion-file`) is now stricter and more accurate: only the root level offers all global flags (`--help`, `-h`, `--help-complete`, `--version`, `--completion-file`), while subcommands only offer `-h` and `--help` as global flags. Completions are always context-aware and match the CLI's actual argument parsing.
- PowerShell completion script (`--completion-file-pwsh`) now provides completions for subcommands and flags at every level, never falls back to file completion, and matches the behavior of modern CLI frameworks.

### Testing & Documentation
- Bash completion tested on Ubuntu 24.04; PowerShell completion tested on PowerShell 7.5.2.
- Guidance on how to test and safely use the new completion features, including manual and optional automated test strategies.
- README and user manual updated to document safe usage of completion scripts and to discourage polluting shell config files.

## [1.1.3] - 2025-06-26

### Added
- User-friendly scripts for building and cleaning all example projects at once:
  - `compile-all-examples.sh` and `clean-all-examples.sh` (Linux/macOS)
  - `compile-all-examples.ps1` and `clean-all-examples.ps1` (Windows)
- Emoji/status output in all scripts for a more pleasant user experience.

### Improved
- All example project outputs are now standardized to the `example-bin/` folder for easier access and cleanup.
- Updated `README.md` to document the new scripts and output location for examples.

## [1.1.2] - 2025-06-20

### Improved
- Boolean flag handling now strictly follows standard CLI conventions: flags are always `false` by default and only become `true` if present on the command line.
- Documentation and examples updated to clarify boolean flag default behavior and best practices.
- Internal logic for `GetParameterValue` and parameter parsing unified for robust and predictable flag/parameter handling.

### Fixed
- Edge case where boolean flags with default `'true'` would always be true, even if not present, is now clearly documented as nonstandard.
- Test and example output now matches standard CLI expectations for boolean flags and parameters.

### Updated
- README, API Reference, Technical Docs, and User Manual to clarify boolean flag behavior and best practices.

## [1.1.1] - 2025-06-20

### Fixed
- Changed default value of boolean flags from 'true' to 'false' to follow standard CLI conventions
- Fixed boolean flag handling in `GetParameterValue` to properly detect flag presence

### Tests
- Added test cases to verify correct boolean flag behavior
- Improved test output messages for invalid flag values

### Updated
- Documentation to reflect new boolean flag default behavior
- API reference with examples of boolean flag usage
- TestFlags example to demonstrate proper boolean flag handling

## [1.1.0] - 2024-12-24

### Added
- Parameter validation for URL type (must start with http://, https://, git://, or ssh://)
- Parameter validation for DateTime type (must be in format "YYYY-MM-DD HH:MM")
- Parameter validation for Enum type (must match allowed values)
- Parameter validation for Integer and Float types
- Password parameter type with masked output
- Comprehensive test suite for parameter validation

### Updated
- Expanded parameter validation documentation in README
- Added parameter type reference to user manual
- Improved validation error messages with examples
- Added test coverage for edge cases and error scenarios
- Updated technical documentation with validation details
- Updated API reference with new parameter types

### Fixed
- Parameter validation edge cases and error handling
- Type conversion issues for numeric parameters
- Test failures in parameter validation suite


## [1.0.2] - 2024-12-21

### Updated

- Added api reference
- Added more examples with comments
- Added screenshots to README.md
- Added useful unicode characters for cli interfaces to user manual

## [1.0.1] - 2024-12-21

### Updated

- Updated README.md
- Updated user manual
- Updated technical docs
- Updated beginners guide 
- Updated test output
- More comments
- New style for spinner


## [1.0.0] - 2024-12-20

### Added
- Initial release of the CLI Framework
- Command and subcommand support with hierarchical structure
- Parameter handling with validation and type checking
- Progress indicators (spinner and progress bar)
- Colored console output support
- Comprehensive help system with auto-generated documentation
- Interface-based design for type safety and extensibility
- Error handling with context-aware help display
- Example applications:
  - SimpleDemo: Basic command implementation
  - ProgressDemo: Progress indicators showcase
  - SubCommandDemo: Hierarchical commands example

### Documentation
- Complete user manual with examples
- Technical documentation with architecture details
- Inline code documentation
- README with quick start guide
- System requirements and compatibility information

[Unreleased]: https://github.com/ikelaiah/cli-fp/compare/v2.0.0-rc.1...HEAD
[2.0.0-rc.1]: https://github.com/ikelaiah/cli-fp/compare/v2.0.0-beta.3...v2.0.0-rc.1
[2.0.0-beta.3]: https://github.com/ikelaiah/cli-fp/compare/v2.0.0-beta.2...v2.0.0-beta.3
[2.0.0-beta.2]: https://github.com/ikelaiah/cli-fp/compare/v2.0.0-beta.1...v2.0.0-beta.2
[2.0.0-beta.1]: https://github.com/ikelaiah/cli-fp/compare/v2.0.0-alpha.3...v2.0.0-beta.1
[2.0.0-alpha.3]: https://github.com/ikelaiah/cli-fp/compare/v2.0.0-alpha.2...v2.0.0-alpha.3
[2.0.0-alpha.2]: https://github.com/ikelaiah/cli-fp/compare/v2.0.0-alpha.1...v2.0.0-alpha.2
[2.0.0-alpha.1]: https://github.com/ikelaiah/cli-fp/compare/v1.10.0...v2.0.0-alpha.1
[1.10.0]: https://github.com/ikelaiah/cli-fp/compare/v1.9.2...v1.10.0
[1.9.2]: https://github.com/ikelaiah/cli-fp/compare/v1.9.1...v1.9.2
[1.9.1]: https://github.com/ikelaiah/cli-fp/compare/v1.9.0...v1.9.1
[1.9.0]: https://github.com/ikelaiah/cli-fp/compare/v1.8.0...v1.9.0
[1.8.0]: https://github.com/ikelaiah/cli-fp/compare/v1.7.2...v1.8.0
[1.7.2]: https://github.com/ikelaiah/cli-fp/compare/v1.7.1...v1.7.2
[1.7.1]: https://github.com/ikelaiah/cli-fp/compare/v1.7.0...v1.7.1
[1.7.0]: https://github.com/ikelaiah/cli-fp/compare/v1.6.2...v1.7.0
[1.6.2]: https://github.com/ikelaiah/cli-fp/compare/v1.6.1...v1.6.2
[1.6.1]: https://github.com/ikelaiah/cli-fp/compare/v1.6.0...v1.6.1
[1.6.0]: https://github.com/ikelaiah/cli-fp/compare/v1.5.4...v1.6.0
[1.5.4]: https://github.com/ikelaiah/cli-fp/compare/v1.5.3...v1.5.4
[1.5.3]: https://github.com/ikelaiah/cli-fp/compare/v1.5.2...v1.5.3
[1.5.2]: https://github.com/ikelaiah/cli-fp/compare/v1.5.1...v1.5.2
[1.5.1]: https://github.com/ikelaiah/cli-fp/compare/v1.5.0...v1.5.1
[1.5.0]: https://github.com/ikelaiah/cli-fp/compare/v1.4.3...v1.5.0
[1.4.3]: https://github.com/ikelaiah/cli-fp/compare/v1.4.2...v1.4.3
[1.4.2]: https://github.com/ikelaiah/cli-fp/compare/v1.4.1...v1.4.2
[1.4.1]: https://github.com/ikelaiah/cli-fp/compare/v1.4.0...v1.4.1
[1.4.0]: https://github.com/ikelaiah/cli-fp/compare/v1.3.3...v1.4.0
[1.3.3]: https://github.com/ikelaiah/cli-fp/compare/v1.3.2...v1.3.3
[1.3.2]: https://github.com/ikelaiah/cli-fp/compare/v1.3.1...v1.3.2
[1.3.1]: https://github.com/ikelaiah/cli-fp/compare/v1.3.0...v1.3.1
[1.3.0]: https://github.com/ikelaiah/cli-fp/compare/v1.2.0...v1.3.0
[1.2.0]: https://github.com/ikelaiah/cli-fp/compare/v1.1.6...v1.2.0
[1.0.0]: https://github.com/ikelaiah/cli-fp/releases/tag/v1.0.0

