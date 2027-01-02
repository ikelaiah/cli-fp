# cli-fp Roadmap

The runtime library is the primary product. Goals: a small public API, clear
internal boundaries, trustworthy tests, and low maintenance cost. New
convenience APIs must reuse the existing parsing, validation, help, and
completion code.

Finished work is in the [changelog](CHANGELOG.md).

## v2.0.0 — Make Execution State Explicit

RC.1 freezes the beta.3 runtime and generator. The
[independent migration check](tests/migration/README.md) covers two real
BB10 MultiTool handlers on Linux. Before stable, review RC feedback for
unexpected changes in command selection, exit codes and output.
See the [accepted design and migration plan](docs/decisions/ADR-003-execution-context.md).

## Released

| Version | Date | Theme |
| --- | --- | --- |
| v2.0.0-rc.1 | 2027-01-02 | First release candidate and independent 1.x migration check (prerelease) |
| v2.0.0-beta.3 | 2027-01-02 | Simpler dispatch, help and project generation (prerelease) |
| v2.0.0-beta.2 | 2027-01-02 | Simpler option lookup and a tested 1.x migration guide (prerelease) |
| v2.0.0-beta.1 | 2027-01-02 | Leaner shell completion and versioned prerelease docs (prerelease) |
| v2.0.0-alpha.3 | 2027-01-02 | Typed positional arguments and the `--` terminator (prerelease) |
| v2.0.0-alpha.2 | 2027-01-01 | Separate output streams and removal of legacy hooks (prerelease) |
| v2.0.0-alpha.1 | 2027-01-01 | Explicit execution contexts and `App.Run` (prerelease) |
| v1.10.0 | 2027-01-01 | Runtime maintenance and lower memory use for typo suggestions |
| v1.9.2 | 2026-12-28 | Documentation style picker |
| v1.9.1 | 2026-12-28 | Versioned documentation on DocSprout 1.21.3 |
| v1.9.0 | 2026-12-09 | One help layout, clearer hints |
| v1.8.0 | 2026-12-02 | Ready-made command groups |
| v1.7.2 | 2026-12-01 | Unicode text on Windows |
| v1.7.1 | 2026-12-01 | Group options, Windows spinners |
| v1.7.0 | 2026-12-01 | Pleasant output: aligned help, short errors, stderr |
| v1.6.2 | 2026-09-21 | Documentation publishing on DocSprout |
| v1.6.1 | 2026-09-15 | Reserved version flags, alias ordering |
| v1.6.0 | 2026-09-14 | Completion scripts extracted, tests grouped |
| v1.5.4 | 2026-09-13 | Validation and example accuracy |
| v1.5.3 | 2026-09-12 | Generator safety |
| v1.5.2 | 2026-09-12 | Progress caption safety |
| v1.5.1 | 2026-09-12 | Case-insensitive lookup, completion fixes |
| v1.5.0 | 2026-09-11 | Defensive CLI core |
| v1.4.3 | 2026-09-11 | Versioned documentation |
| v1.4.2 | 2026-09-10 | Correctness patch |
| v1.4.1 | 2026-09-09 | Documentation accuracy |
| v1.4.0 | 2026-09-09 | Documentation and learning path |
| v1.3.3 | 2026-08-14 | Stabilisation |
| v1.3.2 | 2026-07-30 | Public contract corrections |
