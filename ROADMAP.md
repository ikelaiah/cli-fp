# cli-fp Roadmap

The runtime library is the primary product. Goals: a small public API, clear
internal boundaries, trustworthy tests, and low maintenance cost. New
convenience APIs must reuse the existing parsing, validation, help, and
completion code.

Finished work is in the [changelog](CHANGELOG.md).

## v1.7.0 — Pleasant Output (next)

One public API addition: `TConsole.WriteErrorLn`.

Implemented, unreleased:

- Aligned help screens with value placeholders and inline defaults.
- Errors on stderr, so pipelines receive only real output.
- Short errors with typo suggestions and a help hint.
- Reject `-n=value` instead of storing a wrong value.
- Working cursor control in classic Windows consoles.
- Diagrams that render on GitHub and on the documentation site.

To decide before release:

- Show help for nested groups and reject unknown options on groups. Today
  `repo --bogus` shows help and returns 0.
- Check Unicode spinners on Windows systems without a UTF-8 code page.

## v2.0.0 — Make Execution State Explicit

- Design positional arguments and the `--` terminator together.
- Give commands an explicit execution context; remove the shared parsed-value
  list.
- Remove test-only methods and mutable state from `TCLIApplication`.
- Remove APIs deprecated in 1.x, including completion callbacks.
- Reserve `-h` and `--help` at registration.
- Reconsider the `CLI.Errors` hierarchy.

## Released

| Version | Date | Theme |
| --- | --- | --- |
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
