# cli-fp v1.7.1 — Group options and Windows spinners

Two bug fixes. Most programs need no changes.

## Before you upgrade

- **Options on a top-level group are checked.** `repo --bogus` used to show help
  and return 0. It now prints an error to stderr and returns 1. `repo` alone and
  `repo --help` are unchanged.

## Fixed

- A top-level group ignored unknown or malformed options, so a mistyped option
  looked successful. Nested groups already rejected them.
- Unknown-subcommand errors below a nested group name the full path, such as
  `for repo remote` instead of `for remote`.
- Unicode spinners printed garbage or `?` in Windows consoles unless the whole
  system used UTF-8. All styles now show the right symbols, given a terminal
  font that contains them.
- The `.bashrc` completion warning no longer starts with a symbol that Windows
  code pages cannot show.

## API

- `TProgressIndicator` gains a protected virtual method, `WriteContent`.
  Existing `RenderText` and `ComposeText` overrides still work.

## Known limitation

- Other Unicode text printed with `TConsole` still passes through the Windows
  code pages, so symbols may be garbled.
