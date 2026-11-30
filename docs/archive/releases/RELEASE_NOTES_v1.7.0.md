# cli-fp v1.7.0 — Pleasant Output

Aligned help, short errors that suggest the fix, and errors on stderr.

```console
$ ./SubCommandDemo repo clnoe
Error: Unknown subcommand "clnoe" for repo
Did you mean "clone"?
Available subcommands: init, clone, remote
Run "SubCommandDemo repo --help" for usage.
```

## Before you upgrade

- **Framework errors go to stderr.** Scripts that read error text from stdout
  must capture stderr. Help, version, and completion output stay on stdout.
  Exit codes are unchanged.
- **`-n=value` is rejected.** Use `-n value` or `--name=value`.
- **Help and error wording changed.** Update scripts or tests that match the
  exact text.

## Added

- "Did you mean" suggestions for mistyped commands, subcommands, and options.
- Value placeholders in help, such as `--url <url>`.
- `TConsole.WriteErrorLn`, plain and coloured, writes a line to stderr. This is
  the only public API addition.

## Changed

- Help columns line up. Defaults appear inline, `false` flag defaults are
  hidden, and groups show `<command>` in their usage line.
- `--help-complete` lists every command under its full path.
- Usage errors name the `--help` command to run instead of printing the whole
  help screen.

## Fixed

- `-n=Ada` was stored as `Ada=`. With `DebugMode` on, this form also printed
  password values.
- Errors about options with only a short flag showed an empty name.
- A stray word given to a root-only application was reported as an unknown
  command above an empty command list.
- `ClearLine` and cursor movement printed raw escape codes in classic Windows
  consoles. The original console mode is restored on exit.

## Documentation

- SVG diagrams replace Mermaid and ASCII, which the site showed as source.
- Shorter technical documentation and roadmap.
- README sample output is checked against the real program in CI.
