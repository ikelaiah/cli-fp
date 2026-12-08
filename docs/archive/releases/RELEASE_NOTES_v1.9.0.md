# cli-fp v1.9.0 — One help layout, clearer hints

Help and errors read the same on every screen. No code changes needed to
upgrade.

## Changed

- Every help screen uses `Usage:`, `Commands:`, `Options:`, and
  `Global options:`, including `--help-complete`.
- Option hints share one bracket:

  ```text
  -u, --url <url>           Repository URL (required)
  -l, --log-level <choice>  Logging verbosity level (one of: debug, info, warn, error; default: info)
  ```

- Usage lines show the program name without `.exe` on Windows.
- Unknown or missing commands list the choices and point to `--help`:

  ```text
  Error: Unknown command "nope"
  Available commands: repo
  Run "SubCommandDemo --help" for usage.
  ```

- Enum errors list choices as `one of: debug, info, warn`.

## Check when upgrading

- `AddEnumParameter`, `AddDateTimeParameter`, `AddArrayParameter`, and
  `AddUrlParameter` no longer append hint text to `Description`. Help adds it.
  Code that reads `Description` now gets the text it passed.
- Scripts or tests that match old help text, such as `Built-in options:` or
  `Use --help for more information.`, need the new wording.
