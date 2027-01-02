# Completion tests

From the repository root, run the check for your shell with FPC on PATH.

```bash
bash tests/completion-tests/run_ci_bash.sh
```

```powershell
powershell -ExecutionPolicy Bypass -File tests\completion-tests\run_ci_pwsh.ps1
```

Both checks compile `completion_fixture.lpr` in a temporary directory,
generate the script and exercise its completion function. They verify
Boolean suggestions and preserve a literal `:4` enum choice before the
final directive. Bash also covers an empty word, spaces in values, the
`--` terminator and a pre-existing read-only `tree` variable. PowerShell
parses the script and loads it in the test process.

For a failing Bash case, run the same command with `bash -x`. For PowerShell
argument diagnostics, `test-pwsh-args.ps1` prints the words passed to a
debug completer. To inspect native argument boundaries, compile
`test-paramcount.lpr` in this directory and run `test-pwsh-params.ps1` here.

See the [shell guide](../../docs/completion.md) for interactive use and
[the framework tests](../test_completion_scripts.pas) for exact script output.
