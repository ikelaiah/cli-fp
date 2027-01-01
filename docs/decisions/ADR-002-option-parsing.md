# ADR-002 — Share option parsing between version detection and dispatch

**Status** Accepted in [PR #61](https://github.com/ikelaiah/cli-fp/pull/61)

## Context

A command-level version request can skip validation. To recognise it, the
application has to know whether a token is a flag or part of a value.
For example, `--name=--version` assigns a name, while `--count -3 -v`
requests the version. Two independent token readers could disagree here.

## Decision

Keep command selection, output and dispatch in the application façade
described in [ADR-001](ADR-001-application-facade-and-completion-scripts.md).
Move the two scans and their shared `ReadOption` helper into
`CLI.Internal.Parser`.

- `HasVersionOption` scans without changing parsed values or emitting output.
- `ParseOptions` fills the caller's list in argument order. On a syntax error
  it returns a diagnostic and leaves the successfully parsed prefix intact.
  Its optional trace callback receives redacted text.
- The application decides when to run each scan, where diagnostics go and
  when to show a help hint. It still owns the list and validates the values.

## Consequences

The parser can be tested without a console or application instance. Keeping
two passes preserves version and help precedence. Parsing eagerly before
checking those requests could report syntax errors or print debug output
on paths that currently return early. Changes to token boundaries need
tests for both passes.
