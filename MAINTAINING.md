# Maintaining cli-fp

Start with the [unit map](docs/technical-docs.md#architecture) to find the
owner of a behaviour. For changes to argument handling, trace the
[execution flow](docs/technical-docs.md#execution-flow) before editing the
parser. The [contribution guide](CONTRIBUTING.md#testing) lists the test commands.

## Keep changes small

- **Bug fix.** Reproduce the failure in the closest existing suite. Check
  that the test fails for the expected reason before applying the fix.
- **Refactor.** Pin down current behaviour first. Keep mechanical moves
  separate from changes to parsing, output or exit codes so a reviewer can
  tell which change affected users.
- **Feature.** Show a real caller in an example, test success and failure,
  and update the relevant guide. Check whether help, completion and generated
  programs need the same change.
- **Public API.** Keep callers compiling within a major version, including programs that
  implement interfaces directly. Reserve breaking changes for a major
  release and document how to migrate.

## Choose where the code belongs

Keep setup in `TCLIApplication` and per-call dispatch in `TInvocation`. Extract a helper
when you can name the rule it owns and test it independently. For example,
a change to how an option consumes its value belongs in `ReadToken` because
request detection, parsing and completion all use it. Test all three paths.

Prefer existing units and the Free Pascal libraries. Explain the concrete
need and platform cost of a new dependency. When adding an internal unit,
check the [Lazarus package](packages/lazarus/cli_fp.lpk) and keep the unit
out of the generated public package interface. Record lasting design
decisions and their trade-offs in [an ADR](docs/decisions/README.md).

## Review before merging

1. Identify who owns each new mutable value, when it resets and who frees
   it. For execution state, exercise two calls on the same application,
   including a failure followed by success.
2. For user-visible output, check stdout, stderr and the exit code. Use a
   dummy password to verify that debug output and diagnostics redact it.
3. Run the [affected suites](docs/technical-docs.md#tests). Check the
   [Linux and Windows jobs](.github/workflows/tests.yml) for platform
   differences and report any checks you could not run.
4. Update the [changelog](CHANGELOG.md) for user-facing changes. Keep the
   execution guide in sync when moving a responsibility between units.

## Release banners

Open the [editable SVG](docs/images/release-banner.svg) in a text editor
or Inkscape. Update the elements with IDs `version`, `headline` and `title`.
Keep the terminal example in `demo` and its description in `desc` in sync.
Use a short, single-line headline. The template uses DejaVu Sans and
DejaVu Sans Mono. Export the PNG from the repository root, substituting
the new version in the filename.

```bash
inkscape docs/images/release-banner.svg -o docs/images/cli-fp-v2.0.0-alpha.1.png
```

Check the 1280 × 400 preview for clipping. Commit the SVG and the new PNG.
Keep older PNGs intact. In the GitHub release editor, use a Markdown image
with descriptive alt text and the raw PNG URL pinned to the artwork commit.
This keeps the banner stable when the template changes.
