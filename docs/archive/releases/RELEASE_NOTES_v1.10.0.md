# cli-fp v1.10.0 — Runtime maintenance

Typo suggestions use less memory, particularly when an argument is long.
The framework skips candidates that cannot improve the current suggestion
and retains only three rows of edit costs. It still counts adjacent swaps
as one edit and prefers the first command when suggestions tie.

This release also simplifies option parsing, validation, output and shell
completion. The maintenance guide and execution walkthrough explain where
these behaviours live and which tests cover them.

## Upgrading from v1.9.2

Rebuild your application with the updated units. The public 1.x API, command
syntax and completion script formats are unchanged. If you copy units into
your project manually, include the new `cli.internal.commands.pas` and
`cli.internal.parser.pas` files from `src/`. The Lazarus package lists both.
