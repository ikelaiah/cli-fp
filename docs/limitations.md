# Current limitations and gotchas

[How do I...?](how-to.md) · [Commands](commands.md) · [Options](options.md)

Current boundaries, verified against the source and tests.

## Command model

- [Positional arguments](commands.md#positional-arguments) are limited to roots
  and leaves. Only the last argument can repeat. After `--`, every word is
  literal, including flags and built-in requests.
- Root-command options belong only to the root action. Named commands and
  subcommands do not inherit them.
- The framework has no persistent/global option model across a command tree.
- A command group does not inherit child options.
- `-h` and `--help` are reserved at every scope, including case variants.
- A top-level command with subcommands always shows help when run alone. A
  nested group runs its own `Execute`; make it a `TGroupCommand` for the same
  result. Both reject options they do not define.
- Built-in `-v`/`--version` are reserved case-insensitively at every scope and
  skip execution. This is independent of the lack of inherited user options.

## Values and validation

- `Context.TryGetOption` returns strings. Convert validated integers, floats, and
  Booleans in your command code.
- An absent `AddFlag` normally yields the default string `false`; inspect the
  returned value rather than treating the helper's Boolean result as a
  “was supplied” indicator.
- `AddBooleanParameter` accepts `true`/`false`; bare presence is also
  interpreted as `true` for 1.x compatibility.
- A `Path` parameter validates only that a value was provided. Check existence,
  permissions, and path policy in your command.
- A password is an ordinary string after retrieval. Framework debug output
  redacts registered password values, but your output and external logging must
  redact them too.
- A URL validator accepts only values beginning with `http://`, `https://`,
  `git://`, or `ssh://`.
- Registered integer and float options accept negative values in either
  `--count=-1` or `--count -1` form. For another value beginning with `-`, use
  the equals form so it is not read as a new option.
- Option flags are matched case-insensitively. If an option appears more than
  once, the last occurrence wins across short and long aliases. Equals syntax
  is supported for long options only; `-n=Ada` is rejected, use `-n Ada`.
- Float parsing uses the process locale's decimal separator.
- An omitted Boolean without a default returns `False` from lookup but places
  `'false'` in the output. Empty non-Boolean values fall back to a non-empty
  default; otherwise lookup returns `False` with an empty string.

## Completion

- Built-in completion covers registered commands, subcommands, options,
  Boolean values, and enum choices.
- The framework has no dynamic callbacks for filesystem, database or API
  candidates. The deprecated 1.x registration methods were removed in alpha.2.

If one of these boundaries blocks your design, use a small application-level
parser around the framework or open an issue with a concrete desired command
line and expected behavior. Do not rely on a roadmap item as though it were a
released feature.
