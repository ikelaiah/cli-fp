# cli-fp v1.8.0 — Ready-made command groups

One new class. No code changes needed to upgrade.

## Added

- `TGroupCommand`, a command that shows its help when run alone, at any depth.
  Use it instead of writing a class for each command group:

  ```pascal
  Remote := TGroupCommand.Create('remote', 'Remote repository commands');
  Remote.AddSubCommand(Add);
  ```

## Behavior

- `repo remote` prints the same help as `repo remote --help` and returns 0.
- `repo remote --x` prints an error to stderr and returns 1.
- Existing group classes behave as before, including nested groups with their
  own `Execute`.
