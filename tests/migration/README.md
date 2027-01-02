# Independent 1.x migration check

This optional Linux test compares v1.10.0 and the current checkout with
[BB10 MultiTool](https://github.com/bb10root/bb10mt/tree/c0c0489dff0e1d79ebee20e86e27702242166ac3).
It exercises the real `raw dump` and `raw nvram` handlers through a small
entry point that registers only their parent. The full application, hardware,
network services and other operation handlers are outside this check.

## Reproduce

Use a cli-fp checkout with the v1.10.0 tag, Git, Python 3 and FPC with the
`crc` unit. The RC.1 run used FPC 3.2.2 on Linux x86-64. From the repository
root, obtain a trusted copy of the consumer once.

```sh
git clone https://github.com/bb10root/bb10mt.git ../bb10mt
python3 tests/migration/check_bb10mt.py ../bb10mt
```

The script reads the pinned commit from the local clone, compiles and runs
third-party code, and needs no network access. It builds both versions in
temporary directories and leaves both checkouts untouched. The only edits
to the v2 copy of `uraw.pas` add `CLI.Interfaces`, pass the execution context
to the three handlers and replace five option lookups. The four supporting
units are unchanged.

## Results

Of 49 cases, 42 matched on exit status, stdout, stderr and file contents.
Five of those checks also require the extracted bytes at the expected path.
The input is a synthetic record with a known payload. No device data is needed.

The other seven cases check the expected status and output on both versions.

| Input | v1.10.0 | v2 |
| --- | --- | --- |
| `RAW DUMP -H`, `raw dump --HELP`, `raw dump --help=false` | Missing required input | Show help |
| `__complete raw d` | Includes unrelated candidates | Only `dump` and the directive |
| `raw dump -- --help` | Show help | Treat `--help` literally and report missing input |
| Extra word after valid options | Quote the word | Report its position |
| Trailing `--` after valid options | Reject unknown option | Dispatch the handler, which rejects the empty test file |

A separate one-time review replayed the Linux registrations from all nine
command units with stand-in handlers. All 97 comparisons matched, covering
the four application requests (no arguments, help, complete help, version)
and three requests (`-h`, `--help`, `--version`) for each of 31 command paths.
This checks registration and built-in output only.

See [migrating from 1.x](../../docs/commands.md#migrating-from-1x) for the
source changes and guidance for callers.
