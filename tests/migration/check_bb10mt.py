"""Offline Linux check. Run with a local bb10root/bb10mt clone as argv[1]."""
from pathlib import Path
import shlex
import struct
import subprocess
import sys
import tempfile
import zlib

ROOT = Path(__file__).resolve().parents[2]
REV = 'c0c0489dff0e1d79ebee20e86e27702242166ac3'
PAYLOAD = b'cli-fp offline sample'


def source(repo, revision, name):
    return subprocess.check_output(['git', '--no-replace-objects', 'show', f'{revision}:{name}'], cwd=repo)


def build(directory, upstream, legacy):
    directory.mkdir()
    library = ROOT / 'src'
    if legacy:
        library = directory / 'src'
        library.mkdir()
        names = subprocess.check_output(
            ['git', 'ls-tree', '--name-only', 'v1.10.0:src'], cwd=ROOT, text=True)
        for name in names.splitlines():
            if name.endswith('.pas'):
                (library / name).write_bytes(source(ROOT, 'v1.10.0', 'src/' + name))

    for name in ('uraw', 'bbui', 'nvre', 'umct', 'umisc'):
        unit = source(upstream, REV, name + '.pas')
        if name == 'uraw' and not legacy:
            unit = unit.replace(b'CLI.Command,', b'CLI.Interfaces, CLI.Command,')
            unit = unit.replace(b'Execute: integer', b'Execute(const Context: IExecutionContext): integer')
            unit = unit.replace(b'GetParameterValue(', b'Context.TryGetOption(')
        (directory / (name + '.pas')).write_bytes(unit)

    (directory / 'bb10mt.lpr').write_text("""program bb10mt;
uses CLI.Interfaces, CLI.Application, CLI.Console, uRaw;
var App: ICLIApplication;
begin
  App := CreateCLIApplication('BB10 MultiTool', 'v0.7.0.0');
  App.RegisterCommand(RawCommand);
  ExitCode := App.Execute;
  TConsole.ResetColors;
end.
""")
    subprocess.run(['fpc', '-B', '-MObjFPC', '-Scghi', '-FU.', f'-Fu{library}', 'bb10mt.lpr'],
                   cwd=directory, check=True)
    return directory / 'bb10mt'


def run(binary, command):
    with tempfile.TemporaryDirectory() as tmp:
        work = Path(tmp)
        # One synthetic NVRE record, block 7, revision 2.
        header = struct.pack('<HHIIIII', 0, 7, 2, zlib.crc32(PAYLOAD), 0, len(PAYLOAD) + 32, len(PAYLOAD))
        (work / 'in.bin').write_bytes(header + struct.pack('<I', zlib.crc32(header)) + PAYLOAD + b'NVRE')
        (work / 'empty.bin').touch()
        result = subprocess.run([binary, *shlex.split(command)], cwd=work, capture_output=True, timeout=5)
        files = {p.relative_to(work): p.read_bytes() for p in work.rglob('*') if p.is_file()}
        return result.returncode, result.stdout, result.stderr, files


SAME = [
    '', '--help', '--version', '--help-complete', 'raw', 'raw --help', 'raw --version',
    'raw nvram --help', 'raw dump --help', 'raw dump --version', 'raw dump -h',
    'raw dump -v', 'raw dump -V', 'raw dump --VERSION', 'raw dump --version=bad',
    'raw dump -i empty.bin -o out -m -2 --version', 'raw dump --help --version',
    'raw dump --mct -2 --help', 'raw typo', 'raw nvram', 'raw dump', 'raw dump --inpt file',
    'raw dump -i empty.bin -o out -m -1', 'raw dump -i empty.bin -o out --mct=oops',
    'raw dump -i empty.bin -o out -m 3', 'raw dump -i missing.bin',
    'raw nvram -i=in.bin', 'raw nvram --input=', 'raw nvram -i empty.bin -o out',
    '__complete raw ""', '__complete raw dump --m', '__complete raw nvram -',
    'raw dump --mct=abc --help', 'raw dump -i empty.bin -o out -m 1.5',
    'raw dump --input=--help', 'raw nvram --input=in.bin -o out --input=missing.bin',
    'raw nvram -i in.bin -o out -v',
]
EXTRACT = {
    'raw nvram -i in.bin -o out': 'out',
    'raw nvram --INPUT=in.bin --output="out dir"': 'out dir',
    'raw nvram --input=empty.bin -i in.bin -o out': 'out',
    'raw nvram -i in.bin -o a --output=b': 'b',
    'raw nvram --input=in.bin --output=a=b': 'a=b',
}
# Expected exit status and stdout/stderr prefixes on each side.
HELP = (0, b'Usage:', b'')
REQUIRED = (1, b'', b'Error: Required parameter "--input"')
CHANGED = {
    'RAW DUMP -H': (REQUIRED, HELP),
    'raw dump --HELP': (REQUIRED, HELP),
    'raw dump --help=false': (REQUIRED, HELP),
    '__complete raw d': ((0, b'dump\nnvram\n', b''), (0, b'dump\n:0\n', b'')),
    'raw dump -- --help': (HELP, REQUIRED),
    'raw dump -i empty.bin -o out stray': (
        (1, b'', b'Error: Unexpected positional argument "stray"'),
        (1, b'', b'Error: Unexpected positional argument at position 1')),
    'raw dump -i empty.bin -o out --': (
        (1, b'', b'Error: Unknown parameter "--"'), (1, b'Bad MCT offset!', b'')),
}


def matches(result, expected):
    code, out, err, _ = result
    status, stdout, stderr = expected
    return (code == status and (out.startswith(stdout) if stdout else not out)
            and (err.startswith(stderr) if stderr else not err))


def main(upstream):
    with tempfile.TemporaryDirectory() as tmp:
        old = build(Path(tmp) / 'old', upstream, True)
        new = build(Path(tmp) / 'new', upstream, False)
        for command in [*SAME, *EXTRACT, *CHANGED]:
            baseline = run(old, command)
            current = run(new, command)
            code, _, _, files = current
            if command in CHANGED:
                before, after = CHANGED[command]
                if not (matches(baseline, before) and matches(current, after) and files == baseline[3]):
                    raise AssertionError((command, baseline, current))
            elif baseline != current or code not in (0, 1):
                raise AssertionError((command, baseline, current))
            if command in EXTRACT:
                path = Path(EXTRACT[command]) / '0007+00000002.bin'
                if code or files.get(path) != PAYLOAD:
                    raise AssertionError((command, path))
        print(f'{len(SAME) + len(EXTRACT)} matched including {len(EXTRACT)} extractions, '
              f'{len(CHANGED)} expected differences verified')


if __name__ == '__main__':
    if len(sys.argv) != 2:
        sys.exit('Usage: python3 tests/migration/check_bb10mt.py PATH_TO_BB10MT_CLONE')
    main(Path(sys.argv[1]))
