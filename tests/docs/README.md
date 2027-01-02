# Current documentation recipes

Run `node tests/docs/verify-recipes.cjs` from the repository with Node.js 18+
and FPC on PATH. The same command is required on Linux and Windows CI.

The runner extracts current Markdown Pascal blocks, supplies the units/classes
explicitly required for fragments, compiles them in temporary directories, and
checks stdout and exit codes. It also executes documented platform build/run
commands in isolated source copies. Clone/cd preambles are fulfilled by those
local copies; the checks do not clone the network repository for each example.

Coverage includes the complete beginner program, combined How-To option
recipes, conversion/default/error cases, command shapes, option tables,
terminal methods, and example/generator build instructions. Local relative
links are checked. Historical documentation is not rewritten or executed.

Shell completion syntax/parser contracts remain in `tests/completion-tests`;
the framework suite covers parser/lookup behaviour directly. DocSprout build and
rendered-site inspection are separate release checks, not implied by these
recipe tests.

## Build the release site

From a clean, tagged release checkout with all tags available, use Python 3.13
and run the same commands as the Pages workflow.

```sh
python -m pip install "git+https://github.com/ikelaiah/docsprout.git@v1.22.0"
docsprout check
docsprout audit --strict
python tools/build-docs.py
```

Keep `docs/versions.json` ordered newest first. Set `current` to the tag's
version, including its prerelease suffix, so DocSprout can verify HEAD.
Open `build/docs-site/index.html` and confirm it redirects to the first
stable version. Check that the new version is available in the selector.

The builder checks the release manifest
and renders each tag with DocSprout. In v1.5.4, v1.6.0 and v1.6.1, some
guides link to Markdown files outside the published navigation. The builder
points those links at the matching GitHub tag in temporary copies only.
