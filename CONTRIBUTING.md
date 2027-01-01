# Contributing to CLI Framework for Free Pascal

First off, thank you for considering contributing to CLI Framework for Free Pascal! It's people like you that make it such a great tool.

## Code of Conduct

Please be respectful and constructive when participating in this project.

## How Can I Contribute?

### Reporting Bugs

Before creating bug reports, please check the issue list as you might find out that you don't need to create one. When you are creating a bug report, please include as many details as possible:

* Use a clear and descriptive title
* Describe the exact steps which reproduce the problem
* Provide specific examples to demonstrate the steps
* Describe the behavior you observed after following the steps
* Explain which behavior you expected to see instead and why
* Include your environment details (OS, FPC version, etc.)

### Suggesting Enhancements

Enhancement suggestions are tracked as GitHub issues. When creating an enhancement suggestion, please include:

* A clear and descriptive title
* A detailed description of the proposed functionality
* Example code showing how the feature would be used
* Explain why this enhancement would be useful
* List any alternatives you've considered

### Pull Requests

* Fill in the required template
* Follow the Pascal coding style
* Include appropriate test cases
* Update documentation for significant changes
* End all files with a newline

## Pascal Coding Style Guidelines

* Use PascalCase for type names and method names
* Use PascalCase for variable names and parameters; loop counters may be `i`, `j`
* Add meaningful comments to explain complex logic
* Keep methods focused and reasonably sized
* Follow Object Pascal conventions

## Development Process

See the [maintenance guide](MAINTAINING.md) for review guidelines and the
[execution flow](docs/technical-docs.md#execution-flow) for how cli-fp runs a command.

1. Fork the repo and create your branch from `main`
2. Make your changes
3. Add tests if applicable
4. Ensure the test suite passes
5. Update documentation if needed
6. Issue that pull request!

## Testing

* Run the framework test suite with `bash tests/run_tests.sh` on Linux/macOS
  or `powershell -ExecutionPolicy Bypass -File tests\run_tests.ps1` on Windows
* Run the required completion contracts with
  `bash tests/completion-tests/run_ci_bash.sh` on Linux/macOS or
  `powershell -ExecutionPolicy Bypass -File tests\completion-tests\run_ci_pwsh.ps1`
  on Windows
* Run the code-generator suite with `bash tests/codegen/run_unit_tests.sh`,
  `bash tests/codegen/run_golden_test.sh`, `bash tests/codegen/run_ops_test.sh`,
  and `bash tests/codegen/run_compile_smoke.sh` on Linux/macOS, or
  `powershell -ExecutionPolicy Bypass -File tests\codegen\run_all_tests.ps1`
  on Windows
* Add test cases for new functionality
* Ensure existing tests pass

## Documentation

* Update README.md if needed
* Run `node tests/docs/verify-recipes.cjs` (Node.js 18+ and FPC on PATH).
  It compiles Pascal directly from current Markdown and executes the documented
  platform-specific build/run recipes in temporary repository copies.
* Add inline documentation for new code
* Update user manual for significant changes
* Keep technical documentation current

## Questions?

* Feel free to open an issue for discussion
* Contact the maintainers directly

Thank you for your contribution! 🚀
