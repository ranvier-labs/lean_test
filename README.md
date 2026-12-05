# LeanTest

[![CI](https://github.com/cpehle/lean_test/actions/workflows/ci.yml/badge.svg)](https://github.com/cpehle/lean_test/actions/workflows/ci.yml)

A Rust-inspired test framework for Lean4.

## Features

- `@[test ...]` parametric attribute with optional CI cadence (`fast`, `pr`, `nightly`, `manual`), named `suite`, `tag`/`tags`, `serial`, `ignore`, `should_error`, `error := "..."`, `name := "..."`, and `timeout := <ms>`
- Legacy `@[test_ignore]`, `@[test_should_error]`, and `@[test_serial]` attributes
- Assertion helpers: `assertTrue`, `assertEqual`, `assertThrows`, etc.
- Built-in CLI driver (`LeanTest.runCli`) with hierarchical `--cadence`, `--suite`, `--tag`/`--exclude-tag`, `--filter`/`--skip`, `--shard K/N`, `--list`, `--fail-fast`, `-j N` parallel execution with automatic `serial` drain, empty-selection exit-code-`2` guard, `--verify-failure-exit` sentinel, and `--junit` / `--json` reports
- Integration with `lake test`

## Installation

Add to your `lakefile.lean`:

```lean
require LeanTest from git "https://github.com/cpehle/lean_test.git" @ "main"
```

## Usage

### Writing Tests

```lean
import LeanTest

@[test]
def testAddition : IO Unit := do
  LeanTest.assertEqual (2 + 2) 4

@[test]
def testComparison : IO Unit := do
  LeanTest.assertTrue (1 < 2)
  LeanTest.assertFalse (2 < 1)

@[test_ignore]
def testSlowOperation : IO Unit := do
  -- Skipped by default, run with --ignored
  IO.sleep 10000

@[test_should_error]
def testExpectedError : IO Unit := do
  throw <| IO.userError "expected"
```

### Creating a Test Driver

Create a 4-line `TestDriver.lean` using `LeanTest.runCli`:

```lean
import LeanTest
import Test.Basic

unsafe def main (args : List String) : IO UInt32 :=
  LeanTest.runCli #[`Test.Basic] args
```

Add to your `lakefile.lean`:

```lean
@[test_driver]
lean_exe test where
  root := `TestDriver
  supportInterpreter := true
```

### Running Tests

```bash
lake test                                  # Run fast cadence tests (default)
lake test -- --cadence pr -j 4             # Run fast + pr cadence tests in parallel
lake test -- --cadence nightly --list      # Dry-run list fast + pr + nightly tests
lake test -- --suite stress                # Run a named suite directly
lake test -- --tag e2e --exclude-tag slow  # Tag-based selection
lake test -- --filter foo --skip bar       # Substring filter + exclusion (exits 2 if 0 match)
lake test -- --shard 1/4 -j 4              # Deterministic 1-based CI matrix shard
lake test -- --junit reports/junit.xml     # Emit JUnit XML report (or --json FILE)
lake test -- --verify-failure-exit         # Built-in failure-control sentinel (exits 1)
lake test -- --ignored --jobs 4            # Include @[test_ignore] tests concurrently
lake test -- --fail-fast                   # Stop scheduling after first failure
lake test -- --help                        # Show help
```

Parallel execution is opt-in via `-j` / `--jobs`. Tests marked `@[test serial]` (or
`@[test_serial]`) automatically drain sequentially after the parallel phase completes.

CI runs the build and test suite on Ubuntu and macOS. It also exercises ignored tests in
parallel, checks CLI error handling, validates commit subjects, and checks the diff for
whitespace errors.

## Assertions

| Function | Description |
|----------|-------------|
| `assertTrue cond` | Assert condition is true |
| `assertFalse cond` | Assert condition is false |
| `assertEqual a b` | Assert two values are equal |
| `assertNotEqual a b` | Assert two values are not equal |
| `assertSome opt` | Assert option is Some |
| `assertNone opt` | Assert option is None |
| `assertThrows action` | Assert action throws an error |
| `assertNoThrow action` | Assert action doesn't throw |
| `assertSatisfies v p msg` | Assert value satisfies predicate |
| `fail msg` | Unconditionally fail |

## Project Structure

```
LeanTest/
├── lakefile.lean
├── lean-toolchain
├── LeanTest.lean           # Main module (re-exports everything)
├── LeanTest/
│   ├── Basic.lean          # Core types (Cadence, ShardSpec, TestConfig, TestSummary)
│   ├── Assert.lean         # Assertion helpers
│   ├── Attr.lean           # Parametric @[test ...] & legacy attributes
│   ├── Runner.lean         # Cadence/suite/tag/shard runner, serial drain & JUnit/JSON reports
│   └── Cli.lean            # Built-in LeanTest.runCli driver
├── Test/
│   ├── Basic.lean          # Core tests
│   └── CadenceAndCli.lean  # Cadence, suite, tag, serial, shard & report tests
└── TestDriver.lean         # Test driver executable
```

## Commit Template

This repo uses scoped conventional commit subjects:

```text
type(scope): summary
```

A commit message template is included at [.gitmessage](.gitmessage). Enable it locally:

```bash
./scripts/setup-git-hooks.sh
```

This sets:
- `commit.template=.gitmessage`
- `core.hooksPath=.githooks`

Included hooks:
- `pre-commit`: fails on staged whitespace errors and conflict markers
- `commit-msg`: enforces `type(scope): summary`
- `pre-push`: validates pushed commit subjects with `scripts/check-commit-messages.sh`

Manual check example:

```bash
./scripts/check-commit-messages.sh
```

With no explicit range, the checker validates commits ahead of the configured upstream branch.
Pass a revision range when auditing a different part of history.

## Releasing

The package version is declared in `lakefile.lean`. After the release commit passes CI, create
and push an annotated tag with the matching version, for example `v0.1.0`. The release workflow
re-runs the build and extended test suite, verifies that the tag matches the package version,
and creates the corresponding GitHub source release.

## License

[Apache License 2.0](LICENSE)
