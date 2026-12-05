/-
Copyright (c) 2026 Christian Pehle. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.

# Built-In CLI Driver for LeanTest (`LeanTest.Cli`)

Eliminates per-repository `TestDriver.lean` boilerplate:
```lean
import LeanTest
import MyPkg.Tests

unsafe def main (args : List String) : IO UInt32 :=
  LeanTest.runCli #[`MyPkg.Tests] args
```
-/

import Lean
import Lean.Util.Path
import LeanTest.Basic
import LeanTest.Attr
import LeanTest.Runner

namespace LeanTest

private def parsePositiveNat (flag value : String) : IO Nat := do
  match value.toNat? with
  | some (Nat.succ n) => pure (Nat.succ n)
  | some 0 => throw <| IO.userError s!"{flag} must be greater than 0"
  | none => throw <| IO.userError s!"invalid value for {flag}: {value}"

/-- Print full CLI usage for `LeanTest.runCli`. -/
def printCliHelp : IO Unit := do
  IO.println "Usage: lake test [-- OPTIONS] [FILTER]"
  IO.println ""
  IO.println "Selection & CI Cadence Options:"
  IO.println "  --cadence TIER        Run tests up to TIER: fast | pr | nightly | manual | all"
  IO.println "  --suite NAME          Run tests in named suite (repeatable)"
  IO.println "  --tag TAG             Run tests carrying TAG (repeatable)"
  IO.println "  --exclude-tag TAG     Exclude tests carrying TAG (repeatable)"
  IO.println "  --filter PATTERN      Only run tests matching PATTERN (repeatable, or positional)"
  IO.println "  --skip PATTERN        Exclude tests matching PATTERN (repeatable)"
  IO.println "  --ignored             Include tests marked @[test_ignore]"
  IO.println "  --shard K/N           Deterministic 1-based shard K of N for CI matrix jobs"
  IO.println "  --allow-empty         Exit 0 instead of 2 when filters match zero tests"
  IO.println ""
  IO.println "Execution & Reporting Options:"
  IO.println "  -j, --jobs N          Run up to N parallel-safe tests concurrently (serial tests drain after)"
  IO.println "  --fail-fast           Stop scheduling tests after the first failure"
  IO.println "  --list                List selected tests with cadence/suite/tag metadata and exit 0"
  IO.println "  --junit FILE          Write JUnit XML report to FILE"
  IO.println "  --json FILE           Write JSON report to FILE (or '-' for stdout)"
  IO.println "  --verify-failure-exit Run built-in failure-control sentinel (exits 1)"
  IO.println "  -h, --help            Show this help"

/-- Parse CLI arguments into a `RunConfig`. Automatically enables `requireNonEmpty := true`
    whenever any narrowing selector (`--filter`, `--suite`, `--tag`, `--shard`) is passed. -/
def parseCliArgs (args : List String) : IO RunConfig := do
  let mut config : RunConfig := {}
  let mut remaining := args
  while !remaining.isEmpty do
    match remaining with
    | "--cadence" :: [] => throw <| IO.userError "--cadence requires fast|pr|nightly|manual|all"
    | "--cadence" :: cStr :: rest =>
      match Cadence.parse? cStr with
      | some c => config := { config with cadence := some c }
      | none   => throw <| IO.userError s!"unknown cadence '{cStr}' (expected fast|pr|nightly|manual|all)"
      remaining := rest
    | "--suite" :: [] => throw <| IO.userError "--suite requires a suite name"
    | "--suite" :: s :: rest =>
      config := { config with suites := config.suites.push s }
      remaining := rest
    | "--tag" :: [] => throw <| IO.userError "--tag requires a tag name"
    | "--tag" :: t :: rest =>
      config := { config with includeTags := config.includeTags.push t }
      remaining := rest
    | "--exclude-tag" :: [] => throw <| IO.userError "--exclude-tag requires a tag name"
    | "--exclude-tag" :: t :: rest =>
      config := { config with excludeTags := config.excludeTags.push t }
      remaining := rest
    | "--filter" :: [] => throw <| IO.userError "--filter requires a pattern"
    | "--filter" :: pat :: rest =>
      config := { config with filters := config.filters.push pat }
      remaining := rest
    | "--skip" :: [] => throw <| IO.userError "--skip requires a pattern"
    | "--skip" :: pat :: rest =>
      config := { config with skips := config.skips.push pat }
      remaining := rest
    | "--shard" :: [] => throw <| IO.userError "--shard requires K/N (e.g. 1/4)"
    | "--shard" :: s :: rest =>
      match ShardSpec.parse? s with
      | some sh => config := { config with shard := some sh }
      | none    => throw <| IO.userError s!"invalid --shard '{s}' (expected 1-based K/N with 1 <= K <= N)"
      remaining := rest
    | "--ignored" :: rest =>
      config := { config with includeIgnored := true }
      remaining := rest
    | "--fail-fast" :: rest =>
      config := { config with failFast := true }
      remaining := rest
    | "--list" :: rest =>
      config := { config with listOnly := true }
      remaining := rest
    | "--allow-empty" :: rest =>
      config := { config with allowEmpty := true }
      remaining := rest
    | "--verify-failure-exit" :: rest =>
      config := { config with verifyFailureExit := true }
      remaining := rest
    | "--junit" :: [] => throw <| IO.userError "--junit requires a file path"
    | "--junit" :: path :: rest =>
      config := { config with junitPath := some path }
      remaining := rest
    | "--json" :: [] => throw <| IO.userError "--json requires a file path (or '-')"
    | "--json" :: path :: rest =>
      config := { config with jsonPath := some path }
      remaining := rest
    | "--jobs" :: [] | "-j" :: [] =>
      throw <| IO.userError "--jobs requires a positive integer"
    | "--jobs" :: value :: rest =>
      config := { config with jobs := ← parsePositiveNat "--jobs" value }
      remaining := rest
    | "-j" :: value :: rest =>
      config := { config with jobs := ← parsePositiveNat "-j" value }
      remaining := rest
    | "--help" :: _ | "-h" :: _ =>
      printCliHelp
      IO.Process.exit 0
    | arg :: rest =>
      if arg.startsWith "-" then
        throw <| IO.userError s!"unknown option: {arg}"
      else
        config := { config with filters := config.filters.push arg }
        remaining := rest
    | [] => break

  let requireNonEmpty := config.hasExplicitSelection
  return { config with requireNonEmpty := requireNonEmpty }

/-- One-line test driver entrypoint for `TestDriver.lean`.
    Returns exit code `0` (pass), `1` (failure), or `2` (bad CLI args / empty selection). -/
unsafe def runCli (modules : Array Lean.Name) (args : List String)
    (opts : Lean.Options := {}) : IO UInt32 := do
  let config ← try parseCliArgs args catch e =>
    (← IO.getStderr).putStrLn s!"error: {e}"
    return 2
  Lean.initSearchPath (← Lean.findSysroot)
  Lean.enableInitializersExecution
  let imports : Array Lean.Import := #[{ module := `LeanTest }] ++
    modules.map fun m => { module := m }
  let env ← Lean.importModules imports {}
  runTestsAndExit env opts config

end LeanTest
