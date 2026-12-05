/-
Copyright (c) 2026 Christian Pehle. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.

# Core Types for LeanTest
-/

namespace LeanTest

/-- CI execution cadence tier for a test.

Cadences are hierarchically ordered: `fast ⊆ pr ⊆ nightly ⊆ manual`:
- `fast`: runs on every commit / local `lake test` (default).
- `pr`: runs on pull requests (integration / E2E tests).
- `nightly`: runs on scheduled nightly CI (heavy stress / fuzz suites).
- `manual`: opt-in only (`--cadence all` / `--ignored` / explicit `--suite`).
-/
inductive Cadence where
  | fast
  | pr
  | nightly
  | manual
  deriving Inhabited, BEq, DecidableEq, Repr

namespace Cadence

def rank : Cadence → Nat
  | .fast    => 0
  | .pr      => 1
  | .nightly => 2
  | .manual  => 3

def toString : Cadence → String
  | .fast    => "fast"
  | .pr      => "pr"
  | .nightly => "nightly"
  | .manual  => "manual"

instance : ToString Cadence := ⟨Cadence.toString⟩

instance : Ord Cadence where
  compare a b := compare a.rank b.rank

/-- True when a test at `testCadence` should execute under `targetCadence`. -/
def includedIn (testCadence targetCadence : Cadence) : Bool :=
  testCadence.rank <= targetCadence.rank

def parse? (s : String) : Option Cadence :=
  match s.toLower with
  | "fast"             => some .fast
  | "pr"               => some .pr
  | "nightly"          => some .nightly
  | "manual" | "all"   => some .manual
  | _                  => none

end Cadence

/-- Deterministic 1-based shard partition (`index ∈ [1, total]`, e.g. `2/4`). -/
structure ShardSpec where
  index : Nat
  total : Nat
  deriving Inhabited, BEq, Repr

namespace ShardSpec

def parse? (s : String) : Option ShardSpec :=
  match s.splitOn "/" with
  | [kStr, nStr] =>
    match kStr.toNat?, nStr.toNat? with
    | some k, some n =>
      if k >= 1 && n >= 1 && k <= n then some { index := k, total := n }
      else none
    | _, _ => none
  | _ => none

def toString (sh : ShardSpec) : String :=
  s!"{sh.index}/{sh.total}"

instance : ToString ShardSpec := ⟨ShardSpec.toString⟩

end ShardSpec

/-- Configuration for a single test. -/
structure TestConfig where
  /-- Optional custom name for the test. -/
  name : Option String := none
  /-- If true, skip this test by default (requires `--ignored`). -/
  ignore : Bool := false
  /-- If true, expect this test to throw an error. -/
  shouldError : Bool := false
  /-- If shouldError is true, optionally match error message pattern. -/
  errorPattern : Option String := none
  /-- CI execution cadence tier (default `.fast`). -/
  cadence : Cadence := .fast
  /-- Optional named suite (e.g. `"e2e"`, `"stress"`, `"fuzz"`). -/
  suite : Option String := none
  /-- Optional free-form tags for `--tag` / `--exclude-tag` filtering. -/
  tags : Array String := #[]
  /-- If true, never run this test concurrently with other tests under `-j N`. -/
  serial : Bool := false
  /-- Optional advisory timeout in milliseconds. -/
  timeoutMs : Option Nat := none
  deriving Inhabited, BEq, Repr

namespace TestConfig

/-- Merge two `TestConfig` values (used when multiple test attributes annotate one declaration). -/
def merge (a b : TestConfig) : TestConfig :=
  {
    name         := b.name.orElse (fun _ => a.name)
    ignore       := a.ignore || b.ignore
    shouldError  := a.shouldError || b.shouldError
    errorPattern := b.errorPattern.orElse (fun _ => a.errorPattern)
    cadence      := if b.cadence.rank > a.cadence.rank then b.cadence else a.cadence
    suite        := b.suite.orElse (fun _ => a.suite)
    tags         := b.tags.foldl (fun acc t => if acc.contains t then acc else acc.push t) a.tags
    serial       := a.serial || b.serial
    timeoutMs    := b.timeoutMs.orElse (fun _ => a.timeoutMs)
  }

end TestConfig

/-- A registered test entry. -/
structure TestEntry where
  /-- The declaration name of the test function. -/
  declName : Lean.Name
  /-- Configuration for this test. -/
  config : TestConfig
  deriving Inhabited, Repr

/-- Result of running a single test. -/
inductive TestResult where
  /-- Test passed with given duration in milliseconds. -/
  | passed (duration : Nat)
  /-- Test failed with given duration and error message. -/
  | failed (duration : Nat) (error : String)
  /-- Test was skipped with given reason. -/
  | skipped (reason : String)
  deriving Inhabited, Repr

/-- Summary of a test run. -/
structure TestSummary where
  /-- Total number of tests. -/
  total : Nat
  /-- Number of passed tests. -/
  passed : Nat
  /-- Number of failed tests. -/
  failed : Nat
  /-- Number of skipped tests. -/
  skipped : Nat
  /-- Total duration in milliseconds. -/
  duration : Nat
  /-- Individual test results. -/
  results : Array (Lean.Name × TestResult)
  deriving Inhabited, Repr

/-- Check if all tests passed. -/
def TestSummary.allPassed (s : TestSummary) : Bool :=
  s.failed == 0

end LeanTest
