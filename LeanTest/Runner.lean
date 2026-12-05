/-
Copyright (c) 2026 Christian Pehle. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.

# Test Runner for LeanTest

Supports:
- Hierarchical CI cadences (`--cadence fast|pr|nightly|all`)
- Named suites (`--suite`), tags (`--tag`, `--exclude-tag`), substring filters (`--filter`, `--skip`)
- Empty-selection guard (`requireNonEmpty` → exit code `2`)
- Deterministic CI sharding (`--shard k/N`) & dry-run listing (`--list`)
- Per-test `serial := true` scheduling under parallel `-j N` execution
- Built-in failure-control sentinel (`--verify-failure-exit` → exit code `1`)
- JUnit XML (`--junit`) and JSON (`--json`) structured reports
-/

import Lean
import LeanTest.Basic
import LeanTest.Assert
import LeanTest.Attr

namespace LeanTest

open Lean

/-- Configuration for running tests. -/
structure RunConfig where
  /-- Include tests marked as ignored (`@[test_ignore]`). -/
  includeIgnored : Bool := false
  /-- Stop on first failure. -/
  failFast : Bool := false
  /-- Legacy single substring filter (kept for backwards compatibility). -/
  filter : Option String := none
  /-- Additional substring filters (if non-empty, test name must match at least one). -/
  filters : Array String := #[]
  /-- Substring exclusions (if test name matches any, it is skipped). -/
  skips : Array String := #[]
  /-- Explicit CI cadence ceiling (`none` defaults to `.fast`, or `.manual` if `--suite` is given). -/
  cadence : Option Cadence := none
  /-- Named suites to include (if non-empty, test `suite` must match one). -/
  suites : Array String := #[]
  /-- Required tags (if non-empty, test must carry at least one of these tags). -/
  includeTags : Array String := #[]
  /-- Excluded tags (if test carries any of these tags, it is excluded). -/
  excludeTags : Array String := #[]
  /-- Optional deterministic shard (`k/N`, 1-based). -/
  shard : Option ShardSpec := none
  /-- Maximum number of tests to run concurrently. -/
  jobs : Nat := 1
  /-- List selected tests and exit 0 without executing them. -/
  listOnly : Bool := false
  /-- Fail with exit code `2` if zero tests match selection (prevents silent 0/0 CI passes). -/
  requireNonEmpty : Bool := false
  /-- Explicitly allow zero matched tests even when filters/suites are specified. -/
  allowEmpty : Bool := false
  /-- Optional JUnit XML output path. -/
  junitPath : Option System.FilePath := none
  /-- Optional JSON summary output path (`"-"` writes to stdout). -/
  jsonPath : Option System.FilePath := none
  /-- Built-in failure-control sentinel: run an intentional failure and exit 1. -/
  verifyFailureExit : Bool := false
  deriving Inhabited, Repr

/-- Default run configuration. -/
def RunConfig.default : RunConfig := {}

/-- Check whether `s` contains `pat` as a substring (Lean-version independent). -/
@[inline] def hasSubstr (s pat : String) : Bool :=
  pat.isEmpty || (s.splitOn pat).length >= 2

/-- Get the display name for a test. -/
def getTestName (entry : TestEntry) : String :=
  entry.config.name.getD entry.declName.toString

/-- Sort tests into a deterministic execution order. -/
def sortTests (tests : Array TestEntry) : Array TestEntry :=
  tests.qsort fun a b =>
    let aName := getTestName a
    let bName := getTestName b
    if aName == bName then
      compare a.declName.toString b.declName.toString |>.isLT
    else
      compare aName bName |>.isLT

/-- True when the caller supplied any narrowing selector (`filter`, `suite`, `tag`, `shard`). -/
def RunConfig.hasExplicitSelection (config : RunConfig) : Bool :=
  config.filter.isSome || !config.filters.isEmpty || !config.suites.isEmpty ||
  !config.includeTags.isEmpty || config.shard.isSome

/-- Resolve the effective cadence ceiling for a `RunConfig`. -/
def RunConfig.effectiveCadence (config : RunConfig) : Cadence :=
  match config.cadence with
  | some c => c
  | none   =>
    -- If `--suite` or `--tag` was explicitly selected without `--cadence`, don't hide higher-cadence
    -- tests inside that requested suite/tag (e.g. `--suite stress` immediately runs nightly stress!).
    if !config.suites.isEmpty || !config.includeTags.isEmpty || config.includeIgnored then
      .manual
    else
      .fast

/-- Filter, sort, and optionally shard tests based on `RunConfig`. -/
def prepareTests (config : RunConfig) (tests : Array TestEntry) : Array TestEntry := Id.run do
  let effCadence := config.effectiveCadence
  let mut allPatterns := config.filters
  if let some f := config.filter then
    allPatterns := allPatterns.push f

  let filtered := sortTests <| tests.filterMap fun entry =>
    let declStr := entry.declName.toString
    let dispStr := getTestName entry
    let ignoreOk := !entry.config.ignore || config.includeIgnored
    let cadenceOk := Cadence.includedIn entry.config.cadence effCadence
    let suiteOk :=
      if config.suites.isEmpty then true
      else match entry.config.suite with
        | some s => config.suites.contains s
        | none   => false
    let includeTagOk :=
      if config.includeTags.isEmpty then true
      else config.includeTags.any fun t => entry.config.tags.contains t
    let excludeTagOk :=
      !config.excludeTags.any fun t => entry.config.tags.contains t
    let filterOk :=
      if allPatterns.isEmpty then true
      else allPatterns.any fun pat => hasSubstr declStr pat || hasSubstr dispStr pat
    let skipOk :=
      !config.skips.any fun pat => hasSubstr declStr pat || hasSubstr dispStr pat

    if ignoreOk && cadenceOk && suiteOk && includeTagOk && excludeTagOk && filterOk && skipOk then
      let entry :=
        if config.includeIgnored && entry.config.ignore then
          { entry with config := { entry.config with ignore := false } }
        else
          entry
      some entry
    else
      none

  match config.shard with
  | none => return filtered
  | some sh =>
    if sh.total == 0 then return filtered
    let mut sharded : Array TestEntry := #[]
    for i in [:filtered.size] do
      if (i % sh.total) + 1 == sh.index then
        sharded := sharded.push filtered[i]!
    return sharded

/-- True if the configuration enables parallel test execution. -/
def RunConfig.parallelEnabled (config : RunConfig) : Bool :=
  config.jobs > 1

/-- Run a single test and return the result. -/
unsafe def runSingleTest (env : Environment) (opts : Options) (entry : TestEntry) : IO TestResult := do
  let startTime ← IO.monoMsNow

  if entry.config.ignore then
    return .skipped "ignored"

  try
    let testFn ← IO.ofExcept <| env.evalConst (IO Unit) opts entry.declName
    testFn

    let endTime ← IO.monoMsNow
    let duration := endTime - startTime

    if entry.config.shouldError then
      return .failed duration "expected error but test passed"
    else
      return .passed duration

  catch e =>
    let endTime ← IO.monoMsNow
    let duration := endTime - startTime
    let errMsg := toString e

    if entry.config.shouldError then
      match entry.config.errorPattern with
      | none => return .passed duration
      | some pattern =>
        if hasSubstr errMsg pattern then
          return .passed duration
        else
          return .failed duration s!"error did not match pattern '{pattern}': {errMsg}"
    else
      return .failed duration errMsg

/-- Format a single test result for display. -/
def formatResult (name : String) (result : TestResult) : String :=
  let status := match result with
    | .passed duration => s!"ok ({duration}ms)"
    | .failed duration msg => s!"FAILED ({duration}ms)\n  Error: {msg}"
    | .skipped reason => s!"skipped ({reason})"
  let maxNameLen := 50
  let nameLen := min maxNameLen name.length
  let dots := String.ofList (List.replicate (maxNameLen - nameLen) '.')
  s!"{name} {dots} {status}"

/-- Format the test summary for display. -/
def formatSummary (summary : TestSummary) : String :=
  s!"\nTest Summary:
  Passed:   {summary.passed}
  Failed:   {summary.failed}
  Skipped:  {summary.skipped}
  Total:    {summary.total}
  Duration: {summary.duration}ms"

/-- Update aggregate counters with a single test result. -/
def updateCounts (summary : TestSummary) (declName : Name) (result : TestResult) : TestSummary :=
  let summary := { summary with results := summary.results.push (declName, result) }
  match result with
  | .passed _ => { summary with passed := summary.passed + 1 }
  | .failed _ _ => { summary with failed := summary.failed + 1 }
  | .skipped _ => { summary with skipped := summary.skipped + 1 }

/-- Create an empty summary for the given number of tests. -/
def mkEmptySummary (total : Nat) : TestSummary :=
  {
    total := total
    passed := 0
    failed := 0
    skipped := 0
    duration := 0
    results := #[]
  }

/-- Result payload returned by a worker task. -/
private structure CompletedTest where
  index : Nat
  declName : Name
  name : String
  result : TestResult

/-- Run tests sequentially. -/
unsafe def runTestsSequential (env : Environment) (opts : Options) (tests : Array TestEntry) (config : RunConfig) :
    IO TestSummary := do
  let mut summary := mkEmptySummary tests.size
  let mut stop := false
  let mut index := 0
  while h : index < tests.size do
    let entry := tests[index]
    let name := getTestName entry
    let result ←
      if stop then
        pure <| .skipped "fail-fast"
      else
        runSingleTest env opts entry
    IO.println (formatResult name result)
    summary := updateCounts summary entry.declName result
    if config.failFast then
      match result with
      | .failed _ _ => stop := true
      | _ => pure ()
    index := index + 1
  return summary

/-- Start a single test on the Lean task pool. -/
unsafe def spawnTestTask (env : Environment) (opts : Options) (index : Nat) (entry : TestEntry) :
    IO (Task (Except IO.Error CompletedTest)) := do
  IO.asTask do
    let result ← runSingleTest env opts entry
    return {
      index := index
      declName := entry.declName
      name := getTestName entry
      result := result
    }

/-- Flush contiguous completed test results in discovery order. -/
private def flushCompleted
    (buffer : Array (Option CompletedTest))
    (nextIndex : Nat)
    (summary : TestSummary) :
    IO (Nat × TestSummary) := do
  let mut nextIndex := nextIndex
  let mut summary := summary
  while h : nextIndex < buffer.size do
    match buffer[nextIndex] with
    | some completed =>
      IO.println (formatResult completed.name completed.result)
      summary := updateCounts summary completed.declName completed.result
      nextIndex := nextIndex + 1
    | none => break
  return (nextIndex, summary)

/-- Run parallelizable tests with bounded concurrency, then drain `serial := true` tests sequentially,
    preserving deterministic output and `--fail-fast` semantics across both phases. -/
unsafe def runTestsParallel (env : Environment) (opts : Options) (tests : Array TestEntry) (config : RunConfig) :
    IO TestSummary := do
  let parTests := tests.filter fun e => !e.config.serial
  let serTests := tests.filter fun e => e.config.serial

  let parTotal := parTests.size
  let workerCount := min parTotal config.jobs
  let mut summary := mkEmptySummary tests.size
  let mut completed : Array (Option CompletedTest) := Array.replicate parTotal none
  let mut nextToStart := 0
  let mut nextToPrint := 0
  let mut stopScheduling := false
  let mut active : List (Task (Except IO.Error CompletedTest)) := []

  while h : nextToStart < workerCount do
    let task ← spawnTestTask env opts nextToStart parTests[nextToStart]!
    active := task :: active
    nextToStart := nextToStart + 1

  while h : !active.isEmpty do
    let (taskResult, remaining) ←
      match active with
      | [] => unreachable!
      | head :: tail => IO.waitAny' (head :: tail)
    active := remaining

    let completedTest ← match taskResult with
      | .ok done => pure done
      | .error err =>
        pure {
          index := nextToPrint
          declName := parTests[nextToPrint]!.declName
          name := getTestName parTests[nextToPrint]!
          result := .failed 0 s!"unexpected task failure: {err}"
        }

    completed := completed.set! completedTest.index (some completedTest)
    let flushed ← flushCompleted completed nextToPrint summary
    nextToPrint := flushed.1
    summary := flushed.2

    if config.failFast then
      match completedTest.result with
      | .failed _ _ => stopScheduling := true
      | _ => pure ()

    if !stopScheduling && nextToStart < parTotal then
      let task ← spawnTestTask env opts nextToStart parTests[nextToStart]!
      active := task :: active
      nextToStart := nextToStart + 1

  while h : nextToStart < parTotal do
    let entry := parTests[nextToStart]!
    let result : TestResult := .skipped "fail-fast"
    IO.println (formatResult (getTestName entry) result)
    summary := updateCounts summary entry.declName result
    nextToStart := nextToStart + 1

  -- Phase 2: Drain `serial := true` tests sequentially (never overlapping with parallel phase)
  for entry in serTests do
    let name := getTestName entry
    let result ←
      if stopScheduling then
        pure <| .skipped "fail-fast"
      else
        runSingleTest env opts entry
    IO.println (formatResult name result)
    summary := updateCounts summary entry.declName result
    if config.failFast then
      match result with
      | .failed _ _ => stopScheduling := true
      | _ => pure ()

  return summary

/-! ## Structured CI Report Exporters (JUnit XML & JSON) -/

private def xmlEscape (s : String) : String := Id.run do
  let mut out := ""
  for c in s.toList do
    out := out ++ match c with
      | '&'  => "&amp;"
      | '<'  => "&lt;"
      | '>'  => "&gt;"
      | '"'  => "&quot;"
      | '\'' => "&apos;"
      | _    => String.singleton c
  return out

private def jsonEscape (s : String) : String := Id.run do
  let mut out := ""
  for c in s.toList do
    out := out ++ match c with
      | '\\' => "\\\\"
      | '"'  => "\\\""
      | '\n' => "\\n"
      | '\r' => "\\r"
      | '\t' => "\\t"
      | _    => String.singleton c
  return out

private def msToSecStr (ms : Nat) : String :=
  let sec := ms / 1000
  let rem := ms % 1000
  let pad := if rem < 10 then s!"00{rem}" else if rem < 100 then s!"0{rem}" else s!"{rem}"
  s!"{sec}.{pad}"

/-- Format a `TestSummary` as standard JUnit XML (consumed natively by GitHub Actions / GitLab / Jenkins). -/
def formatJunitXml (summary : TestSummary) (suiteName : String := "LeanTest") : String := Id.run do
  let mut out := "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\n"
  out := out ++ s!"<testsuite name=\"{xmlEscape suiteName}\" tests=\"{summary.total}\" failures=\"{summary.failed}\" skipped=\"{summary.skipped}\" time=\"{msToSecStr summary.duration}\">\n"
  for (declName, res) in summary.results do
    let nm := xmlEscape declName.toString
    match res with
    | .passed dur =>
      out := out ++ s!"  <testcase name=\"{nm}\" time=\"{msToSecStr dur}\"/>\n"
    | .failed dur msg =>
      out := out ++ s!"  <testcase name=\"{nm}\" time=\"{msToSecStr dur}\">\n"
      out := out ++ s!"    <failure message=\"{xmlEscape msg}\">{xmlEscape msg}</failure>\n"
      out := out ++ "  </testcase>\n"
    | .skipped reason =>
      out := out ++ s!"  <testcase name=\"{nm}\" time=\"0.000\">\n"
      out := out ++ s!"    <skipped message=\"{xmlEscape reason}\"/>\n"
      out := out ++ "  </testcase>\n"
  out := out ++ "</testsuite>\n"
  return out

/-- Format a `TestSummary` as compact JSON for CI telemetry & dashboards. -/
def formatJsonReport (summary : TestSummary) : String := Id.run do
  let mut items : Array String := Array.emptyWithCapacity summary.results.size
  for (declName, res) in summary.results do
    let nm := jsonEscape declName.toString
    let obj := match res with
      | .passed dur =>
        "{\"name\":\"" ++ nm ++ "\",\"status\":\"passed\",\"duration_ms\":" ++ toString dur ++ "}"
      | .failed dur msg =>
        "{\"name\":\"" ++ nm ++ "\",\"status\":\"failed\",\"duration_ms\":" ++ toString dur ++ ",\"error\":\"" ++ jsonEscape msg ++ "\"}"
      | .skipped reason =>
        "{\"name\":\"" ++ nm ++ "\",\"status\":\"skipped\",\"reason\":\"" ++ jsonEscape reason ++ "\"}"
    items := items.push obj
  let joined := String.intercalate "," items.toList
  "{\"total\":" ++ toString summary.total ++
  ",\"passed\":" ++ toString summary.passed ++
  ",\"failed\":" ++ toString summary.failed ++
  ",\"skipped\":" ++ toString summary.skipped ++
  ",\"duration_ms\":" ++ toString summary.duration ++
  ",\"tests\":[" ++ joined ++ "]}\n"

/-- Write optional JUnit XML and/or JSON reports configured in `RunConfig`. -/
def writeReports (config : RunConfig) (summary : TestSummary) : IO Unit := do
  if let some jp := config.junitPath then
    if let some parent := jp.parent then
      IO.FS.createDirAll parent
    IO.FS.writeFile jp (formatJunitXml summary)
  if let some gp := config.jsonPath then
    let txt := formatJsonReport summary
    if gp.toString == "-" then
      IO.print txt
    else
      if let some parent := gp.parent then
        IO.FS.createDirAll parent
      IO.FS.writeFile gp txt

/-- Format a single test entry line for `--list` dry-run inspection. -/
def formatListEntry (entry : TestEntry) : String :=
  let c := entry.config
  let suiteStr := match c.suite with | some s => s!" suite={s}" | none => ""
  let tagsStr := if c.tags.isEmpty then "" else s!" tags=[{String.intercalate "," c.tags.toList}]"
  let serStr := if c.serial then " serial" else ""
  let ignStr := if c.ignore then " ignored" else ""
  s!"{getTestName entry}  [cadence={c.cadence}{suiteStr}{tagsStr}{serStr}{ignStr}]"

/-- Run all tests and return a summary. -/
unsafe def runTests (env : Environment) (opts : Options) (config : RunConfig := {}) : IO TestSummary := do
  let allTests := getTests env
  let tests := prepareTests config allTests

  IO.println s!"Running {tests.size} tests...\n"

  let startTime ← IO.monoMsNow
  let summary ←
    if config.parallelEnabled then
      runTestsParallel env opts tests config
    else
      runTestsSequential env opts tests config

  let endTime ← IO.monoMsNow
  let duration := endTime - startTime

  let summary := { summary with duration := duration }

  IO.println (formatSummary summary)
  writeReports config summary

  return summary

/-- Run tests and return exit code:
    - `0`: all selected tests passed (or `--list` succeeded)
    - `1`: one or more tests failed (also returned by `--verify-failure-exit`)
    - `2`: zero tests matched when `requireNonEmpty` is active (and not `--allow-empty`) -/
unsafe def runTestsAndExit (env : Environment) (opts : Options) (config : RunConfig := {}) : IO UInt32 := do
  if config.verifyFailureExit then
    let sentinelName := `LeanTest.FailureControl.verifyFailureExit
    let res : TestResult := .failed 0 "intentional --verify-failure-exit sentinel"
    IO.println "Running 1 tests...\n"
    IO.println (formatResult sentinelName.toString res)
    let summary := updateCounts (mkEmptySummary 1) sentinelName res
    IO.println (formatSummary summary)
    writeReports config summary
    return 1

  let allTests := getTests env
  let tests := prepareTests config allTests

  if tests.isEmpty && config.requireNonEmpty && !config.allowEmpty then
    (← IO.getStderr).putStrLn "error: no tests matched the selected cadence/suite/tag/filter criteria (pass --allow-empty to permit 0/0)"
    return 2

  if config.listOnly then
    for t in tests do
      IO.println (formatListEntry t)
    IO.println s!"\nSelected {tests.size} test(s)."
    return 0

  let summary ← runTests env opts config
  return if summary.allPassed then 0 else 1

end LeanTest
