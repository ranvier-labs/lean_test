/-
Copyright (c) 2026 Christian Pehle. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.

# Cadence, Suite, Tag, Serial, Sharding & Report Tests
-/

import LeanTest

namespace Test.CadenceAndCli

open LeanTest

@[test cadence := fast, suite := "unit", tag := "cadence"]
def testCadenceHierarchy : IO Unit := do
  assertTrue (Cadence.includedIn .fast .fast)
  assertTrue (Cadence.includedIn .fast .pr)
  assertTrue (Cadence.includedIn .pr .pr)
  assertFalse (Cadence.includedIn .pr .fast)
  assertFalse (Cadence.includedIn .nightly .pr)
  assertTrue (Cadence.includedIn .nightly .nightly)
  assertTrue (Cadence.includedIn .manual .manual)
  assertEqual (Cadence.parse? "fast") (some .fast)
  assertEqual (Cadence.parse? "PR") (some .pr)
  assertEqual (Cadence.parse? "nightly") (some .nightly)
  assertEqual (Cadence.parse? "all") (some .manual)
  assertEqual (Cadence.parse? "bogus") none

@[test cadence := fast, suite := "unit", tags := ["shard", "filter"]]
def testPrepareTestsCadenceSuiteTagAndSharding : IO Unit := do
  let entries : Array TestEntry := #[
    { declName := `A.fastUnit,   config := { cadence := .fast,    suite := some "unit",   tags := #["core"] } },
    { declName := `B.prE2e,      config := { cadence := .pr,      suite := some "e2e",    tags := #["c99", "ipc"] } },
    { declName := `C.nightlyStr, config := { cadence := .nightly, suite := some "stress", tags := #["long", "ipc"] } },
    { declName := `D.manualExp,  config := { cadence := .manual,  suite := some "manual", tags := #["exp"] } },
    { declName := `E.ignored,    config := { ignore := true,      suite := some "unit" } }
  ]

  -- Default (fast) includes only fast non-ignored tests
  let rFast := prepareTests {} entries
  assertEqual (rFast.map (·.declName)) #[`A.fastUnit]

  -- `--cadence pr` includes fast + pr
  let rPr := prepareTests { cadence := some .pr } entries
  assertEqual (rPr.map (·.declName)) #[`A.fastUnit, `B.prE2e]

  -- `--cadence nightly` includes fast + pr + nightly
  let rNight := prepareTests { cadence := some .nightly } entries
  assertEqual (rNight.map (·.declName)) #[`A.fastUnit, `B.prE2e, `C.nightlyStr]

  -- `--suite stress` selects stress tests directly without requiring `--cadence nightly`
  let rStress := prepareTests { suites := #["stress"] } entries
  assertEqual (rStress.map (·.declName)) #[`C.nightlyStr]

  -- `--tag ipc --exclude-tag long` keeps only `B.prE2e`
  let rTag := prepareTests { includeTags := #["ipc"], excludeTags := #["long"] } entries
  assertEqual (rTag.map (·.declName)) #[`B.prE2e]

  -- `--skip` excludes matching patterns
  let rSkip := prepareTests { cadence := some .nightly, skips := #["E2e"] } entries
  assertEqual (rSkip.map (·.declName)) #[`A.fastUnit, `C.nightlyStr]

  -- Deterministic sharding: shards 1/2 and 2/2 partition all 3 nightly tests disjointly!
  let s1 := prepareTests { cadence := some .nightly, shard := some { index := 1, total := 2 } } entries
  let s2 := prepareTests { cadence := some .nightly, shard := some { index := 2, total := 2 } } entries
  assertEqual (s1.size + s2.size) 3
  assertEqual (ShardSpec.parse? "2/4") (some { index := 2, total := 4 })
  assertEqual (ShardSpec.parse? "5/4") none
  assertEqual (ShardSpec.parse? "0/4") none

@[test cadence := fast, suite := "unit", tag := "reports"]
def testJunitAndJsonReports : IO Unit := do
  let s0 := mkEmptySummary 3
  let s1 := updateCounts s0 `Pkg.passTest (.passed 12)
  let s2 := updateCounts s1 `Pkg.failTest (.failed 5 "expected 1 < 0")
  let s3 := updateCounts s2 `Pkg.skipTest (.skipped "fail-fast")
  let summary := { s3 with duration := 17 }

  let xml := formatJunitXml summary "TestSuite"
  assertTrue (hasSubstr xml "tests=\"3\"")
  assertTrue (hasSubstr xml "failures=\"1\"")
  assertTrue (hasSubstr xml "skipped=\"1\"")
  assertTrue (hasSubstr xml "expected 1 &lt; 0")

  let js := formatJsonReport summary
  assertTrue (hasSubstr js "\"total\":3")
  assertTrue (hasSubstr js "\"passed\":1")
  assertTrue (hasSubstr js "\"failed\":1")
  assertTrue (hasSubstr js "\"status\":\"failed\"")

@[test should_error, error := "needle_42"]
def testParametricShouldErrorPattern : IO Unit := do
  throw <| IO.userError "failure containing needle_42 inside message"

@[test cadence := pr, suite := "e2e", tag := "smoke"]
def testPrCadenceSmoke : IO Unit := do
  assertEqual (6 * 7) 42

@[test cadence := nightly, suite := "stress", tags := ["heavy", "long"]]
def testNightlyCadenceSample : IO Unit := do
  assertTrue (1000 > 999)

private initialize serialInFlight : IO.Ref Nat ← IO.mkRef 0

@[test serial, suite := "unit", tag := "serial"]
def testSerialOne : IO Unit := do
  let before ← serialInFlight.modifyGet fun n => (n, n + 1)
  assertEqual before 0 "serial test overlapped with another serial test!"
  IO.sleep 15
  serialInFlight.modify (· - 1)

@[test serial, suite := "unit", tag := "serial"]
def testSerialTwo : IO Unit := do
  let before ← serialInFlight.modifyGet fun n => (n, n + 1)
  assertEqual before 0 "serial test overlapped with another serial test!"
  IO.sleep 15
  serialInFlight.modify (· - 1)

end Test.CadenceAndCli
