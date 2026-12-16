/-
Copyright (c) 2026 Christian Pehle. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.

# Test Attributes for LeanTest

Defines `@[test ...]`, `@[test_ignore]`, `@[test_should_error]`, and `@[test_serial]`
using Lean 4's official `registerParametricAttribute` + `registerTagAttribute` APIs
so all metadata (cadence, suite, tags, serial flag, error pattern, timeout) persists
cleanly across async elaboration and `.olean` imports with **zero global keyword pollution**!

Supported `@[test ...]` syntax (all options optional, comma- or space-separated):
```lean
@[test]
@[test serial]
@[test cadence := pr, suite := "e2e", tag := "c99"]
@[test cadence := nightly, suite := "stress", tags := ["long", "disk"]]
@[test should_error, error := "invalid magic"]
@[test name := "custom label", timeout := 5000]
```
-/

import Lean
import LeanTest.Basic

namespace LeanTest

open Lean

/-- Return true exactly when a declaration type is `IO Unit`. -/
def isValidTestType (type : Expr) : Bool :=
  if type.isAppOfArity ``IO 1 then
    type.appArg!.isConstOf ``Unit
  else
    false

/-- Validate that a declaration has the correct type for a test (`IO Unit`). -/
def validateTestType (env : Environment) (declName : Name) : AttrM Unit := do
  let some info := env.find? declName
    | throwError "unknown declaration '{declName}'"
  let type := info.type
  unless isValidTestType type do
    throwError "@[test] function must have type 'IO Unit', got {type}"

/-- Zero-keyword-pollution syntax category for optional clauses inside `@[test ...]`. -/
declare_syntax_cat leanTestOpt

syntax ident ":=" ident : leanTestOpt
syntax ident ":=" str : leanTestOpt
syntax ident ":=" num : leanTestOpt
syntax ident ":=" "[" str,* "]" : leanTestOpt
syntax ident : leanTestOpt

/-- Parametric `@[test ...]` attribute syntax (plain `@[test]` has 0 options). -/
syntax (name := testAttrSyntax) "test" (leanTestOpt ","?)* : attr

private def parseTestOpt (cfg : TestConfig) (stx : Syntax) : AttrM TestConfig := do
  match stx with
  | `(leanTestOpt| $k:ident := $v:ident) =>
    match k.getId.toString with
    | "cadence" =>
      let raw := v.getId.toString
      match Cadence.parse? raw with
      | some c => pure { cfg with cadence := c }
      | none   => throwErrorAt v "unknown LeanTest cadence '{raw}' (expected fast, pr, nightly, or manual)"
    | other =>
      throwErrorAt k "unknown @[test] identifier option '{other}' (expected cadence := fast|pr|nightly|manual)"
  | `(leanTestOpt| $k:ident := $s:str) =>
    match k.getId.toString with
    | "suite" => pure { cfg with suite := some s.getString }
    | "tag"   =>
      let t := s.getString
      let tags' := if cfg.tags.contains t then cfg.tags else cfg.tags.push t
      pure { cfg with tags := tags' }
    | "name"  => pure { cfg with name := some s.getString }
    | "error" => pure { cfg with shouldError := true, errorPattern := some s.getString }
    | other   =>
      throwErrorAt k "unknown @[test] string option '{other}' (expected suite, tag, name, or error)"
  | `(leanTestOpt| $k:ident := $n:num) =>
    match k.getId.toString with
    | "timeout" => pure { cfg with timeoutMs := some n.getNat }
    | other     => throwErrorAt k "unknown @[test] numeric option '{other}' (expected timeout := <ms>)"
  | `(leanTestOpt| $k:ident := [ $ss:str,* ]) =>
    match k.getId.toString with
    | "tags" =>
      let mut tags' := cfg.tags
      for s in ss.getElems do
        let t := s.getString
        if !tags'.contains t then tags' := tags'.push t
      pure { cfg with tags := tags' }
    | other => throwErrorAt k "unknown @[test] list option '{other}' (expected tags := [...])"
  | `(leanTestOpt| $flag:ident) =>
    match flag.getId.toString with
    | "serial"       => pure { cfg with serial := true }
    | "ignore"       => pure { cfg with ignore := true }
    | "should_error" => pure { cfg with shouldError := true }
    | other          =>
      throwErrorAt flag "unknown @[test] flag '{other}' (expected serial, ignore, or should_error)"
  | other =>
    throwErrorAt other "unsupported @[test] option: {other}"

/-- The `@[test ...]` parametric attribute storing `TestConfig` per declaration. -/
initialize testAttr : ParametricAttribute TestConfig ←
  registerParametricAttribute {
    name := `testAttrSyntax
    descr := "Mark a function as a LeanTest test (with optional cadence, suite, tags, serial, ignore, should_error)"
    getParam := fun declName stx => do
      let env ← getEnv
      validateTestType env declName
      let mut cfg : TestConfig := {}
      if stx.getNumArgs >= 2 then
        for item in stx[1].getArgs do
          if item.getNumArgs >= 1 then
            cfg ← parseTestOpt cfg item[0]
      return cfg
  }

/-- The `@[test_ignore]` attribute marks a test to be skipped by default (run with `--ignored`). -/
initialize testIgnoreAttr : TagAttribute ←
  registerTagAttribute `test_ignore "Mark a test to be skipped by default" (fun declName => do
    let env ← getEnv
    validateTestType env declName
  )

/-- The `@[test_should_error]` attribute marks a test that is expected to throw an error. -/
initialize testShouldErrorAttr : TagAttribute ←
  registerTagAttribute `test_should_error "Mark a test as expected to throw an error" (fun declName => do
    let env ← getEnv
    validateTestType env declName
  )

/-- The `@[test_serial]` attribute marks a test as non-parallelizable under `-j N`. -/
initialize testSerialAttr : TagAttribute ←
  registerTagAttribute `test_serial "Mark a test to run serially even under --jobs N" (fun declName => do
    let env ← getEnv
    validateTestType env declName
  )

/-- Get all registered tests from the environment, merging `@[test ...]` with legacy
    `@[test_ignore]`, `@[test_should_error]`, and `@[test_serial]` attributes. -/
def getTests (env : Environment) : Array TestEntry := Id.run do
  let mut byName : NameMap TestConfig := {}
  let addCfg (m : NameMap TestConfig) (declName : Name) (cfg : TestConfig) : NameMap TestConfig :=
    match m.find? declName with
    | some prev => m.insert declName (TestConfig.merge prev cfg)
    | none      => m.insert declName cfg

  byName := env.constants.map₁.fold (init := byName) fun m declName _ =>
    let m := match testAttr.getParam? env declName with
      | some cfg => addCfg m declName cfg
      | none     => m
    let m := if testIgnoreAttr.hasTag env declName then addCfg m declName { ignore := true } else m
    let m := if testShouldErrorAttr.hasTag env declName then addCfg m declName { shouldError := true } else m
    if testSerialAttr.hasTag env declName then addCfg m declName { serial := true } else m

  let mut tests : Array TestEntry := #[]
  for (declName, cfg) in byName.toList do
    tests := tests.push { declName, config := cfg }
  return tests

end LeanTest
