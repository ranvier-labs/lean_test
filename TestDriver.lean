/-
Copyright (c) 2026 Christian Pehle. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.

# Test Driver
-/

import LeanTest
import Test.Basic
import Test.CadenceAndCli

unsafe def main (args : List String) : IO UInt32 :=
  LeanTest.runCli #[`Test.Basic, `Test.CadenceAndCli] args
