/-
Copyright (c) 2026 Vizagrams contributors. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.
-/
import Test.Reference.Helpers

/-!
# Helpers for the encoding references (`Encodings.lean`, from `encodings.jl`)
-/

namespace Test.Reference

open DataTable Encodings

/-- Equal values, floats up to `close`. -/
def valueClose : Option Value → Option Value → Bool
  | some (.float a), some (.float b) => close a b
  | a, b => a == b

def pairClose (p q : Float × Float) : Bool := close p.1 q.1 && close p.2 q.2

/-- The scale inferred for `channel` on `c` (frame 300 × 200, in the given coordinates), applied to each value of `c`,
gives `outs`. -/
def scaleMatches (c : Column) (channel : String) (outs : Array (Option Value))
    (coordinate : Option Coordinate := none) : Bool :=
  match inferScale c channel { field := "" } (300, 200) coordinate with
  | .ok s =>
    let got := c.values.map (·.bind s)
    got.size == outs.size && (got.zip outs).all fun (u, v) => valueClose u v
  | .error _ => false

/-- `inferEncodings` on `data` for one channel gives the level `dt`, and `scaleData` gives the
column `outs` for that channel. -/
def encodingMatches (data : DataTable) (channel : String) (pe : PartialEncoding) (dt : Measure)
    (outs : Array (Option Value)) : Bool :=
  match inferEncodings data #[(channel, pe)] with
  | .ok encs =>
    match encs[0]?, scaleData encs data with
    | some (_, e), .ok scaled =>
      e.datatype == dt &&
      match scaled.column? channel with
      | some col =>
        let got := col.values
        got.size == outs.size && (got.zip outs).all fun (u, v) => valueClose u v
      | none => false
    | _, _ => false
  | .error _ => false

end Test.Reference
