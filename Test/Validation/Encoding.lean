import Test.Helpers

/-! # Tests for `Vizagrams.Encoding`

The comparison with Vizagrams.jl is in `Test/Reference/Encodings.lean`. These tests cover
what Julia does not or does differently: missing values, booleans, a single category for
`size`, errors, and colors in the scaled data. -/

open DataTable Encodings Test

def isOk {α : Type} : Except String α → Bool
  | .ok _ => true
  | .error _ => false

/-! ## Missing values are left out of the inference (Julia fails on them) -/

def withMissing : Column := .of #[some 1.0, none, some 3.0]

#guard inferDatatype withMissing == .quantitative
#guard inferDatatype (.of #[some (1 : Int), none, some 3]) == .ordinal
#guard inferDomain withMissing .quantitative "foo" == .interval 1 3
#guard match inferScale withMissing "foo" { field := "" } with
  | .ok s => (s (.float 2)) == some (.float 0.5)
  | .error _ => false

/-! ## Booleans are nominal (Julia: quantitative) -/

def flags : Column := .of #[true, false, true]

#guard inferDatatype flags == .nominal
#guard inferDatatype (.of #[some true, none]) == .nominal
#guard inferDomain flags .nominal "x" == .values #[.bool false, .bool true]
-- on a 300-pixel axis: `false` at 75 and `true` at 225 (Julia: 17.6 and 282.4)
#guard match inferScale flags "x" { field := "" } with
  | .ok s => s (.bool false) == some (.float 75) && s (.bool true) == some (.float 225)
  | .error _ => false
-- the first two colors of the categorical palette, as for two strings, not the ends of a
-- gradient
#guard match inferScale flags "color" { field := "" },
    inferScale (.of #["a", "b"]) "color" { field := "" } with
  | .ok s, .ok t =>
    s (.bool false) == t (.string "a") && s (.bool true) == t (.string "b") &&
      s (.bool false) != s (.bool true)
  | _, _ => false
-- declared quantitative, they get Julia's linear scale (`false` = 0, `true` = 1)
#guard match inferScale flags "foo" { field := "", datatype := some .quantitative } with
  | .ok s => s (.bool false) == some (.float 0) && s (.bool true) == some (.float 1)
  | .error _ => false

/-! ## A single category for `size` gets size 6.5, the middle of 3 to 10 (Julia fails) -/

#guard match inferCodomain (.values #[.string "only"]) .nominal "size" (300, 300) with
  | .values vs => vs == #[.float 6.5]
  | _ => false
#guard linspace 3 10 1 == #[6.5]
#guard linspace 3 10 3 == #[3, 6.5, 10]
#guard linspace 3 10 0 == #[]

/-! ## Errors -/

def table : DataTable := .ofColumns! #[
  ("a", .of #[1.5, 2.5, 4.0]),
  ("b", .of #["x", "y", "x"])]

#guard !isOk (inferEncodings table #[("x", { field := "nope" })])
-- a linear scale with categories, or a categorical one with an interval
#guard !isOk (inferEncodings table #[("x", { field := "b", scaleType := some .linear })])
#guard !isOk (inferEncodings table
  #[("x", { field := "a", scaleType := some .categorical, domain := some (.interval 0 1) })])

/-! ## The scaled data -/

def scaled : DataTable :=
  match inferEncodings table #[("x", { field := "a" }), ("color", { field := "b" }),
      ("y", { field := "b", domain := some (.values #[.string "x"]) })] >>= (scaleData · table) with
  | .ok t => t
  | .error _ => DataTable.empty

-- one column per channel, named after it, in the order of the encodings (Fig. 4.12)
#guard scaled.columnNames == #["x", "color", "y"]
#guard scaled.dataType? "x" == some .float
-- colors are `#RRGGBB` strings, and read back as colors
#guard scaled.dataType? "color" == some .string
#guard (scaled.getColor? 0 "color").map Sty.Color.to_hex == (scaled.get? 0 "color").bind Value.toString?
#guard scaled.getColor? 0 "color" == scaled.getColor? 2 "color"
#guard scaled.getColor? 0 "color" != scaled.getColor? 1 "color"
-- a value outside a given categorical domain is missing
#guard scaled.get? 1 "y" == none
#guard (scaled.get? 0 "y").isSome
-- the scaled data is a dataset: it can be grouped by a channel
#guard (scaled.groupBy "color").map (·.size) == some 2

/-! ## Given scales -/

#guard match inferEncodings table #[("x", { field := "b", scale := some .identity })] with
  | .ok #[(_, e)] => e.datatype == .nominal && e.scale (.string "x") == some (.string "x")
  | _ => false
#guard match inferEncodings table
    #[("x", { field := "a", scale := some (.generic fun v => (number? v).map (.float <| · * 2)) })] with
  | .ok #[(_, e)] => e.scale (.float 2) == some (.float 4)
  | _ => false
