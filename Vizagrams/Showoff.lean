/-
Copyright (c) 2026 Vizagrams contributors. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.
-/

/-!
# Formatting numbers for tick labels

Port of the floating-point part of Showoff.jl (`showoff`), which Vizagrams.jl uses to write
the labels of axis ticks and legends. All the labels of an axis get the same number of
decimals, the fewest that tell them apart:

| values | labels |
|---|---|
| `0, 0.25, 0.5, 0.75, 1` | `0.00, 0.25, 0.50, 0.75, 1.00` |
| `10, 20, 30` | `10, 20, 30` |
| `-1.5, 0, 1.5` | `-1.5, 0.0, 1.5` |
| `0, 50000, 100000` | `0, 5.0×10⁴, 1.0×10⁵` |

**Number of decimals.** For each value, Showoff.jl takes the shortest decimal that reads back
as the same 32-bit float (Ryu's `reduce_shortest`) and looks at the power of ten of its last
digit: `0.25` is `25 × 10⁻²`, `30` is `3 × 10¹`. The number of decimals is minus the smallest
of these powers (never negative, and at most 16 more than the largest power). Rounding to 32
bits first drops the noise of 64-bit arithmetic: `0.30000000000000004` reads as `0.3`.

**Scientific notation** is used when the range of the values (largest minus smallest) is above
`10⁴` or below `10⁻⁴`. Each label is a mantissa with a power of ten (`5.0×10⁴`); the mantissas
get the same number of decimals by the rule above, plus one. Zero is written `0`.

The digits are computed with exact integer arithmetic on the binary value of the floats, as
Julia's `Ryu.writefixed` and `Ryu.writeexp` do (ties go to the even digit: `0.125` with two
decimals is `0.12`).

| Showoff.jl | Lean |
|---|---|
| `showoff(xs)` | `showoff xs` |
| `showoff(xs, :plain)`, `:scientific`, `:engineering` | `showoff xs .plain`, `.scientific`, `.engineering` |

Showoff.jl also formats dates and, for other types, falls back to Julia's `show`; these are
not ported (dates: issue #54). An empty array gives no labels (Showoff.jl throws an error).
-/

namespace Showoff

/-- The notation of the labels: `auto` chooses `plain` or `scientific` from the range. -/
inductive Format where
  | auto | plain | scientific | engineering
deriving Repr, BEq, Inhabited

/-- `x` is neither infinite nor NaN. -/
def is_finite (x : Float) : Bool := !x.isNaN && !x.isInf

/-- The sign and exact value of a finite 64-bit float: `|x| = m · 2^e`. -/
def float_parts (x : Float) : Bool × Nat × Int :=
  let bits := x.toBits
  let neg := bits >>> 63 == 1
  let e := ((bits >>> 52) &&& 0x7FF).toNat
  let f := (bits &&& 0xFFFFFFFFFFFFF).toNat
  if e == 0 then (neg, f, -1074) else (neg, f + 2 ^ 52, (e : Int) - 1075)

/-- `m · 2^e · 10^k` as a fraction `(numerator, denominator)` of natural numbers. -/
def scaled (m : Nat) (e k : Int) : Nat × Nat :=
  (m * 2 ^ e.toNat * 10 ^ k.toNat, 2 ^ (-e).toNat * 10 ^ (-k).toNat)

/-- `num / den` rounded to the nearest integer, ties to the even one. -/
def round_half_even (num den : Nat) : Nat :=
  let q := num / den
  let r := num % den
  if 2 * r > den then q + 1
  else if 2 * r < den then q
  else if q % 2 == 0 then q else q + 1

/-- `floor x` as an integer, for a finite float. -/
def floor_int (x : Float) : Int :=
  let f := x.floor
  if f < 0 then -(((-f).toUInt64.toNat : Nat) : Int) else (f.toUInt64.toNat : Int)

/-- `Ryu.writefixed(x, precision)`: `x` with exactly `precision` decimals, correctly rounded
(ties to even). Negative numbers, `-0.0` included, start with `-`. -/
def writefixed (x : Float) (precision : Nat) : String :=
  let (neg, m, e) := float_parts x
  let (num, den) := scaled m e precision
  let digits := toString (round_half_even num den)
  let digits := "".pushn '0' (precision + 1 - digits.length) ++ digits
  let body :=
    if precision == 0 then digits
    else
      let k := digits.length - precision
      (digits.take k).toString ++ "." ++ (digits.drop k).toString
  (if neg then "-" else "") ++ body

/-- `Ryu.writeexp(x, precision)`: `x` as `d.ddd` (with `precision` decimals) times a power
of ten, written `e+05`, `e-07`, `e+100`; correctly rounded (ties to even). -/
def writeexp (x : Float) (precision : Nat) : String :=
  let (neg, m, e) := float_parts x
  let sign := if neg then "-" else ""
  let mantissa (digits : String) :=
    if precision == 0 then digits
    else (digits.take 1).toString ++ "." ++ (digits.drop 1).toString
  let expo (p : Int) :=
    let s := toString p.natAbs
    (if p < 0 then "e-" else "e+") ++ "".pushn '0' (2 - s.length) ++ s
  if m == 0 then sign ++ mantissa ("".pushn '0' (precision + 1)) ++ expo 0
  else
    -- the power of ten of the leading digit: `10^p ≤ |x| < 10^(p+1)`
    let p0 := floor_int (Float.log10 x.abs)
    let p :=
      let (n, d) := scaled m e (-p0)
      if n < d then p0 - 1 else if n ≥ 10 * d then p0 + 1 else p0
    let (num, den) := scaled m e ((precision : Int) - p)
    let n := round_half_even num den
    let (n, p) := if n ≥ 10 ^ (precision + 1) then (n / 10, p + 1) else (n, p)
    sign ++ mantissa (toString n) ++ expo p

/-- The power of ten of the last digit of the shortest decimal that reads back as the 32-bit
float nearest to `y` (the exponent of Ryu's `reduce_shortest(Float32(y))`): `-2` for `0.25`,
`1` for `30`, `-1` for `0.30000000000000004`. It is the largest `k` such that a multiple of
`10^k` rounds to that float. -/
def shortest_exponent32 (y : Float) : Int :=
  let b := y.toFloat32.toBits
  let e := ((b >>> 23) &&& 0xFF).toNat
  let f := (b &&& 0x7FFFFF).toNat
  if e == 0xFF || (e == 0 && f == 0) then 0
  else
    let (mant, ex) : Nat × Int := if e == 0 then (f, -149) else (f + 2 ^ 23, (e : Int) - 150)
    -- the floats that round to this one lie in `[lo, hi] · 2^(ex-2)`; the bounds belong to
    -- the interval when the mantissa is even (round half to even)
    let lo := 4 * mant - (if f == 0 && e > 1 then 1 else 2)
    let hi := 4 * mant + 2
    let incl := mant % 2 == 0
    let E := ex - 2
    let fits (k : Int) : Bool :=
      let loN := lo * 2 ^ E.toNat * 10 ^ (-k).toNat
      let hiN := hi * 2 ^ E.toNat * 10 ^ (-k).toNat
      let step := 10 ^ k.toNat * 2 ^ (-E).toNat
      if incl then
        let d := (loN + step - 1) / step
        d * step ≤ hiN
      else
        let d := loN / step + 1
        d * step < hiN
    let start := floor_int (Float.log10 y.toFloat32.toFloat.abs) + 2
    let rec go : Nat → Int → Int
      | 0, k => k
      | fuel + 1, k => if fits k then k else go fuel (k - 1)
    go 400 start

/-- Showoff.jl's `plain_precision_heuristic`: the number of decimals that writes all the
finite values with their shortest digits (see the module documentation). -/
def plain_precision_heuristic (xs : Array Float) : Nat :=
  let big : Int := 2 ^ 62
  let (e10min, e10max) := (xs.filter is_finite).foldl (init := (big, -big))
    fun (e10min, e10max) y =>
      let e10 := if y.abs ≤ 1e-16 then min e10min 0 else shortest_exponent32 y
      (min e10min e10, max e10max e10)
  (max 0 (min (-e10min) (-e10max + 16))).toNat

/-- `round(y, sigdigits = 15)`, for a positive `y`. -/
private def round_sigdigits15 (y : Float) : Float :=
  let d := 14 - Float.floor (Float.log10 y)
  if d ≥ 0 then (y * Float.pow 10 d).round / Float.pow 10 d
  else (y / Float.pow 10 (-d)).round * Float.pow 10 (-d)

/-- Showoff.jl's `scientific_precision_heuristic`: the number of decimals of the mantissas,
one more than `plain_precision_heuristic` gives for them. -/
def scientific_precision_heuristic (xs : Array Float) : Nat :=
  let ys := (xs.filter is_finite).map fun x =>
    if x == 0 then 0
    else
      let z := Float.log10 x.abs
      round_sigdigits15 (Float.pow 10 (z - z.floor))
  plain_precision_heuristic ys + 1

/-- `x` with `precision` decimals; `∞`, `-∞` and `NaN` for the special values. -/
def format_fixed (x : Float) (precision : Nat) : String :=
  if x.isNaN then "NaN"
  else if x.isInf then (if x > 0 then "∞" else "-∞")
  else writefixed x precision

private def superscript (c : Char) : Char :=
  match c with
  | '0' => '⁰' | '1' => '¹' | '2' => '²' | '3' => '³' | '4' => '⁴'
  | '5' => '⁵' | '6' => '⁶' | '7' => '⁷' | '8' => '⁸' | '9' => '⁹'
  | '-' => '⁻' | c => c

/-- Showoff.jl's `get_engineering_string`: the mantissa and power of ten of `x` with the power
moved to a multiple of three (`1.2334e5` becomes `123.34` and `3`). -/
def engineering_string (x : Float) (precision : Nat) : String × Int :=
  let s := writeexp x precision
  let parts := s.splitOn "e"
  let base := parts[0]!
  let power := (parts[1]!.replace "+" "").toInt!
  let move : Nat := if power ≥ 0 then (power % 3).toNat else 3 - (power.natAbs % 3)
  let negComp := if base.startsWith "-" then 1 else 0
  let (out, _) := base.toList.foldl (init := ("", 1)) fun (out, i) c =>
    let out := if c != '.' then out.push c else out
    let out := if i == 2 + move + negComp then out.push '.' else out
    (out, i + 1)
  (out, power - move)

/-- Showoff.jl's `format_fixed_scientific`: `x` as `d.dd×10ⁿ`, with `precision` decimals;
`0` for zero. With `engineering`, the power is a multiple of three. -/
def format_fixed_scientific (x : Float) (precision : Nat) (engineering : Bool) : String :=
  if x == 0 then "0"
  else if x.isInf then (if x > 0 then "∞" else "-∞")
  else if x.isNaN then "NaN"
  else
    let (base, power) :=
      if engineering then
        let (b, p) := engineering_string x precision
        let ps := toString p.natAbs
        (b, (if p < 0 then "-" else "+") ++ "".pushn '0' (2 - ps.length) ++ ps)
      else
        let parts := (writeexp x precision).splitOn "e"
        (parts[0]!, parts[1]!)
    let sign := if power.startsWith "-" then "⁻" else ""
    let digits := (power.toList.dropWhile fun c => !('1' ≤ c && c ≤ '9'))
    let sup := if digits.isEmpty then "⁰"
      else String.ofList (digits.filter (fun c => '0' ≤ c && c ≤ '9') |>.map superscript)
    base ++ "×10" ++ sign ++ sup

/-- Julia's `show` of a float that is not finite. -/
private def show_nonfinite (x : Float) : String :=
  if x.isNaN then "NaN" else if x > 0 then "Inf" else "-Inf"

/-- Tick labels for `xs`, all with the same number of decimals (Showoff.jl's `showoff`).
Infinite values are written `∞` and `-∞`; the range ignores them and NaN. -/
def showoff (xs : Array Float) (format : Format := .auto) : Array String :=
  let finite := xs.filter is_finite
  match finite[0]? with
  | none => xs.map show_nonfinite
  | some first =>
    let xmin := finite.foldl min first
    let xmax := finite.foldl max first
    let format :=
      if format == .auto then
        if xmax != xmin && (Float.log10 (xmax - xmin)).abs > 4 then Format.scientific
        else .plain
      else format
    match format with
    | .scientific | .engineering =>
      let p := scientific_precision_heuristic xs
      xs.map (format_fixed_scientific · p (format == .engineering))
    | _ =>
      let p := plain_precision_heuristic xs
      xs.map (format_fixed · p)

end Showoff
