/-
Copyright (c) 2026 Vizagrams contributors. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.
-/

/-!
# Tick generation

Port of `generate_ticks_ext_wilkinson.jl` of Vizagrams.jl: the Extended Wilkinson algorithm
of Talbot, Lin and Hanrahan ("An Extension of Wilkinson's Algorithm for Positioning Tick
Labels on Axes", 2010), which chooses "nice" tick values for an axis. Vizagrams.jl's code
is based on the Python implementation in `ctplot` (`ctplot/ticks.py`).

Given a data range `[dmin, dmax]` and a desired number of ticks `m`, `wilk_ext` searches
for evenly spaced labels `lmin, lmin + lstep, …, lmax` maximizing a weighted score of four
criteria:

- *simplicity*: steps that are multiples of the "nice" numbers `Q` (earlier is nicer), and
  labels that include zero;
- *coverage*: the labels cover the data range closely;
- *density*: about `m` labels;
- *legibility*: constant (as in Vizagrams.jl).

`generate_tick_labels dmin dmax m` returns the tick values.
-/

namespace Ticks

/-- The integer mantissa and binary exponent of a finite float (`x = m · 2^e`). -/
private def float_parts (x : Float) : Int × Int :=
  let bits := x.toBits
  let sign : Int := if bits >>> 63 == 1 then -1 else 1
  let expBits := ((bits >>> 52) &&& 0x7FF).toNat
  let frac := (bits &&& 0xFFFFFFFFFFFFF).toNat
  if expBits == 0 then (sign * frac, -1074)
  else (sign * (frac + 2 ^ 52), (expBits : Int) - 1075)

/-- Whether the remainder of `x` divided by `y` is exactly zero, i.e. `rem(x, y) == 0` in
Julia (the floating-point remainder is exact, so this is `x / y ∈ ℤ` over the reals).
Computed with integers, since Lean has no `fmod` for `Float`. -/
def rem_is_zero (x y : Float) : Bool :=
  if y == 0 || x.isNaN || y.isNaN || x.isInf || y.isInf then false
  else if x == 0 then true
  else
    let (mx, ex) := float_parts x
    let (my, ey) := float_parts y
    -- x / y = mx / my · 2^(ex - ey)
    if ex ≥ ey then (mx * 2 ^ (ex - ey).toNat) % my == 0
    else mx % (my * 2 ^ (ey - ex).toNat) == 0

def coverage (dmin dmax lmin lmax : Float) : Float :=
  1.0 - 0.5 * ((dmax - lmax) ^ 2 + (dmin - lmin) ^ 2) / (0.1 * (dmax - dmin)) ^ 2

def coverage_max (dmin dmax span : Float) : Float :=
  let drange := dmax - dmin
  if span > drange then 1.0 - (0.5 * (span - drange)) ^ 2 / (0.1 * drange) ^ 2 else 1.0

def density (k m dmin dmax lmin lmax : Float) : Float :=
  let r := (k - 1.0) / (lmax - lmin)
  let rt := (m - 1.0) / (max lmax dmax - min lmin dmin)
  2.0 - max (r / rt) (rt / r)

def density_max (k m : Float) : Float :=
  if k ≥ m then 2.0 - (k - 1.0) / (m - 1.0) else 1.0

/-- The 1-based position of `q` in `Q` (`findfirst` in Julia). -/
private def position (q : Float) (Q : Array Float) : Option Nat :=
  (Q.findIdx? (· == q)).map (· + 1)

def simplicity (q : Float) (Q : Array Float) (j lmin lmax lstep : Float) : Float :=
  let n := Float.ofNat Q.size
  let i := Float.ofNat ((position q Q).getD 0)
  let v : Float :=
    if rem_is_zero lmin lstep ||
        (rem_is_zero (lstep - lmin) lstep && lmin ≤ 0 && lmax ≥ 0) then 1 else 0
  1 - (i - 1) / (n - 1) - j + v

def simplicity_max (q : Float) (Q : Array Float) (j : Float) : Float :=
  match position q Q with
  | none => 0
  | some i => 1 - (Float.ofNat i - 1) / (Float.ofNat Q.size - 1) - j + 1

def legibility (_lmin _lmax _lstep : Float) : Float := 1.0

def score (w : Array Float) (simplicity coverage density legibility : Float) : Float :=
  w[0]! * simplicity + w[1]! * coverage + w[2]! * density + w[3]! * legibility

/-- The labels chosen by `wilk_ext`: from `lmin` to `lmax` in steps of `lstep`, with the
search parameters (`j`, `q`, `k`) and score of the best candidate. -/
structure Labels where
  lmin : Float
  lmax : Float
  lstep : Float
  j : Float
  q : Float
  k : Float
  score : Float
deriving Repr, Inhabited

/-- Bound on each search loop. The loops of Vizagrams.jl are unbounded and stop when the
score bounds can no longer beat the best score; this bound is never reached for finite
inputs. -/
private def fuel : Nat := 10000

/--
The Extended Wilkinson search (`wilk_ext` in Vizagrams.jl), with the same defaults:

- `Q`: the "nice" numbers, nicest first;
- `onlyInside`: `0` lets the labels go beyond the data range or stay inside it; `> 0` keeps
  them inside; `< 0` makes them cover it;
- `w`: the weights of simplicity, coverage, density and legibility.

When `dmin ≥ dmax` or `m < 1` the result is the degenerate `(dmin, dmax, dmax - dmin, 1, 0,
2, 0)`, as in Vizagrams.jl.
-/
def wilk_ext (dmin dmax m : Float) (onlyInside : Int := 0)
    (Q : Array Float := #[1, 5, 2, 2.5, 4, 3]) (w : Array Float := #[0.2, 0.25, 0.5, 0.05]) :
    Labels := Id.run do
  if dmin ≥ dmax || m < 1 then
    return ⟨dmin, dmax, dmax - dmin, 1, 0, 2, 0⟩
  let mut best := -1.0
  let mut result : Labels := ⟨dmin, dmax, dmax - dmin, 1, 0, 2, 0⟩
  let mut j := 1.0
  let mut stop := false
  for _ in [0:fuel] do
    if stop then break
    for q in Q do
      let sm := simplicity_max q Q j
      if score w sm 1 1 1 < best then
        stop := true
        break
      let mut k := 2.0
      for _ in [0:fuel] do
        let dm := density_max k m
        if score w sm 1 dm 1 < best then break
        let delta := (dmax - dmin) / (k + 1.0) / j / q
        let mut z := Float.ceil (Float.log10 delta)
        for _ in [0:fuel] do
          let step := j * q * Float.pow 10.0 z
          let cm := coverage_max dmin dmax (step * (k - 1.0))
          if score w sm cm dm 1 < best then break
          let minStart := Float.floor (dmax / step) * j - (k - 1.0) * j
          let maxStart := Float.ceil (dmin / step) * j
          if minStart > maxStart then
            z := z + 1
            break
          -- `for start in min_start:max_start` (both are integers)
          let count := (maxStart - minStart).toUInt64.toNat + 1
          for i in [0:count] do
            let start := minStart + Float.ofNat i
            let lmin := start * (step / j)
            let lmax := lmin + step * (k - 1.0)
            let lstep := step
            let scr := score w (simplicity q Q j lmin lmax lstep) (coverage dmin dmax lmin lmax)
              (density k m dmin dmax lmin lmax) (legibility lmin lmax lstep)
            if scr > best &&
                (onlyInside ≤ 0 || (lmin ≥ dmin && lmax ≤ dmax)) &&
                (onlyInside ≥ 0 || (lmin ≤ dmin && lmax ≥ dmax)) then
              best := scr
              result := ⟨lmin, lmax, lstep, j, q, k, scr⟩
          z := z + 1
        k := k + 1
    j := j + 1
  return result

/--
Tick values for the data range `[dmin, dmax]` with about `m` ticks (`generate_tick_labels`
in Vizagrams.jl): `lmin, lmin + lstep, …, lmax` from `wilk_ext`, or just `lmin` when the
step is zero.
-/
def generate_tick_labels (dmin dmax m : Float) : Array Float :=
  let l := wilk_ext dmin dmax m
  if l.lstep == 0 then #[l.lmin]
  else
    let n := Float.round ((l.lmax - l.lmin) / l.lstep)
    if n < 0 then #[] else
    (Array.range (n.toUInt64.toNat + 1)).map fun i => l.lmin + Float.ofNat i * l.lstep

end Ticks
