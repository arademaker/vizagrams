/-
Copyright (c) 2026 Vizagrams contributors. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.
-/
import Vizagrams.ColorSchemes

/-!
# Scales

Port of `scales/scales.jl` and `scales/binscale.jl` of Vizagrams.jl. A scale maps data
values to visual values (thesis §4.7.1). In Julia one `Linear` or `Categorical` type covers
numbers and colors, chosen at run time by the type of the codomain. Here each case is its own
typed scale, so that a scale is just a function:

| Vizagrams.jl | Lean |
|---|---|
| `Linear(domain, codomain::Tuple{Real,Real})` | `Linear` |
| `Linear(domain, codomain::Symbol)` (scheme) | `LinearColor` with a `ColorScheme` |
| `Linear(domain, codomain::Tuple{Symbol,Symbol})` | `LinearColor.between` |
| `Categorical(domain, codomain::Tuple{Real,Real})` | `Categorical` |
| `Categorical(domain, codomain::Vector)` | `CategoricalTo` |
| `Categorical(domain, codomain::Symbol)` (scheme) | `CategoricalColor` |
| `Categorical(domain, codomain::Tuple{Symbol,Symbol})` | `CategoricalColor.between` |
| `IdScale`, `GenericScale` | `IdScale`, `GenericScale` |
| `BinScale` | `BinScale` |

Values outside a categorical domain give `none` (Julia: `nothing`, or the transparent color
`#00000000` for color scales).
-/

namespace Scales

open Sty

/-! ### Color interpolation (ColorSchemes.jl) -/

/-- `w · c₁ + (1 - w) · c₂`, component-wise in RGB and alpha (`weighted_color_mean` in
Colors.jl). -/
def mix (w : Float) (c₁ c₂ : Color) : Color :=
  let m (x y : Float) := w * x + (1 - w) * y
  ⟨m c₁.r c₂.r, m c₁.g c₂.g, m c₁.b c₂.b, m c₁.a c₂.a⟩

/-- The color of `x` in the scheme, with `range` mapped onto the whole scheme and values
outside it clamped; between two colors of the scheme the result is interpolated in RGB
(`get(cs, x, range)` in ColorSchemes.jl). -/
def ColorScheme.get (cs : ColorScheme) (x : Float) (range : Float × Float) : Color :=
  let (lo, hi) := if range.2 - range.1 != 0 then range else (0, 1)
  let n := cs.colors.size
  if n == 0 then .rgb 0 0 0 else
  let scaleby := Float.ofNat (n - 1) / (hi - lo)
  let xclamp := max lo (min hi x)
  let beforeFp := (xclamp - lo) * scaleby + 1
  let before := Float.floor beforeFp
  let b := before.toUInt64.toNat
  let a := min (b + 1) n
  let cpt := beforeFp - before
  mix (1 - cpt) cs.colors[b - 1]! cs.colors[a - 1]!

/-- An 8-bit color (components rounded to multiples of 1/255, half to even). -/
private def quantize (c : Color) : Color :=
  match Color.of_hex? c.to_hex with
  | some q => q
  | none => c

/-- `n` colors evenly spaced in RGB from `c₁` to `c₂`, rounded to 8 bits
(`range(c₁, c₂; length = n)` in Colors.jl, for colors given by name or hex, which are 8-bit). -/
def ColorScheme.between (c₁ c₂ : Color) (n : Nat) : ColorScheme where
  name := s!"{c₁.to_hex}-{c₂.to_hex}"
  colors := (Array.range n).map fun i =>
    let t := if n ≤ 1 then 0 else Float.ofNat i / Float.ofNat (n - 1)
    quantize (mix (1 - t) c₁ c₂)

/-! ### Linear scales -/

/-- Linear map from `domain` onto `codomain` (`Linear` in Vizagrams.jl). Values outside the
domain are extrapolated; a one-point domain maps everything to `codomain.1`. -/
structure Linear where
  domain : Float × Float := (0, 100)
  codomain : Float × Float := (0, 100)
deriving Repr, Inhabited

def Linear.apply (s : Linear) (x : Float) : Float :=
  let dspan := s.domain.2 - s.domain.1
  if dspan == 0 then s.codomain.1
  else s.codomain.1 + ((x - s.domain.1) / dspan) * (s.codomain.2 - s.codomain.1)

/-- The inverse map (`inverse(scale::Linear, y)`): the linear scale from the codomain back
to the domain. Vizagrams.jl's version returns `scale(y)` instead (see `DEVIATIONS.md`). -/
def Linear.inverse (s : Linear) (y : Float) : Float :=
  Linear.apply { domain := s.codomain, codomain := s.domain } y

instance : CoeFun Linear (fun _ => Float → Float) := ⟨Linear.apply⟩

/-- Linear map from `domain` onto a color scheme (`Linear(domain, :scheme)`). -/
structure LinearColor where
  domain : Float × Float
  codomain : ColorScheme
deriving Repr, Inhabited

def LinearColor.apply (s : LinearColor) (x : Float) : Color := s.codomain.get x s.domain

/-- Linear map from `domain` onto the colors between `c₁` and `c₂`
(`Linear(domain, (c₁, c₂))`: a scheme of 100 colors). -/
def LinearColor.between (domain : Float × Float) (c₁ c₂ : Color) : LinearColor :=
  { domain, codomain := ColorScheme.between c₁ c₂ 100 }

instance : CoeFun LinearColor (fun _ => Float → Color) := ⟨LinearColor.apply⟩

/-! ### Categorical scales -/

/-- The 1-based position of `x` in `domain` (`findfirst`). -/
private def index_of {α : Type} [BEq α] (domain : Array α) (x : α) : Option Nat :=
  (domain.findIdx? (· == x)).map (· + 1)

/-- Categories evenly spaced over `codomain`, in the order of `domain` (`Categorical(domain,
(a, b))`). A single category goes to the middle. -/
structure Categorical (α : Type) where
  domain : Array α
  codomain : Float × Float := (0, 100)
deriving Repr, Inhabited

def Categorical.apply {α : Type} [BEq α] (s : Categorical α) (x : α) : Option Float := do
  let i ← index_of s.domain x
  let n := s.domain.size
  let (a, b) := s.codomain
  if n == 1 then return (a + b) / 2
  return a + Float.ofNat (i - 1) * (b - a) / Float.ofNat (n - 1)

instance {α : Type} [BEq α] : CoeFun (Categorical α) (fun _ => α → Option Float) :=
  ⟨Categorical.apply⟩

/-- The `i`-th category goes to the `i`-th value (`Categorical(domain, values::Vector)`). -/
structure CategoricalTo (α β : Type) where
  domain : Array α
  codomain : Array β
deriving Repr, Inhabited

def CategoricalTo.apply {α β : Type} [BEq α] (s : CategoricalTo α β) (x : α) : Option β := do
  let i ← index_of s.domain x
  s.codomain[i - 1]?

instance {α β : Type} [BEq α] : CoeFun (CategoricalTo α β) (fun _ => α → Option β) :=
  ⟨CategoricalTo.apply⟩

/-- The `i`-th category goes to the `i`-th color of the scheme, or its last color when there
are more categories than colors (`Categorical(domain, :scheme)`). -/
structure CategoricalColor (α : Type) where
  domain : Array α
  codomain : ColorScheme
deriving Repr, Inhabited

def CategoricalColor.apply {α : Type} [BEq α] (s : CategoricalColor α) (x : α) : Option Color := do
  let i ← index_of s.domain x
  s.codomain.colors[min i s.codomain.colors.size - 1]?

/-- Categories evenly spaced over the colors between `c₁` and `c₂`
(`Categorical(domain, (c₁, c₂))`). -/
def CategoricalColor.between {α : Type} (domain : Array α) (c₁ c₂ : Color) : CategoricalColor α :=
  { domain, codomain := ColorScheme.between c₁ c₂ domain.size }

instance {α : Type} [BEq α] : CoeFun (CategoricalColor α) (fun _ => α → Option Color) :=
  ⟨CategoricalColor.apply⟩

/-! ### Identity and generic scales -/

/-- The identity (`IdScale`). -/
structure IdScale (α : Type) where
deriving Repr, Inhabited

def IdScale.apply {α : Type} (_ : IdScale α) (x : α) : α := x

instance {α : Type} : CoeFun (IdScale α) (fun _ => α → α) := ⟨IdScale.apply⟩

/-- Any function (`GenericScale`). -/
structure GenericScale (α β : Type) where
  f : α → β

instance {α β : Type} : CoeFun (GenericScale α β) (fun _ => α → β) := ⟨GenericScale.f⟩

/-! ### Bin scales -/

/-- The edges of `nbins` histogram bins for `data`, closed on the left, as chosen by
StatsBase.jl (`histrange`): `nbins` is a hint, and the bin width is rounded to 1, 2 or 5
times a power of ten. -/
def histrange (data : Array Float) (nbins : Nat) : Array Float := Id.run do
  if data.isEmpty || nbins == 0 then return #[0]
  let lo := data.foldl min data[0]!
  let hi := data.foldl max data[0]!
  let mut start := 0.0
  let mut step := 1.0
  let mut divisor := 1.0
  let mut len := 1.0
  if hi == lo then
    start := hi
    step := max 1 (ulp start)
  else
    let bw := max ((hi - lo) / Float.ofNat nbins) (max (ulp hi) (ulp lo))
    let lbw := Float.log10 bw
    if lbw ≥ 0 then
      step := Float.pow 10 (Float.floor lbw)
      let r := bw / step
      if r ≤ 1.1 then pure ()
      else if r ≤ 2.2 then step := step * 2
      else if r ≤ 5.5 then step := step * 5
      else step := step * 10
      start := step * Float.floor (lo / step)
      len := Float.ceil ((hi - start) / step)
    else
      divisor := Float.pow 10 (-Float.floor lbw)
      let r := bw * divisor
      if r ≤ 1.1 then pure ()
      else if r ≤ 2.2 then divisor := divisor / 2
      else if r ≤ 5.5 then divisor := divisor / 5
      else divisor := divisor / 10
      start := Float.floor (lo * divisor)
      len := Float.ceil (hi * divisor - start)
  -- fix up the endpoints (closed on the left)
  for _ in [0:1000] do
    if lo < start / divisor then start := start - step else break
  for _ in [0:1000] do
    if (start + (len - 1) * step) / divisor ≤ hi then len := len + 1 else break
  return (Array.range len.toUInt64.toNat).map fun i => (start + Float.ofNat i * step) / divisor
where
  /-- The spacing of floats at `x` (`eps(x)` in Julia). -/
  ulp (x : Float) : Float :=
    let a := Float.abs x
    if a == 0 then Float.ofScientific 5 true 324 else
    let e := Float.floor (Float.log2 a)
    -- `log2` can be off by one near powers of two
    let e := if Float.pow 2 e > a then e - 1 else if Float.pow 2 (e + 1) ≤ a then e + 1 else e
    Float.pow 2 (max (e - 52) (-1074))

/-- The bin of `x` among the bins of `edges` (sorted), numbered from 0: the bin `[eᵢ, eᵢ₊₁)`
that holds `x`, closed on the left as StatsBase.jl's histograms count their values. A value
before the first edge goes to the first bin, and one at or after the last edge to the last
bin. Every function that bins a value uses it, so that a value is always put in the bin that
counts it. In Vizagrams.jl, `binscale`, `bindata` and `reducerbinscale` put a value on an
inner edge in the bin at its left (DEVIATIONS.md, "Bins are closed on the left"). -/
def binIndex (x : Float) (edges : Array Float) : Nat :=
  let nbins := edges.size - 1
  if nbins == 0 then 0
  else ((Array.range nbins).filter fun i => edges[i]! ≤ x).foldl max 0

/-- The center of the bin of `x` among the bins of `edges` (sorted), as `binIndex` (`binscale`
in Vizagrams.jl): values beyond the first or last edge go to the first or last bin. With fewer
than two edges there is no bin, and `x` is kept. -/
def bin_center (x : Float) (edges : Array Float) : Float :=
  if edges.size < 2 then x
  else
    let i := binIndex x edges
    (edges[i]! + edges[i + 1]!) / 2

/-- The weight of the bin of `x`, as `binIndex`, and `0` for a value outside the edges, before
the first or at or after the last (`reducerbinscale` in Vizagrams.jl). -/
def bin_weight (x : Float) (edges weights : Array Float) : Float :=
  if edges.size < 2 || x < edges[0]! || x ≥ edges[edges.size - 1]! then 0
  else weights[binIndex x edges]!

/-- Bins the value, then maps it linearly onto `codomain` (`BinScale` in Vizagrams.jl):
`f` sends a value to its bin center (or to its bin's reduced weight), and `domain` is the
range of `f`. -/
structure BinScale where
  f : Float → Float
  domain : Float × Float
  codomain : Float × Float

/-- `BinScale(; data, codomain, nbins)`: values go to the center of their histogram bin. With
a `reducer`, they go instead to the reducer of the data in their bin
(`BinScale(reducer; data, …)`). -/
def BinScale.mk' (data : Array Float) (codomain : Float × Float := (0, 100)) (nbins : Nat := 10)
    (reducer : Option (Array Float → Float) := none) : BinScale :=
  let edges := histrange data nbins
  match reducer with
  | none =>
    { f := (bin_center · edges), domain := (edges[0]!, edges[edges.size - 1]!), codomain }
  | some red =>
    -- `searchsortedlast(edges, x)`: the number of edges ≤ x
    let binOf (x : Float) : Nat := (edges.filter (· ≤ x)).size
    let w := (Array.range edges.size).map fun i => red (data.filter (binOf · == i + 1))
    let wmin := w.foldl min w[0]!
    let wmax := w.foldl max w[0]!
    { f := (bin_weight · edges w), domain := (wmin, wmax), codomain }

def BinScale.apply (s : BinScale) (x : Float) : Float :=
  ({ domain := s.domain, codomain := s.codomain } : Linear) (s.f x)

instance : CoeFun BinScale (fun _ => Float → Float) := ⟨BinScale.apply⟩

end Scales
