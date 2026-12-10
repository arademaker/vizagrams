/-
Copyright (c) 2026 Vizagrams contributors. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.
-/
import Vizagrams.Scales
import Vizagrams.Ticks
import Vizagrams.Data
import Vizagrams.Mark

/-!
# Encodings

An encoding (thesis §4.7.1) has a channel, a field and a scale: it applies the scale to the
column `field` of the dataset and names the result after the channel. The encodings of a plot
turn the dataset into a scaled dataset with one column per channel (Fig. 4.12), and the graphic
expression draws that scaled dataset (§4.7.3: `Graphic Expression ∘ Scale(Data, Encodings)`).
Channels are not limited to visual variables, so a scale maps a data value to any value.

To keep specifications short, scales are inferred from "smart defaults" (§4.7.1). The thesis
does not fix them; they follow Vizagrams.jl (`scales/inferscales.jl`,
`encoding/inferencodings.jl`, `scales/getscales.jl`), in cartesian and in polar coordinates
(the `coordinate` argument; the rows for `r` and `angle` apply only in polar coordinates).

| Vizagrams.jl | Lean |
|---|---|
| `:q`, `:o`, `:n` | `Measure.quantitative`, `.ordinal`, `.nominal` |
| `(field = :a, datatype = :n, scale_domain = …, scale_codomain = …, scale_type = …, scale = …, legend = (…))` | `PartialEncoding` |
| `legend = (title, fmark, flag, n, pad)` | `LegendConfig` |
| the inferred `(field, datatype, scale)` | `Encoding` |
| `infer_datatype`, `infer_domain`, `infer_codomain`, `infer_scaletype`, `infer_scale` | `inferDatatype`, `inferDomain`, `inferCodomain`, `inferScaleType`, `inferScale` |
| `infer_encodings_data` | `inferEncodings` |
| `scaledata(spec, data)` | `scaleData` |

A scaled column holds `DataTable.Value`s: numbers as `Float`, colors as `#RRGGBB` strings
(`#RRGGBBAA` if not opaque), as in Fig. 4.12 (`DataTable.getColor?` reads them back). So the
scaled dataset is a `DataTable` like any other, which graphic expressions can split and
group.
-/

open DataTable (Value Column)
open Sty (Color)

namespace Encodings

/-- The coordinate system of a plot (`config.coordinate`): cartesian (`x`, `y`), polar
(`r`, `angle`), or none at all (`noAxes`, Julia's `coordinate = nothing`): no axes, no grid,
and a transparent frame, whatever the encodings. Unset (`config.coordinate = none`), it is
inferred: cartesian when there is an `x` encoding. -/
inductive Coordinate where
  | cartesian
  | polar
  | noAxes
deriving BEq, Repr, Inhabited

/-- The level of measurement of a field (Bertin's nominal, ordinal and quantitative; `:n`,
`:o` and `:q` in Vizagrams.jl). Not to be confused with `DataTable.DataType`, the type of
the values stored in a column. -/
inductive Measure where
  | quantitative
  | ordinal
  | nominal
deriving Repr, BEq, DecidableEq, Inhabited

/-- The domain of a scale: an interval of numbers or a list of categories. -/
inductive Domain where
  | interval (lo hi : Float)
  | values (vs : Array Value)
deriving Repr, BEq, Inhabited

/-- The codomain of a scale: an interval of numbers, a list of values, a color scheme or the
colors between two colors. -/
inductive Codomain where
  | interval (lo hi : Float)
  | values (vs : Array Value)
  | scheme (cs : Scales.ColorScheme)
  | between (c₁ c₂ : Color)
deriving Repr, Inhabited

/-- Whether a scale is continuous or maps categories (`:Linear`, `:Categorical`). -/
inductive ScaleType where
  | linear
  | categorical
deriving Repr, BEq, DecidableEq, Inhabited

/-- A scale of an encoding: one of the scales of `Vizagrams/Scales.lean`, on data values. The
scale stays inspectable (domain, codomain, scheme) for guides such as axes and legends. -/
inductive Scale where
  | linear (s : Scales.Linear)
  | linearColor (s : Scales.LinearColor)
  | categorical (s : Scales.Categorical Value)
  | categoricalTo (s : Scales.CategoricalTo Value Value)
  | categoricalColor (s : Scales.CategoricalColor Value)
  | identity
  | generic (f : Value → Option Value)
deriving Inhabited

/-- The number of a value for a continuous scale: booleans count as `0` and `1`, as in Julia
(used when a boolean field is declared quantitative). -/
def number? : Value → Option Float
  | .int i => some (Float.ofInt i)
  | .float x => some x
  | .bool b => some (if b then 1 else 0)
  | .string _ => none

/-- The scale applied to a value. Numbers come out as `Float`, colors as `#RRGGBB` strings
(`#RRGGBBAA` if not opaque); `none` for a value the scale does not map (not a number, or not
in a categorical domain). -/
def Scale.apply : Scale → Value → Option Value
  | .linear s, v => (number? v).map fun x => .float (s x)
  | .linearColor s, v => (number? v).map fun x => .string (s x).to_hex
  | .categorical s, v => (s v).map .float
  | .categoricalTo s, v => s v
  | .categoricalColor s, v => (s v).map fun c => .string c.to_hex
  | .identity, v => some v
  | .generic f, v => f v

instance : CoeFun Scale (fun _ => Value → Option Value) := ⟨Scale.apply⟩

/-- The options of the legend of a channel (`legend = (…)` in an encoding of Vizagrams.jl).
The `color` and `size` channels have a legend unless `flag` is false; any other channel has
one only if it has options. -/
structure LegendConfig where
  flag : Bool := true
  /-- The title (the field by default). -/
  title : Option String := none
  /-- The mark of an entry (`Legend.color_circle` for colors, `Legend.size_circle` for sizes
  and a unit circle otherwise by default). -/
  fmark : Option (Value → FreeMonad.𝕋 GraphicalMark.Mark) := none
  n : Nat := 5
  pad : Float := 5
deriving Inhabited

/-- What a user gives for a channel: the field and, optionally, what not to infer, and the
options of its legend. -/
structure PartialEncoding where
  field : String
  datatype : Option Measure := none
  scale : Option Scale := none
  domain : Option Domain := none
  codomain : Option Codomain := none
  scaleType : Option ScaleType := none
  legend : Option LegendConfig := none
deriving Inhabited

/-- An encoding (thesis §4.7.1): the field, its level of measurement and the scale, and the
options of its legend. The channel is the key under which it is stored. -/
structure Encoding where
  field : String
  datatype : Measure
  scale : Scale
  legend : Option LegendConfig := none
deriving Inhabited

/-! ### Inference (`scales/inferscales.jl`) -/

/-- The non-missing values of a column. -/
def values (c : Column) : Array Value := c.values.filterMap id

/-- The numbers of a column (missing values and strings left out). -/
def numbers (c : Column) : Array Float := (values c).filterMap number?

private def minMax (xs : Array Float) : Float × Float :=
  (xs.foldl min (xs[0]?.getD 0), xs.foldl max (xs[0]?.getD 0))

/-- The level of measurement of a column (`infer_datatype`): strings and booleans are
nominal; integers are ordinal when they span fewer than 10 values
(`length(minimum:maximum) < 10`); everything else is quantitative. Julia makes booleans
quantitative (`false` = 0, `true` = 1); here they are two categories, as Bertin's levels of
measurement suggest (see `DEVIATIONS.md`). -/
def inferDatatype (c : Column) : Measure :=
  match c with
  | .string _ | .bool _ => .nominal
  | .int a =>
    let is := a.filterMap id
    match is[0]? with
    | none => .quantitative
    | some i₀ =>
      let lo := is.foldl min i₀
      let hi := is.foldl max i₀
      if hi - lo + 1 < 10 then .ordinal else .quantitative
  | _ => .quantitative

/-- The domain of an `x` or `y` axis for numbers (`infer_xy_axis_domain_q`): the data range
widened by 1/15 on each side, extended to the outer ticks, or snapped to them when they are
within 1/20 of the range. -/
def inferXYAxisDomainQ (data : Array Float) : Float × Float :=
  let (lo, hi) := minMax data
  let range := hi - lo
  let dmin := lo - range / 15
  let dmax := hi + range / 15
  let ticks := Ticks.generate_tick_labels dmin dmax 5
  let t₀ := ticks[0]?.getD dmin
  let t₁ := ticks.back?.getD dmax
  let dlo := if Float.abs (dmin - t₀) < range / 20 then t₀ else min dmin t₀
  let dhi := if Float.abs (dmax - t₁) < range / 20 then t₁ else max dmax t₁
  (dlo, dhi)

/-- The domain of a channel (`infer_domain`). Numbers: for `x` and `y`, the domain of
`inferXYAxisDomainQ`; in polar coordinates, `(0, maximum)` for `r` and the domain of
`inferXYAxisDomainQ` for `angle`; otherwise from the minimum to the maximum. Categories: the
values, sorted; integers of an ordinal: all the integers from the minimum to the maximum. -/
def inferDomain (c : Column) (datatype : Measure) (channel : String)
    (coordinate : Option Coordinate := none) : Domain :=
  match datatype with
  | .quantitative =>
    let (lo, hi) :=
      if channel == "x" || channel == "y" then inferXYAxisDomainQ (numbers c)
      else if coordinate == some .polar && channel == "r" then (0, (minMax (numbers c)).2)
      else if coordinate == some .polar && channel == "angle" then inferXYAxisDomainQ (numbers c)
      else minMax (numbers c)
    .interval lo hi
  | .nominal =>
    -- `sort(unique(data))`
    let vs := (values c).foldl (fun acc v => if acc.contains v then acc else acc.push v) #[]
    .values (vs.qsort Value.lt)
  | .ordinal =>
    -- `collect(minimum(data):maximum(data))`, for integers
    let is := (values c).filterMap Value.toInt?
    match is[0]? with
    | none => .values #[]
    | some i₀ =>
      let lo := is.foldl min i₀
      let hi := is.foldl max i₀
      .values ((Array.range (hi - lo + 1).toNat).map fun (k : Nat) => .int (lo + (k : Int)))

/-- The number of categories of a domain. -/
def Domain.size : Domain → Nat
  | .values vs => vs.size
  | .interval .. => 0

/-- `n` numbers evenly spaced from `a` to `b` (`range(a, b, length = n)`). For `n = 1`, where
Julia fails, the single number is the middle `(a + b) / 2`, as a categorical scale places a
single category. -/
def linspace (a b : Float) (n : Nat) : Array Float :=
  if n ≤ 1 then (if n == 1 then #[(a + b) / 2] else #[])
  else (Array.range n).map fun i => a + Float.ofNat i * (b - a) / Float.ofNat (n - 1)

/-- The codomain of a channel (`infer_codomain`): positions span the frame (categories are
inset), sizes go from 3 to 10, colors use a scheme per level of measurement, and any other
channel goes to `(0, 1)`. In polar coordinates, `r` goes from the center to half the smaller
side of the frame (nominal categories inset by a quarter of their share), and `angle` makes a
full turn: `(0, 2π)` for numbers, and for `n` categories the angles `2πk/n`. -/
def inferCodomain (domain : Domain) (datatype : Measure) (channel : String)
    (framesize : Float × Float) (coordinate : Option Coordinate := none) : Codomain :=
  let n := Float.ofNat domain.size
  let position (w : Float) : Codomain := match datatype with
    | .quantitative => .interval 0 w
    | .nominal => .interval (w / (n + 2)) (w - w / (n + 2))
    | .ordinal => .interval (w / n / 2) (w - w / n / 2)
  let m := min framesize.1 framesize.2
  let polar := coordinate == some .polar
  match channel, datatype with
  | "x", _ => position framesize.1
  | "y", _ => position framesize.2
  | "r", .nominal => if polar then .interval (m / n / 4) (m / 2 - m / n / 4) else .interval 0 1
  | "r", _ => if polar then .interval 0 (m / 2) else .interval 0 1
  | "angle", .quantitative => if polar then .interval 0 (2 * LinearAlgebra.π) else .interval 0 1
  | "angle", _ =>
    if polar then .values (((linspace 0 (2 * LinearAlgebra.π) (domain.size + 1)).pop).map .float)
    else .interval 0 1
  | "size", .quantitative => .interval 3 10
  | "size", _ => .values ((linspace 3 10 domain.size).map .float)
  | "color", .quantitative => .scheme Scales.hawaii
  | "color", .nominal => .scheme Scales.tableau_superfishel_stone
  | "color", .ordinal => .scheme Scales.jblue
  | _, _ => .interval 0 1

/-- `Categorical` for nominal and ordinal data, `Linear` for quantitative (`infer_scaletype`). -/
def inferScaleType : Measure → ScaleType
  | .quantitative => .linear
  | _ => .categorical

/-- The scale of a type with a domain and a codomain (the constructors `Linear(; domain,
codomain)` and `Categorical(; domain, codomain)`, which choose by the codomain). -/
def makeScale (st : ScaleType) (domain : Domain) (codomain : Codomain) : Except String Scale :=
  match st, domain, codomain with
  | .linear, .interval lo hi, .interval a b => .ok (.linear { domain := (lo, hi), codomain := (a, b) })
  | .linear, .interval lo hi, .scheme cs => .ok (.linearColor { domain := (lo, hi), codomain := cs })
  | .linear, .interval lo hi, .between c₁ c₂ => .ok (.linearColor (.between (lo, hi) c₁ c₂))
  | .categorical, .values vs, .interval a b => .ok (.categorical { domain := vs, codomain := (a, b) })
  | .categorical, .values vs, .values ws => .ok (.categoricalTo { domain := vs, codomain := ws })
  | .categorical, .values vs, .scheme cs => .ok (.categoricalColor { domain := vs, codomain := cs })
  | .categorical, .values vs, .between c₁ c₂ => .ok (.categoricalColor (.between vs c₁ c₂))
  | .linear, .values _, _ => .error "a linear scale needs an interval domain"
  | .linear, _, .values _ => .error "a linear scale needs an interval or color codomain"
  | .categorical, .interval .., _ => .error "a categorical scale needs a list of categories"

/-- The scale of a channel (`infer_scale`): the given scale, or one built from the given or
inferred data type, domain, codomain and scale type. -/
def inferScale (c : Column) (channel : String) (pe : PartialEncoding)
    (framesize : Float × Float := (300, 300)) (coordinate : Option Coordinate := none) :
    Except String Scale :=
  match pe.scale with
  | some s => .ok s
  | none =>
    let datatype := pe.datatype.getD (inferDatatype c)
    let domain := pe.domain.getD (inferDomain c datatype channel coordinate)
    let codomain := pe.codomain.getD (inferCodomain domain datatype channel framesize coordinate)
    makeScale (pe.scaleType.getD (inferScaleType datatype)) domain codomain

/-! ### Encodings of a dataset (`encoding/inferencodings.jl`, `scales/getscales.jl`) -/

/-- The encodings of the given channels on `data`, with every scale inferred
(`infer_encodings_data`, whose default frame is 300 × 200). Fails if a field is not a column
or a given domain or codomain does not fit the scale type. -/
def inferEncodings (data : DataTable) (channels : Array (String × PartialEncoding))
    (framesize : Float × Float := (300, 200)) (coordinate : Option Coordinate := none) :
    Except String (Array (String × Encoding)) :=
  channels.mapM fun (channel, pe) => do
    let some c := data.column? pe.field
      | throw s!"channel '{channel}': no column '{pe.field}'"
    let scale ← inferScale c channel pe framesize coordinate
    let datatype := pe.datatype.getD (inferDatatype c)
    return (channel, { field := pe.field, datatype, scale, legend := pe.legend })

/-- The scaled dataset (Fig. 4.12, `scaledata(spec, data)`): for each channel, in order, the
column of its field with its scale applied, named after the channel. A value the scale does
not map is missing. -/
def scaleData (encodings : Array (String × Encoding)) (data : DataTable) :
    Except String DataTable := do
  let cols ← encodings.mapM fun (channel, e) => do
    let some c := data.column? e.field
      | throw s!"channel '{channel}': no column '{e.field}'"
    let col ← Column.ofValues (c.values.map (·.bind e.scale))
    return (channel, col)
  DataTable.ofColumns cols

end Encodings

/-- The color in row `i` of column `name`, stored as `#RRGGBB` or `#RRGGBBAA` by a color
scale. -/
def DataTable.getColor? (t : DataTable) (i : Nat) (name : String) : Option Color :=
  (t.get? i name).bind Value.toString? |>.bind Color.of_hex?
