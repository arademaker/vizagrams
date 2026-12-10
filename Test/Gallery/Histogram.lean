import Vizagrams

/-!
# Gallery: Histogram

The gallery page "Histogram" of Vizagrams.jl (`docs/src/gallery/histogram.md`, commit 1d9923a),
with the Julia code in comments above the Lean code.

- The numbers of Julia's `rand(100)` after `Random.seed!(4)` are written here.
- StatsBase's `fit(Histogram, x, nbins=10)` gives the edges `0.0:0.1:1.0` for these numbers,
  which `bin_edges` computes the same way (`histrange`), and the number of values in each
  bin.
- The text of a `TextMark` is a string: Julia's `TextMark(text=row.h[1])` takes the count, an
  integer, and writes it as such; here it is formatted as an integer.
-/

open GraphicalMark GraphicalPrimitive FreeMonad LinearAlgebra Envelope Sty
open Marks Plots Encodings

namespace Gallery.Histogram

/-- The plot, or the empty diagram if it fails. -/
def plotD (p : Except String Plot) : 𝕋 Mark :=
  match p with
  | .ok p => ((p : Mark) : 𝕋 Mark)
  | .error _ => NilD

/-- The number of column `c` in a row. -/
def num (row : DataTable) (c : String) : Float := ((row.get? 0 c).bind number?).getD 0

/-- A count, as an integer. -/
def count (x : Float) : String := toString x.round.toInt64

/-- The text of `TextMark(text=…, fontsize=…)`. -/
def textMark (text : String) (fontsize : Float) : 𝕋 Mark :=
  (({ text, fontsize } : TextMark) : Mark)

/-! ## 1. Creating a Histogram Quickly -/

/-
Random.seed!(4)
data = StructArray(x=rand(100),)
hist = Plot(
    data=data,
    x=bindata(data.x),
    y=countbin(data.x),
    graphic=Hist()
)

draw(hist)
-/
/-- The numbers of Julia's `rand(100)` after `Random.seed!(4)`. -/
def xs : Array Float := #[
  0.640560125688334, 0.3244420648938249, 0.4284151183931746, 0.3539981006442484,
  0.6240687276682546, 0.6093405087159935, 0.8148945670877987, 0.8581761761029205,
  0.4037354612337182, 0.0465632242904217, 0.46079375823300184, 0.23653413851585414,
  0.5616823570640757, 0.8295347567225702, 0.6877230841636806, 0.48457722652079827,
  0.8574183603562568, 0.5019688218144165, 0.46509258174600643, 0.9139243738764997,
  0.8988924651705463, 0.21960977858670605, 0.06037385523635341, 0.11431932418843094,
  0.8276760414998834, 0.5475397233252607, 0.8159334877118128, 0.6791489434158131,
  0.9234073469913137, 0.588608026827289, 0.9655435124426841, 0.9689717890441853,
  0.3700511410277585, 0.9252731672804814, 0.36562522511027085, 0.15673193660803542,
  0.5761171392212233, 0.4815792427281611, 0.8499021885218158, 0.1512127891717162,
  0.6026315293750658, 0.8752427026103645, 0.4479437123418444, 0.6797418029178991,
  0.8951460038632557, 0.3753804665727667, 0.42139733688904235, 0.8162784435702374,
  0.4925105187447588, 0.21073940556559967, 0.33129739228282684, 0.4285687872702951,
  0.7705341197413721, 0.11200245309187484, 0.5380654173827643, 0.20485906499945394,
  0.6599616466199261, 0.5051499066121654, 0.6089184177322454, 0.8357702479228285,
  0.09942414283811873, 0.7330721267274701, 0.40800090600302463, 0.3676010970291791,
  0.9408622568595247, 0.6283323077663837, 0.4596363701822491, 0.38054865157982964,
  0.4202196080406787, 0.9357195644138552, 0.8749097390632607, 0.9887116589634328,
  0.8850442312936958, 0.654354549533481, 0.33035378144723415, 0.6362942989719393,
  0.5833842527846491, 0.7951315576134046, 0.1776254689978578, 0.25057409400489294,
  0.3091716853426798, 0.5701525393542016, 0.6994266946458999, 0.5763165356538221,
  0.8667895179398338, 0.5118850145976572, 0.7117564678568687, 0.5909473231353721,
  0.5628940413963958, 0.9770102709955509, 0.8877812184075815, 0.25634416951926386,
  0.7002010690740803, 0.062244153256606594, 0.5027044120217843, 0.10133253899454842,
  0.6260060524629513, 0.7912881561428027, 0.8176220920889817, 0.8510237962747135]

def data : DataTable := .ofColumns! #[("x", .of xs)]

def hist : Except String Plot :=
  plot #[("x", .of (bindata xs)), ("y", .of (countbin xs))] data
    (graphic := GraphicExpression.ofMark (({} : Hist) : Mark))

#diagram VizBackend.draw₁ (plotD hist)

/-
hist = Plot(
    data=data,
    x=bindata(data.x),
    y=countbin(data.x),
    h=(value=countbin(data.x),scale=IdScale()),
    graphic= Hist() + ∑(i=:x) do row
        T(row.x[1],row.y[1]+10)TextMark(text=row.h[1],fontsize=8)
    end
)

draw(hist)
-/
def histText : Except String Plot :=
  plot #[("x", .of (bindata xs)), ("y", .of (countbin xs)),
      ("h", { source := .of (countbin xs), scale := some .identity })] data
    (graphic := GraphicExpression.ofMark (({} : Hist) : Mark) +
      ∑ (i := "x") fun row =>
        translate ![num row "x", num row "y" + 10] * textMark (count (num row "h")) 8)

#diagram VizBackend.draw₁ (plotD histText)

/-! ## 2. Histogram Graphic Expression -/

/-
hist = Plot(
    data = data,
    config=(;
        grid=NilD(),
        xaxis=(;title="Histogram"),
        yaxis=(;title="Count"),
    ),
    encodings=(
        x=(value=bindata(data.x,nbins=5),),
        y=(value=countbin(data.x,nbins=5),datatype=:q),
    ),
    graphic = data-> begin

        # compute the bin width
        w = let
            u = sort(unique(data.x))
            u[2]-u[1]-1
        end

        # draw each bar
        ∑(i=:x) do row
                S(:fillOpacity=>0.9,:fill=>:steelblue)*
                T(row.x[1],0)Bar(w=w,h=row.y[1],orientation=:v)
        end(data)
    end
)

draw(hist)
-/
/-- The numbers of a column, sorted, without repetitions (`sort(unique(…))`). -/
def sortedUnique (d : DataTable) (c : String) : Array Float :=
  ((Array.range d.nrows).filterMap fun i => (d.get? i c).bind number?).qsort (· < ·)
    |>.toList.eraseDups.toArray

def histBars : Except String Plot :=
  plot #[("x", .of (bindata xs 5)),
      ("y", { source := .of (countbin xs 5), datatype := some .quantitative })] data
    (graphic := GraphicExpression.ofFn fun data =>
      let w :=
        let u := sortedUnique data "x"
        u[1]!-u[0]! - 1
      (∑ (i := "x") fun row =>
        ({ fill_opacity := some 0.9, fill_color := some Marks.steelblue } : Style) *
          (translate ![num row "x", 0] *
            ((({ w, h := num row "y", orientation := .v } : Bar) : Mark) : 𝕋 Mark))).eval data)
    (config := { grid := some NilD, xaxis := { title := some "Histogram" },
                 yaxis := { title := some "Count" } })

#diagram VizBackend.draw₁ (plotD histBars)

/-! ## 3. Computing the Histogram Manually -/

/-
Random.seed!(4)
# Create a histogram
h = fit(Histogram, rand(100), nbins=10)

# Get the edges of the bins
edges = h.edges[1]

# Compute the centers of the bins
bin_centers = (edges[1:end-1] .+ edges[2:end]) ./ 2

data = StructArray(x=bin_centers, h=h.weights)
-/
def edges : Array Float := bin_edges xs 10

/-- The number of values in each bin `[eᵢ, eᵢ₊₁)`, the last one closed (`h.weights`). -/
def weights : Array Float :=
  (Array.range (edges.size - 1)).map fun i =>
    (xs.filter fun x => edges[i]! ≤ x && (x < edges[i + 1]! || i + 2 == edges.size)).size.toFloat

def binCenters : Array Float :=
  (Array.range (edges.size - 1)).map fun i => (edges[i]! + edges[i + 1]!) / 2

-- as StatsBase: `0.0:0.1:1.0` and `[4, 6, 6, 10, 13, 14, 14, 6, 18, 9]`
#guard edges.size == 11 && (edges.zip ((Array.range 11).map (·.toFloat / 10))).all
  fun (a, b) => Float.abs (a - b) < 1e-12
#guard weights == #[4, 6, 6, 10, 13, 14, 14, 6, 18, 9]

def data2 : DataTable := .ofColumns! #[("x", .of binCenters), ("h", .of weights)]

/-
hist = Plot(
    data = data,
    config=(;xaxis=(;tickvalues=collect(h.edges[1])),),
    encodings=(
        x=(field=:x,datatype=:q,guide=(tickvalues=collect(h.edges[1]),)),
        y=(field=:h,datatype=:q),
    ),
    graphic = data->begin
        bar_width = (data.x[2] - data.x[1])*0.95
        ∑() do row
            T(row[:x],0)*
            S(:fillOpacity=>0.9,:fill=>:steelblue)*
            Bar(w=bar_width,h=row[:y])
        end(data)
    end
)

draw(hist)
-/
/-- The bars of the bins, `0.95` of the distance between the first two apart. -/
def bars (data : DataTable) (bar : Float → DataTable → 𝕋 Mark) : 𝕋 Mark :=
  let barWidth := ((data.get? 1 "x").bind number? |>.getD 0) -
    ((data.get? 0 "x").bind number? |>.getD 0)
  (∑ fun row => bar (barWidth * 0.95) row).eval data

-- Julia's `guide=(tickvalues=…,)` in an encoding is not read by Vizagrams.jl 0.2.16
def histManual : Except String Plot :=
  Plot.of data2 #[("x", { field := "x", datatype := some .quantitative }),
      ("y", { field := "h", datatype := some .quantitative })]
    (GraphicExpression.ofFn fun data => bars data fun w row =>
      translate ![num row "x", 0] *
        (({ fill_opacity := some 0.9, fill_color := some Marks.steelblue } : Style) *
          ((({ w, h := num row "y" } : Bar) : Mark) : 𝕋 Mark)))
    { xaxis := { tickvalues := some (edges.map .float) } }

#diagram VizBackend.draw₁ (plotD histManual)

/-
hist2 = Plot(
    config =(
        frame=NilD(),
        yaxis=NilD(),
        grid=NilD(),
    ),
    data = data,
    encodings=(
        x=(field=:x,datatype=:q),
        y=(field=:h,datatype=:q),
        h=(field=:h,datatype=:q,scale=IdScale(),),
    ),
    graphic = sdata->begin
        w = (sdata.x[2] - sdata.x[1])*0.95
        ∑() do row
            T(row[:x],0)*
            S(:fillOpacity=>0.9,:fill=>:steelblue)*
            (
                Bar(w=w,h=row[:y]) ↑
                (T(0,4),TextMark(fontsize=14,text=row[:h]))
            )
        end(sdata)
    end
)

draw(hist2)
-/
def hist2 : Except String Plot :=
  Plot.of data2 #[("x", { field := "x", datatype := some .quantitative }),
      ("y", { field := "h", datatype := some .quantitative }),
      ("h", { field := "h", datatype := some .quantitative, scale := some .identity })]
    (GraphicExpression.ofFn fun data => bars data fun w row =>
      translate ![num row "x", 0] *
        (({ fill_opacity := some 0.9, fill_color := some Marks.steelblue } : Style) *
          (((({ w, h := num row "y" } : Bar) : Mark) : 𝕋 Mark) ↑[4]
            textMark (count (num row "h")) 14)))
    { frame := some NilD, yaxis := { mark := some NilD }, grid := some NilD }

#diagram VizBackend.draw₁ (plotD hist2)

end Gallery.Histogram
