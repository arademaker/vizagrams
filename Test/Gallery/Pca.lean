import Vizagrams

/-!
# Gallery: PCA Plot

Port of `docs/src/gallery/pca.md` of Vizagrams.jl: a scatter plot of samples of a bivariate
normal distribution, the line of their first principal component (PCA), and the histogram
of the distances of the points to the line, rotated to stand on it.

The Julia page draws the samples with Distributions.jl (`MvNormal`, `Random.seed!(4)`) and
fits the PCA with MultivariateStats.jl. Lean has neither, so `data/pca.csv` holds the samples
(`x`, `y`) and their projections on the PCA line (`pca_x`, `pca_y`), written by that Julia
code (see `data/README.md`).
-/

open GraphicalMark GraphicalPrimitive FreeMonad LinearAlgebra Envelope Sty
open Marks Plots Encodings

namespace Gallery.Pca

/-- The plot, or the empty diagram if it fails. -/
def plotD (p : Except String Plot) : 𝕋 Mark :=
  match p with
  | .ok p => ((p : Mark) : 𝕋 Mark)
  | .error _ => NilD

/-- The number of column `c` in a row. -/
def num (row : DataTable) (c : String) : Float := ((row.get? 0 c).bind number?).getD 0

/-- The numbers of column `c`. -/
def nums (d : DataTable) (c : String) : Array Float :=
  (Array.range d.nrows).map fun i => ((d.get? i c).bind number?).getD 0

/-- The width and the height of the bounding box of a diagram (`boundingwidth`,
`boundingheight`). -/
def boundingSize (d : 𝕋 Mark) : Float × Float :=
  let b := bounding_box_𝕋 d
  (b.upper 0 - b.lower 0, b.upper 1 - b.lower 1)

/-- Julia's `sign`. -/
def sign (x : Float) : Float := if x > 0 then 1 else if x < 0 then -1 else 0

/-! ## 1. Generating the Data and Computing the PCA -/

/-
# Generate data from Multivariate Normal
dist = MvNormal([0,0],[1 0.5; 0.5 1.0])
Random.seed!(4)
samples = rand(dist,100)
x = samples[1,:]
y = samples[2,:];

# Perform PCA
M = fit(PCA, samples; maxoutdim = 1)
transformed_data = MultivariateStats.transform(M, samples)
lsample = reconstruct(M,[-3.,3.0]')

# M = fit(PCA, samples; maxoutdim=2)
samples_pca = reconstruct(M, transformed_data)
pca_x = samples_pca[1,:]
pca_y = samples_pca[2,:];

# DataFrame
df = DataFrame(x=x,y=y,pca_x=pca_x,pca_y=pca_y);
df[!,:err] = map(row->sign(row[:y]-row[:pca_y])√((row[:x]-row[:pca_x])^2 + (row[:y]-row[:pca_y])^2),eachrow(df));

# PCA Equation
lsample = reconstruct(M,[-0.,1.0]')
x1 = lsample[1,1]
y1 = lsample[2,1]
x2 = lsample[1,2]
y2 = lsample[2,2]
α = (y1-y2)/(x1-x2)
β = y1 - α*x1

pcaeq(x) = α*x + β
-/
/-- The samples and their projections on the PCA line. -/
def samples : DataTable := (DataTable.ofCSV (include_str "data/pca.csv")).toOption.getD {}

def xs : Array Float := nums samples "x"
def ys : Array Float := nums samples "y"
def pcaXs : Array Float := nums samples "pca_x"
def pcaYs : Array Float := nums samples "pca_y"

/-- The signed distance of each point to the PCA line. -/
def errs : Array Float := (Array.range xs.size).map fun i =>
  sign (ys[i]! - pcaYs[i]!) * ((xs[i]! - pcaXs[i]!) ^ 2 + (ys[i]! - pcaYs[i]!) ^ 2).sqrt

def df : DataTable := .ofColumns! #[
  ("x", .of xs), ("y", .of ys), ("pca_x", .of pcaXs), ("pca_y", .of pcaYs), ("err", .of errs)]

/-- The slope and the intercept of the PCA line, through two of the projected points (Julia
takes the points of the line at 0 and 1 along the component, which lie on the same line). -/
def α : Float := (pcaYs[0]! - pcaYs[1]!) / (pcaXs[0]! - pcaXs[1]!)
def β : Float := pcaYs[0]! - α * pcaXs[0]!

def pcaeq (x : Float) : Float := α * x + β

-- The line is the one of the Julia page (`α` and `β` from `reconstruct(M, [-0., 1.0]')`).
#guard (α - 1.0313259121454812).abs < 1e-9
#guard (β - -0.09495182381367592).abs < 1e-9

/-! ## 2. Creating the Plots -/

/-
plt = Plot(
    config =(
        frame_style=S(:strokeWidth=>0),
        grid=NilD(),
    ),
    data = df,
    x=:x,
    y=:y,
    graphic = S(:fill=>:steelblue,:opacity=>0.8,:strokeOpacity=>1,:stroke=>:white)Circle(r=3)
)

draw(plt)
-/
def white : Color := .rgb 1 1 1

def plt : Except String Plot :=
  Plot.of df #[("x", { field := "x" }), ("y", { field := "y" })]
    (GraphicExpression.ofTree
      (({ fill_color := some steelblue, opacity := some 0.8, stroke_opacity := some 1,
          stroke_color := some white } : Style) * ((Prim.circle 3 : Mark) : 𝕋 Mark)))
    { frame_style := { stroke_width := some (.px 0) }
      grid := some NilD }

#diagram VizBackend.draw₁ (plotD plt)

/-
lx = [-2.8,4.0]
ly = pcaeq.(lx)
line_pca = S(:stroke=>:grey,:strokeWidth=>2,:strokeDasharray=>5)Line(getscale(plt,:x)(lx),getscale(plt,:y)(ly))

plt_line = plt + line_pca
draw(plt_line)
-/
/-- The scale of channel `c` of `plt`, applied to a number. -/
def sc (c : String) (v : Float) : Float :=
  ((plt.toOption.bind (·.getscale c)).bind fun s => (s (.float v)).bind number?).getD 0

def lx : Array Float := #[-2.8, 4.0]
def ly : Array Float := lx.map pcaeq

/-- The PCA line. The backend draws only preset dash patterns, so `:strokeDasharray => 5` is
`StrokeDash.dashed` (DEVIATIONS.md). -/
def linePca : 𝕋 Mark :=
  ({ stroke_color := some grey, stroke_width := some (.px 2), stroke_dash := some .dashed } :
      Style) *
    ((Prim.polyline #[![sc "x" lx[0]!, sc "y" ly[0]!], ![sc "x" lx[1]!, sc "y" ly[1]!]] : Mark) :
      𝕋 Mark)

def pltLine : 𝕋 Mark := plotD plt + linePca

#diagram VizBackend.draw₁ pltLine

/-
hist = Plot(
    data=df,
    config=(;
        grid=NilD(),
        xaxis=(;ticktexts="",title=""),
        yaxis=NilD(),
        frame=NilD(),
        ),
    x=bindata(df.err),
    y=countbin(df.err),
    h=(value=countbin(df.err),scale=IdScale(),),
    graphic = Hist() + ∑(i=:x) do rows
        S(:fill=>:steelblue)T(rows.x[1],rows.y[1]+10)TextMark(text=rows.h[1])
    end
)

draw(hist)
-/
/-- A count, as an integer. -/
def count (x : Float) : String := toString x.round.toInt64

def hist : Except String Plot :=
  plot #[("x", .of (bindata errs)), ("y", .of (countbin errs)),
      ("h", { source := .of (countbin errs), scale := some .identity })] df
    (graphic := GraphicExpression.ofMark (({} : Hist) : Mark) +
      ∑ (i := "x") fun rows =>
        ({ fill_color := some steelblue } : Style) *
          (translate ![num rows "x", num rows "y" + 10] *
            (({ text := count (num rows "h") } : TextMark) : Mark)))
    (config := {
      grid := some NilD
      -- Julia's `ticktexts = ""` is the same text for every tick (there are fewer than 100)
      xaxis := { ticktexts := some (Array.replicate 100 ""), title := some "" }
      yaxis := { mark := some NilD }
      frame := some NilD })

#diagram VizBackend.draw₁ (plotD hist)

/-! ## 3. Combining the Plots -/

/-
# Compute the maximum error from the PCA line
maxerr = findmax(identity,abs.(df.err))[2]
error_width = getscale(plt,:y)(pcaeq(df[maxerr,:x])) - getscale(plt,:y)(df[maxerr,:y])

# Compute the PCA angle
Δx = getscale(plt,:x)(lx)[2] - getscale(plt,:x)(lx)[1]
Δy = getscale(plt,:y)(ly)[2] - getscale(plt,:y)(ly)[1]
ang = atan(Δy/Δx)

# Compute the histogram pixel size
hbb= boundingwidth(hist)/2

# Compute the scaling factor so that the histogram
# width matches the error_width width
rel = cos(ang)*error_width/hbb

# Compute where to place the histogram
px = 2.5
py = pcaeq.(px)
px = getscale(plt,:x)(px)
py = getscale(plt,:y)(py)

viz = plt_line + T(px,py)R(-π/2 + ang)U(rel)T(-hbb,0)hist

draw(viz, height=500)
-/
/-- The index of the largest distance to the line (the first one, as `findmax`). -/
def maxerr : Nat :=
  (Array.range errs.size).foldl (fun k i => if errs[i]!.abs > errs[k]!.abs then i else k) 0

def errorWidth : Float := sc "y" (pcaeq xs[maxerr]!) - sc "y" ys[maxerr]!

def ang : Float :=
  let Δx := sc "x" lx[1]! - sc "x" lx[0]!
  let Δy := sc "y" ly[1]! - sc "y" ly[0]!
  Float.atan (Δy / Δx)

def hbb : Float := (boundingSize (plotD hist)).1 / 2

def rel : Float := Float.cos ang * errorWidth / hbb

def viz : 𝕋 Mark :=
  let px := sc "x" 2.5
  let py := sc "y" (pcaeq 2.5)
  pltLine + translate ![px, py] * (rotate (-π / 2 + ang) * (scale rel *
    (translate ![-hbb, 0] * plotD hist)))

#diagram VizBackend.draw₁ viz

end Gallery.Pca
