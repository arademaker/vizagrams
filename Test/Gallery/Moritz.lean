import Vizagrams

/-!
# Gallery: Replicating OECD Better Life Visualization

The gallery page "Replicating OECD Better Life Visualization" of Vizagrams.jl
(`docs/src/gallery/moritz.md`, commit 1d9923a), with the Julia code in comments above the
Lean code: Moritz Stefaner's OECD Better Life Index, with custom marks (petals, flowers,
stems and plants).

- The data are `docs/src/assets/oecd.csv` of Vizagrams.jl, copied to `Test/Gallery/data/`
  (see its README) and read when this file is compiled. Julia transforms the table with
  DataFrames.jl (`groupby`, `combine`, `leftjoin`); here the same steps are written with
  arrays, keeping the order of the rows of DataFrames.jl (the groups in the order in which
  they first appear).
- The colors of `rainbow_12`, picked from ColorSchemes.jl's `:rainbow`, and the random
  flower of Julia (`Random.seed!(4)`, `rand`, `get(colorschemes[:rainbow], rand())`) are
  written as Julia computes them.
-/

open GraphicalMark GraphicalPrimitive GeometricPrimitive FreeMonad LinearAlgebra Envelope Sty
open Marks Plots Encodings
open DataTable (Value)

namespace Gallery.Moritz

/-! ## 1. Creating Petal -/

/-
# Creating a colorscheme
rainbow_12 = ColorScheme(colourschemes[:rainbow][reverse(vcat(1:2:17,2,8,14))]);

struct Petal <: Mark
    height::Real
    width::Real
    color::String
end

# Default Petal
Petal(;height=1, width=0.5, color="steelblue") = Petal(height, width,color)

function θ(p::Petal)
    (;height, width, color) = p
    return η([
                Prim(CBezierPolygon(
                    [[0,0],[0,height],[0,0]],
                    [[-width,height*0.8],[0,height],[0,height],[width,height*0.8],[0,0],[0,0]]),
                S(:fill=>color, :strokeWidth=>0))
            ])
end
draw(Petal())
-/
/-- `rainbow_12`: twelve colors of ColorSchemes.jl's `:rainbow`. -/
def rainbow12 : Array String := #["#E69537", "#6EB38A", "#4F1EA9", "#DB2122", "#E67431",
  "#DCAB3C", "#B4BD4C", "#83BA70", "#5CA7A5", "#447CCD", "#4039C4", "#781C86"]

def rainbow12Scheme : Scales.ColorScheme :=
  { name := "rainbow_12", colors := rainbow12.map fun c => (Color.of_hex? c).getD (.rgb 0 0 0) }

structure Petal where
  height : Float := 1
  width : Float := 0.5
  color : String := "#4682B4"
deriving TypeName

instance : MarkZeta Petal := .mk fun p =>
  let style : Style := {
    fill_color := Color.of_hex? p.color
    stroke_width := some (.px 0) }
  ((Prim.mk (.cbezier_polygon #[![0, 0], ![0, p.height], ![0, 0]]
    #[![-p.width, p.height * 0.8], ![0, p.height], ![0, p.height], ![p.width, p.height * 0.8],
      ![0, 0], ![0, 0]]) style : Mark) : 𝕋 Mark)

instance : Coe Petal Mark := ⟨Mark.mk⟩

def petal : 𝕋 Mark := (({} : Petal) : Mark)

#diagram VizBackend.draw₁ petal

/-! ## 2. Creating Flower -/

/-
struct Flower <: Mark
    heights::Vector{Real}
    widths::Vector{Real}
    colors::Vector{String}
end

function ζ(flower::Flower)
    (;heights, widths, colors) = flower
    numberpetals = length(heights)
    angles = range(0,2π,numberpetals+1)[begin:end-1]
    reduce(+,map(x->R(-x[1])* Petal(x[2],x[3],x[4]),
            zip(angles,heights, widths, colors)))
end

Random.seed!(4)
npetals = 8
heights = rand(npetals);
widths = heights * 0.35
colors = map(x->"#"*hex(get(colourschemes[:rainbow], rand())),1:npetals)
flower = Flower(heights, widths,colors)

draw(flower)
-/
structure Flower where
  heights : Array Float
  widths : Array Float
  colors : Array String
deriving TypeName

instance : MarkZeta Flower := .mk fun f =>
  let n := f.heights.size
  let petals := (Array.range n).map fun i =>
    rotate (-(2 * π * i.toFloat / n.toFloat)) *
      ((({ height := f.heights[i]!, width := f.widths.getD i 0,
           color := f.colors.getD i "#000000" } : Petal) : Mark) : 𝕋 Mark)
  match petals.toList with
  | [] => NilD
  | p :: ps => ps.foldl (· + ·) p

instance : Coe Flower Mark := ⟨Mark.mk⟩

/-- Julia's `rand(8)` after `Random.seed!(4)`. -/
def heights : Array Float := #[0.640560125688334, 0.3244420648938249, 0.4284151183931746,
  0.3539981006442484, 0.6240687276682546, 0.6093405087159935, 0.8148945670877987,
  0.8581761761029205]
def widths : Array Float := heights.map (· * 0.35)
/-- The colors that follow in Julia's random sequence. -/
def colors : Array String :=
  #["#B4BD4C", "#E39C39", "#E69237", "#E68033", "#559FB0", "#4334BE", "#81BA72", "#9EBE5A"]

def flower : 𝕋 Mark := (({ heights, widths, colors } : Flower) : Mark)

#diagram VizBackend.draw₁ flower

/-! ## 3. Creating Stem -/

/-
struct Stem <: Mark
    height::Real
    text::String
end

function ζ(stem::Stem)
    (;height, text) = stem
    stem_bar = T(0,height) * T(0,-height)Bar(h=height,w=0.05)

    t = TextMark(text=text,angle=π/2,fontsize=7)
    textbox = U(1.2)rectboundingbox(t,S(:fill=>:white)) + t
    textbox = U(0.05) * textbox
    textbox = amiddle(stem_bar,textbox)*textbox
    return stem_bar + textbox
end
stem_height = 5
stem_text = "Text"

stem = Stem(stem_height, stem_text)
draw(stem)
-/
structure Stem where
  height : Float
  text : String
deriving TypeName

instance : MarkZeta Stem := .mk fun s =>
  let stemBar : 𝕋 Mark := translate ![0, s.height] * (translate ![0, -s.height] *
    ((({ h := s.height, w := 0.05 } : Bar) : Mark) : 𝕋 Mark))
  let t : 𝕋 Mark := (({ text := s.text, angle := π / 2, fontsize := 7 } : TextMark) : Mark)
  let textbox := scale 1.2 * rectboundingbox t { fill_color := some (.rgb 1 1 1) } + t
  let textbox := scale 0.05 * textbox
  let textbox := amiddle stemBar textbox * textbox
  stemBar + textbox

instance : Coe Stem Mark := ⟨Mark.mk⟩

def stem : 𝕋 Mark := (({ height := 5, text := "Text" } : Stem) : Mark)

#diagram VizBackend.draw₁ stem

/-! ## 4. Creating Plant -/

/-
struct Plant <: Mark
    flower_heights::Vector{Real}
    flower_widths::Vector{Real}
    flower_colors::Vector{String}
    stem_height::Real
    stem_text::String
end

function ζ(plant::Plant)
    (;flower_heights, flower_widths, flower_colors, stem_height, stem_text) = plant

    flower = Flower(flower_heights, flower_widths, flower_colors)
    stem = Stem(stem_height, stem_text)
    d = stem + T(0,stem_height) * flower
end

plant = Plant(heights, widths, colors, stem_height, stem_text)
draw(plant)
-/
structure Plant where
  flower_heights : Array Float
  flower_widths : Array Float
  flower_colors : Array String
  stem_height : Float
  stem_text : String
deriving TypeName

instance : MarkZeta Plant := .mk fun p =>
  let flower : 𝕋 Mark :=
    (({ heights := p.flower_heights, widths := p.flower_widths, colors := p.flower_colors } :
      Flower) : Mark)
  let stem : 𝕋 Mark := (({ height := p.stem_height, text := p.stem_text } : Stem) : Mark)
  stem + translate ![0, p.stem_height] * flower

instance : Coe Plant Mark := ⟨Mark.mk⟩

def plant : 𝕋 Mark :=
  (({ flower_heights := heights, flower_widths := widths, flower_colors := colors,
      stem_height := 5, stem_text := "Text" } : Plant) : Mark)

#diagram VizBackend.draw₁ plant

/-! ## 5. Making the Plot -/

/-
path = joinpath(pkgdir(Vizagrams), "docs", "src", "assets", "oecd.csv")
df = DataFrame(CSV.File(path));
df[!,:BLI_Index] = map(x->split(x,"_")[1], df.INDICATOR)

df = leftjoin(df,combine(groupby(df, :Indicator), :Value => maximum, :Value=> minimum), on=:Indicator)
df[!,:Norm_Value] = map(row->(row[:Value] - row[:Value_minimum])/(row[:Value_maximum] - row[:Value_minimum]),eachrow(df))
df = combine(groupby(df,[:Country,:BLI_Index]),:Norm_Value=>mean)
df = rename(df,:BLI_Index => :Topic, :Norm_Value_mean => :Value)
df = leftjoin(df,combine(groupby(df,:Country),:Value=>sum),on=:Country)
df = filter(row->row[:Country]!="OECD - Total",df)
df[!,:Country] = map(x->x == "Korea" ? "South Korea" : x ,df.Country)
df[!,:Country] = map(x->x == "Türkiye" ? "Turkey" : x ,df.Country)
df[!,:Country] = map(x->x == "Slovak Republic" ? "Slovakia" : x ,df.Country);
-/
def raw : DataTable := (DataTable.ofCSV (include_str "data/oecd.csv")).toOption.getD {}

/-- The strings of column `c`. -/
def strs (d : DataTable) (c : String) : Array String :=
  (Array.range d.nrows).map fun i => ((d.get? i c).bind (·.toString?)).getD ""

/-- The numbers of column `c`. -/
def nums (d : DataTable) (c : String) : Array Float :=
  (Array.range d.nrows).map fun i => ((d.get? i c).bind number?).getD 0

/-- The distinct values of `xs`, in the order in which they first appear. -/
def firsts {α : Type} [BEq α] (xs : Array α) : Array α :=
  xs.foldl (fun acc x => if acc.contains x then acc else acc.push x) #[]

/-- The index (the topic) of an indicator: `split(x, "_")[1]`. -/
def bliIndex (indicator : String) : String := (indicator.splitOn "_").headD ""

/-- The country names of the visualization. -/
def rename (c : String) : String :=
  if c == "Korea" then "South Korea" else if c == "Türkiye" then "Turkey"
  else if c == "Slovak Republic" then "Slovakia" else c

/-- The table of the plot: for each country and topic, the mean of the values of the topic's
indicators, normalized to `[0, 1]` by indicator (`Value`), and the sum of these means for
the country (`Value_sum`), in the order of DataFrames.jl (the groups in the order in which
they first appear). -/
def means : Array (String × String × Float) := Id.run do
  let countries := strs raw "Country"
  let indicators := strs raw "Indicator"
  let topics := (strs raw "INDICATOR").map bliIndex
  let values := nums raw "Value"
  -- the minimum and maximum of each indicator
  let mut range : Std.HashMap String (Float × Float) := {}
  for i in [0:raw.nrows] do
    let v := values[i]!
    range := range.insert indicators[i]! <| match range[indicators[i]!]? with
      | some (lo, hi) => (min lo v, max hi v)
      | none => (v, v)
  -- the sum and count of the normalized values by country and topic
  let mut index : Std.HashMap (String × String) Nat := {}
  let mut groups : Array (String × String × Float × Nat) := #[]
  for i in [0:raw.nrows] do
    let (lo, hi) := range[indicators[i]!]!
    let x := (values[i]! - lo) / (hi - lo)
    let key := (countries[i]!, topics[i]!)
    match index[key]? with
    | some k =>
      let (c, t, s, n) := groups[k]!
      groups := groups.set! k (c, t, s + x, n + 1)
    | none =>
      index := index.insert key groups.size
      groups := groups.push (key.1, key.2, x, 1)
  return groups.map fun (c, t, s, n) => (c, t, s / n.toFloat)

/-- The sum of the means of country `c`. -/
def sumOf (c : String) : Float := means.foldl (fun a r => if r.1 == c then a + r.2.2 else a) 0

/-- The rows of the table, without the OECD total. -/
def dfRows : Array (String × String × Float × Float) :=
  (means.filter (·.1 != "OECD - Total")).map fun r => (rename r.1, r.2.1, r.2.2, sumOf r.1)

/-- The table of `dfRows`. -/
def df : DataTable := .ofColumns! #[
  ("Country", .of (dfRows.map (·.1))),
  ("Topic", .of (dfRows.map (·.2.1))),
  ("Value", .of (dfRows.map (·.2.2.1))),
  ("Value_sum", .of (dfRows.map (·.2.2.2)))]

/-- The topics, in the order in which they appear (`unique(df.Topic)`). -/
def topics : Array Value := (firsts (strs df "Topic")).map .string

/-- The plot, or the empty diagram if it fails. -/
def plotD (p : Except String Plot) : 𝕋 Mark :=
  match p with
  | .ok p => ((p : Mark) : 𝕋 Mark)
  | .error _ => NilD

/-- The number of column `c` in the first row. -/
def num (rows : DataTable) (c : String) : Float := ((rows.get? 0 c).bind number?).getD 0

-- The table agrees with the DataFrames.jl code above (446 rows; the first and last rows).
#guard df.nrows == 446
#guard (num df "Value" - 0.42156648588331513).abs < 1e-12
#guard (num df "Value_sum" - 6.547855775257226).abs < 1e-12
#guard (strs df "Country").back! == "Costa Rica"
#guard ((nums df "Value").back! - 0.6312056737588652).abs < 1e-12
#guard firsts (strs df "Topic") ==
  #["JE", "CG", "HO", "PS", "IW", "SC", "ES", "EQ", "HS", "SW", "WL"]

/-! ### 5.1 Scatter Plot -/

/-
scatter_plt = Plot(
    title="Scatter Plot",
    figsize=(1000,200),
    data=df,
    config=(
        xaxis=(title="Countries", ticktextangle=π/2),
        yaxis=(title="Value in Topics",),
        ),
    encodings=(
        x = (field = :Country, datatype = :n),
        y = (field = :Value, datatype = :q),
        color = (field = :Topic, datatype=:n,scale_domain=unique(df.Topic),scale_range=rainbow_12),
    ),
    graphic = ∑(row->begin
            T(row[:x],row[:y])*S(:fill=>row[:color],:opacity=>0.8)*Circle(r=3)
        end)
);

draw(scatter_plt, width=800)
-/
def color : PartialEncoding :=
  { field := "Topic", datatype := some .nominal, domain := some (.values topics),
    codomain := some (.scheme rainbow12Scheme) }

def scatterPlt : Except String Plot :=
  Plot.of df #[
      ("x", { field := "Country", datatype := some .nominal }),
      ("y", { field := "Value", datatype := some .quantitative }),
      ("color", color)]
    (∑ fun row =>
      translate ![num row "x", num row "y"] *
        (({ fill_color := row.getColor? 0 "color", opacity := some 0.8 } : Style) *
          ((Prim.circle 3 : Mark) : 𝕋 Mark)))
    { title := "Scatter Plot"
      figsize := (1000, 200)
      xaxis := { title := some "Countries", ticktextangle := π / 2 }
      yaxis := { title := some "Value in Topics" } }

#diagram VizBackend.draw₁ (plotD scatterPlt)

/-! ### 5.2 Flower Plot -/

/-
flowerplt = Plot(
    title="MyPlot",
    figsize=(1000,200),
    data=df,
    config=(
        xaxis=(title="Countries", ticktextangle=π/2),
        yaxis=(title="Value in Topics",),
        ),
    encodings=(
        x = (field = :Country, datatype = :n),
        y = (field = :Value_sum, datatype = :q),
        color = (field = :Topic, datatype=:n,scale_domain=unique(df.Topic),scale_range=rainbow_12),
        h = (field=:Value, datatype=:q, scale=IdScale()),
    ),
    graphic= ∑(i=:x,orderby=:x, row-> begin
                T(first(row.:x),first(row.:y))U(20)Flower(row.h, 0.30*row.h,row.color)
            end
            )
);

draw(flowerplt,width=800)
-/
def flowerPlt : Except String Plot :=
  Plot.of df #[
      ("x", { field := "Country", datatype := some .nominal }),
      ("y", { field := "Value_sum", datatype := some .quantitative }),
      ("color", color),
      ("h", { field := "Value", datatype := some .quantitative, scale := some .identity })]
    (∑ (i := "x") (orderby := "x") fun rows =>
      let h := nums rows "h"
      translate ![num rows "x", num rows "y"] * (scale 20 *
        ((({ heights := h, widths := h.map (0.30 * ·), colors := strs rows "color" } :
          Flower) : Mark) : 𝕋 Mark)))
    { title := "MyPlot"
      figsize := (1000, 200)
      xaxis := { title := some "Countries", ticktextangle := π / 2 }
      yaxis := { title := some "Value in Topics" } }

#diagram VizBackend.draw₁ (plotD flowerPlt)

/-! ### 5.3 Plant Plot -/

/-
plt = Plot(
        figsize=(1000,200),
        data=df,
        config=(
            frame=NilD(),
            grid=NilD(),
            xaxis=(ticktexts="",tickmark=NilD()),
            yaxis=(axisarrow=NilD(),title=""),
            ),
        encodings=(
            x = (field = :Country, datatype = :n),
            y = (field = :Value_sum, datatype = :q, scale_domain=(0,8)),
            color = (field = :Topic, datatype=:n,scale_domain=unique(df.Topic),scale_range=rainbow_12),
            h = (field=:Value, datatype=:q, scale=IdScale(),),
            text=(field=:Country,datatype=:n, scale=IdScale()),
        ),
        graphic = ∑(i=:x, rows-> begin
                    T(rows.:x[1],0) * U(20)*
                    Plant(
                        flower_heights=rows.h,
                        flower_widths =0.30rows.h,
                        flower_colors=rows.color,
                        stem_height=rows.y[1]/20,
                        stem_text=rows.text[1]
                    )
            end)
    )
draw(plt,width=800)
-/
/-- The plant of the rows of a country. -/
def plantOf (rows : DataTable) : 𝕋 Mark :=
  let h := nums rows "h"
  let p : Plant := {
    flower_heights := h
    flower_widths := h.map (0.30 * ·)
    flower_colors := strs rows "color"
    stem_height := num rows "y" / 20
    stem_text := (strs rows "text")[0]! }
  translate ![num rows "x", 0] * (scale 20 * ((p : Mark) : 𝕋 Mark))

def plt : Except String Plot :=
  Plot.of df #[
      ("x", { field := "Country", datatype := some .nominal }),
      ("y", { field := "Value_sum", datatype := some .quantitative,
              domain := some (.interval 0 8) }),
      ("color", color),
      ("h", { field := "Value", datatype := some .quantitative, scale := some .identity }),
      ("text", { field := "Country", datatype := some .nominal, scale := some .identity })]
    (∑ (i := "x") plantOf)
    { figsize := (1000, 200)
      frame := some NilD
      grid := some NilD
      -- Julia's `ticktexts = ""` is the same text for every tick
      xaxis := { ticktexts := some ((firsts (strs df "Country")).map fun _ => "")
                 tickmark := some NilD }
      yaxis := { axisarrow := some NilD, title := some "" } }

#diagram VizBackend.draw₁ (plotD plt)

end Gallery.Moritz
