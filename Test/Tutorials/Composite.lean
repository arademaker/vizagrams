import Test.Tutorials.Customization

/-!
# Tutorial 7: Composite Visualizations

The tutorial "7 - Composite Visualizations" of Vizagrams.jl
(`docs/src/tutorials/7_composite.md`, commit 1d9923a), with the Julia code in comments above
the Lean code: plots side by side (facets), plots inside plots (nesting), and plots joined by
lines across their axes.

- The cars are those of tutorial 4 (`Test/Tutorials/Expressiveness.lean`), with the year as a
  number (`70` for `1970-01-01`), as the Julia tutorial makes it.
- Julia draws the data of section 3 at random (`randn`, `rand` after `Random.seed!(4)`);
  `data/admissions.csv` holds the numbers that its code draws (see `data/README.md`).
-/

open GraphicalMark GraphicalPrimitive FreeMonad LinearAlgebra Envelope Sty
open Marks Plots Encodings VizBackend
open DataTable (Value)
open Tutorials.Expressiveness (plotD num nums mean groups firstStrs white)
open Tutorials.Customization (black text)

namespace Tutorials.Composite

/-- A plot as a tree. -/
def plotT (p : Plot) : 𝕋 Mark := ((p : Mark) : 𝕋 Mark)

/-- The texts of column `c`. -/
def strs (d : DataTable) (c : String) : Array String :=
  (Array.range d.nrows).map fun i => ((d.get? i c).bind Value.toString?).getD ""

/-
df = DataFrame(dataset("cars"));
df[!,:Year] = map(x->parse(Int,x[3:4]),df.Year)
df = dropmissing(df);
-/
/-- The cars, with the year as a number (`parse(Int, x[3:4])`). -/
def df : DataTable :=
  let cars := Expressiveness.df
  let years : Array Int := (strs cars "Year").map fun y =>
    ((String.ofList ((y.toList.drop 2).take 2)).toInt?).getD 0
  .ofColumns! <| cars.columnNames.map fun n =>
    (n, if n == "Year" then .of years else (cars.column? n).getD (.of (#[] : Array Int)))

#guard (df.get? 0 "Year") == some (.int 70) ∧ (df.get? (df.nrows - 1) "Year") == some (.int 82)

/-! ## 1.1 Facet Plot via Diagramming -/

/-- The channels of a facet: the horsepower and the miles per gallon of the cars. -/
def facetChannels : Array (String × Channel) :=
  #[("x", { source := "Horsepower", domain := some (.interval 40 250) }),
    ("y", { source := "Miles_per_Gallon", domain := some (.interval 0 50) })]

/-
facet = ∑(i=:Origin,op=→) do gdf
    Plot(
        title=gdf.Origin[1],
        config=(;legends=NilD()),
        data=gdf,
        x=(field=:Horsepower,scale_domain=(40,250)),
        y=(field=:Miles_per_Gallon,scale_domain=(0,50)),
    )
end(df)

draw(facet,width=800)
-/
/-- The facets, one plot per origin, with `channels` for each. -/
def facets (channels : Array (String × Channel)) : 𝕋 Mark :=
  -- Julia's `∑` groups in the order of first appearance (USA, Japan, Europe) and puts the
  -- last group first; Lean's puts the first group first. Ordering by origin gives Julia's
  -- order here (Europe, Japan, USA).
  (∑ (i := "Origin") (op := (· → ·)) (orderby := "Origin") fun gdf =>
    plotD <| plot channels gdf
      (config := { title := (strs gdf "Origin")[0]!, legends := some NilD })).eval df

def facet : 𝕋 Mark := facets facetChannels

#diagram draw₁ facet

/-
colorscale = infer_scale(data=df.Origin, variable=:color)
facet = ∑(i=:Origin,op=→) do gdf
    Plot(
        title=gdf.Origin[1],
        config=(;legends=NilD()),
        data=gdf,
        x=(field=:Horsepower,scale_domain=(40,250)),
        y=(field=:Miles_per_Gallon,scale_domain=(0,50)),
        color=(value=row->colorscale(row.Origin),scale=IdScale()),
    )
end(df)

draw(facet,width=800)
-/
/-- The color scale of the origins (`infer_scale(data = df.Origin, variable = :color)`). -/
def colorscale : Option Scale :=
  ((df.column? "Origin").map fun c => inferScale c "color" { field := "Origin" }).bind
    (·.toOption)

/-- The color of the origin of a row. -/
def colorOf (row : DataTable) : String :=
  ((colorscale.bind fun s => (row.get? 0 "Origin").bind s).bind Value.toString?).getD ""

def coloredFacet : 𝕋 Mark :=
  facets (facetChannels.push ("color", { source := .row colorOf, scale := some .identity }))

#diagram draw₁ coloredFacet

/-! ## 1.2 Facet Plot via Plot Specification -/

/-
facet = Plot(
    config=(
        figsize=(300,200),
        coordinate=nothing,
        frame=NilD(),
        legends=(;transform=T(1030,200)),
        ),
    data=df,
    x=(field=:Horsepower,scale=IdScale()),
    y=(field=:Miles_per_Gallon,scale=IdScale()),
    color=(field=:Origin,),
    origin=(field=:Origin,scale=IdScale()),

    graphic= data->begin
        ∑(i=:color,op=(x,y)->x→(T(10,0),y)) do gdf
            Plot(
                title=gdf.origin[1],
                config=(legends=NilD(),xaxis=(;title="")),
                data=gdf,
                x=(field=:x,scale_domain=(0,250)),
                y=(field=:y,scale_domain=(0,50)),
                color=(field=:color,scale=IdScale()))
        end(data)↓(T(0,-10),TextMark(text="Horsepower",pos=[150,0]))
    end
)
draw(facet,width=800)
-/
/-- The plot of the cars of one origin, from the scaled data of the outer plot. -/
def innerFacet (gdf : DataTable) : 𝕋 Mark :=
  plotD <| plot
    #[("x", { source := "x", domain := some (.interval 0 250) }),
      ("y", { source := "y", domain := some (.interval 0 50) }),
      ("color", { source := "color", scale := some .identity })]
    gdf (config := { title := (strs gdf "origin")[0]!, legends := some NilD,
                     xaxis := { title := some "" } })

def specFacet : 𝕋 Mark := plotD <| plot
  #[("x", { source := "Horsepower", scale := some .identity }),
    ("y", { source := "Miles_per_Gallon", scale := some .identity }),
    ("color", "Origin"),
    ("origin", { source := "Origin", scale := some .identity })]
  df
  (graphic := .ofFn fun data =>
    -- `x → (T(10, 0), y)` is `x →[10] y`; `↓ (T(0, -10), …)` is `↓[10]`
    (∑ (i := "color") (op := fun a b => a →[10] b) (orderby := "origin") innerFacet).eval data
      ↓[10]
      text { text := "Horsepower", pos := ![150, 0] })
  -- Julia's `coordinate = nothing` overrides the cartesian default: the plot has no axes and
  -- no grid. In Lean `coordinate := none` means "infer it", so the axes and grid are removed.
  (config := { figsize := (300, 200), frame := some NilD, axes := some NilD,
               grid := some NilD, legends_transform := some (translate ![1030, 200]) })

#diagram draw₁ specFacet

/-! ## 2. Nesting -/

/-
plt = Plot(
    data=df,
    figsize=(500,300),
    x=(field=:Year,scale_domain=(68,84)),
    y=:Cylinders,
    color = (field=:Origin,datatype=:n,),
    angle = (field=:Origin, scale=IdScale()),
    size = (field=:Acceleration, scale_range=(2.0,20)),
    graphic= ∑(i=:x,∑(i=:y) do rows
            acc = mean(rows.size)
            countvalues = sort(countmap(rows.color))
            colors = collect(keys(countvalues))
            angles = 2π.*values(countvalues)./length(rows.angle)
            T(rows.x[1],rows.y[1])U(acc)*
            Pizza(angles=angles,colors=colors,style=S(:strokeWidth=>0.5))
    end)
)

draw(plt)
-/
/-- The pie of the cars of one year and number of cylinders: a slice per origin, as large as
its share of the cars, in the order of the colors (`sort(countmap(rows.color))`). -/
def pie (rows : DataTable) : 𝕋 Mark :=
  let cs := strs rows "color"
  let colors := (cs.foldl (fun acc c => if acc.contains c then acc else acc.push c) #[]).qsort
    (· < ·)
  let angles := colors.map fun c =>
    2 * π * (cs.filter (· == c)).size.toFloat / (strs rows "angle").size.toFloat
  translate ![num rows "x", num rows "y"] * (scale (mean rows "size") *
    ((({ angles, colors := colors.map fun c => (Color.of_hex? c).getD black,
         style := { stroke_width := some (.px 0.5) } } : Pizza) : Mark) : 𝕋 Mark))

def pies : 𝕋 Mark := plotD <| plot
  #[("x", { source := "Year", domain := some (.interval 68 84) }),
    ("y", "Cylinders"),
    ("color", { source := "Origin", datatype := some .nominal }),
    ("angle", { source := "Origin", scale := some .identity }),
    ("size", { source := "Acceleration", codomain := some (.interval 2 20) })]
  df (graphic := ∑ (i := "x") (∑ (i := "y") pie)) (config := { figsize := (500, 300) })

#diagram draw₁ pies

/-
plt = Plot(
    config=(;
        figsize=(400,170),
        frame=NilD(),
        xaxis=(;axisarrow=NilD(),tickmark=NilD()),
        yaxis=(;axisarrow=NilD(),tickmark=S(:opacity=>0)Circle(r=2),ticktextangle=π/2),
        xgrid=NilD(),
        ygrid=(;style=S(:strokeWidth=>48,:vectorEffect=>"none",:strokeOpacity=>0.03)),
        legends=(;transform=T(420,120)U(0.5))
        ),
    data=df,
    x=(field=:Cylinders),
    y=(field=:Origin),
    color=(field=:Acceleration,),
    horsepower=(field=:Horsepower,scale=IdScale()),
    miles=(field=:Miles_per_Gallon,scale=IdScale()),
    cylinder=(field=:Cylinders,scale=IdScale(),datatype=:o),
    origin=(field=:Origin,scale=IdScale()),

    graphic=
        ∑(i=:cylinder,orderby=:cylinder,descend=true,
            ∑(i=:origin,orderby=:origin,) do gdf
                T(gdf.x[1],gdf.y[1])*
            centralize_graphic(U(0.19)*
                Plot(
                    config=(
                        frame_style=S(:fill=>:white,:fillOpacity=>1.0,),
                        legends=NilD(),
                        yaxis=(;title=""),
                        xaxis=(;title="")),
                    data=gdf,
                    x=(field=:horsepower,scale_domain=(0,250)),
                    y=(field=:miles,scale_domain=(0,50)),
                    color=(field=:color,scale=IdScale())
            ))
            end
    )
)
draw(plt,width=800)
-/
/-- The small plot of the cars of one number of cylinders and origin, centered at its place. -/
def smallPlot (gdf : DataTable) : 𝕋 Mark :=
  translate ![num gdf "x", num gdf "y"] * centralize_graphic (scale 0.19 * plotD (plot
    #[("x", { source := "horsepower", domain := some (.interval 0 250) }),
      ("y", { source := "miles", domain := some (.interval 0 50) }),
      ("color", { source := "color", scale := some .identity })]
    gdf (config := { frame_style := { fill_color := some white, fill_opacity := some 1 },
                     legends := some NilD, yaxis := { title := some "" },
                     xaxis := { title := some "" } })))

/-- The y grid: wide bands, 48 units wide whatever the scale (`:vectorEffect => "none"`). -/
def bands : Style := { stroke_width := some (.abs 48), stroke_opacity := some 0.03 }

def nested : 𝕋 Mark := plotD <| plot
  #[("x", "Cylinders"), ("y", "Origin"), ("color", "Acceleration"),
    ("horsepower", { source := "Horsepower", scale := some .identity }),
    ("miles", { source := "Miles_per_Gallon", scale := some .identity }),
    ("cylinder", { source := "Cylinders", scale := some .identity,
                   datatype := some .ordinal }),
    ("origin", { source := "Origin", scale := some .identity })]
  df
  (graphic := ∑ (i := "cylinder") (orderby := "cylinder") (descend := true)
    (∑ (i := "origin") (orderby := "origin") smallPlot))
  (config := {
    figsize := (400, 170)
    frame := some NilD
    xaxis := { axisarrow := some NilD, tickmark := some NilD }
    yaxis := { axisarrow := some NilD, ticktextangle := π / 2,
               tickmark := some (({ opacity := some 0 } : Style) *
                 ((Prim.circle 2 : Mark) : 𝕋 Mark)) }
    xgrid := { mark := some NilD }
    ygrid := { style := some bands }
    legends_transform := some (translate ![420, 120] * scale 0.5) })

#diagram draw₁ nested

/-! ## 3. Integrated -/

/-
Random.seed!(4)
toefl = 10randn(100) .+ 300
rating = 10randn(100) .+ 100
score = 5rand(100) .+ 5;
accept = rand([0,0,1],100);
df = DataFrame(:toefl=>toefl,:rating=>rating,:score=>score,:accept=>accept);
-/
def admissions : DataTable :=
  (DataTable.ofCSV (include_str "data/admissions.csv")).toOption.getD {}

def toefl : Array Float := nums admissions "toefl"
def rating : Array Float := nums admissions "rating"
def score : Array Float := nums admissions "score"
def accept : Array Float := nums admissions "accept"

#guard admissions.nrows == 100 ∧ (accept.filter (· == 1)).size == 35

/-
plt_accept = Plot(
    title = "Acceptance",
    config=(;grid=NilD(),
        xaxis=(;title="count"),
        yaxis=(;title=""),
        ),
    data=df,
    x=(value=row->sum(df.accept .== row.accept),scale_domain=(0,70)),
    y=:accept,
    graphic=∑(i=:y) do rows
        S(:fill=>:steelblue)T(0,rows.y[1])Bar(w=rows.x[1],h=50,orientation=:h)
    end
)
draw(plt_accept)
-/
/-- A horizontal bar of width `w` and height `h`, at height `y`. -/
def hbar (y w h : Float) (s : Style) : 𝕋 Mark :=
  s * (translate ![0, y] * ((({ w, h, orientation := .h } : Bar) : Mark) : 𝕋 Mark))

def pltAccept : Except String Plot := plot
  #[("x", { source := .row fun r => (accept.filter (· == num r "accept")).size,
            domain := some (.interval 0 70) }),
    ("y", "accept")]
  admissions
  (graphic := ∑ (i := "y") fun rows =>
    hbar (num rows "y") (num rows "x") 50 { fill_color := some steelblue })
  (config := { title := "Acceptance", grid := some NilD, xaxis := { title := some "count" },
               yaxis := { title := some "" } })

#diagram draw₁ (plotD pltAccept)

/-
function tohist(data, title)
    Plot(
        title = title,
        config=(;
            grid=NilD(),
            xaxis=(;title="count"),
            yaxis=(;tickvalues=bin_edges(data),title=""),
            ),
        y = bindata(data),
        x = (value=countbin(data),scale_domain=(0,maximum(countbin(data))+2)),

        graphic = data-> begin
        # compute the bin width
        w = let
            u = sort(unique(data.y))
            u[2]-u[1]-1
        end

        # draw each bar
        ∑(i=:y) do row
                S(:fillOpacity=>0.9,:fill=>:steelblue)*
                T(0,row.y[1])Bar(h=w,w=row.x[1],orientation=:h)
        end(data)
    end
    )
end

data = [toefl,rating,score]
plts = map(x->tohist(x[1],x[2]),zip(data,["TOEFL","RATING","SCORE"]));
plts = vcat(plts,plt_accept)
plt = reduce((x,y)->x→(T(10,0),y),plts);

draw(plt,width=800)
-/
/-- The histogram of `data`, with bars as wide as the bins less 1. -/
def tohist (data : Array Float) (title : String) : Except String Plot :=
  let counts := countbin data
  plot #[("y", .of (bindata data)),
      ("x", { source := .of counts,
              domain := some (.interval 0 (counts.foldl max 0 + 2)) })]
    (graphic := .ofFn fun d =>
      let u := (nums d "y").foldl (fun acc v => if acc.contains v then acc else acc.push v) #[]
        |>.qsort (· < ·)
      let w := u[1]! - u[0]! - 1
      (∑ (i := "y") fun row =>
        hbar (num row "y") (num row "x") w
          { fill_opacity := some 0.9, fill_color := some steelblue }).eval d)
    (config := { title, grid := some NilD, xaxis := { title := some "count" },
                 yaxis := { tickvalues := some ((bin_edges data).map .float),
                            title := some "" } })

def plts : Array (Except String Plot) :=
  #[tohist toefl "TOEFL", tohist rating "RATING", tohist score "SCORE", pltAccept]

/-- The plots side by side, 10 apart (`reduce((x, y) -> x → (T(10, 0), y), plts)`). -/
def plt : 𝕋 Mark :=
  ((plts.map plotD).toList.tail).foldl (fun a b => a →[10] b) (plotD plts[0]!)

#diagram draw₁ plt

/-
gs = getmarkpath(Plot,plt,G)
lines = mapreduce(+,1:10) do i
    pts = map(zip(plts,[:toefl,:rating,:score,:accept],gs)) do row
        y = getscale(row[1],:y)(df[i,row[2]])
        pos = row[3]([0.0,y])
        pos = row[3]([0.0,y])
    end
    S(:stroke=>:orange)Line(pts)
end

d = plt + lines
draw(d,width=800)
-/
def orange : Color := .rgb 1 (165 / 255) 0

/-- The transformation of each plot of `plt` (`getmarkpath(Plot, plt, G)`). -/
def gs : Array Mat2Vec2 := getmarkpathG Plot plt

/-- The line of row `i` across the plots: its value on the y axis of each. -/
def lineOf (i : Nat) : 𝕋 Mark :=
  let columns := #["toefl", "rating", "score", "accept"]
  let pts := (Array.range 4).map fun k =>
    let y := ((plts[k]!.toOption.bind (·.getscale "y")).bind fun s =>
      ((admissions.get? i columns[k]!).bind s).bind number?).getD 0
    let g : Mat2Vec2 := gs[k]!
    LinearAlgebra.apply g ![0, y]
  ({ stroke_color := some orange } : Style) * ((Prim.polyline pts : Mark) : 𝕋 Mark)

def lines : 𝕋 Mark := (List.range 10).foldl (fun acc i => acc + lineOf i) NilD

def d : 𝕋 Mark := plt + lines

#diagram draw₁ d

end Tutorials.Composite
