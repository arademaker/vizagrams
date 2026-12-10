import Vizagrams

/-!
# Gallery: Nightingale's Rose Diagram

The gallery page "Nightingale's Rose Diagram" of Vizagrams.jl
(`docs/src/gallery/nightingale.md`, commit 1d9923a), with the Julia code in comments above
the Lean code. It recreates Florence Nightingale's rose diagram of the causes of mortality
in the army in the East.

- The data are `docs/src/assets/nightingale1.csv` and `nightingale2.csv` of Vizagrams.jl
  (MIT license), copied to `Test/Gallery/data/` and read when this file is compiled. There
  are no date columns yet (#54): the dates are strings, used only to group the rows.
- Julia's `hconcat(rows, rmaj=rmaj, rmin=rmin)` is `DataTable.addColumn`.
-/

open GraphicalMark GraphicalPrimitive FreeMonad LinearAlgebra Envelope Sty
open Marks Plots Encodings
open DataTable (Value)

namespace Gallery.Nightingale

/-
path = joinpath(pkgdir(Vizagrams), "docs", "src", "assets", "nightingale1.csv")
df1 = DataFrame(CSV.File(path));
path = joinpath(pkgdir(Vizagrams), "docs", "src", "assets", "nightingale2.csv")
df2 = DataFrame(CSV.File(path));
-/
def df1 : DataTable := (DataTable.ofCSV (include_str "data/nightingale1.csv")).toOption.getD {}
def df2 : DataTable := (DataTable.ofCSV (include_str "data/nightingale2.csv")).toOption.getD {}

/-- `Dates.LOCALES["english"].months` -/
def months : Array String := #["January", "February", "March", "April", "May", "June", "July",
  "August", "September", "October", "November", "December"]

/-- The colors close to the original diagram. -/
def colors : Array Value := #["#93bee2ff", "#f2a4abff", "#808080ff"].map .string

/-- The number of column `c` in a row. -/
def num (row : DataTable) (c : String) : Float := ((row.get? 0 c).bind number?).getD 0

/-- The numbers of column `c`. -/
def nums (d : DataTable) (c : String) : Array Float :=
  (Array.range d.nrows).map fun i => ((d.get? i c).bind number?).getD 0

/-- The running sums of `xs` (`cumsum`). -/
def cumsum (xs : Array Float) : Array Float :=
  xs.foldl (fun s x => s.push (s.back?.getD 0 + x)) #[]

/-- The rows of one date with the columns `rmaj` and `rmin`, the outer and inner radii of its
slices, stacked in the order of the causes (`hconcat(rows, rmaj=rmaj, rmin=rmin)`). -/
def stacked (rows : DataTable) : DataTable :=
  let rmaj := cumsum (nums rows "r")
  let rmin := #[0] ++ rmaj.pop
  ((rows.addColumn "rmaj" (.of rmaj)) >>= (·.addColumn "rmin" (.of rmin))).toOption.getD rows

/-- The slices of one date, rotated by `θ` from their angle. -/
def slices (rows : DataTable) (θ : Float) : 𝕋 Mark :=
  (∑ fun row =>
    ({ fill_color := row.getColor? 0 "color", opacity := some 1 } : Style) *
      ((Prim.slice (num row "rmaj") (num row "rmin") ![0, 0] (π / 6) (num row "angle" + θ) :
        Mark) : 𝕋 Mark)).eval (stacked rows)

/-- The plot, or the empty diagram if it fails. -/
def plotD (p : Except String Plot) : 𝕋 Mark :=
  match p with
  | .ok p => ((p : Mark) : 𝕋 Mark)
  | .error _ => NilD

/-! ## 2. Initial Polar Plot -/

/-
plt = Plot(
    data=df1,
    config=(
        raxis=(angle=3π/4,tickvalues=[0,20,40,60,80,100]),
        coordinate=:polar,
        figsize=(300,300),
        ),
    encodings=(
        r = (
            field=:countsqr,
            datatype=:q,
            scale_domain =(0,100),),
        angle = (
            field=:month,
            datatype=:n,
            scale_domain = Dates.LOCALES["english"].months,
            ),
        cause=(field=:order,scale=IdScale()),
        color = (field=:cause,scale_range=colors),
        date = (field=:datetime,scale=IdScale()),
    ),
    graphic = ∑(i=:date,orderby=:cause,descend=false) do rows
        rmaj = cumsum(rows.r)
        rmin = vcat(0,rmaj[begin:end-1])
        ∑() do row
            S(:fill=>row.color,:opacity=>1.0)*
            Slice(rmajor=row.rmaj,rminor=row.rmin,θ=row.angle+π/2-π/12,ang=π/6)
        end(hconcat(rows,rmaj=rmaj,rmin=rmin))
    end
);

draw(plt, height=500)
-/
def plt : Except String Plot :=
  Plot.of df1 #[
      ("r", { field := "countsqr", datatype := some .quantitative,
              domain := some (.interval 0 100) }),
      ("angle", { field := "month", datatype := some .nominal,
                  domain := some (.values (months.map .string)) }),
      ("cause", { field := "order", scale := some .identity }),
      ("color", { field := "cause", codomain := some (.values colors) }),
      ("date", { field := "datetime", scale := some .identity })]
    (∑ (i := "date") (orderby := "cause") fun rows => slices rows (π / 2 - π / 12))
    { raxis := { angle := 3 * π / 4, tickvalues := some (#[0, 20, 40, 60, 80, 100].map .float) }
      coordinate := some .polar
      figsize := (300, 300) }

#diagram VizBackend.draw₁ (plotD plt)

/-! ## 3. Rose Diagram -/

/-
function roseplot(data; title="",legends=true, legend_transform=T(0,0))
    if legends == false
        legends = NilD()
    else
        legends = (;transform=legend_transform)
    end
    return Plot(
        data=data,
        title=T(0,100)TextMark(text=title, fontsize=8),
        config=(
            coordinate=:polar,
            frame=NilD(),
            grid=NilD(),
            axes=NilD(),
            legends=legends,
            ),
        encodings=(
            r = (
                field=:countsqr,
                datatype=:q,
                scale_domain =(0,100), scale_range=(1,150)),
            angle = (
                field=:month,
                datatype=:n,
                scale_domain = Dates.LOCALES["english"].months,
                scale_range = collect(range(0, -2π; length=12 + 1))[begin:(end-1)]
                ),
            month=(field=:month, datatype=:n,scale=IdScale()),
            cause=(field=:order,scale=IdScale()),
            color = (field=:cause,scale_range=colors),
            date = (field=:datetime,scale=IdScale()),
        ),
        graphic = data->
        R(-π/2)*∑(i=:date,orderby=:cause,descend=false) do rows
            rmaj = cumsum(rows.r)
            rmin = vcat(0,rmaj[begin:end-1])
            slices = ∑() do row
                S(:fill=>row.color,:opacity=>1.0)*
                Slice(rmajor=row.rmaj,rminor=row.rmin,θ=row.angle-1.5π-π/12,ang=π/6)
            end(hconcat(rows,rmaj=rmaj,rmin=rmin))

            r_text = max(rmaj[end]+5,50)
            x = cos(rows.angle[1]) * r_text
            y = sin(rows.angle[1]) * r_text
            return slices +
                   T(x,y)TextMark(text=rows.month[1],angle=rows.angle[1]-π/2,fontsize=4)
        end(data)
    );
end
-/
/-- The slices of one date, and the name of its month at their end. -/
def rose (rows : DataTable) : 𝕋 Mark :=
  let rmaj := cumsum (nums rows "r")
  let rText := max (rmaj.back?.getD 0 + 5) 50
  let angle := num rows "angle"
  let month := ((rows.get? 0 "month").bind (·.toString?)).getD ""
  slices rows (-1.5 * π - π / 12) +
    translate ![Float.cos angle * rText, Float.sin angle * rText] *
      ((({ text := month, angle := angle - π / 2, fontsize := 4 } : TextMark) : Mark) : 𝕋 Mark)

/-- The rose diagram of `data`, with a title, and with its legends at `legends` (none if
`none`). -/
def roseplot (data : DataTable) (title : String := "")
    (legends : Option Mat2Vec2 := some identity) : Except String Plot :=
  Plot.of data #[
      ("r", { field := "countsqr", datatype := some .quantitative,
              domain := some (.interval 0 100), codomain := some (.interval 1 150) }),
      ("angle", { field := "month", datatype := some .nominal,
                  domain := some (.values (months.map .string)),
                  codomain := some (.values ((Array.range 12).map fun i =>
                    .float (-2 * π * i.toFloat / 12))) }),
      ("month", { field := "month", datatype := some .nominal, scale := some .identity }),
      ("cause", { field := "order", scale := some .identity }),
      ("color", { field := "cause", codomain := some (.values colors) }),
      ("date", { field := "datetime", scale := some .identity })]
    (GraphicExpression.ofFn fun data =>
      rotate (-π / 2) * (∑ (i := "date") (orderby := "cause") rose).eval data)
    { titlemark := some (translate ![0, 100] *
        ((({ text := title, fontsize := 8 } : TextMark) : Mark) : 𝕋 Mark))
      coordinate := some .polar
      frame := some NilD
      grid := some NilD
      axes := some NilD
      legends := if legends.isNone then some NilD else none
      legends_transform := legends }

/-
rose1 = roseplot(df1, title="April 1854 to March 1855",legends=false)
rose2 = roseplot(df2, title="April 1855 to March 1856",
                legends=true,legend_transform=T(-50,-90)U(0.7))

draw(rose2 + T(300,0)rose1,height=400,width=800)
-/
def rose1 : Except String Plot := roseplot df1 "April 1854 to March 1855" none
def rose2 : Except String Plot :=
  roseplot df2 "April 1855 to March 1856" (some (translate ![-50, -90] ∘ₜ scale 0.7))

def roses : 𝕋 Mark := plotD rose2 + translate ![300, 0] * plotD rose1

#diagram VizBackend.draw₁ roses

/-! ## 4. Complete Rose Diagram -/

/-
ang = -π/2 + π/12 + getscale(rose1,:angle)("April")
x = cos(ang)*90
y = sin(ang)*90

posrose1 = [x,y]
posrose1 = T(300,0)(posrose1)

ang = -π/2 + π/12 + getscale(rose2,:angle)("April")
x = cos(ang)*60
y = sin(ang)*60
posrose2 = [x,y]

l = S(:strokeDasharray=>5)Line([posrose1,[100,-50],posrose2])
d = rose2 + T(300,0)rose1 + l

maintitle = TextMark(text="Diagram of the Causes of Mortality",fontfamily="monospace")
subtitle = TextMark(text="in the Army in the East",fontfamily="monospace")
title = maintitle ↓ (T(0,-5),subtitle)

d = d + T(0,150)acenter(d,title)*title

draw(d,height=400,width=800)
-/
/-- The angle of April in a rose plot (`getscale(rose, :angle)("April")`). -/
def april (p : Except String Plot) : Float :=
  ((p.toOption.bind (·.getscale "angle")).bind fun s => (s (.string "April")).bind number?).getD 0

def posrose1 : Vec2 :=
  let ang := -π / 2 + π / 12 + april rose1
  ![Float.cos ang * 90 + 300, Float.sin ang * 90]

def posrose2 : Vec2 :=
  let ang := -π / 2 + π / 12 + april rose2
  ![Float.cos ang * 60, Float.sin ang * 60]

/-- The dashed line between the roses. The backend draws only preset dash patterns, so
`:strokeDasharray => 5` is `dashed` (DEVIATIONS.md, "Dashed strokes"). -/
def l : 𝕋 Mark :=
  ({ stroke_dash := some .dashed } : Style) *
    ((Prim.polyline #[posrose1, ![100, -50], posrose2] : Mark) : 𝕋 Mark)

def maintitle : 𝕋 Mark :=
  (({ text := "Diagram of the Causes of Mortality", fontfamily := "monospace" } : TextMark) :
    Mark)
def subtitle : 𝕋 Mark :=
  (({ text := "in the Army in the East", fontfamily := "monospace" } : TextMark) : Mark)
def title : 𝕋 Mark := maintitle ↓[5] subtitle

def d₀ : 𝕋 Mark := roses + l
def d : 𝕋 Mark := d₀ + translate ![0, 150] * (acenter d₀ title * title)

#diagram VizBackend.draw₁ d

end Gallery.Nightingale
