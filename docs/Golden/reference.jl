# Reference SVGs for the golden tests, produced by Vizagrams.jl.
#
# Generated with Julia 1.13.4 and Vizagrams.jl 0.2.16 (commit 1d9923a), with StructArrays.jl
# for the data of the `gexpr_*` cases. Run it once after
# changing the cases; CI only reads the committed files in `ref/`:
#
#     julia --project=<env with Vizagrams.jl> docs/Golden/reference.jl
#
# Each case is a diagram of the Vizagrams.jl README, of the tutorial "Basics of Diagram
# Drawing" (docs/src/tutorials/1_basics.md, block number in the name), or a check of the
# default style (`default_*`), or a check of opacity, text, arrows, alignment or guides
# (frames, grids, axes, legends), or a plot of the thesis (Code 5.10–5.12). `docs/Golden/Cases.lean`
# has the same diagrams in Lean. For every case this writes `ref/<name>.svg` and a line
# `<name> xmin ymin xmax ymax` (Julia's `boundingbox`) in `ref/bboxes.tsv`.

using Vizagrams
using StructArrays

d1 = Circle() + T(2, 0) * Square()

function sierpinski(n)
    if n == 0
        return Polygon([(1, 0), (0, 0), (1 / 2, 1)])
    else
        t = sierpinski(n - 1)
        return U(0.5) * (T(-1 / 2, 0)t + T(0, 1)t + T(1 / 2, 0)t)
    end
end

# the data of the graphic expression cases, rows in reverse: Julia's `op_alg` combines them in
# reverse, the Lean port in order (DEVIATIONS.md, "Graphic expressions")
gexpr_data = reverse(StructArray(r=[0.5, 1.0, 0.75, 0.25], c=["a", "a", "b", "b"]))
side_by_side = ∑(op=(x, y) -> x → (T(0.5, 0), y)) do row
    Circle(r=row.r)
end
# the scales of the axis cases
sx = Linear(domain=(0, 10), codomain=(0, 300))
sy = Linear(domain=(10, 46), codomain=(0, 200))
sc = Categorical(domain=["USA", "Europe", "Japan"], codomain=(0, 300))
d8 = T(3, 0)Circle() + T(0, 2)RegularPolygon(n=3) + R(π / 10)U(2)Square()

# the data of the plot cases, rows in reverse, as for the graphic expression cases
cars = reverse(StructArray(Horsepower=[130, 165, 95, 97, 88, 90, 113, 46, 150, 65, 75, 200],
    Miles_per_Gallon=[18.0, 15.0, 24.0, 27.0, 27.0, 26.0, 24.0, 26.0, 16.0, 35.0, 31.0, 10.0],
    Origin=["USA", "USA", "Japan", "Japan", "Japan", "Europe", "Europe", "Europe", "USA",
        "Japan", "Japan", "USA"],
    Acceleration=[12.0, 11.5, 15.0, 14.5, 14.5, 14.5, 13.5, 20.5, 12.5, 19.0, 16.5, 15.0],
    Cylinders=[8, 8, 4, 4, 4, 4, 4, 4, 8, 4, 4, 6]))
series = StructArray(t=1:12, v=[1.0, 3.0, 2.0, 5.0, 4.0, 6.0, 2.0, 2.5, 3.5, 3.0, 4.5, 5.5],
    s=[fill("a", 6); fill("b", 6)])
"""
    bindata_left(data; nbins=10)

`bindata(data; nbins)` of Vizagrams.jl with the bin of a value `x` closed on the left,
`[eᵢ, eᵢ₊₁)`, as StatsBase.jl counts it and `countbin` looks it up: `bindata` puts a value on
an inner edge in the bin at its left (DEVIATIONS.md, "Bins are closed on the left").
"""
function bindata_left(data; nbins=10)
    e = bin_edges(data; nbins=nbins)
    centers = (e[1:end-1] .+ e[2:end]) ./ 2
    return [centers[clamp(searchsortedlast(e, x), 1, length(e) - 1)] for x in data]
end

measures = [12.65, 12.98, 10.8, 8.23, 7.75, 9.91, 12.85, 13.97, 12.36, 9.62, 8.38, 9.89, 12.89, 14.72, 13.83, 11.14, 9.24, 10.0, 12.82, 15.24, 15.13, 12.72, 10.34, 10.28, 12.73, 15.54, 16.24, 14.31, 11.63, 10.79, 12.66, 15.65, 17.12, 15.84, 13.09, 11.52, 12.69, 15.64, 17.77, 17.24]
scores = StructArray(g=repeat(["a", "b", "c"], inner=8),
    v=[3.0, 5.0, 4.0, 6.0, 5.5, 4.5, 9.0, 5.0, 7.0, 8.0, 6.5, 7.5, 9.5, 8.5, 7.0, 2.0,
       4.0, 4.5, 3.0, 5.0, 4.0, 3.5, 4.5, 6.0])
# the data of tutorial 6, with the columns `d` and `e` of `Random.seed!(4)`
radar = StructArray(y=[10, 10, 20, 10, 20, 30], k=["key1", "key2", "key3", "key4", "key5", "key6"],
    d=[1, 1, 1, 1, 0, 0], e=[1, 3, 2, 3, 2, 3])
slices = StructArray(x=[1, 2, 3, 5, 1, 2], y=[10, 10, 20, 10, 20, 30],
    k=["key1", "key2", "key3", "key4", "key5", "key6"])
# the pie charts of tutorial 6 built from `Slice`; their graphics read the scale of the plot
# they belong to, as in the tutorial
pie_encodings = (color=(field=:k, datatype=:n),
    angle=(field=:x, datatype=:q, scale_domain=(0, sum(slices.x)), scale_range=(0, 2π)),
    r=(field=:y, scale_range=(80, 120)))
pie_slices = Plot(figsize=(300, 250), data=slices, encodings=pie_encodings,
    graphic=data -> begin
        acc = cumsum(vcat(0, getscale(pie_slices, :angle)(slices.x)[begin:end-1]))
        data = hconcat(data, acc=acc)
        ∑() do row
            S(:fill => row.color)Slice(rmajor=row.r, ang=row.angle, θ=row.acc, rminor=20)
        end(data)
    end)
pie_labels = Plot(figsize=(300, 250), data=slices,
    encodings=(; pie_encodings..., text=(field=:y, scale=IdScale())),
    graphic=data -> begin
        acc = cumsum(vcat(0, getscale(pie_labels, :angle)(slices.x)[begin:end-1]))
        data = hconcat(data, acc=acc)
        ∑() do row
            r = row.r + 15
            x = r * cos(row.acc - π / 2 + row.angle / 2)
            y = r * sin(row.acc - π / 2 + row.angle / 2)
            S(:fill => row.color, :stroke => :white)Slice(rmajor=row.r, ang=row.angle, θ=row.acc, rminor=20) +
            S(:fill => row.color)T(x, y)TextMark(text=row.text, fontsize=8)
        end(data)
    end)
# `replot` of two plots, as in Vizagrams.jl's `test_quickplot.jl` (with fewer points)
rx = collect(0:0.5:10)
replot1 = Plot(; x=rx, y=sin.(rx), graphic=Line())
replot2 = Plot(; x=rx, y=cos.(sqrt.(rx)), color=cos.(sqrt.(rx)), graphic=Circle(; r=1))
# the floating bars of the gallery (`docs/src/gallery/floatingbar.md`): the rows of
# `weather.csv`, reshaped as by its DataFrames code (`stack`, then consecutive pairs by location)
weather_labels = ["winter mean low", "annual mean low", "annual mean", "annual mean high",
    "summer mean high"]
weather = [("Ontario", [-9, 3, 8, 13, 27]), ("England", [3, 8, 12, 16, 24]),
    ("Kentucky", [-3, 8, 14, 20, 30])]
pairwise(l) = [(l[i], l[i + 1]) for i in 1:length(l)-1]
weather_rows = [(location=loc, low_temp=t[1], high_temp=t[2], label_temp=l[1] * " | " * l[2])
    for (loc, ts) in weather for (l, t) in zip(pairwise(weather_labels), pairwise(ts))]
floatingbar = Plot(
    config = (;yaxis=(;title="Temperature (°C)")),
    data=StructArray(weather_rows),
    x = :location,
    y = (field=:high_temp,scale_domain=(-10,40), scale_range=(0,200)),
    low_y = (field=:low_temp,scale_domain=(-10,40), scale_range=(0,200)),
    color = (field=:label_temp,scale_range=["#F28E2B","#4E79A7","#FFBE7D","#A0CBE8"]),
    graphic =
        ∑() do row
            S(:fill=>row.color,:stroke=>:white)*
            Trail([[row.x,row.low_y],[row.x,row.y]],20)
        end
)
# the grouped bars of the gallery (`docs/src/gallery/groupedbar.md`), with a StructArray in
# place of its DataFrame
grouped_df = StructArray(
    category = ["A", "A", "A", "B", "B", "B", "C", "C", "C"],
    group = ["x", "y", "z", "x", "y", "z", "x", "y", "z"],
    value = [0.1, 0.6, 0.9, 0.7, 0.2, 1.1, 0.6, 0.1, 0.2])
groupedbar = Plot(
    data=grouped_df,
    encodings=(
        x=(field=:category,),
        y=(field=:value,),
        color=(field=:group,datatype=:n),
    ),
    graphic =
        ∑(i=:x,op=+,
            ∑(i=:color,op=→,orderby=:color, descend=false,
                data-> begin
                w = 20
                bars = ∑() do row
                    S(:fill=>row[:color])Bar(h=row[:y],c=[row[:x],0], w = w)
                end(data)
                total_width = boundingwidth(bars)
                T(-total_width/2-w/2,0)bars
            end
            )
        )
)
groupedbar_h = Plot(
    data=grouped_df,
    figsize=(400,300),
    encodings=(
        x=(field=:value,),
        y=(field=:category,),
        color=(field=:group,datatype=:n),
    ),
    graphic =
        ∑(i=:y,op=+,
            ∑(i=:color,op=↑,orderby=:color, descend=false,
                data-> begin
                w = 20
                bars = ∑() do row
                    S(:fill=>row[:color])T(0,row[:y])R(-π/2)Bar(h=row[:x], w = w)
                end(data)
                total_height = boundingheight(bars)
                T(0,-total_height/2-w/2)bars
            end
            )
        )
)
# Nightingale's rose diagrams of the gallery (`docs/src/gallery/nightingale.md`). The CSV files
# (copied to docs/Docs/Gallery/data) have no commas inside fields; they are read with `split` in
# place of CSV.jl.
function readcsv(path)
    lines = filter(!isempty, readlines(path))
    unquote(x) = strip(x, '"')
    header = Symbol.(unquote.(split(lines[1], ",")))
    rows = [unquote.(split(l, ",")) for l in lines[2:end]]
    parsecol(c) = all(x -> tryparse(Int, x) !== nothing, c) ? parse.(Int, c) :
        all(x -> tryparse(Float64, x) !== nothing, c) ? parse.(Float64, c) : String.(c)
    return StructArray(NamedTuple{Tuple(header)}(Tuple(parsecol([r[j] for r in rows])
        for j in eachindex(header))))
end
using Dates
night_df1 = readcsv(joinpath(@__DIR__, "..", "Docs", "Gallery", "data", "nightingale1.csv"))
night_df2 = readcsv(joinpath(@__DIR__, "..", "Docs", "Gallery", "data", "nightingale2.csv"))
night_colors = ["#93bee2ff","#f2a4abff","#808080ff"]
nightingale_plt = Plot(
    data=night_df1,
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
        color = (field=:cause,scale_range=night_colors),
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
            color = (field=:cause,scale_range=night_colors),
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
rose1 = roseplot(night_df1, title="April 1854 to March 1855",legends=false)
rose2 = roseplot(night_df2, title="April 1855 to March 1856",
                legends=true,legend_transform=T(-50,-90)U(0.7))
roses = rose2 + T(300,0)rose1
nightingale_d = let
    ang = -π/2 + π/12 + getscale(rose1,:angle)("April")
    posrose1 = T(300,0)([cos(ang)*90, sin(ang)*90])
    ang = -π/2 + π/12 + getscale(rose2,:angle)("April")
    posrose2 = [cos(ang)*60, sin(ang)*60]
    l = S(:strokeDasharray=>5)Line([posrose1,[100,-50],posrose2])
    d = rose2 + T(300,0)rose1 + l
    maintitle = TextMark(text="Diagram of the Causes of Mortality",fontfamily="monospace")
    subtitle = TextMark(text="in the Army in the East",fontfamily="monospace")
    title = maintitle ↓ (T(0,-5),subtitle)
    d + T(0,150)acenter(d,title)*title
end
# the histograms of the gallery (`docs/src/gallery/histogram.md`)
using Random, StatsBase
Random.seed!(4)
hist_data = StructArray(x=rand(100),)
gallery_hist = Plot(
    data=hist_data,
    x=bindata(hist_data.x),
    y=countbin(hist_data.x),
    graphic=Hist()
)
gallery_hist_text = Plot(
    data=hist_data,
    x=bindata(hist_data.x),
    y=countbin(hist_data.x),
    h=(value=countbin(hist_data.x),scale=IdScale()),
    graphic= Hist() + ∑(i=:x) do row
        T(row.x[1],row.y[1]+10)TextMark(text=row.h[1],fontsize=8)
    end
)
gallery_hist_bars = Plot(
    data = hist_data,
    config=(;
        grid=NilD(),
        xaxis=(;title="Histogram"),
        yaxis=(;title="Count"),
    ),
    encodings=(
        x=(value=bindata(hist_data.x,nbins=5),),
        y=(value=countbin(hist_data.x,nbins=5),datatype=:q),
    ),
    graphic = data-> begin
        w = let
            u = sort(unique(data.x))
            u[2]-u[1]-1
        end
        ∑(i=:x) do row
                S(:fillOpacity=>0.9,:fill=>:steelblue)*
                T(row.x[1],0)Bar(w=w,h=row.y[1],orientation=:v)
        end(data)
    end
)
Random.seed!(4)
hist_h = fit(Histogram, rand(100), nbins=10)
hist_edges = hist_h.edges[1]
hist_centers = (hist_edges[1:end-1] .+ hist_edges[2:end]) ./ 2
hist_data2 = StructArray(x=hist_centers, h=hist_h.weights)
gallery_hist_manual = Plot(
    data = hist_data2,
    config=(;xaxis=(;tickvalues=collect(hist_h.edges[1])),),
    encodings=(
        x=(field=:x,datatype=:q,guide=(tickvalues=collect(hist_h.edges[1]),)),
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
gallery_hist2 = Plot(
    config =(
        frame=NilD(),
        yaxis=NilD(),
        grid=NilD(),
    ),
    data = hist_data2,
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
# the box plots and penguins of the gallery (`docs/src/gallery/boxplot.md`, `penguins.md`), with
# the penguins of docs/Docs/Gallery/data/penguins.csv (the rows with missing values left out). The
# page's own `BoxPlot` mark is called `GalleryBoxPlot` here, since this file also uses
# Vizagrams' `BoxPlot`.
penguins = readcsv(joinpath(@__DIR__, "..", "Docs", "Gallery", "data", "penguins.csv"))
struct GalleryBoxPlot <: Mark
    data
    box_width::Real
end
GalleryBoxPlot(;data=[-3,-1,0,1,4],box_width=1) = GalleryBoxPlot(data,box_width)
function Vizagrams.ζ(boxplot::GalleryBoxPlot)
    (;data, box_width) = boxplot
    m = median(data)
    q1=quantile(data,0.25)
    q3=quantile(data,0.75)
    iqr = q3 - q1
    li = max(q1 - 1.5*iqr,minimum(data))
    ls = min(q3 + 1.5*iqr,maximum(data))
    boxbottom = T(0,m)T(0,-(m-q1)/2)Rectangle(h=m-q1,w=box_width)
    boxtop = T(0,m)T(0,(q3-m)/2)Rectangle(h=q3-m,w=box_width)
    linetop    = S(:strokeWidth=>1)*Line([[0,q3],[0,ls]])
    linebottom = S(:strokeWidth=>1)*Line([[0,q1],[0,li]])
    linem = S(:strokeWidth=>2,:stroke=>:white)*Line([[-box_width/2,m],[box_width/2,m]])
    return boxtop + boxbottom + linem + linetop + linebottom
end
gallery_boxplot = plot(penguins,x=:species,color=:species,y=:body_mass_g,
    graphic=∑(i=:x) do rows
        S(:fill=>rows.color[1])T(rows.x[1],0)GalleryBoxPlot(data=rows.y,box_width=40)
    end
)
gallery_boxplot_mark = plot(penguins,x=:species,color=:species,y=:body_mass_g,
    graphic=BoxPlot()
)
gallery_boxplot_h = plot(penguins,y=:species,color=:species,x=:body_mass_g,
    graphic=∑(i=:y) do rows
        S(:fill=>rows.color[1])T(0,rows.y[1])R(-π/2)GalleryBoxPlot(data=rows.x,box_width=40)
    end
)
struct PenguinBill <: Mark
    bill_length::Real
    bill_depth::Real
end
PenguinBill(;bill_length=40, bill_depth=20) = PenguinBill(bill_length, bill_depth)
function Vizagrams.ζ(p::PenguinBill)::TMark
    (;bill_depth, bill_length) = p
    bill = R(-π/2)U(1/30)Polygon([[-bill_depth,0],[0,bill_length],[bill_depth,0]])
    bill = S(:fill=>:orange)T(0.5,0)*bill
    splash = T(-0.2,0)*QBezierPolygon([[0.2,0],[1,0]],[[1.,1],[0.5,-1]])
    splash = R(π/4)T(-0.1,0.1)S(:fill=>:white)*splash
    eye = T(0.3,0.3)S(:fill=>:orange)Circle(r=0.1) + T(0.3,0.3)Circle(r=0.05)
    return bill + Circle() + splash + eye
end
penguins_1 = plot(penguins,x=:island,y=:species,graphic = PenguinBill())
penguins_2 = plot(penguins;
    x=:island,
    y=:species,
    graphic=Mark(
        U(20)S(:opacity => 1)PenguinBill())
)
penguins_3 = plot(penguins,
    x=:island,
    y=:species,
    color=:species,
    bill_length= (field=:bill_length_mm,scale=IdScale()),
    bill_depth= (field=:bill_depth_mm,scale=IdScale()),
    graphic= ∑(i=:x, ∑(i=:y) do row
        T(row.x[1],row.y[1])U(20)*
        S(:fill=>row.color[1])*
        PenguinBill(
            bill_length=median(row.bill_length),
            bill_depth=median(row.bill_depth)
        )
    end)
)
penguins_4 = plot(penguins,
    x=:island,
    y=:species,
    sex=(field=:sex,scale=IdScale()),
    color=:species,
    bill_length= (field=:bill_length_mm,scale_range=[10,100],),
    bill_depth= (field=:bill_depth_mm,scale_range=[10,30]),
    graphic= ∑(i=:x, ∑(i=:y,orderby=:sex, descend=true, ∑(i=:sex,op=↑) do row
                T(0,-10)*
                T(row.x[1],row.y[1])U(10)*
                S(:fill=>row.color[1])*
                (
                    PenguinBill(bill_length=median(row.bill_length),bill_depth=median(row.bill_depth))
                    ←
                    (T(-0.5,0),S(:fill=>:grey)TextMark(text=row.sex[1],fontsize=0.7,fontfamily="monospace"))
                )
    end
    ))
)
# Minard's chart of the gallery (`docs/src/gallery/minard.md`), with the HistData tables of
# docs/Docs/Gallery/data in place of RDatasets.jl
minard_dir = joinpath(@__DIR__, "..", "Docs", "Gallery", "data")
troops = readcsv(joinpath(minard_dir, "Minard.troops.csv"))
minard_temp = readcsv(joinpath(minard_dir, "Minard.temp.csv"))
cities = readcsv(joinpath(minard_dir, "Minard.cities.csv"))
minard_plt = Plot(
    title="Minard",
    config=(
        xaxis=NilD(),
        yaxis=(titleangle=π/2,),
    ),
    figsize=(1000,300),
    data=troops,
    encodings=(
        x = (field = :Long,),
        y = (field = :Lat,scale_domain=(53.8,56)),
        color = (field = :Direction, datatype=:n, scale_range=["#bd9e39",:gray]),
        detail = (field = :Group, datatype=:n),
        size = (field=:Survivors, scale_range=(1,10)),
    ),
    graphic = ∑(i=:detail,∑(i=:color) do row
        S(:fill=>row.color[1])Trail(pts=row.x ⊗ row.y,ws=row.size)
    end)
)
cities_graphic = ∑() do row
    T(minard_plt(row,:Long,:x),minard_plt(row,:Lat,:y))*TextMark(text=row.City)
end(cities);
plt_temp = Plot(
    figsize=(1000,100),
    config = (
        ygrid=NilD(),
        xaxis=(title="Logitude",),
        yaxis=(title="Temperature",titleangle=π/2),
        ),
    data=minard_temp,
    encodings=(
        x = (field = :Long,scale = getscale(minard_plt,:x)),
        y = (field = :Temp,),
    ),
    graphic = S(:stroke=>:black)Line() + S(:fill=>:black, :opacity=>1)Square(l=10)
)
sales = StructArray(k=["a", "a", "b", "b", "b", "c", "d", "d"],
    s=["p", "q", "p", "q", "r", "q", "p", "r"], v=[3.0, 5.0, 2.0, 4.0, 6.0, 7.0, 1.0, 8.0])
plt = Plot(data=cars, x=(field=:Horsepower,), y=(field=:Miles_per_Gallon,),
    color=(field=:Origin,), graphic=Circle(r=5))
plot_mark = S(:fill => :white, :stroke => :black) * Circle(r=2) + Circle() + T(2, 0) * Square()
new_plt = Plot(data=cars, x=(field=:Horsepower,), y=(field=:Miles_per_Gallon,),
    color=(field=:Origin,), size=(field=:Acceleration,), graphic=Mark(plot_mark))
viz_title = TextMark(text="Creating a New Viz", anchor=:c, fontsize=20)
viz_frame = S(:fillOpacity => 0, :stroke => :black)T(400, 100) * Rectangle(h=370, w=1000)

# The OECD Better Life visualization of the gallery (`docs/src/gallery/moritz.md`), with the
# data of `docs/src/assets/oecd.csv` (copied to docs/Docs/Gallery/data) and the random heights and
# colors of the flower written out as in docs/Docs/Gallery/Moritz.lean.
using DataFrames, Statistics
using Vizagrams.ColorSchemes
import Vizagrams: ζ, θ
rainbow_12 = ColorScheme(colorschemes[:rainbow][reverse(vcat(1:2:17, 2, 8, 14))])
struct Petal <: Mark
    height::Real
    width::Real
    color::String
end
Petal(; height=1, width=0.5, color="steelblue") = Petal(height, width, color)
function θ(p::Petal)
    (; height, width, color) = p
    return η([
        Prim(CBezierPolygon(
                [[0, 0], [0, height], [0, 0]],
                [[-width, height * 0.8], [0, height], [0, height], [width, height * 0.8],
                    [0, 0], [0, 0]]),
            S(:fill => color, :strokeWidth => 0))
    ])
end
struct Flower <: Mark
    heights::Vector{Real}
    widths::Vector{Real}
    colors::Vector{String}
end
function ζ(flower::Flower)
    (; heights, widths, colors) = flower
    numberpetals = length(heights)
    angles = range(0, 2π, numberpetals + 1)[begin:end-1]
    reduce(+, map(x -> R(-x[1]) * Petal(x[2], x[3], x[4]),
        zip(angles, heights, widths, colors)))
end
moritz_heights = [0.640560125688334, 0.3244420648938249, 0.4284151183931746,
    0.3539981006442484, 0.6240687276682546, 0.6093405087159935, 0.8148945670877987,
    0.8581761761029205]
moritz_widths = moritz_heights * 0.35
moritz_colors = ["#B4BD4C", "#E39C39", "#E69237", "#E68033", "#559FB0", "#4334BE", "#81BA72",
    "#9EBE5A"]
struct Stem <: Mark
    height::Real
    text::String
end
function ζ(stem::Stem)
    (; height, text) = stem
    stem_bar = T(0, height) * T(0, -height)Bar(h=height, w=0.05)
    t = TextMark(text=text, angle=π / 2, fontsize=7)
    textbox = U(1.2)rectboundingbox(t, S(:fill => :white)) + t
    textbox = U(0.05) * textbox
    textbox = amiddle(stem_bar, textbox) * textbox
    return stem_bar + textbox
end
struct Plant <: Mark
    flower_heights::Vector{Real}
    flower_widths::Vector{Real}
    flower_colors::Vector{String}
    stem_height::Real
    stem_text::String
end
Plant(; flower_heights, flower_widths, flower_colors, stem_height, stem_text) =
    Plant(flower_heights, flower_widths, flower_colors, stem_height, stem_text)
function ζ(plant::Plant)
    (; flower_heights, flower_widths, flower_colors, stem_height, stem_text) = plant
    flower = Flower(flower_heights, flower_widths, flower_colors)
    stem = Stem(stem_height, stem_text)
    d = stem + T(0, stem_height) * flower
end
oecd = DataFrame(readcsv(joinpath(@__DIR__, "..", "Docs", "Gallery", "data", "oecd.csv")))
oecd[!, :BLI_Index] = map(x -> split(x, "_")[1], oecd.INDICATOR)
oecd = leftjoin(oecd, combine(groupby(oecd, :Indicator), :Value => maximum, :Value => minimum),
    on=:Indicator)
oecd[!, :Norm_Value] = map(row -> (row[:Value] - row[:Value_minimum]) /
                                  (row[:Value_maximum] - row[:Value_minimum]), eachrow(oecd))
oecd = combine(groupby(oecd, [:Country, :BLI_Index]), :Norm_Value => mean)
oecd = rename(oecd, :BLI_Index => :Topic, :Norm_Value_mean => :Value)
oecd = leftjoin(oecd, combine(groupby(oecd, :Country), :Value => sum), on=:Country)
oecd = filter(row -> row[:Country] != "OECD - Total", oecd)
oecd[!, :Country] = map(x -> x == "Korea" ? "South Korea" : x, oecd.Country)
oecd[!, :Country] = map(x -> x == "Türkiye" ? "Turkey" : x, oecd.Country)
oecd[!, :Country] = map(x -> x == "Slovak Republic" ? "Slovakia" : x, oecd.Country)
moritz_scatter = Plot(
    title="Scatter Plot",
    figsize=(1000, 200),
    data=oecd,
    config=(
        xaxis=(title="Countries", ticktextangle=π / 2),
        yaxis=(title="Value in Topics",),
    ),
    encodings=(
        x=(field=:Country, datatype=:n),
        y=(field=:Value, datatype=:q),
        color=(field=:Topic, datatype=:n, scale_domain=unique(oecd.Topic), scale_range=rainbow_12),
    ),
    graphic=∑(row -> begin
        T(row[:x], row[:y]) * S(:fill => row[:color], :opacity => 0.8) * Circle(r=3)
    end)
)
moritz_flowers = Plot(
    title="MyPlot",
    figsize=(1000, 200),
    data=oecd,
    config=(
        xaxis=(title="Countries", ticktextangle=π / 2),
        yaxis=(title="Value in Topics",),
    ),
    encodings=(
        x=(field=:Country, datatype=:n),
        y=(field=:Value_sum, datatype=:q),
        color=(field=:Topic, datatype=:n, scale_domain=unique(oecd.Topic), scale_range=rainbow_12),
        h=(field=:Value, datatype=:q, scale=IdScale()),
    ),
    graphic=∑(i=:x, orderby=:x, row -> begin
        T(first(row.:x), first(row.:y))U(20)Flower(row.h, 0.30 * row.h, row.color)
    end)
)
moritz_plants = Plot(
    figsize=(1000, 200),
    data=oecd,
    config=(
        frame=NilD(),
        grid=NilD(),
        xaxis=(ticktexts="", tickmark=NilD()),
        yaxis=(axisarrow=NilD(), title=""),
    ),
    encodings=(
        x=(field=:Country, datatype=:n),
        y=(field=:Value_sum, datatype=:q, scale_domain=(0, 8)),
        color=(field=:Topic, datatype=:n, scale_domain=unique(oecd.Topic), scale_range=rainbow_12),
        h=(field=:Value, datatype=:q, scale=IdScale(),),
        text=(field=:Country, datatype=:n, scale=IdScale()),
    ),
    graphic=∑(i=:x, rows -> begin
        T(rows.:x[1], 0) * U(20) *
        Plant(
            flower_heights=rows.h,
            flower_widths=0.30rows.h,
            flower_colors=rows.color,
            stem_height=rows.y[1] / 20,
            stem_text=rows.text[1]
        )
    end)
)

# The PCA plot of the gallery (`docs/src/gallery/pca.md`). The samples and their projections
# on the PCA line are read from docs/Docs/Gallery/data/pca.csv, written by the page's code with
# Distributions.jl and MultivariateStats.jl, which the golden environment does not need; the
# line goes through two of the projected points, as in docs/Docs/Gallery/Pca.lean.
pca_df = DataFrame(readcsv(joinpath(@__DIR__, "..", "Docs", "Gallery", "data", "pca.csv")))
pca_df[!, :err] = map(row -> sign(row[:y] - row[:pca_y])√((row[:x] - row[:pca_x])^2 +
                                                            (row[:y] - row[:pca_y])^2), eachrow(pca_df))
pca_α = (pca_df.pca_y[1] - pca_df.pca_y[2]) / (pca_df.pca_x[1] - pca_df.pca_x[2])
pca_β = pca_df.pca_y[1] - pca_α * pca_df.pca_x[1]
pcaeq(x) = pca_α * x + pca_β
pca_plt = Plot(
    config=(
        frame_style=S(:strokeWidth => 0),
        grid=NilD(),
    ),
    data=pca_df,
    x=:x,
    y=:y,
    graphic=S(:fill => :steelblue, :opacity => 0.8, :strokeOpacity => 1, :stroke => :white)Circle(r=3)
)
pca_lx = [-2.8, 4.0]
pca_ly = pcaeq.(pca_lx)
line_pca = S(:stroke => :grey, :strokeWidth => 2, :strokeDasharray => 5)Line(
    getscale(pca_plt, :x)(pca_lx), getscale(pca_plt, :y)(pca_ly))
pca_plt_line = pca_plt + line_pca
pca_hist = Plot(
    data=pca_df,
    config=(;
        grid=NilD(),
        xaxis=(; ticktexts="", title=""),
        yaxis=NilD(),
        frame=NilD(),
    ),
    x=bindata(pca_df.err),
    y=countbin(pca_df.err),
    h=(value=countbin(pca_df.err), scale=IdScale(),),
    graphic=Hist() + ∑(i=:x) do rows
        S(:fill => :steelblue)T(rows.x[1], rows.y[1] + 10)TextMark(text=rows.h[1])
    end
)
pca_maxerr = findmax(identity, abs.(pca_df.err))[2]
pca_error_width = getscale(pca_plt, :y)(pcaeq(pca_df[pca_maxerr, :x])) -
                  getscale(pca_plt, :y)(pca_df[pca_maxerr, :y])
pca_Δx = getscale(pca_plt, :x)(pca_lx)[2] - getscale(pca_plt, :x)(pca_lx)[1]
pca_Δy = getscale(pca_plt, :y)(pca_ly)[2] - getscale(pca_plt, :y)(pca_ly)[1]
pca_ang = atan(pca_Δy / pca_Δx)
pca_hbb = boundingwidth(pca_hist) / 2
pca_rel = cos(pca_ang) * pca_error_width / pca_hbb
pca_px = getscale(pca_plt, :x)(2.5)
pca_py = getscale(pca_plt, :y)(pcaeq(2.5))
pca_viz = pca_plt_line + T(pca_px, pca_py)R(-π / 2 + pca_ang)U(pca_rel)T(-pca_hbb, 0)pca_hist

# Tutorial 4 (`docs/src/tutorials/4_expressiveness.md`), with the cars dataset of VegaDatasets.jl
# without its rows with missing values, as docs/Docs/Tutorials/data/cars.csv.
t_cars = DataFrame(readcsv(joinpath(@__DIR__, "..", "Docs", "Tutorials", "data", "cars.csv")))
t4_gdf = combine(groupby(t_cars, [:Year, :Origin]), :Horsepower => mean, :Miles_per_Gallon => mean)
t4_scatter = Plot(
    config=(xaxis=(ticktextangle=π / 2,),),
    data=t4_gdf,
    encodings=(
        x=(field=:Year,),
        y=(field=:Horsepower_mean,),
        color=(field=:Origin,),
    ),
    graphic=∑() do row
        S(:fill => row.color)Circle(r=5, c=[row.x, row.y])
    end
)
t4_lines = Plot(
    config=(xaxis=(ticktextangle=π / 2,),),
    data=t4_gdf,
    encodings=(
        x=(field=:Year,),
        y=(field=:Horsepower_mean,),
        color=(field=:Origin,),
    ),
    graphic=∑(i=:color) do rows
        S(:stroke => rows.color[1], :strokeWidth => 3)Line(rows.x, rows.y)
    end
)
t4_faces = Plot(
    title="MyPlot",
    data=t_cars,
    encodings=(
        x=(field=:Horsepower,),
        y=(field=:Displacement,),
        color=(field=:Origin, scale_range=:tableau_superfishel_stone),
        smile=(field=:Cylinders, scale_range=(-1, 1),),
    ),
    graphic=∑() do row
        T(row[:x], row[:y])U(5)Face(headstyle=S(:fill => row[:color]), smile=row[:smile])
    end
)
t4_arrows = Plot(
    config=(xaxis=(ticktextangle=π / 2,),),
    data=t4_gdf,
    encodings=(
        x=(field=:Year,),
        y=(field=:Horsepower_mean,),
        color=(field=:Origin,),
    ),
    graphic=∑(i=:color) do rows
        S(:stroke => rows.color[1], :strokeWidth => 2) *
        Arrow(rows.x, rows.y, headsize=5, headstyle=S(:fill => rows.color[1]))
    end
)
t4_areas = Plot(
    title="MyPlot",
    config=(
        xaxis=(ticktextangle=π / 2,),
        yaxis=(ticktextangle=0, ticktextanchor=:c),
    ),
    data=sort(t4_gdf, :Year),
    encodings=(
        x=(field=:Year,),
        y=(field=:Horsepower_mean,),
        color=(field=:Origin,),
    ),
    graphic=∑(i=:color, orderby=:color, descend=false) do row
        S(:strokeWidth => 5)Area(pts=row.x ⊗ row.y, color=row.color[1])
    end
)
t4_totals = rename(combine(groupby(t_cars, [:Origin]), nrow,), :nrow => :Total_Cars)
t4_total_bars = Plot(
    data=t4_totals,
    encodings=(
        x=(field=:Origin,),
        y=(field=:Total_Cars,),
        text=(field=:Total_Cars, scale=IdScale()),
    ),
    graphic=∑() do row
        bar = S(:fill => :steelblue) * Bar(h=row[:y], c=[row[:x], 0], w=40)
        text = TextMark(text=row[:text])
        return bar ↑ (T(row[:x], 5), text)
    end
)
t4_gdf2 = combine(groupby(t_cars, [:Origin, :Cylinders]), :Miles_per_Gallon => mean,
    :Horsepower => mean)
t4_stacked = Plot(
    data=t4_gdf2,
    encodings=(
        x=(field=:Cylinders,),
        y=(field=:Miles_per_Gallon_mean, scale_domain=(0, 100)),
        color=(field=:Origin, datatype=:n),
    ),
    graphic=∑(i=:x, op=+,
        ∑(i=:color, op=↑, orderby=:color, descend=false,
            ∑() do row
                S(:fill => row[:color])Bar(h=row[:y], c=[row[:x], 0], w=40)
            end
        )
    )
)
t4_stacked_text = Plot(;
    data=t4_gdf2,
    encodings=(
        x=(field=:Cylinders,),
        y=(field=:Miles_per_Gallon_mean, scale_domain=(0, 100)),
        color=(field=:Origin, datatype=:n),
        text=(field=:Miles_per_Gallon_mean, scale=x -> x),
    ),
    graphic=∑(i=:x, op=+,
        ∑(i=:color, op=↑, orderby=:color, descend=false,
            ∑() do row
                S(:fill => row[:color])Bar(; h=row[:y], c=[row[:x], 0], w=40) +
                S(:fill => :white) * TextMark(;
                    text=round(row[:text]; digits=1), pos=[row[:x], row[:y] / 2], fontsize=7
                )
            end,
        ),
    ),
)
t4_stacked_widths = Plot(;
    data=t4_gdf2,
    encodings=(
        x=(field=:Cylinders,),
        y=(field=:Miles_per_Gallon_mean, scale_domain=(0, 100)),
        color=(field=:Origin, datatype=:n),
        text=(field=:Miles_per_Gallon_mean, scale=IdScale()),
        w=(
            field=:Horsepower_mean,
            scale_domain=(75, 160),
            scale_range=(20, 50),
            legend=(fmark=x -> Bar(; h=1, w=x),),
        ),
        textw=(field=:Horsepower_mean, scale=IdScale()),
    ),
    graphic=∑(i=:x, op=+,
        ∑(i=:color, op=↑, orderby=:color, descend=false,
            ∑() do row
                S(:fill => row[:color])Bar(; h=row[:y], c=[row[:x], 0], w=row[:w]) +
                S(:fill => :white) * TextMark(;
                    text=round(row[:text]; digits=1),
                    pos=[row[:x] + row[:w] / 2 - 2, row[:y] / 2],
                    fontsize=5,
                    angle=π / 2,
                    anchor=:s,
                ) +
                S(:fill => :white) * TextMark(;
                    text=round(row[:textw]; digits=1),
                    pos=[row[:x], 2],
                    fontsize=5,
                    anchor=:s,
                )
            end,
        ),
    ),
)

# Tutorial 5 (`docs/src/tutorials/5_customization.md`), with the cars of tutorial 4.
t5_face_legend = Plot(
    title="MyPlot",
    data=t_cars,
    encodings=(
        x=(field=:Horsepower,),
        y=(field=:Displacement,),
        color=(field=:Origin, scale_range=:tableau_superfishel_stone),
        smile=(field=:Cylinders, scale_range=(-1, 1), legend=(fmark=x -> Face(size=7, smile=x),)),
    ),
    graphic=∑() do row
        T(row[:x], row[:y])U(5)Face(headstyle=S(:fill => row[:color]), smile=row[:smile])
    end
)
t5_plt = Plot(
    title="MyPlot",
    data=t_cars,
    encodings=(
        x=(field=:Horsepower,),
        y=(field=:Displacement,),
        color=(field=:Origin, scale_range=:tableau_superfishel_stone),
        smile=(field=:Cylinders, scale_range=(-1, 1)),
    ),
    graphic=∑() do row
        T(row[:x], row[:y])U(5)Face(headstyle=S(:fill => row[:color]), smile=row[:smile])
    end
)
t5_legend_title = S(:fontWeight => "bold")TextMark(fontfamily="Helvetica", text="Smile", fontsize=8)
t5_legend_marks =
    Face(smile=-1) ↓
    (T(0, -0.4), TextMark(text="Cylinders = 3", fontsize=0.6)) →
    (T(2, 0), TextMark(text="...", fontsize=1)) →
    (T(2, 0), Face(smile=1) ↓
              (T(0, -0.4), TextMark(text="Cylinders = 3", fontsize=0.6)))
t5_legend = t5_legend_title ↓ (T(0, -10), U(8)t5_legend_marks)
t5_custom_legend = t5_plt + T(t5_plt.config.figsize[1] + 30, 130)t5_legend
t5_gdf = sort(combine(groupby(t_cars, [:Year, :Origin]), :Horsepower => mean,
        :Miles_per_Gallon => mean, :Cylinders => median), :Year)
t5_frames_axes = Plot(
    config=(
        frame_style=S(:stroke => :white),
        xgrid=(; style=S(:strokeWidth => 30, :strokeOpacity => 0.05)),
        xaxis=(
            title="years",
            titleangle=π / 2,
            titlefontsize=8,
            ticktextangle=π / 2,
            ticktexts=collect(1970:1982),
            axisarrow=S(:stroke => :red, :fill => :red)Arrow(pts=[[0, 0], [300, 0]], headsize=5),
        ),
        ygrid=NilD(),
        yaxis=(
            title=TextMark(text="Mean Horsepower", fontsize=7, style=S(:fontWeight => :bold),
                angle=π / 2),
            ticktextangle=π / 2,
            tickmark=T(2, 0)Square(l=6),
        ),
    ),
    data=t5_gdf,
    encodings=(
        x=(field=:Year,),
        y=(field=:Horsepower_mean,),
        color=(field=:Origin,),
        size=(field=:Cylinders_median,),
    ),
    graphic=S(:opacity => 0.5, :stroke => :black)Circle()
)
t5_titled_plt = Plot(
    data=t_cars,
    encodings=(
        x=(field=:Horsepower,),
        y=(field=:Displacement,),
        size=(field=:Cylinders,),
    ),
    graphic=S(:fill => :steelblue, :opacity => 0.2, :stroke => :black)Circle()
)
t5_maintitle = S(:fontWeight => :bold)TextMark(text="Main Title", anchor=:e, fontfamily="monospace")
t5_subtitle = S(:fontStyle => :italic)TextMark(text="Subtitle", anchor=:e, fontsize=8,
    fontfamily="monospace")
t5_title = t5_maintitle ↓ (T(0, -5), t5_subtitle)
t5_titled = t5_titled_plt ↑ t5_title

# Tutorial 7 (`docs/src/tutorials/7_composite.md`), with the cars of tutorial 4, the year as a
# number. `sort(countmap(…))` needs OrderedCollections, which defines it as
# `OrderedDict(sort!(collect(d)))`: the sorted pairs are used here. `x=(field=:Cylinders)` is
# `x=:Cylinders`. The random data of section 3 is read from docs/Docs/Tutorials/data/admissions.csv,
# written by the tutorial's code.
t7_df = copy(t_cars)
t7_df[!, :Year] = map(x -> parse(Int, x[3:4]), t7_df.Year)
t7_facet = ∑(i=:Origin, op=→) do gdf
    Plot(
        title=gdf.Origin[1],
        config=(; legends=NilD()),
        data=gdf,
        x=(field=:Horsepower, scale_domain=(40, 250)),
        y=(field=:Miles_per_Gallon, scale_domain=(0, 50)),
    )
end(t7_df)
t7_colorscale = infer_scale(data=t7_df.Origin, variable=:color)
t7_colored_facet = ∑(i=:Origin, op=→) do gdf
    Plot(
        title=gdf.Origin[1],
        config=(; legends=NilD()),
        data=gdf,
        x=(field=:Horsepower, scale_domain=(40, 250)),
        y=(field=:Miles_per_Gallon, scale_domain=(0, 50)),
        color=(value=row -> t7_colorscale(row.Origin), scale=IdScale()),
    )
end(t7_df)
t7_spec_facet = Plot(
    config=(
        figsize=(300, 200),
        coordinate=nothing,
        frame=NilD(),
        legends=(; transform=T(1030, 200)),
    ),
    data=t7_df,
    x=(field=:Horsepower, scale=IdScale()),
    y=(field=:Miles_per_Gallon, scale=IdScale()),
    color=(field=:Origin,),
    origin=(field=:Origin, scale=IdScale()),
    graphic=data -> begin
        ∑(i=:color, op=(x, y) -> x → (T(10, 0), y)) do gdf
            Plot(
                title=gdf.origin[1],
                config=(legends=NilD(), xaxis=(; title="")),
                data=gdf,
                x=(field=:x, scale_domain=(0, 250)),
                y=(field=:y, scale_domain=(0, 50)),
                color=(field=:color, scale=IdScale()))
        end(data) ↓ (T(0, -10), TextMark(text="Horsepower", pos=[150, 0]))
    end
)
t7_pies = Plot(
    data=t7_df,
    figsize=(500, 300),
    x=(field=:Year, scale_domain=(68, 84)),
    y=:Cylinders,
    color=(field=:Origin, datatype=:n,),
    angle=(field=:Origin, scale=IdScale()),
    size=(field=:Acceleration, scale_range=(2.0, 20)),
    graphic=∑(i=:x, ∑(i=:y) do rows
        acc = mean(rows.size)
        countvalues = sort(collect(countmap(rows.color)))
        colors = first.(countvalues)
        angles = 2π .* last.(countvalues) ./ length(rows.angle)
        T(rows.x[1], rows.y[1])U(acc) *
        Pizza(angles=angles, colors=colors, style=S(:strokeWidth => 0.5))
    end)
)
t7_nested = Plot(
    config=(;
        figsize=(400, 170),
        frame=NilD(),
        xaxis=(; axisarrow=NilD(), tickmark=NilD()),
        yaxis=(; axisarrow=NilD(), tickmark=S(:opacity => 0)Circle(r=2), ticktextangle=π / 2),
        xgrid=NilD(),
        ygrid=(; style=S(:strokeWidth => 48, :vectorEffect => "none", :strokeOpacity => 0.03)),
        legends=(; transform=T(420, 120)U(0.5))
    ),
    data=t7_df,
    x=:Cylinders,
    y=:Origin,
    color=(field=:Acceleration,),
    horsepower=(field=:Horsepower, scale=IdScale()),
    miles=(field=:Miles_per_Gallon, scale=IdScale()),
    cylinder=(field=:Cylinders, scale=IdScale(), datatype=:o),
    origin=(field=:Origin, scale=IdScale()),
    graphic=∑(i=:cylinder, orderby=:cylinder, descend=true,
        ∑(i=:origin, orderby=:origin,) do gdf
            T(gdf.x[1], gdf.y[1]) *
            centralize_graphic(U(0.19) *
                               Plot(
                config=(
                    frame_style=S(:fill => :white, :fillOpacity => 1.0,),
                    legends=NilD(),
                    yaxis=(; title=""),
                    xaxis=(; title="")),
                data=gdf,
                x=(field=:horsepower, scale_domain=(0, 250)),
                y=(field=:miles, scale_domain=(0, 50)),
                color=(field=:color, scale=IdScale())
            ))
        end
    )
)
t7_adm = DataFrame(readcsv(joinpath(@__DIR__, "..", "Docs", "Tutorials", "data", "admissions.csv")))
t7_plt_accept = Plot(
    title="Acceptance",
    config=(; grid=NilD(),
        xaxis=(; title="count"),
        yaxis=(; title=""),
    ),
    data=t7_adm,
    x=(value=row -> sum(t7_adm.accept .== row.accept), scale_domain=(0, 70)),
    y=:accept,
    graphic=∑(i=:y) do rows
        S(:fill => :steelblue)T(0, rows.y[1])Bar(w=rows.x[1], h=50, orientation=:h)
    end
)
function tohist(data, title)
    Plot(
        title=title,
        config=(;
            grid=NilD(),
            xaxis=(; title="count"),
            yaxis=(; tickvalues=bin_edges(data), title=""),
        ),
        y=bindata(data),
        x=(value=countbin(data), scale_domain=(0, maximum(countbin(data)) + 2)),
        graphic=data -> begin
            w = let
                u = sort(unique(data.y))
                u[2] - u[1] - 1
            end
            ∑(i=:y) do row
                S(:fillOpacity => 0.9, :fill => :steelblue) *
                T(0, row.y[1])Bar(h=w, w=row.x[1], orientation=:h)
            end(data)
        end
    )
end
t7_plts = map(x -> tohist(x[1], x[2]),
    zip([t7_adm.toefl, t7_adm.rating, t7_adm.score], ["TOEFL", "RATING", "SCORE"]))
t7_plts = vcat(t7_plts, t7_plt_accept)
t7_plt = reduce((x, y) -> x → (T(10, 0), y), t7_plts)
t7_gs = getmarkpath(Plot, t7_plt, G)
t7_lines = mapreduce(+, 1:10) do i
    pts = map(zip(t7_plts, [:toefl, :rating, :score, :accept], t7_gs)) do row
        y = getscale(row[1], :y)(t7_adm[i, row[2]])
        pos = row[3]([0.0, y])
    end
    S(:stroke => :orange)Line(pts)
end
t7_d = t7_plt + t7_lines

# tutorial 2, "Working with Graphical Marks" (docs/src/tutorials/2_custommarks.md)
import Vizagrams: ζ
struct Tree <: Mark
    h
end
Tree(; h=2) = Tree(h)
function ζ(tree::Tree)
    height = tree.h
    trunk = S(:fill => :brown)T(0, height / 2) * Rectangle(h=height, w=0.5)
    angles = collect(0:0.7:2π)
    leaves = S(:fill => :green) * (
        Circle(r=0.5) +
        mapreduce(x -> T(cos(x) * (0.5), sin(x) * (0.5))Circle(r=0.3), +, angles)
    )
    return trunk + T(0, height)leaves
end
struct Forest <: Mark
    n
end
Forest(; n=2) = Forest(n)
function ζ(m::Forest)
    Random.seed!(4)
    n = m.n
    pos = 2 .* rand(n, 2) .- 1
    pos = pos[sortperm(pos[:, 2], rev=true), :]
    trees = mapreduce(x -> T(x...)U(0.1) * Tree(), +, eachrow(pos))
    return trees + S(:fillOpacity => 0.1) * (Square(l=2.5))
end
t2_faces = Face() →
    Face(eyestyle=S(:fill => :red)) →
    Face(smile=1) →
    Face(smilestyle=S(:strokeDasharray => 2), smile=-1) →
    Face(headstyle=S(:fill => :grey))
t2_combined = Face(smile=0.5) +
    mapreduce(a -> R(a)Arrow(pts=[[1, 0], [2, 0]], headsize=a / 10), +, 0:π/10:π) +
    S(:fill => :grey)T(0, -1.5) * Rectangle(h=1, w=2)

# tutorial 3, "Basics of Data Visualization" (docs/src/tutorials/3_datavisualization.md),
# with the cars dataset of tutorial 4 (`t_cars`, `t4_gdf`); the `disasters` dataset is
# replaced by the made-up numbers of the page `docs/Docs/Tutorials/DataVisualization.lean`
Random.seed!(4)
t3_plt = plot(x=rand(10), y=rand(10))
t3_d1 = t3_plt↑S(:fontWeight => :bold)TextMark(; text="This is my plot", anchor=:e, fontsize=14)
t3_d2 =
    R(π / 5) * (
        t3_plt↑(
            S(:fontWeight => :bold) *
            TextMark(; text="This is my plot rotated", anchor=:e, fontsize=14)
        )
    )
t3_d = t3_d1 → (T(50, 0), t3_d2)
# `t3_d` is not a case: its plots are placed by the width of the bold titles, which Julia
# measures with the regular font (DEVIATIONS.md, "Text is measured with Adobe's font
# metrics"), so the rotated plot is about 8 units to the left of where Lean puts it.
t3_scatter = Plot(
    data=t_cars,
    encodings=(
        x=(field=:Horsepower,),
        y=(field=:Miles_per_Gallon,),
        color=(field=:Origin,)
    ),
    graphic=Circle(r=5)
)
t3_spec = Plot(
    title="Plot",
    figsize=(500, 300),
    config=(
        xgrid=(flag=true,),
        ygrid=(flag=true,)
    ),
    data=t_cars,
    encodings=(
        x=(field=:Horsepower, datatype=:q),
        y=(field=:Miles_per_Gallon,),
        color=(field=:Acceleration, scale_range=(:red, :blue)),
        size=(field=:Cylinders, datatype=:o, scale_range=(1, 3)),
    ),
    graphic=S(:stroke => :black)Circle(r=3)
)
t3_yearly(graphic) = Plot(
    config=(xaxis=(ticktextangle=π / 2,),),
    data=t4_gdf,
    encodings=(
        x=(field=:Year,),
        y=(field=:Horsepower_mean,),
        color=(field=:Origin,),
    ),
    graphic=graphic
)
t3_lines = t3_yearly(S(:strokeWidth => 4)Line())
t3_lines_squares = t3_yearly(S(:strokeWidth => 4)Line() + S(:opacity => 1)Square(l=10))
t3_bars = Plot(
    config=(xaxis=(ticktextangle=π / 2,),),
    data=t4_gdf,
    encodings=(
        x=(field=:Year,),
        y=(field=:Horsepower_mean,),
    ),
    graphic=S(:fill => :steelblue)Bar(w=20)
)
t3_stacked = Plot(
    config=(xaxis=(ticktextangle=π / 2,),),
    data=t4_gdf,
    encodings=(
        x=(field=:Year,),
        y=(field=:Horsepower_mean, scale_domain=(0, 400)),
        color=(field=:Origin,),
    ),
    graphic=S(:stroke => :black)Bar(w=20)
)
t3_kinds = ["Drought", "Earthquake", "Epidemic", "Extreme temperature", "Extreme weather",
    "Flood", "Landslide", "Mass movement (dry)", "Volcanic activity", "Wildfire"]
t3_rows = [(t3_kinds[i+1], 1900 + 10j, ((i * 7 + j * 13) % 10 + 1)^3 * 1000)
           for i in 0:9 for j in 0:11 if (i + j) % 3 != 0]
disasters = DataFrame(Entity=first.(t3_rows), Year=getindex.(t3_rows, 2),
    Deaths=last.(t3_rows))
t3_disasters = Plot(
    title="Disasters",
    config=(
        grid=NilD(),
    ),
    figsize=(500, 400),
    data=disasters,
    encodings=(
        x=(field=:Year, datatype=:q, scale_domain=(1900, 2017)),
        y=(field=:Entity, datatype=:n, scale_domain=unique(sort(disasters.Entity, rev=true))),
        color=(field=:Entity, legend=(flag=false,)),
        size=(field=:Deaths, datatype=:q, scale_domain=(0, maximum(disasters.Deaths)), scale_range=(2, 30))
    ),
    graphic=S(:stroke => :black, :opacity => 0.8)Circle()
)

# The graph visualization of the notebook `tutorials/graph_visualization.ipynb`, with the random
# graph of docs/Docs/Gallery/data/graph_nodes.csv and graph_edges.csv (written by the notebook's
# code with Graphs.jl and NetworkLayout.jl, which the golden environment does not need).
using LinearAlgebra
graph_nodes = readcsv(joinpath(@__DIR__, "..", "Docs", "Gallery", "data", "graph_nodes.csv"))
graph_edg = readcsv(joinpath(@__DIR__, "..", "Docs", "Gallery", "data", "graph_edges.csv"))
graph_nodes = StructArray(x=Float64.(graph_nodes.x), y=Float64.(graph_nodes.y),
    c=Float64.(graph_nodes.c))
function graph_plot(r)
    Plot(
        config=(guide=false,),
        data=graph_nodes,
        encodings=(
            x=(field=:x,),
            y=(field=:y,),
            color=(field=:c, legend=(flag=false,)),
        ),
        graphic=∑() do row
            S(:fill => row.color)T(row.x, row.y)Circle(r=r)
        end
    )
end
graph_plt1 = graph_plot(5)
graph_edges1 = ∑() do row
    x_src, x_dst = getscale(graph_plt1, :x).([graph_nodes[row.src][1], graph_nodes[row.dst][1]])
    y_src, y_dst = getscale(graph_plt1, :y).([graph_nodes[row.src][2], graph_nodes[row.dst][2]])
    Line([[x_src, y_src], [x_dst, y_dst]])
end(graph_edg)
graph_lines = graph_plt1.spec + graph_edges1 + graphic(graph_plt1)
graph_plt2 = graph_plot(3)
graph_edges2 = ∑() do row
    x_src, x_dst = getscale(graph_plt2, :x).([graph_nodes[row.src][1], graph_nodes[row.dst][1]])
    y_src, y_dst = getscale(graph_plt2, :y).([graph_nodes[row.src][2], graph_nodes[row.dst][2]])
    he = 2
    le = norm([x_dst, y_dst] - [x_src, y_src])
    α = 0
    pti = (1 - α) * [x_src, y_src] + α * [x_dst, y_dst]
    α = 1 - (he + 4) / le
    pte = (1 - α) * [x_src, y_src] + α * [x_dst, y_dst]
    return Arrow(pts=[pti, pte], headsize=2)
end(graph_edg)
graph_arrows = graph_plt2.spec + graph_edges2 + graph_plt2.graphic(scaledata(graph_plt2))
graph_ngr = ∑() do row
    T(row[:x], row[:y])U(0.5)Circle(r=row.c)
end(graph_nodes)
graph_egr = ∑() do row
    x_src, y_src = graph_nodes[row.src]
    x_dst, y_dst = graph_nodes[row.dst]
    Line([[x_src, y_src], [x_dst, y_dst]])
end(graph_edg)
graph_diagram = graph_ngr + graph_egr

# The sankey diagram of the notebook `tutorials/sankey.ipynb` of Vizagrams.jl, with the 1000
# random students read from docs/Docs/Gallery/data/sankey_students.csv (drawn by the
# notebook's code with Distributions.jl, which the golden environment does not need). The
# wire is drawn with the style of the final diagram: Julia leaves an unstyled
# `CBezierPolygon` unfilled with a black stroke, Lean fills it black (DEVIATIONS.md,
# "Default style of Slice and CBezierPolygon").
struct SmoothWire <: Mark
    ptstart
    ptend
    hstart
    hend
end
SmoothWire(; ptstart=[0, 0.5], ptend=[1, 1.5], hstart=1, hend=1) =
    SmoothWire(ptstart, ptend, hstart, hend)
function Vizagrams.ζ(w::SmoothWire)::TMark
    (; ptstart, ptend, hstart, hend) = w
    stop = ptstart + [0, hstart / 2]
    sbot = ptstart + [0, -hstart / 2]
    etop = ptend + [0, hend / 2]
    ebot = ptend + [0, -hend / 2]
    midx = (ptend[1] + ptstart[1]) / 2
    q = CBezierPolygon(
        [sbot, stop, etop, ebot],
        [sbot, stop, [midx, stop[2]], [midx, etop[2]], etop, ebot, [midx, ebot[2]], [midx, sbot[2]]]
    )
    return dmlift(q)
end
sk_wire_style = S(:strokeWidth => 0, :fill => :grey, :fillOpacity => 0.2)
sk_df = DataFrame(readcsv(joinpath(@__DIR__, "..", "Docs", "Gallery", "data", "sankey_students.csv")))
sk_df[!, :count] = map(x -> 1, eachrow(sk_df))
sk_vert = let
    gdf = combine(groupby(sk_df, [:under, :grad]), :count => sum)
    gdf[!, :vertex] = map(row -> "under_" * row[:under] * "_" * row[:grad], eachrow(gdf))
    gdf = rename(gdf, :under => :country, :count_sum => :w)
    gdf[!, :degree] = map(row -> "under", eachrow(gdf))
    vert = copy(gdf[!, [:vertex, :country, :degree, :w]])
    gdf = combine(groupby(sk_df, [:grad, :pos]), :count => sum)
    gdf[!, :vertex] = map(row -> "grad_" * row[:grad] * "_" * row[:pos], eachrow(gdf))
    gdf = rename(gdf, :grad => :country, :count_sum => :w)
    gdf[!, :degree] = map(row -> "grad", eachrow(gdf))
    gdf = gdf[gdf[!, :country] .!= "NOTHING", :]
    vert = vcat(vert, copy(gdf[!, [:vertex, :country, :degree, :w]]))
    gdf = gdf[gdf[!, :pos] .!= "NOTHING", :]
    gdf[!, :degree] = map(row -> "pos", eachrow(gdf))
    gdf = rename(gdf, :country => :grad)
    gdf[!, :vertex] = map(row -> "pos_" * row[:grad] * "_" * row[:pos], eachrow(gdf))
    gdf = rename(gdf, :pos => :country)
    vert = vcat(vert, copy(gdf[!, [:vertex, :country, :degree, :w]]))
    sort(vert, :w, rev=true)
end
sk_dv = combine(groupby(sk_vert, [:country, :degree]), :w => sum, renamecols=false)
sk_dv[!, :v] = map(row -> row[:degree] * "_" * row[:country], eachrow(sk_dv))
sk_plt = Plot(
    title="MyPlot",
    figsize=(800, 340) ./ 2,
    data=sk_dv,
    encodings=(
        x=(field=:degree, datatype=:n, guide=(tickvalues=["under", "grad", "pos"],)),
        y=(field=:w, datatype=:q, guide=(lim=(0, 1500),)),
        color=(field=:country, datatype=:n),
        country=(field=:country, datatype=:n, scale=IdScale()),
        degree=(field=:degree, datatype=:n, scale=IdScale()),
    ),
    graphic=∑(i=:x, op=+,
        ∑(i=:color, op=(x, y) -> x↑(T(0, 10), y), orderby=:country, descend=true,
            ∑(row -> begin
                S(:fill => row[:color], :id => row[:degree] * "_" * row[:country]) *
                Bar(h=row[:y], c=[row[:x], 0], w=35)
            end
            ))
    )
)
sk_gp = let
    gplt = Vizagrams.flatten(ζ(sk_plt)._2)
    barpos = StructArray(map(x -> (v=x.s.d[:id], xbar=x.geom.c[1],
        ybar=x.geom.c[2], hbar=x.geom.h, wbar=x.geom.w, color=x.s.d[:fill]), gplt))
    dv = leftjoin(sk_dv, DataFrame(barpos), on=:v)
    edges = DataFrame(:src => [], :tgt => [], :weight => [])
    for cols in [[:under, :grad], [:grad, :pos]]
        gdf = combine(groupby(sk_df, cols), :count => sum)
        gdf[!, :src] = map(row -> string(cols[1]) * "_" * row[cols[1]], eachrow(gdf))
        gdf[!, :tgt] = map(row -> string(cols[2]) * "_" * row[cols[2]], eachrow(gdf))
        gdf[!, :weight] = gdf[!, :count_sum]
        edges = vcat(edges, gdf[!, [:src, :tgt, :weight]])
    end
    edges = leftjoin(edges, dv[!, [:xbar, :ybar, :hbar, :wbar, :v, :w, :country, :degree]], on=:src => :v)
    edges = rename(edges, :xbar => :x_src, :ybar => :y_src, :country => :src_country,
        :degree => :src_degree, :hbar => :hbar_src)
    edges = leftjoin(edges, dv[!, [:xbar, :ybar, :v, :country, :degree, :hbar]], on=:tgt => :v)
    edges = rename(edges, :xbar => :x_tgt, :ybar => :y_tgt, :country => :tgt_country,
        :degree => :tgt_degree, :hbar => :hbar_tgt)
    edges = dropmissing(edges)
    edges[!, :h] = map(row -> row[:hbar_src] * row[:weight] / row[:w], eachrow(edges))
    temp = combine(groupby(edges, [:src_country, :src_degree]), :h => cumsum, :src => identity,
        :tgt => identity)
    temp = rename(temp, :src_identity => :src, :tgt_identity => :tgt, :h_cumsum => :hc)
    edges = leftjoin(edges, temp[!, [:src, :tgt, :hc]], on=[:src, :tgt])
    gp = DataFrame()
    for g in groupby(edges, [:src_country, :src_degree])
        g = sort(g, :hbar_src, rev=true)
        g[1, :y_src] = g[1, :y_src] + (g[1, :hbar_src] - g[1, :hc]) / 2
        for i in 2:size(g)[1]
            g[i, :y_src] = g[i, :y_src] + g[i, :hbar_src] / 2 - g[i, :h] / 2 - g[i-1, :hc]
        end
        gp = vcat(gp, g)
    end
    edges = copy(gp)
    temp = combine(groupby(sort(copy(edges), :hbar_src, rev=true), [:tgt_country, :tgt_degree]),
        :h => cumsum, :src => identity, :tgt => identity)
    temp = rename(temp, :src_identity => :src, :tgt_identity => :tgt, :h_cumsum => :hc_tgt)
    edges = leftjoin(edges, temp[!, [:src, :tgt, :hc_tgt]], on=[:src, :tgt])
    gp = DataFrame()
    for g in groupby(sort(copy(edges), :hbar_src, rev=true), [:tgt_country, :tgt_degree])
        g[1, :y_tgt] = g[1, :y_tgt] + (g[1, :hbar_tgt] - g[1, :h]) / 2
        for i in 2:size(g)[1]
            g[i, :y_tgt] = g[i, :y_tgt] + g[i, :hbar_tgt] / 2 - g[i, :h] / 2 - g[i-1, :hc_tgt]
        end
        gp = vcat(gp, g)
    end
    leftjoin(gp, dv[!, [:v, :color]], on=:src => :v)
end
sk_sankey = ∑(op=+) do row
    sk_wire_style * SmoothWire(
        ptstart=[row[:x_src] + row[:wbar] / 2, row[:y_src]],
        ptend=[row[:x_tgt] - row[:wbar] / 2, row[:y_tgt]],
        hstart=row[:h],
        hend=row[:h],)
end
sk_d = sk_sankey(StructArray(NamedTuple.(eachrow(sk_gp)))) + sk_plt.graphic(scaledata(sk_plt))

# The notebook "Trail Study" of Vizagrams.jl (`tutorials/trailstudy.ipynb`, commit 1d9923a):
# how the `Trail` mark is built, step by step. Its code, with script-safe loops.
using Vizagrams
using Transducers
using LinearAlgebra
tr_pts = [[0, 0], [1.7, 1], [2, 0], [2, 1], [3, 1], [3, 0]]
tr_ws = 1 / 10 * [1, 0.5, 0.4, 0.9, 0.5, 0.5]
tr_d = mapreduce(x -> S(:opacity => 0.2)Circle(c=x[1], r=x[2]), +, zip(tr_pts, tr_ws)) + Line(tr_pts)
tr_angles = collect(
    Map(v -> atan(v[2], v[1]))(Map(x -> x[2] - x[1])(Partition(2; step=1)(tr_pts)))
)
function tr_perpendicular_points(pts, ang=π / 2)
    perps = []
    for i in 1:length(pts)
        if i == 1
            anglein = tr_angles[i] + ang
            vin = pts[i] + R(anglein)([tr_ws[i], 0])
            push!(perps, vin)
            continue
        elseif i == length(pts)
            anglein = tr_angles[i-1] + ang
            vin = pts[i] + R(anglein)([tr_ws[i], 0])
            push!(perps, vin)
            continue
        end
        anglein = tr_angles[i-1] + ang
        angleout = tr_angles[i] + ang
        vin = pts[i] + R(anglein)([tr_ws[i], 0])
        vout = pts[i] + R(angleout)([tr_ws[i], 0])
        push!(perps, vin, vout)
    end
    return perps
end
tr_pts_pos = tr_perpendicular_points(tr_pts)
tr_pts_neg = tr_perpendicular_points(tr_pts, -π / 2)
tr_points = mapreduce(x -> S(:fill => :green)Circle(c=x, r=0.01), +, tr_pts_pos) +
            mapreduce(x -> S(:fill => :red)Circle(c=x, r=0.01), +, tr_pts_neg)
tr_dpts = tr_d + tr_points
tr_lsp = S(:stroke => :green)reduce(+, tr_pts_pos |> Partition(2, step=2) |> Map(x -> Line(x)) |> collect)
tr_lsn = S(:stroke => :red)reduce(+, tr_pts_neg |> Partition(2, step=2) |> Map(x -> Line(x)) |> collect)
function tr_point_line_extension(r::Real, a::Line, b::Line)
    ae = a.pts[2] + 5r * normalize(a.pts[2] - a.pts[1])
    ae = Line([a.pts[2], ae])
    be = b.pts[1] - 5r * normalize(b.pts[2] - b.pts[1])
    be = Line([b.pts[1], be])
    flag, ipt = intersects(ae, be)
    if flag
        return [ipt]
    end
    return [a.pts[2], b.pts[1]]
end
function tr_extension_or_cutoff(r::Real, a::Line, b::Line, pt)
    flag, ipt = intersects(a, b)
    if flag
        return [ipt]
    end
    return tr_point_line_extension(r, a, b)
end
tr_ls_pos = tr_pts_pos |> Partition(4, step=2) |> Map(x -> [Line([x[1], x[2]]), Line([x[3], x[4]])]) |> collect
tr_ls_neg = tr_pts_neg |> Partition(4, step=2) |> Map(x -> [Line([x[1], x[2]]), Line([x[3], x[4]])]) |> collect
tr_new_pts_neg = []
tr_new_pts_pos = []
for i in 1:length(tr_ls_neg)
    npt = tr_extension_or_cutoff(tr_ws[i+1], tr_ls_neg[i]..., tr_pts[i+1])
    push!(tr_new_pts_neg, npt...)
    ppt = tr_extension_or_cutoff(tr_ws[i+1], tr_ls_pos[i]..., tr_pts[i+1])
    push!(tr_new_pts_pos, ppt...)
end
tr_new_pts_neg = [tr_pts_neg[begin], tr_new_pts_neg..., tr_pts_neg[end]]
tr_new_pts_pos = [tr_pts_pos[begin], tr_new_pts_pos..., tr_pts_pos[end]]
tr_ncs = mapreduce(x -> S(:fill => :red)Circle(c=x, r=0.01), +, tr_new_pts_neg)
tr_pcs = mapreduce(x -> S(:fill => :green)Circle(c=x, r=0.01), +, tr_new_pts_pos)
tr_joined = tr_d + tr_ncs + tr_pcs + S(:stroke => :green)Line(tr_new_pts_pos) +
            S(:stroke => :red)Line(tr_new_pts_neg)
tr_trail = S(:opacity => 0.1)Trail(tr_pts, tr_ws) + tr_d
tr_pts2 = [[0, 0], [1, 3.8], [2, 0], [3, 0], [4, 2]]
tr_fixed = S(:fillOpacity => 1.0)Trail(pts=tr_pts2, ws=0.1)


cases = [
    "readme_diag1" => d1,
    "readme_diag2" => S(:fill => :white, :stroke => :black) * Circle(r=2) + d1,
    "basics_01" => Circle(),
    "basics_03" => Square(),
    "basics_04" => R(π / 4) * Square(),
    "basics_05" => S(:fill => :red, :stroke => :blue, :strokeWidth => 2) * Square(),
    "basics_06" => S(:fill => :red, :stroke => :blue, :strokeWidth => 2)R(π / 4) * Square(),
    "basics_07" => S(:fill => :blue)Circle() + S(:fill => :red)RegularPolygon(n=3) +
                   S(:fill => :green)Square(),
    "basics_08" => d8,
    "basics_09" => S(:fill => :blue) * d8 +
                   T(2, -2)S(:stroke => :red, :strokeWidth => 5)Line([[0, 0], [3, 0], [3, 3]]),
    "basics_10" => (Circle() + T(2, 0) * Circle()) + T(5, 0)R(π / 5) * (S(:fill => :blue) * d8),
    "basics_11" => Circle() → Circle() ↑ Square(),
    "basics_12" => Circle() → (T(0.5, 0), Circle() → (T(0.5, 0), Circle())),
    "basics_13" => mapreduce(c -> Circle(), (x, y) -> x → (T(0.5, 0), y), 1:5),
    "basics_17" => sierpinski(5),
    # default style of an open curve: black stroke, no fill
    "default_line" => Line([[0, 0], [2, 0], [2, 1]]) + T(0, -1) * Square(),
    # stacking next to the empty diagram moves nothing (`beside`)
    "beside_empty_left" => NilD() → (T(0.5, 0), Circle()),
    "beside_empty_middle" => Circle() → (T(0.5, 0), NilD() → (T(0.5, 0), Square())),
    # graphic expressions: group by `c`, the groups one above the other, the circles of each
    # group side by side
    "gexpr_nested" => ∑(side_by_side; i=:c, op=(x, y) -> x ↑ (T(0, 0.5), y))(gexpr_data),
    "gexpr_style" => (S(:fill => :red) * side_by_side)(gexpr_data),
    # opacity: Code 5.5 of the thesis, without its text mark
    "opacity_thesis" => let
        d1 = S(:fill => :red, :strokeWidth => 10, :stroke => :black)Circle(r=1.5) +
             T(1.5, 0)R(π / 4) * Square(l=2)
        d3 = U(4)S(:opacity => 0.1)Rectangle(h=1, w=2)
        d3 + T(-1, 0) * d1
    end,
    # the stroke covers the fill: with `opacity` the fill does not show through the stroke
    "opacity_stroke_fill" => S(:fill => :red, :stroke => :blue, :strokeWidth => 60,
        :opacity => 0.5) * Circle(),
    "fill_stroke_opacity" => S(:fill => :red, :fillOpacity => 0.3, :stroke => :blue,
        :strokeOpacity => 0.6, :strokeWidth => 20) * Square(),
    # a frame as in the thesis: no fill, a black stroke, over a red circle
    "frame_fill_opacity_0" => S(:fill => :red)Circle() +
                              S(:fillOpacity => 0, :stroke => :black)Rectangle(h=1, w=3),
    # a color with alpha over a blue square
    "fill_rgba" => T(0.5, 0)S(:fill => :blue)Square() + S(:fill => "#FF000080")Circle(),
    # the inner opacity overrides the outer one, they do not multiply
    "opacity_nested" => S(:opacity => 0.2) * (S(:fill => :blue, :opacity => 0.8)Circle() +
                                              T(2.5, 0)S(:fill => :blue)Circle()),
    # text, measured with the font metrics, next to a square
    "text_plain" => Prim(TextGeom(text="Horsepower 0.25", fontsize=20)) + T(0, -10)U(10)Square(),
    "text_anchor_middle" => S(:textAnchor => :middle)Prim(TextGeom(text="Miles_per_Gallon", fontsize=20)) +
                            T(0, -10)U(10)Square(),
    "text_anchor_end" => S(:textAnchor => :end)Prim(TextGeom(text="Origin", fontsize=20)) +
                         T(0, -10)U(10)Square(),
    "text_rotated" => Prim(TextGeom(text="Acceleration", fontsize=20, θ=π / 2)) + U(10)Square(),
    # the nine anchors of a text mark, each with a dot at its position
    "textmark_anchors" => foldl(
        (acc, (a, i, j)) -> acc + T(60i, -40j) * (TextMark(text="anchor $a", anchor=a, fontsize=10) +
                                                 U(1.5)Circle()),
        [(:nw, 0, 0), (:n, 1, 0), (:ne, 2, 0), (:w, 0, 1), (:c, 1, 1), (:e, 2, 1),
         (:sw, 0, 2), (:s, 1, 2), (:se, 2, 2)]; init=NilD()),
    "textmark_rotated" => TextMark(text="Miles_per_Gallon", fontsize=12, angle=π / 2, anchor=:s) +
                          U(4)Circle(),
    "textmark_title" => Title(text="My title", fontsize=13) + T(0, -20)U(10)Square(),
    # an axis title centered below an axis (as `xaxis` does)
    "textmark_align_title" => let a = Arrow(pts=[[0, 0], [100, 0]], headsize=4),
        t = TextMark(text="Horsepower", pos=[0, -15], anchor=:n)
        a + acenter(a, t) * t
    end,
    # arrows: the default (scaled), a polyline with a red head, from coordinates, no head,
    # and a circle as the head
    "arrow_default" => U(50) * Arrow(),
    "arrow_polyline" => U(30) * Arrow(pts=[[0, 0], [2, 1], [3, -1]], headsize=0.5,
        headstyle=S(:fill => :red)),
    "arrow_xy" => U(20) * Arrow([0, 1, 2, 4], [0, 2, 1, 1]),
    "arrow_nohead" => Arrow(pts=[[0, 0], [60, 0]], headsize=0) + U(5)Circle(),
    "arrow_circle_head" => U(30) * Arrow(pts=[[0, 0], [2, 2]], headsize=0.4,
        headmark=Circle(r=0.2)),
    # circles aligned with the corners and the center of a rectangle
    "align_corners" => let b = U(20) * Rectangle(h=2, w=4), c = S(:fill => :red)Circle(r=5)
        b + aleft(b, c) * atop(b, c) * c + aright(b, c) * atop(b, c) * c +
        aleft(b, c) * abottom(b, c) * c + aright(b, c) * abottom(b, c) * c +
        (s = T(30, 15) * Square(l=8); acenter(b, s) * amiddle(b, s) * s)
    end,
    # guides: frames, grids and axes
    # (with a filled shape, so that a shifted copy fails the comparison)
    "frame_default" => Frame() + T(150, 100) * Circle(r=40),
    "frame_styled" => Frame(size=(120, 80), s=S(:stroke => :blue, :strokeWidth => 3)) +
                      T(60, 40) * Circle(r=20),
    "grid_lines" => Grid(positions=[[0, 0], [30, 0], [60, 0], [90, 0]], l=60) +
                    Grid(positions=[[0, 0], [0, 20], [0, 40], [0, 60]], l=90, angle=0) +
                    Frame(size=(90, 60)) + T(45, 30) * Circle(r=12),
    "xaxis_linear" => Vizagrams.inferxaxis(sx; title="Horsepower"),
    "yaxis_linear" => Vizagrams.inferyaxis(sy; title="Miles_per_Gallon", titleangle=π / 2,
        nticks=5),
    "xaxis_categorical" => Vizagrams.inferxaxis(sc; title="Origin"),
    "xaxis_custom" => Vizagrams.inferxaxis(sx; title="Acceleration",
        tickvalues=[0, 2.5, 5, 7.5, 10], axislength=200, ticktextangle=π / 2, ticktextsize=9),
    "yaxis_ticktexts" => Vizagrams.inferyaxis(Categorical(domain=[4, 6, 8], codomain=(0, 100));
        title="Cylinders", ticktexts=["four", "six", "eight"]),
    "axes_plot" => Frame(size=(300, 200)) +
                   Grid(positions=[[sx(t), 0] for t in 0:2.5:10], l=200) +
                   Grid(positions=[[0, sy(t)] for t in 10:10:40], l=300, angle=0) +
                   Vizagrams.inferxaxis(sx; title="Horsepower", nticks=5) +
                   Vizagrams.inferyaxis(sy; title="Miles_per_Gallon", titleangle=π / 2, nticks=5),
    # legends: categorical colors, sizes, a color bar, categories mapped to sizes
    "legend_categorical" => Legend(scale=Categorical(domain=["USA", "Europe", "Japan"],
            codomain=(:red, :blue)), fmark=x -> S(:fill => x)Circle(r=3), title="Origin"),
    "legend_size" => Legend(scale=Linear(domain=(0, 100), codomain=(2, 10)),
        fmark=x -> U(x)Circle(), title="Weight"),
    "legend_colorbar" => Legend(scale=Linear(domain=(0, 50), codomain=(:blue, :red)),
        title="Horsepower"),
    "legend_categorical_size" => Legend(scale=Categorical(domain=[4, 6, 8], codomain=(2, 8)),
        fmark=x -> U(x)Circle(), title="Cylinders", extra=(pad=8,)),
    # plots: the thesis's Code 5.10, 5.11 and 5.12, a line plot and a plot with a title
    "plot_scatter" => plt,
    "plot_diagram_mark" => new_plt,
    "plot_composition" => new_plt + T(470, 0)plt + viz_frame + T(400, 250) * viz_title,
    "plot_line" => Plot(data=series, x=(field=:t,), y=(field=:v,), color=(field=:s,),
        graphic=Line([[0, 0], [1, 1]])),
    "plot_color_quantitative" => Plot(data=cars, x=(field=:Horsepower,),
        y=(field=:Miles_per_Gallon,), color=(field=:Acceleration,)),
    "plot_color_ordinal" => Plot(data=cars, x=(field=:Horsepower,),
        y=(field=:Miles_per_Gallon,), color=(field=:Cylinders,)),
    "plot_title" => Plot(data=cars, x=(field=:Horsepower,), y=(field=:Miles_per_Gallon,),
        config=(title="Cars", figsize=(200, 150))),
    # bars: the mark, and bar charts with and without stacked colors
    "bar_default" => U(30) * Bar() + T(100, 0) * U(10) * Bar(h=3, w=1, c=[1, 2]),
    "bar_horizontal" => U(20) * Bar(h=1, w=3, orientation=:h) +
                        T(100, 0) * U(20) * Bar(h=2, w=1, angle=π / 6),
    "plot_bar" => Plot(data=sales, x=(field=:k,), y=(field=:v, scale_domain=(0, 10)),
        graphic=S(:fill => :steelblue) * Bar(w=30)),
    # histograms: the mark, and the plot of binned data (as `test_histogram.jl`, with the
    # bins of `bindata` closed on the left)
    "hist_default" => U(20) * Hist() + T(150, 0) * U(10) * Hist(xs=[1, 2, 3], ys=[5, 2, 8],
        style=S(:fill => :red)),
    "plot_hist" => Plot(x=bindata_left(measures), y=countbin(measures), graphic=Hist()),
    "plot_bar_stacked" => Plot(data=sales, x=(field=:k,), y=(field=:v, scale_domain=(0, 20)),
        color=(field=:s,), graphic=S(:stroke => :black) * Bar(w=30)),
    # areas: the mark, and an area chart with an area per color
    "area_default" => U(30) * Area() + T(60, 0) * U(20) * Area(pts=[[0, 1], [1, 3], [2, 2], [3, 4]],
        color="blue", opacity=0.6, level=-1),
    "plot_area" => Plot(data=series, x=(field=:t,), y=(field=:v,), color=(field=:s,),
        graphic=Area()),
    # trails: a single width, and a width per point
    "trail_default" => U(20) * Trail(pts=[[0, 0], [2, 1], [4, 0], [6, 2]], ws=0.3) +
                       T(150, 0) * S(:fill => :steelblue) * U(20) *
                       Trail(pts=[[0, 0], [2, 0], [3, 2], [1, 3]], ws=[0.1, 0.4, 0.2, 0.6]),
    # box plots: the mark, and a box plot per group
    "boxplot_default" => U(20) * BoxPlot() + T(80, 0) * S(:fill => :steelblue) * U(10) *
                         BoxPlot(data=[10.0, -2.0, 3.5, 3.5, 7.25, 0.0, 1.0, 20.0], box_width=3),
    "plot_boxplot" => Plot(data=scores, x=(field=:g,), y=(field=:v,), color=(field=:g,),
        graphic=BoxPlot()),
    # faces, as in tutorial 2 (with a red smile in place of the dashed one)
    "face_default" => U(20) * (Face() → Face(eyestyle=S(:fill => :red)) → Face(smile=1) →
        Face(smilestyle=S(:stroke => :red), smile=-1) → Face(headstyle=S(:fill => :grey))),
    # pizzas: the mark (a pie and a donut), and the pie chart of tutorial 6
    "pizza_default" => U(40) * Pizza() + T(100, 0) * U(40) * Pizza(angles=[1, 2, 0, 3],
        colors=[:red, :green, :blue, :orange], rmajor=[1, 0.8, 1, 0.9], rminor=0.4,
        angleinit=π / 4, style=S(:strokeWidth => 1)),
    "plot_pizza" => Plot(figsize=(300, 250), data=slices,
        encodings=(color=(field=:k, datatype=:n),
            angle=(field=:x, datatype=:q, scale_domain=(0, sum(slices.x)), scale_range=(0, 2π)),
            r=(field=:y, scale_range=(80, 120))),
        graphic=Pizza()),
    # the radar plots of tutorial 6, in polar coordinates
    "plot_radar" => Plot(figsize=(300, 300), data=radar, config=(coordinate=:polar,),
        encodings=(r=(field=:y, datatype=:q, scale_domain=(0, 30), scale_range=(0, 150)),
            angle=(field=:k, datatype=:n,
                scale_range=collect(range(0, 2π, length=7))[begin:end-1])),
        graphic=Polygon() + S(:fill => :steelblue, :opacity => 1)Circle(r=10)),
    "plot_radar_donut" => Plot(figsize=(300, 300), data=radar,
        config=(guide=(a_tick_flag=:in,), coordinate=:polar),
        encodings=(r=(field=:y, datatype=:q, scale_domain=(0, 40), scale_range=(70, 150)),
            angle=(field=:k, datatype=:n,
                scale_range=collect(range(0, 2π, length=7))[begin:end-1]),
            color=(field=:d, datatype=:n), size=(field=:e, datatype=:q)),
        graphic=Line() + S(:opacity => 1)Circle()),
    "plot_pizza_slices" => pie_slices,
    "plot_pizza_labels" => pie_labels,
    "plot_replot" => replot(replot1, replot2),
    "gallery_floatingbar" => floatingbar,
    "gallery_groupedbar" => groupedbar,
    "gallery_groupedbar_h" => groupedbar_h,
    "gallery_nightingale_polar" => nightingale_plt,
    "gallery_nightingale_roses" => roses,
    "gallery_nightingale" => nightingale_d,
    "gallery_hist" => gallery_hist,
    "gallery_hist_text" => gallery_hist_text,
    "gallery_hist_bars" => gallery_hist_bars,
    "gallery_hist_manual" => gallery_hist_manual,
    "gallery_hist2" => gallery_hist2,
    "gallery_boxplot" => gallery_boxplot,
    "gallery_boxplot_mark" => gallery_boxplot_mark,
    "gallery_boxplot_h" => gallery_boxplot_h,
    "gallery_penguin" => PenguinBill(),
    "gallery_penguins_1" => penguins_1,
    "gallery_penguins_2" => penguins_2,
    "gallery_penguins_3" => penguins_3,
    "gallery_penguins_4" => penguins_4,
    "gallery_minard_march" => minard_plt + cities_graphic,
    "gallery_minard_temp" => plt_temp,
    "gallery_minard" => (minard_plt + cities_graphic) ↓ plt_temp,
    "gallery_moritz_petal" => U(50) * Petal(),
    "gallery_moritz_flower" => U(50) * Flower(moritz_heights, moritz_widths, moritz_colors),
    "gallery_moritz_stem" => U(30) * Stem(5, "Text"),
    "gallery_moritz_plant" => U(30) * Plant(moritz_heights, moritz_widths, moritz_colors, 5,
        "Text"),
    "gallery_moritz_scatter" => moritz_scatter,
    "gallery_moritz_flowers" => moritz_flowers,
    "gallery_moritz_plants" => moritz_plants,
    "gallery_pca_line" => pca_plt_line,
    "gallery_pca_hist" => pca_hist,
    "gallery_pca" => pca_viz,
    "tutorial2_arrow" => Arrow(),
    "tutorial2_faces" => t2_faces,
    "tutorial2_combined" => t2_combined,
    "tutorial2_trees" => Tree(h=2) → Tree(h=4),
    "tutorial2_forest" => Forest(50),
    "tutorial3_random" => t3_plt,
    "tutorial3_scatter" => t3_scatter,
    "tutorial3_spec" => t3_spec,
    "tutorial3_lines" => t3_lines,
    "tutorial3_lines_squares" => t3_lines_squares,
    "tutorial3_bars" => t3_bars,
    "tutorial3_stacked" => t3_stacked,
    "tutorial3_disasters" => t3_disasters,
    "tutorial4_scatter" => t4_scatter,
    "tutorial4_lines" => t4_lines,
    "tutorial4_faces" => t4_faces,
    "tutorial4_arrows" => t4_arrows,
    "tutorial4_areas" => t4_areas,
    "tutorial4_total_bars" => t4_total_bars,
    "tutorial4_stacked" => t4_stacked,
    "tutorial4_stacked_text" => t4_stacked_text,
    "tutorial4_stacked_widths" => t4_stacked_widths,
    "tutorial5_face_legend" => t5_face_legend,
    "tutorial5_custom_legend" => t5_custom_legend,
    "tutorial5_frames_axes" => t5_frames_axes,
    "tutorial5_titled" => t5_titled,
    "tutorial7_facet" => t7_facet,
    "tutorial7_colored_facet" => t7_colored_facet,
    "tutorial7_spec_facet" => t7_spec_facet,
    "tutorial7_pies" => t7_pies,
    "tutorial7_nested" => t7_nested,
    "tutorial7_accept" => t7_plt_accept,
    "tutorial7_hists" => t7_plt,
    "tutorial7_integrated" => t7_d,
    "notebook_graph_lines" => graph_lines,
    "notebook_graph_arrows" => graph_arrows,
    "notebook_graph_diagram" => graph_diagram,
    "notebook_sankey_wire" => S(:strokeWidth => 0, :fill => :grey) * SmoothWire(),
    "notebook_sankey_bars" => sk_plt,
    "notebook_sankey" => sk_d,
    "notebook_trail_circles" => tr_d,
    "notebook_trail_points" => tr_dpts,
    "notebook_trail_sketch" => tr_dpts + tr_lsn + tr_lsp,
    "notebook_trail_joined" => tr_joined,
    "notebook_trail_trail" => tr_trail,
    "notebook_trail_fixed" => tr_fixed,
]

dir = joinpath(@__DIR__, "ref")
mkpath(dir)
open(joinpath(dir, "bboxes.tsv"), "w") do io
    for (name, d) in cases
        svg = string(draw(d))
        # make it a standalone SVG file: add the namespace, drop Hyperscript's marker
        svg = replace(svg, "<svg " => "<svg xmlns=\"http://www.w3.org/2000/svg\" ", count=1)
        svg = replace(svg, " juliasvgnode=\"true\"" => "")
        write(joinpath(dir, name * ".svg"), svg * "\n")
        bb = boundingbox(d)
        println(io, join([name, bb[1][1], bb[1][2], bb[2][1], bb[2][2]], " "))
    end
end
