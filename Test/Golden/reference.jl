# Reference SVGs for the golden tests, produced by Vizagrams.jl.
#
# Generated with Julia 1.13.4 and Vizagrams.jl 0.2.16 (commit 1d9923a), with StructArrays.jl
# for the data of the `gexpr_*` cases. Run it once after
# changing the cases; CI only reads the committed files in `ref/`:
#
#     julia --project=<env with Vizagrams.jl> Test/Golden/reference.jl
#
# Each case is a diagram of the Vizagrams.jl README, of the tutorial "Basics of Diagram
# Drawing" (docs/src/tutorials/1_basics.md, block number in the name), or a check of the
# default style (`default_*`). `Test/Golden/Cases.lean`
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
d8 = T(3, 0)Circle() + T(0, 2)RegularPolygon(n=3) + R(π / 10)U(2)Square()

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
