/-
Copyright (c) 2026 Vizagrams contributors. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.
-/
import Vizagrams
import Examples.Chess.Engine.Rules

/-!
# Chess pieces

Draws a Staunton-inspired vector chess set as first-class Vizagrams marks (`MarkZeta Piece`):
- `Piece` (defined in `Examples.Chess.Engine.Rules` with `deriving TypeName`) implements
  `MarkZeta`, so pieces live in `𝕋 Mark` as typed leaves and work with `TreeManipulation`
  (`getmark`, `applytomark`);
- all six pieces share a common baseline (`y = -0.40` before scaling) with a classic Staunton
  height progression: Pawn < Rook < Knight < Bishop < Queen < King;
- smooth quadratic Bézier silhouettes (`qbezier_polygon`) use rounded stroke joins and
  contrasting inner detail lines for crisp readability on both light and dark squares;
- `allPieces` demonstrates envelope-based spatial composition (`→` and `↑`).
-/

open GraphicalMark GraphicalPrimitive FreeMonad LinearAlgebra Envelope Sty

namespace Chess

private def whiteFill : Color := Color.rgb 0.98 0.965 0.933
private def whiteStroke : Color := Color.rgb 0.12 0.11 0.10
private def blackFill : Color := Color.rgb 0.15 0.145 0.138
private def blackStroke : Color := Color.rgb 0.067 0.063 0.059
private def blackDetail : Color := Color.rgb 0.86 0.84 0.79

private def pieceStyle : PieceColor → Style
  | .white => {
      fill_color := some whiteFill,
      stroke_color := some whiteStroke,
      stroke_width := some (.px 1.6),
      stroke_linejoin := some .round,
    }
  | .black => {
      fill_color := some blackFill,
      stroke_color := some blackStroke,
      stroke_width := some (.px 1.5),
      stroke_linejoin := some .round,
    }

private def detailColor : PieceColor → Color
  | .white => whiteStroke
  | .black => blackDetail

private def detailStroke (c : PieceColor) (width : Float := 1.15) : Style := {
  fill_color := some Color.transparent,
  stroke_color := some (detailColor c),
  stroke_width := some (.px width),
  stroke_linejoin := some .round,
}

private def pieceScale : Float := 0.88

private def prim (p : Prim) : 𝕋 Mark := (p : Mark)

private def sumMarks (ds : List (𝕋 Mark)) : 𝕋 Mark :=
  ds.foldr (· + ·) NilD

private def mirrorX (v : Vec2) : Vec2 := ![-v 0, v 1]

/-- Closed quadratic Bézier polygon where `none` yields a straight edge to the next vertex
and `some ctrl` curves toward `ctrl`. -/
private def qpoly (verts : Array (Vec2 × Option Vec2)) : 𝕋 Mark :=
  let n := verts.size
  let bpts := verts.map Prod.fst
  let cpts := (Array.range n).map fun i =>
    let a := bpts[i]!
    let b := bpts[(i + 1) % n]!
    match verts[i]!.2 with
    | some c => c
    | none => (0.5 : Float) • (a + b)
  prim (.mk (.qbezier_polygon bpts cpts) {})

/-- Symmetric closed Bézier silhouette built from the right half (`right`, ascending from the
bottom-right corner) and its top vertex `top`. When `top.x = 0` the left half meets at a
single apex; otherwise a straight top edge bridges `top` to its mirror. -/
private def symQpoly (right : Array (Vec2 × Option Vec2)) (top : Vec2) : 𝕋 Mark :=
  let k := right.size
  let leftStart := if top 0 == 0 then top else mirrorX top
  let leftEdges := (Array.range k).map fun idx =>
    let j := k - 1 - idx
    let p := if idx == 0 then leftStart else mirrorX right[j + 1]!.1
    (p, right[j]!.2.map mirrorX)
  let topEdge := if top 0 == 0 then #[] else #[(top, none)]
  let bottomEdge := #[(mirrorX right[0]!.1, none)]
  qpoly (right ++ topEdge ++ leftEdges ++ bottomEdge)

private def qcurve (a ctrl b : Vec2) : 𝕋 Mark :=
  prim (.mk (.qbezier #[a, b] #[ctrl]) {})

/-- Pawn: tiered pedestal base, concave stem with collar flare, and round head. -/
private def pawnShape (c : PieceColor) : 𝕋 Mark :=
  let body := symQpoly #[
    (![0.26, -0.40], none),
    (![0.26, -0.33], none),
    (![0.21, -0.29], some ![0.13, -0.15]),
    (![0.10, -0.04], some ![0.16, -0.03]),
    (![0.16, 0.00], some ![0.15, 0.03]),
    (![0.09, 0.04], none),
  ] ![0.0, 0.05]
  let head := translate ![0, 0.145] * prim (.circle 0.135)
  let baseLine := detailStroke c * prim (.line ![-0.23, -0.32] ![0.23, -0.32])
  let collarLine := detailStroke c * prim (.line ![-0.11, -0.01] ![0.11, -0.01])
  scale pieceScale * (pieceStyle c * (body + head) + baseLine + collarLine)

/-- Rook: pedestal base, slightly tapered tower with corbel flare, and 3-merlon battlements. -/
private def rookShape (c : PieceColor) : 𝕋 Mark :=
  let body := symQpoly #[
    (![0.30, -0.40], none),
    (![0.30, -0.33], none),
    (![0.24, -0.28], some ![0.19, -0.05]),
    (![0.19, 0.12], none),
    (![0.27, 0.19], none),
    (![0.27, 0.35], none),
    (![0.15, 0.35], none),
    (![0.15, 0.25], none),
    (![0.07, 0.25], none),
  ] ![0.07, 0.35]
  let baseLine := detailStroke c * prim (.line ![-0.26, -0.32] ![0.26, -0.32])
  let collarLine := detailStroke c * prim (.line ![-0.20, 0.14] ![0.20, 0.14])
  scale pieceScale * (pieceStyle c * body + baseLine + collarLine)

/-- Knight: curved Staunton horse profile with arched mane, pointed ear, muzzle, and eye. -/
private def knightShape (c : PieceColor) : 𝕋 Mark :=
  let body := qpoly #[
    (![0.28, -0.40], none),
    (![0.28, -0.33], none),
    (![0.23, -0.28], some ![0.33, -0.02]),
    (![0.24, 0.18], some ![0.20, 0.30]),
    (![0.08, 0.34], none),
    (![0.02, 0.38], none),
    (![-0.04, 0.32], some ![-0.16, 0.27]),
    (![-0.27, 0.10], some ![-0.31, 0.03]),
    (![-0.24, 0.00], some ![-0.16, 0.01]),
    (![-0.10, 0.06], some ![-0.02, -0.02]),
    (![-0.08, -0.10], some ![-0.18, -0.16]),
    (![-0.23, -0.28], none),
    (![-0.28, -0.33], none),
    (![-0.28, -0.40], none),
  ]
  let eye := ({ fill_color := some (detailColor c) } : Style) *
    (translate ![-0.08, 0.22] * prim (.circle 0.028))
  let baseLine := detailStroke c * prim (.line ![-0.25, -0.32] ![0.25, -0.32])
  let maneLine := detailStroke c * qcurve ![0.17, -0.22] ![0.23, 0.04] ![0.07, 0.24]
  scale pieceScale * (pieceStyle c * body + baseLine + maneLine + eye)

/-- Bishop: tiered base, slender body, curved mitre with finial sphere and diagonal slit. -/
private def bishopShape (c : PieceColor) : 𝕋 Mark :=
  let body := symQpoly #[
    (![0.30, -0.40], none),
    (![0.30, -0.33], none),
    (![0.22, -0.28], some ![0.13, -0.15]),
    (![0.11, -0.02], some ![0.16, -0.01]),
    (![0.16, 0.02], some ![0.16, 0.05]),
    (![0.12, 0.06], some ![0.23, 0.20]),
  ] ![0.0, 0.35]
  let finial := translate ![0, 0.372] * prim (.circle 0.048)
  let slit := detailStroke c 1.6 * prim (.line ![-0.02, 0.14] ![0.11, 0.26])
  let baseLine := detailStroke c * prim (.line ![-0.26, -0.32] ![0.26, -0.32])
  let collarLine := detailStroke c * prim (.line ![-0.12, 0.02] ![0.12, 0.02])
  scale pieceScale * (pieceStyle c * (body + finial) + baseLine + collarLine + slit)

/-- Queen: curved waist, 5-point splayed crown with finial pearls, and subtle crown band. -/
private def queenShape (c : PieceColor) : 𝕋 Mark :=
  let body := symQpoly #[
    (![0.33, -0.40], none),
    (![0.33, -0.33], none),
    (![0.25, -0.28], some ![0.17, -0.14]),
    (![0.18, -0.02], some ![0.27, 0.14]),
    (![0.34, 0.28], none),
    (![0.21, 0.13], none),
    (![0.18, 0.34], none),
    (![0.08, 0.16], none),
  ] ![0.0, 0.38]
  let pearlPos : List Vec2 := [
    ![-0.34, 0.31], ![-0.18, 0.37], ![0.0, 0.415], ![0.18, 0.37], ![0.34, 0.31],
  ]
  let pearls := sumMarks (pearlPos.map fun p => translate p * prim (.circle 0.035))
  let baseLine := detailStroke c * prim (.line ![-0.28, -0.32] ![0.28, -0.32])
  let crownBand := detailStroke c * qcurve ![-0.18, -0.02] ![0.0, -0.05] ![0.18, -0.02]
  scale pieceScale * (pieceStyle c * (body + pearls) + baseLine + crownBand)

/-- King: regal wide base, collar band, arched two-lobe crown, and top cross. -/
private def kingShape (c : PieceColor) : 𝕋 Mark :=
  let body := symQpoly #[
    (![0.33, -0.40], none),
    (![0.33, -0.33], none),
    (![0.25, -0.28], some ![0.17, -0.14]),
    (![0.19, -0.02], some ![0.35, 0.14]),
    (![0.28, 0.25], some ![0.18, 0.32]),
    (![0.045, 0.26], none),
    (![0.045, 0.35], none),
    (![0.125, 0.35], none),
    (![0.125, 0.415], none),
    (![0.045, 0.415], none),
  ] ![0.045, 0.50]
  let baseLine := detailStroke c * prim (.line ![-0.28, -0.32] ![0.28, -0.32])
  let collarBand := detailStroke c * qcurve ![-0.19, -0.02] ![0.0, -0.05] ![0.19, -0.02]
  let crownRib := detailStroke c * prim (.line ![0.0, 0.00] ![0.0, 0.24])
  scale pieceScale * (pieceStyle c * body + baseLine + collarBand + crownRib)

/-- `Piece` is a first-class graphical mark (`MarkZeta`), so pieces can be composed directly
and inspected in mark trees via `TreeManipulation`. -/
instance : MarkZeta Piece := ⟨fun piece =>
  match piece.pieceType with
  | .pawn => pawnShape piece.color
  | .rook => rookShape piece.color
  | .knight => knightShape piece.color
  | .bishop => bishopShape piece.color
  | .queen => queenShape piece.color
  | .king => kingShape piece.color⟩

instance : Coe Piece Mark := ⟨Mark.mk⟩

/-- Render a `Piece` as a mark tree. -/
def renderPiece (piece : Piece) : 𝕋 Mark := (piece : Mark)

/-- Board-space center of a square (`a1` has center `(0.5, 0.5)` in unit board coordinates). -/
def squareCenter (sq : Square) : Vec2 :=
  ![sq.col.toFloat + 0.5, sq.row.toFloat + 0.5]

/-- Place a piece at `sq` on the board. -/
def placePieceAt (piece : Piece) (sq : Square) : 𝕋 Mark :=
  translate (squareCenter sq) * renderPiece piece

/-! ### Piece showcase -/

private def allTypes : List PieceType := [.pawn, .rook, .knight, .bishop, .queen, .king]

private def beside (gap : Float) : List (𝕋 Mark) → 𝕋 Mark
  | [] => NilD
  | [d] => d
  | d :: ds => d →[gap] beside gap ds

private def piecesRow (c : PieceColor) : 𝕋 Mark :=
  beside 0.3 (allTypes.map fun pt => renderPiece { pieceType := pt, color := c })

/-- Showcase of all six white and six black chess pieces. -/
def allPieces : 𝕋 Mark :=
  piecesRow .white ↑[0.5] piecesRow .black

end Chess
