/-
Copyright (c) 2026 Vizagrams contributors. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.
-/
import Vizagrams
import Examples.Chess.Engine.Rules
import Examples.Chess.Engine.Pieces

/-!
# Chess board

Renders the 8×8 chess board in unit square coordinates (`a1` at `(0, 0)` is dark),
illustrating Vizagrams' diagram algebra (`𝕋 Mark`, `+`, `NilD`, `Style * prim`, `TextMark`):
- warm maple/walnut palette harmonized with the Staunton ivory and obsidian pieces;
- compact 1 walnut frame + 1 light background + 32 dark squares + inner bevel border;
- crisp file (`a`–`h`) and rank (`1`–`8`) coordinate labels via `TextMark` (`anchor := .c`);
- optional translucent game-state overlays (last move, king in check, legal targets) that
  collapse to `NilD` when inactive so every layer composes uniformly with `+`.
-/

open GraphicalMark GraphicalPrimitive FreeMonad LinearAlgebra Envelope Sty Marks

namespace Chess

private def lightSquareColor : Color := Color.rgb 0.91 0.84 0.73
/-- Walnut color for dark squares (reused by the compound animation board). -/
def darkSquareColor : Color := Color.rgb 0.64 0.45 0.30
private def frameFillColor : Color := Color.rgb 0.28 0.19 0.13
private def frameStrokeColor : Color := Color.rgb 0.16 0.10 0.07
private def borderColor : Color := Color.rgb 0.22 0.14 0.09
private def labelColor : Color := Color.rgb 0.26 0.18 0.13
private def selectedColor : Color := { r := 0.20, g := 0.58, b := 0.54, a := 0.48 }
private def legalDotColor : Color := { r := 0.16, g := 0.11, b := 0.08, a := 0.32 }

/-- Translucent amber-gold highlight for the last move's origin and destination squares. -/
def lastMoveColor : Color := { r := 0.95, g := 0.80, b := 0.24, a := 0.46 }

/-- Translucent crimson highlight for a king in check. -/
def checkColor : Color := { r := 0.86, g := 0.16, b := 0.16, a := 0.56 }

private def prim (p : Prim) : 𝕋 Mark := (p : Mark)

private def sumMarks (ds : List (𝕋 Mark)) : 𝕋 Mark :=
  ds.foldr (· + ·) NilD

private def boardFrame : 𝕋 Mark :=
  let style : Style := {
    fill_color := some frameFillColor,
    stroke_color := some frameStrokeColor,
    stroke_width := some (.px 1.2),
    stroke_linejoin := some .round,
  }
  style * prim (.square 8.26 ![4.0, 4.0])

private def lightBackground : 𝕋 Mark :=
  ({ fill_color := some lightSquareColor } : Style) * prim (.square 8.0 ![4.0, 4.0])

private def darkSquares : 𝕋 Mark :=
  let squares := BoardArray.allSquares.filter fun sq => (sq.row + sq.col) % 2 == 0
  ({ fill_color := some darkSquareColor } : Style) *
    sumMarks (squares.map fun sq => prim (.square 1.0 (squareCenter sq)))

/-- Outer walnut frame and light maple square background (reused by `Animation`). -/
def boardBaseLayer : 𝕋 Mark :=
  boardFrame + lightBackground

/-- Inner bevel border around the 8×8 grid (reused by `Animation`). -/
def boardBorder : 𝕋 Mark :=
  let style : Style := {
    fill_color := some Color.transparent,
    stroke_color := some borderColor,
    stroke_width := some (.px 1.5),
  }
  style * prim (.square 8.0 ![4.0, 4.0])

private def coordStyle : Style := {
  fill_color := some labelColor,
  font_weight := some .bold,
}

private def columnLabels : 𝕋 Mark :=
  let files := ['a', 'b', 'c', 'd', 'e', 'f', 'g', 'h']
  sumMarks (files.zipIdx.map fun (ch, col) =>
    let tm : TextMark := {
      text := ch.toString,
      pos := ![col.toFloat + 0.5, -0.46],
      fontsize := 0.30,
      anchor := .c,
      fontfamily := "Helvetica",
      style := coordStyle,
    }
    (tm : Mark))

private def rowLabels : 𝕋 Mark :=
  sumMarks ((List.range 8).map fun row =>
    let tm : TextMark := {
      text := toString (row + 1),
      pos := ![-0.46, row.toFloat + 0.5],
      fontsize := 0.30,
      anchor := .c,
      fontfamily := "Helvetica",
      style := coordStyle,
    }
    (tm : Mark))

/-- File (`a`–`h`) and rank (`1`–`8`) coordinate labels around the board. -/
def boardLabels : 𝕋 Mark :=
  columnLabels + rowLabels

/-- Complete 8×8 chess board with walnut frame, inner border, and optional coordinates. -/
def chessBoard (showCoords : Bool := true) : 𝕋 Mark :=
  boardFrame + lightBackground + darkSquares + boardBorder +
    (if showCoords then boardLabels else NilD)

/-! ### Game-state overlays -/

/-- Translucent square highlight primitive at `sq`. -/
def highlightPrim (sq : Square) (color : Color) : Prim :=
  Prim.square 1.0 (squareCenter sq) 0 { fill_color := some color }

/-- Translucent square highlight mark at `sq`. -/
def highlightSquare (sq : Square) (color : Color) : 𝕋 Mark :=
  (highlightPrim sq color : Mark)

private def lastMoveOverlay (state : GameState) : 𝕋 Mark :=
  match state.lastMove with
  | none => NilD
  | some m => highlightSquare m.fromSq lastMoveColor + highlightSquare m.toSq lastMoveColor

/-- Highlight the checked king's square, if any. -/
def checkOverlayFor (kingSq? : Option Square) : 𝕋 Mark :=
  match kingSq? with
  | some kingSq => highlightSquare kingSq checkColor
  | none => NilD

private def legalTargetsOverlay (state : GameState) (selected : Option Square) : 𝕋 Mark :=
  match selected with
  | none => NilD
  | some sq =>
    let targets := (legalMovesFrom state sq).map (·.toSq)
    let dotStyle : Style := { fill_color := some legalDotColor }
    let ringStyle : Style := {
      fill_color := some Color.transparent,
      stroke_color := some legalDotColor,
      stroke_width := some (.px 4),
    }
    let indicators := targets.map fun target =>
      let c := squareCenter target
      match state.board.get? target with
      | none => dotStyle * prim (.circle 0.16 c)
      | some _ => ringStyle * prim (.circle 0.42 c)
    highlightSquare sq selectedColor + sumMarks indicators

/-- Board together with optional last-move, check, coordinates, and selected-piece overlays. -/
def boardForState (state : GameState) (selected : Option Square := none)
    (showLastMove : Bool := true) (showCoords : Bool := true)
    (checkKingSq? : Option Square :=
      if inCheck state.board state.turn then state.board.findKing? state.turn else none) :
    𝕋 Mark :=
  chessBoard showCoords +
    (if showLastMove then lastMoveOverlay state else NilD) +
    checkOverlayFor checkKingSq? +
    legalTargetsOverlay state selected

end Chess
