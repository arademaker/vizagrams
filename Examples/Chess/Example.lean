/-
Copyright (c) 2026 Vizagrams contributors. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.
-/
import Examples.Chess.Engine

/-!
# Chess example

A playable 2D chess application built to showcase Vizagrams' core ideas in Lean 4.
Move the cursor over any `#diagram` or `#animate` line in VS Code to preview it in the
Lean Infoview.

## What this example showcases in Vizagrams

- **Diagrams as a free monad (`𝕋 Mark`)**: every board, overlay, and piece is a tree of
  graphical marks combined with `+` (composition), `*` (geometric and style actions from
  `ℍ = G × S`), and `NilD` (the empty diagram, identity of `+`).
- **First-class marks (`MarkZeta` + `TypeName`)**: `Piece` implements `MarkZeta`, so pieces
  remain typed leaves inside any `𝕋 Mark` tree and can be queried or transformed after a
  diagram is built via `TreeManipulation` (`getmark`, `applytomark`).
- **Envelope-based layout (`→`, `↑`)**: the piece showcase places shapes side by side and
  stacked vertically using exact envelopes—no manual coordinates required.
- **Separation of geometry and style**: shapes are declared as pure geometry and styled with
  `Style * 𝕋 Mark`; board labels use `TextMark` with centered anchors (`.c`).
- **Interactive & animated rendering via Illuminate**: `VizBackend.draw` bridges any `𝕋 Mark`
  to `Illuminate.Diagram SVG`, unlocking `#diagram` gadgets (`Slider`, `TextInput`, `Checkbox`),
  `#animate` timelines, and standalone HTML/SVG export.

## Engine architecture (`Examples/Chess/Engine/`)

All implementation details live under `Examples/Chess/Engine/` (re-exported by `Engine.lean`):
- `Engine/Rules.lean` — pure chess rules engine (legal moves, castling, en passant, promotion,
  check/checkmate, UCI parsing, and game replay).
- `Engine/Pieces.lean` — `MarkZeta Piece` definitions, single-silhouette polygons, `Style *`
  composition, and envelope-based layout (`allPieces`).
- `Engine/Board.lean` — 8×8 board, `TextMark` coordinates, and translucent `NilD`-composable
  game-state overlays (last move, check, legal targets).
- `Engine/Render.lean` — layered composition (`board + overlays + pieces`), precomputed
  `GameTimeline`, classic matches, and interactive Infoview helpers.
- `Engine/Animation.lean` — pre-translated `Illuminate.Diagram` caching, smooth `easeInOut`
  piece gliding, `.cellophane` fade transitions, and `saveGameAnimationHTML`.
-/

open Chess GraphicalMark FreeMonad Sty

/-! ### 1. Layered composition (`𝕋 Mark`) and envelope layout (`→`, `↑`)

A full chess board is just a sum of `𝕋 Mark` layers (`board + overlays + pieces`, see
`Engine/Board.lean` and `Engine/Render.lean`), while `allPieces` arranges the six piece
types with Vizagrams' envelope operators `→` and `↑` (see `Engine/Pieces.lean`). -/

-- Standard starting position
#diagram VizBackend.draw (renderGameState initialState)

-- All white and black pieces laid out automatically via envelopes (`→[0.3]` and `↑[0.5]`)
#diagram VizBackend.draw allPieces

/-! ### 2. Inspecting legal moves (`NilD`-composable overlays)

Optional layers—such as selected-square hints, last-move highlights, or check warnings—simply
evaluate to `NilD` when inactive, keeping composition uniform with `+` (see `Engine/Board.lean`). -/

-- Select a square (e.g. `"e2"`) to highlight its legal target squares
#diagram VizBackend.draw (renderGameState initialState (selected := "e2"))

/-! ### 3. Replaying real games from pure Lean rules

`renderMoves` runs the UCI move list through `Engine/Rules.lean` (rejecting illegal moves)
and renders the resulting `GameState` with last-move and check/checkmate overlays. -/

-- Play any list of UCI moves (`"fromTo"`, e.g. `"e2e4"`, `"e7e8q"` for promotion)
#diagram VizBackend.draw (renderMoves ["e2e4", "e7e5", "g1f3", "b8c6", "f1b5"])

-- Built-in classic matches: Scholar's Mate and Paul Morphy's 1858 Opera Game
#diagram VizBackend.draw (renderMoves scholarsMateMoves)
#diagram VizBackend.draw (renderMoves operaGameMoves)

/-! ### 4. First-class marks and `TreeManipulation` (`applytomark`)

Because `Piece` has `deriving TypeName` and a `MarkZeta Piece` instance (see `Engine/Pieces.lean`),
every piece stays a typed `Mark` leaf inside `𝕋 Mark`. Without touching the engine, we can
inspect or restyle specific pieces in any finished board diagram using `applytomark`. -/

-- Highlight both kings with a golden halo on the finished Opera Game checkmate position
def goldHaloStyle : Style := {
  fill_color := some { r := 0.96, g := 0.77, b := 0.19, a := 0.55 },
  stroke_color := Color.of_hex? "#D4A017",
  stroke_width := some (.px 2.2),
}

def highlightKings (diagram : 𝕋 Mark) : 𝕋 Mark :=
  applytomark Piece (fun p =>
    if p.pieceType == .king then
      goldHaloStyle * (GraphicalPrimitive.Prim.circle 0.44 : Mark) + renderPiece p
    else
      renderPiece p) diagram

#diagram VizBackend.draw (highlightKings (renderMoves operaGameMoves))

/-! ### 5. Interactive replay (`Slider`, `TextInput`, `Checkbox`)

`VizBackend.draw` turns any `𝕋 Mark` into an `Illuminate.Diagram SVG`, so Vizagrams diagrams
compose directly with Illuminate's interactive Infoview gadgets (see `Engine/Render.lean`). -/

-- Drag the slider from ply 0 to 33 to step through Morphy's Opera Game.
-- Type a square (e.g. "d1") to inspect legal moves at that ply.
#diagram fun
    (ply : Illuminate.Slider "Ply (Opera Game)" 0 33 0)
    (sel : Illuminate.TextInput "Select square (e.g. d1)" "")
    (showLastMove : Illuminate.Checkbox "Highlight last move" true)
    (showCoords : Illuminate.Checkbox "Show coordinates" true) =>
  renderTimelinePly operaGameTimeline ply sel showLastMove showCoords

/-! ### 6. Play live in the Infoview

Type space-separated UCI moves to play live; `Engine/Rules.lean` validates every move and
reports illegal moves in the top status banner. -/

#diagram fun
    (movesText : Illuminate.TextInput "UCI moves (e.g. e2e4 e7e5 g1f3 b8c6)" "e2e4 e7e5 g1f3 b8c6")
    (sel : Illuminate.TextInput "Select square" "f1")
    (showLastMove : Illuminate.Checkbox "Highlight last move" true)
    (showCoords : Illuminate.Checkbox "Show coordinates" true) =>
  renderInteractiveGame movesText sel showLastMove showCoords

/-! ### 7. Animated replay (`#animate` and HTML/SVG export)

`Engine/Animation.lean` pre-translates the board and `MarkZeta Piece` diagrams once into
`Illuminate.Diagram`, gliding pieces via `.transform` and fading captures via `.cellophane`. -/

def scholarsMateSteps : List Illuminate.Step :=
  scholarsMateTimeline.steps (moveDuration := 0.55) (holdDuration := 0.8)

#animate (fps := 3) scholarsMateSteps scholarsMateTimeline.animate

-- To export any match (such as all 33 plies of the Opera Game at 20 fps) to a standalone
-- animated HTML/SVG file for the browser, run:
--   #eval saveGameAnimationHTML "opera_game.html" operaGameMoves (fps := 20)
