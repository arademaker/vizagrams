/-
Copyright (c) 2026 Vizagrams contributors. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.
-/
import Vizagrams
import Examples.Chess.Engine.Rules
import Examples.Chess.Engine.Pieces
import Examples.Chess.Engine.Board

/-!
# Chess game rendering and classic matches

Combines `Rules`, `Pieces`, and `Board` into layered `𝕋 Mark` diagrams (`board + overlays +
pieces`) and bridges them to Illuminate via `VizBackend.draw`:
- `GameTimeline` precomputes each ply's `GameState`, status label, and check square once;
- `renderTimelinePly` and `renderInteractiveGame` back the `Slider`/`TextInput`/`Checkbox`
  Infoview previews in `Examples/Chess/Example.lean`;
- includes built-in classic matches (`scholarsMateMoves`, `operaGameMoves`) and `#guard`s
  checking both rule legality and `getmark Piece` tree inspection.
-/

open GraphicalMark FreeMonad Marks Sty

namespace Chess

/-- Fixed viewport around the board, coordinates, and top status line so interactive
diagrams and animations keep a stable size across frames and toggles. -/
def chessFrame : VizBackend.Frame := {
  xmin := -0.9,
  ymin := -0.9,
  width := 9.2,
  height := 9.8,
}

/-- Short status label for a `(GameStatus, PieceColor)` pair without repeating the last move. -/
def statusLabel (status : GameStatus) (turn : PieceColor) : String :=
  match status with
  | .ongoing => s!"{turn} to move"
  | .check => s!"Check! ({turn} to move)"
  | .checkmate winner => s!"Checkmate — {winner} wins!"
  | .stalemate => "Stalemate (draw)"

/-- Whether a game status should be highlighted as an alert (check or checkmate). -/
def isAlertStatus : GameStatus → Bool
  | .check | .checkmate _ => true
  | .ongoing | .stalemate => false

/-- Format the last move and current game status as a single header line. -/
def statusText (state : GameState) : String :=
  let moveStr := match state.lastMove with
    | none => "Start"
    | some m => s!"Last: {m.toUCI}"
  s!"{moveStr}  |  {statusLabel (gameStatus state) state.turn}"

/-- Render a centered status line above rank 8. -/
def statusBanner (msg : String) (isAlert : Bool := false) : 𝕋 Mark :=
  let color := if isAlert then Color.rgb 0.75 0.12 0.12 else Color.rgb 0.15 0.15 0.15
  let style : Style := {
    fill_color := some color,
    font_weight := if isAlert then some .bold else none,
  }
  let size := if msg.length > 38 then 0.26 else 0.32
  let tm : TextMark := {
    text := msg,
    pos := ![4.0, 8.45],
    fontsize := size,
    anchor := .c,
    style := style,
  }
  (tm : Mark)

/-- Render all pieces currently on `board` as first-class `MarkZeta Piece` marks. -/
def renderPieces (board : BoardArray) : 𝕋 Mark :=
  (board.foldl (init := (0, NilD)) fun (idx, acc) cell =>
    let next := match cell with
      | none => acc
      | some piece => acc + placePieceAt piece { row := idx / 8, col := idx % 8 }
    (idx + 1, next)).2

private def checkKingFor (state : GameState) (status : GameStatus) : Option Square :=
  match status with
  | .check | .checkmate _ => state.board.findKing? state.turn
  | .ongoing | .stalemate => none

/-- Render a complete `GameState` (board, overlays, and pieces). -/
def renderGameState (state : GameState) (selected : String := "")
    (showLastMove : Bool := true) (showCoords : Bool := true)
    (checkKingSq? : Option Square :=
      if inCheck state.board state.turn then state.board.findKing? state.turn else none) :
    𝕋 Mark :=
  let sel := Square.parse? selected.trimAscii.toString
  boardForState state sel showLastMove showCoords checkKingSq? + renderPieces state.board

/-- Render the final state of a UCI move list (falls back to `initialState` on error). -/
def renderMoves (ucis : List String) (selected : String := "")
    (showLastMove : Bool := true) (showCoords : Bool := true) : 𝕋 Mark :=
  match playFinal ucis with
  | .ok st => renderGameState st selected showLastMove showCoords
  | .error _ => renderGameState initialState selected showLastMove showCoords

/-- Precomputed snapshot of a single ply in a chess game timeline. -/
structure TimelineEntry where
  state : GameState
  status : GameStatus
  statusLine : String
  checkKingSq? : Option Square
deriving Inhabited

private def TimelineEntry.ofState (state : GameState) : TimelineEntry :=
  let status := gameStatus state
  { state,
    status,
    statusLine := statusLabel status state.turn,
    checkKingSq? := checkKingFor state status }

/-- Precomputed chess game timeline for fast interactive replay and animation. -/
structure GameTimeline where
  entries : Array TimelineEntry
deriving Inhabited

namespace GameTimeline

/-- Build a `GameTimeline` from a precomputed array of `GameState`s. -/
def ofStates (states : Array GameState) : GameTimeline :=
  { entries := states.map TimelineEntry.ofState }

/-- Build a `GameTimeline` from a UCI move list (falling back to `initialState` on error). -/
def ofMoves (ucis : List String) : GameTimeline :=
  match playMovesArray ucis with
  | .ok states => ofStates states
  | .error _ => ofStates #[initialState]

/-- Number of moves (plies) in the timeline. -/
def numMoves (tl : GameTimeline) : Nat :=
  tl.entries.size - 1

end GameTimeline

/-- Build a precomputed `GameTimeline` from a UCI move list. -/
def gameTimeline (ucis : List String) : GameTimeline :=
  GameTimeline.ofMoves ucis

private def playInteractive (movesText : String) : GameState × Option String :=
  let tokens := (movesText.splitOn " ").map (fun s => s.trimAscii.toString)
    |>.filter (· != "")
  let rec go (st : GameState) : List String → GameState × Option String
    | [] => (st, none)
    | uci :: rest =>
      match applyUCI st uci with
      | .ok next => go next rest
      | .error err => (st, some err)
  go initialState tokens

/-- Render a specific ply from a precomputed `GameTimeline`, with status header and toggles. -/
def renderTimelinePly (timeline : GameTimeline) (ply : Float)
    (selected : String := "") (showLastMove : Bool := true)
    (showCoords : Bool := true) : Illuminate.Diagram Illuminate.SVG :=
  if timeline.entries.isEmpty then
    VizBackend.draw (renderGameState initialState selected showLastMove showCoords)
      (some chessFrame)
  else
    let maxPly := timeline.numMoves
    let idx := min (Float.round (max 0.0 ply)).toUInt64.toNat maxPly
    let entry := timeline.entries[idx]!
    let moveStr := match entry.state.lastMove with
      | none => "Start"
      | some m => s!"Last: {m.toUCI}"
    let header := s!"Ply {idx}/{maxPly}  |  {moveStr}  |  {entry.statusLine}"
    let board := renderGameState entry.state selected showLastMove showCoords
      (checkKingSq? := entry.checkKingSq?)
    VizBackend.draw (board + statusBanner header (isAlert := isAlertStatus entry.status))
      (some chessFrame)

/-- Render a live interactive game typed as space-separated UCI moves. -/
def renderInteractiveGame (movesText : String) (selected : String := "")
    (showLastMove : Bool := true) (showCoords : Bool := true) :
    Illuminate.Diagram Illuminate.SVG :=
  let (st, err?) := playInteractive movesText
  let status := gameStatus st
  let kingSq? := checkKingFor st status
  let banner := match err? with
    | none =>
      let moveStr := match st.lastMove with
        | none => "Start"
        | some m => s!"Last: {m.toUCI}"
      statusBanner s!"{moveStr}  |  {statusLabel status st.turn}"
        (isAlert := isAlertStatus status)
    | some msg => statusBanner msg (isAlert := true)
  let board := renderGameState st selected showLastMove showCoords (checkKingSq? := kingSq?)
  VizBackend.draw (board + banner) (some chessFrame)

/-! ### Classic matches -/

/-- Scholar's Mate (real 7-ply game ending in checkmate on `f7`). -/
def scholarsMateMoves : List String :=
  ["e2e4", "e7e5", "d1h5", "b8c6", "f1c4", "g8f6", "h5f7"]

/-- Paul Morphy vs. Duke Karl & Count Isouard (The Opera Game, Paris 1858) — 17 moves
featuring queenside castling (`e1c1`), a queen sacrifice (`b3b8`), and checkmate (`d1d8#`). -/
def operaGameMoves : List String :=
  [ "e2e4", "e7e5"
  , "g1f3", "d7d6"
  , "d2d4", "c8g4"
  , "d4e5", "g4f3"
  , "d1f3", "d6e5"
  , "f1c4", "g8f6"
  , "f3b3", "d8e7"
  , "b1c3", "c7c6"
  , "c1g5", "b7b5"
  , "c3b5", "c6b5"
  , "c4b5", "b8d7"
  , "e1c1", "a8d8"
  , "d1d7", "d8d7"
  , "h1d1", "e7e6"
  , "b5d7", "f6d7"
  , "b3b8", "d7b8"
  , "d1d8" ]

/-- Precomputed timelines for the built-in classic matches. -/
def scholarsMateTimeline : GameTimeline := gameTimeline scholarsMateMoves
def operaGameTimeline : GameTimeline := gameTimeline operaGameMoves

/-! ### Validation guards -/

-- The Opera Game is 100% legal and ends in checkmate for White after 33 plies (34 states)
#guard match playMovesArray operaGameMoves with
  | .ok states =>
    states.size == 34 &&
    match states.back? with
    | some finalSt => gameStatus finalSt == .checkmate .white
    | none => false
  | .error _ => false

-- Because `Piece` is a `MarkZeta` mark, `getmark` finds all 32 pieces directly
#guard (getmark Piece (renderGameState initialState)).size == 32

end Chess
