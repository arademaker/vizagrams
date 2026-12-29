/-
Copyright (c) 2026 Vizagrams contributors. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.
-/
import Vizagrams
import Examples.Chess.Engine.Rules
import Examples.Chess.Engine.Pieces
import Examples.Chess.Engine.Board
import Examples.Chess.Engine.Render

/-!
# Animated chess games

Animates complete chess matches move by move using `Illuminate.Animation` (`#animate`):
- pre-translates the static board and all 12 piece diagrams once into `Illuminate.Diagram`;
- glides moving pieces (and castling rooks) via a single SVG `transform` matrix per piece;
- fades out captured pieces and fades in check highlights with stable `.cellophane` wrappers
  so Illuminate compresses every move into a single SVG segment;
- exports any match to a standalone animated HTML/SVG file via `saveGameAnimationHTML`.
-/

open GraphicalMark GraphicalPrimitive FreeMonad LinearAlgebra Sty

namespace Chess

/-! ### Pre-translated Illuminate diagrams -/

private def animUnitsPerPx : Float :=
  chessFrame.width / VizBackend.nominal_width_px

private def primsToDiagram (ps : Array Prim) : Illuminate.Diagram Illuminate.SVG :=
  let ds := ps.map (VizBackend.prim_to_diagram animUnitsPerPx ·)
  VizBackend.compose_all ds 0 ds.size

private def frameDiagram (d : Illuminate.Diagram Illuminate.SVG) :
    Illuminate.Diagram Illuminate.SVG :=
  let lo : Illuminate.Vec2 := ⟨chessFrame.xmin, chessFrame.ymin⟩
  let hi : Illuminate.Vec2 :=
    ⟨chessFrame.xmin + chessFrame.width, chessFrame.ymin + chessFrame.height⟩
  let box : Illuminate.PathData :=
    ⟨#[.moveTo lo, .lineTo ⟨hi.x, lo.y⟩, .lineTo hi, .lineTo ⟨lo.x, hi.y⟩, .closePath]⟩
  .withEnv (Illuminate.Envelope.ofBounds lo hi) (.clip box d)

private def transformPoint (m : Illuminate.Matrix) (p : Illuminate.Vec2) : Illuminate.Vec2 :=
  ⟨m.a * p.x + m.b * p.y + m.tx, m.c * p.x + m.d * p.y + m.ty⟩

private def transformPathData (m : Illuminate.Matrix) (pd : Illuminate.PathData) :
    Illuminate.PathData :=
  ⟨pd.commands.map fun
    | .moveTo p => .moveTo (transformPoint m p)
    | .lineTo p => .lineTo (transformPoint m p)
    | .curveTo c1 c2 p =>
      .curveTo (transformPoint m c1) (transformPoint m c2) (transformPoint m p)
    | .arcTo rx ry rot la sw p => .arcTo rx ry rot la sw (transformPoint m p)
    | .closePath => .closePath⟩

private partial def bakeTransforms (m : Illuminate.Matrix) :
    Illuminate.Diagram Illuminate.SVG → Illuminate.Diagram Illuminate.SVG
  | .prim (.path pd fill stroke) => .prim (.path (transformPathData m pd) fill stroke)
  | .transform m' d => bakeTransforms (m * m') d
  | .compose a b => .compose (bakeTransforms m a) (bakeTransforms m b)
  | .withEnv _ d => bakeTransforms m d
  | .cellophane α d => .cellophane α (bakeTransforms m d)
  | d => .transform m d

private def darkSquaresDiagram : Illuminate.Diagram Illuminate.SVG :=
  let cmds := BoardArray.allSquares.foldl (init := (#[] : Array Illuminate.PathCmd)) fun acc sq =>
    if (sq.row + sq.col) % 2 == 0 then
      let x := sq.col.toFloat
      let y := sq.row.toFloat
      acc |>.push (.moveTo ⟨x, y⟩) |>.push (.lineTo ⟨x + 1, y⟩)
          |>.push (.lineTo ⟨x + 1, y + 1⟩) |>.push (.lineTo ⟨x, y + 1⟩)
          |>.push .closePath
    else acc
  let fill : Illuminate.Fill :=
    .solid { color := VizBackend.to_icolor darkSquareColor }
  .prim (.path ⟨cmds⟩ fill { width := 0 })

private def staticBoardDiagram : Illuminate.Diagram Illuminate.SVG :=
  let base := primsToDiagram (flat boardBaseLayer)
  let border := primsToDiagram (flat boardBorder)
  let labels := primsToDiagram (flat boardLabels)
  VizBackend.compose_all #[base, darkSquaresDiagram, border, labels] 0 4

private def makePieceDiagram (color : PieceColor) (pt : PieceType) :
    Illuminate.Diagram Illuminate.SVG :=
  bakeTransforms Illuminate.Matrix.identity
    (primsToDiagram (flat (renderPiece { pieceType := pt, color })))

private def wPawnD   : Illuminate.Diagram Illuminate.SVG := makePieceDiagram .white .pawn
private def wRookD   : Illuminate.Diagram Illuminate.SVG := makePieceDiagram .white .rook
private def wKnightD : Illuminate.Diagram Illuminate.SVG := makePieceDiagram .white .knight
private def wBishopD : Illuminate.Diagram Illuminate.SVG := makePieceDiagram .white .bishop
private def wQueenD  : Illuminate.Diagram Illuminate.SVG := makePieceDiagram .white .queen
private def wKingD   : Illuminate.Diagram Illuminate.SVG := makePieceDiagram .white .king
private def bPawnD   : Illuminate.Diagram Illuminate.SVG := makePieceDiagram .black .pawn
private def bRookD   : Illuminate.Diagram Illuminate.SVG := makePieceDiagram .black .rook
private def bKnightD : Illuminate.Diagram Illuminate.SVG := makePieceDiagram .black .knight
private def bBishopD : Illuminate.Diagram Illuminate.SVG := makePieceDiagram .black .bishop
private def bQueenD  : Illuminate.Diagram Illuminate.SVG := makePieceDiagram .black .queen
private def bKingD   : Illuminate.Diagram Illuminate.SVG := makePieceDiagram .black .king

private def pieceDiagram (p : Piece) : Illuminate.Diagram Illuminate.SVG :=
  match p.color, p.pieceType with
  | .white, .pawn   => wPawnD
  | .white, .rook   => wRookD
  | .white, .knight => wKnightD
  | .white, .bishop => wBishopD
  | .white, .queen  => wQueenD
  | .white, .king   => wKingD
  | .black, .pawn   => bPawnD
  | .black, .rook   => bRookD
  | .black, .knight => bKnightD
  | .black, .bishop => bBishopD
  | .black, .queen  => bQueenD
  | .black, .king   => bKingD

private def placePieceDiagram (p : Piece) (pos : Vec2) : Illuminate.Diagram Illuminate.SVG :=
  .transform (Illuminate.Matrix.translate pos.x pos.y) (pieceDiagram p)

private def squareHighlightDiagram (sq : Square) (color : Color) :
    Illuminate.Diagram Illuminate.SVG :=
  VizBackend.prim_to_diagram animUnitsPerPx (highlightPrim sq color)

private def bannerDiagram (msg : String) (isAlert : Bool := false) :
    Illuminate.Diagram Illuminate.SVG :=
  let color := if isAlert then Color.rgb 0.75 0.12 0.12 else Color.rgb 0.15 0.15 0.15
  let size := if msg.length > 38 then 0.26 else 0.32
  let px := 4.0 / 3.0 * size
  let y := 8.45 + VizBackend.text_baseline_shift * px
  .transform (Illuminate.Matrix.translate 4.0 y)
    (.prim (.text msg {
      fontFamily := "sans-serif",
      fontSize := px,
      bold := isAlert,
      anchor := .middle,
      color := VizBackend.to_icolor color,
    }))

private def lerpVec2 (a b : Vec2) (t : Float) : Vec2 :=
  (1.0 - t) • a + t • b

private def staticPieceAt (p : Piece) (sq : Square) : Illuminate.Diagram Illuminate.SVG :=
  let pos := squareCenter sq
  bakeTransforms (Illuminate.Matrix.translate pos.x pos.y) (pieceDiagram p)

private def staticPiecesDiagram (board : BoardArray)
    (skip : Square → Bool := fun _ => false) : Illuminate.Diagram Illuminate.SVG :=
  let ds := (board.foldl (init := (0, (#[] : Array (Illuminate.Diagram Illuminate.SVG))))
    fun (idx, acc) cell =>
      let sq : Square := { row := idx / 8, col := idx % 8 }
      let next := match cell with
        | some p => if skip sq then acc else acc.push (staticPieceAt p sq)
        | none => acc
      (idx + 1, next)).2
  VizBackend.compose_all ds 0 ds.size

private def renderStaticEntry (entry : TimelineEntry) (header : String) :
    Illuminate.Diagram Illuminate.SVG :=
  let lastMoveD := match entry.state.lastMove with
    | none => .empty
    | some m =>
      .compose (squareHighlightDiagram m.fromSq lastMoveColor)
        (squareHighlightDiagram m.toSq lastMoveColor)
  let checkD := match entry.checkKingSq? with
    | some kingSq => squareHighlightDiagram kingSq checkColor
    | none => .empty
  let piecesD := staticPiecesDiagram entry.state.board
  let bannerD := bannerDiagram header (isAlert := isAlertStatus entry.status)
  frameDiagram <| VizBackend.compose_all
    #[staticBoardDiagram, lastMoveD, checkD, piecesD, bannerD] 0 5

/-- Render an interpolated frame of move `m` transitioning from `beforeEntry` to `afterEntry`
at normalized progress `t ∈ [0, 1]`. -/
def renderMoveFrame (beforeEntry afterEntry : TimelineEntry) (m : Move) (t : Float)
    (plyIdx totalPlies : Nat) : Illuminate.Diagram Illuminate.SVG :=
  let clamped := max 0.0 (min 1.0 t)
  let s := Illuminate.Easing.easeInOut clamped
  let before := beforeEntry.state
  let movingPiece? := before.board.get? m.fromSq
  let capSq? := movingPiece?.bind fun p => capturedSquare? before p m
  let rookMove? := movingPiece?.bind fun p => castlingRookMove? p m
  let rookFrom? := rookMove?.map Prod.fst
  let skip (sq : Square) : Bool :=
    sq == m.fromSq || capSq? == some sq || rookFrom? == some sq
  let highlightsD :=
    .compose (squareHighlightDiagram m.fromSq lastMoveColor)
      (squareHighlightDiagram m.toSq lastMoveColor)
  -- Keep check highlight structurally present across the whole move for SVG segment stability
  let checkD : Illuminate.Diagram Illuminate.SVG :=
    match afterEntry.checkKingSq? with
    | some kingSq =>
      let checkAlpha := max 0.0 (min 1.0 ((clamped - 0.7) / 0.3))
      .cellophane checkAlpha (squareHighlightDiagram kingSq checkColor)
    | none => .empty
  let staticPiecesD := staticPiecesDiagram before.board skip
  -- Keep captured piece wrapped in a single `.cellophane` even at `alpha = 0`
  let capturedD : Illuminate.Diagram Illuminate.SVG :=
    match capSq?.bind before.board.get? with
    | some capPiece =>
      let alpha := max 0.0 (1.0 - s)
      .cellophane alpha (placePieceDiagram capPiece (squareCenter capSq?.get!))
    | none => .empty
  let rookD : Illuminate.Diagram Illuminate.SVG :=
    match rookMove? with
    | some (rFrom, rTo) =>
      match before.board.get? rFrom with
      | some rookPiece =>
        let pos := lerpVec2 (squareCenter rFrom) (squareCenter rTo) s
        placePieceDiagram rookPiece pos
      | none => .empty
    | none => .empty
  let movingD : Illuminate.Diagram Illuminate.SVG :=
    match movingPiece? with
    | some p =>
      let drawnPiece := match m.promotion with
        | some promo => if clamped ≥ 0.85 then { p with pieceType := promo.toPieceType } else p
        | none => p
      let pos := lerpVec2 (squareCenter m.fromSq) (squareCenter m.toSq) s
      placePieceDiagram drawnPiece pos
    | none => .empty
  let activeEntry := if clamped ≥ 0.9 then afterEntry else beforeEntry
  let header := s!"Ply {plyIdx}/{totalPlies}  |  {m.toUCI}  |  {activeEntry.statusLine}"
  let bannerD := bannerDiagram header (isAlert := isAlertStatus activeEntry.status)
  frameDiagram <| VizBackend.compose_all
    #[staticBoardDiagram, highlightsD, checkD, staticPiecesD, capturedD, rookD, movingD, bannerD]
    0 8

/-- Build a timeline of `Illuminate.Step`s for a number of moves, plus a brief final hold. -/
def gameSteps (numMoves : Nat) (moveDuration : Float := 0.6) (holdDuration : Float := 1.0)
    (pauseEachMove : Bool := false) : List Illuminate.Step :=
  List.replicate numMoves { duration := moveDuration, pause := pauseEachMove }
    ++ [{ duration := holdDuration }]

/-- Render the active move frame for a `GameTimeline` and progress array. -/
def renderGameTimeline (timeline : GameTimeline) (progress : Array Float) :
    Illuminate.Diagram Illuminate.SVG :=
  let numMoves := timeline.numMoves
  if timeline.entries.isEmpty then
    VizBackend.draw (renderGameState initialState) (some chessFrame)
  else if numMoves == 0 then
    let entry := timeline.entries[0]!
    renderStaticEntry entry s!"Start  |  {entry.statusLine}"
  else
    let activeIdx? := (List.range numMoves).find? fun i =>
      (progress[i]?.getD 1.0) < 1.0
    match activeIdx? with
    | some i =>
      let beforeEntry := timeline.entries[i]!
      let afterEntry := timeline.entries[i + 1]!
      let t := progress[i]?.getD 0.0
      match afterEntry.state.lastMove with
      | some m => renderMoveFrame beforeEntry afterEntry m t (i + 1) numMoves
      | none => renderStaticEntry afterEntry s!"Ply {i + 1}/{numMoves}  |  {afterEntry.statusLine}"
    | none =>
      let finalEntry := timeline.entries[numMoves]!
      renderStaticEntry finalEntry s!"Final ({numMoves}/{numMoves})  |  {finalEntry.statusLine}"

namespace GameTimeline

/-- Build `Illuminate.Step`s matching this timeline's move count, plus a final hold. -/
def steps (tl : GameTimeline) (moveDuration : Float := 0.6) (holdDuration : Float := 1.0)
    (pauseEachMove : Bool := false) : List Illuminate.Step :=
  gameSteps tl.numMoves moveDuration holdDuration pauseEachMove

/-- Render the active animation frame for an Illuminate progress vector. -/
def animate {n : Nat} (tl : GameTimeline) (progress : Vector Float n) :
    Illuminate.Diagram Illuminate.SVG :=
  renderGameTimeline tl progress.toArray

end GameTimeline

/-! ### Standalone HTML/SVG export -/

/-- Compile a chess match animation and save it as a standalone animated HTML/SVG file
that can be opened directly in any web browser. -/
def saveGameAnimationHTML (path : System.FilePath) (moves : List String)
    (moveDuration : Float := 0.65) (fps : Nat := 15) : IO Unit := do
  match playMovesArray moves with
  | .error err => throw <| IO.userError s!"Invalid chess game: {err}"
  | .ok states =>
    let timeline := GameTimeline.ofStates states
    let steps := timeline.steps (moveDuration := moveDuration)
    let compiled := Illuminate.compileAnimation steps timeline.animate (fps := fps)
    IO.FS.writeFile path compiled.renderHTML

end Chess
