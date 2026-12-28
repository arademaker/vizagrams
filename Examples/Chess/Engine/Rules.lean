/-
Copyright (c) 2026 Vizagrams contributors. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.
-/

/-!
# Chess rules and game engine

Pure 2D chess logic for the Vizagrams chess example:
- Board representation (`BoardArray`, 64 squares indexed by `row * 8 + col`, `a1 = (0, 0)`)
- Complete legal move generation and validation (including castling, en passant, promotion,
  check, checkmate, and stalemate)
- Coordinate (UCI) move parsing (`"e2e4"`, `"e7e8q"`) and full game replay (`playMoves`)
-/

namespace Chess

/-- Side to move / piece color. -/
inductive PieceColor where
  | white
  | black
deriving Repr, BEq, Inhabited

instance : ToString PieceColor where
  toString
    | .white => "White"
    | .black => "Black"

namespace PieceColor

/-- The opposing color. -/
def opposite : PieceColor → PieceColor
  | .white => .black
  | .black => .white

end PieceColor

/-- Kind of chess piece. -/
inductive PieceType where
  | pawn
  | rook
  | knight
  | bishop
  | queen
  | king
deriving Repr, BEq, Inhabited

/-- Valid pawn promotion piece types. -/
inductive PromoPiece where
  | queen
  | rook
  | bishop
  | knight
deriving Repr, BEq, Inhabited

namespace PromoPiece

/-- Convert a promotion piece into its corresponding `PieceType`. -/
def toPieceType : PromoPiece → PieceType
  | .queen => .queen
  | .rook => .rook
  | .bishop => .bishop
  | .knight => .knight

/-- All four legal promotion choices. -/
def all : List PromoPiece := [.queen, .rook, .bishop, .knight]

end PromoPiece

/-- A chess piece (type and color). -/
structure Piece where
  pieceType : PieceType
  color : PieceColor
deriving Repr, BEq, Inhabited, TypeName

/-- Board coordinate (`row` 0..7 = rank 1..8, `col` 0..7 = file a..h). -/
structure Square where
  row : Nat
  col : Nat
deriving Repr, BEq, Inhabited

namespace Square

/-- Linear index into a 64-element board array. -/
def toIndex (sq : Square) : Nat := sq.row * 8 + sq.col

/-- Check whether a square lies on the 8×8 board. -/
def inBounds (sq : Square) : Bool := sq.row < 8 && sq.col < 8

/-- Offset a square by signed `(dRow, dCol)`, returning `none` if off-board. -/
def offset? (sq : Square) (dRow dCol : Int) : Option Square :=
  let r : Int := Int.ofNat sq.row + dRow
  let c : Int := Int.ofNat sq.col + dCol
  if 0 ≤ r && r < 8 && 0 ≤ c && c < 8 then
    some { row := r.toNat, col := c.toNat }
  else
    none

/-- Parse a square directly from algebraic file and rank chars (`'a'..'h'`, `'1'..'8'`). -/
def fromChars? (f r : Char) : Option Square :=
  if 'a' ≤ f && f ≤ 'h' && '1' ≤ r && r ≤ '8' then
    some { row := r.toNat - '1'.toNat, col := f.toNat - 'a'.toNat }
  else
    none

/-- Parse algebraic square coordinates such as `"a1"` or `"e4"`. -/
def parse? (s : String) : Option Square :=
  match s.toList with
  | [f, r] => fromChars? f r
  | _ => none

/-- Format a square in algebraic notation (e.g., `{ row := 0, col := 0 }` → `"a1"`). -/
def toAlgebraic (sq : Square) : String :=
  let file := Char.ofNat ('a'.toNat + sq.col)
  let rank := Char.ofNat ('1'.toNat + sq.row)
  String.ofList [file, rank]

end Square

/-- A chess move from `fromSq` to `toSq`, with optional pawn promotion piece. -/
structure Move where
  fromSq : Square
  toSq : Square
  promotion : Option PromoPiece := none
deriving Repr, BEq, Inhabited

namespace Move

/-- Parse a promotion character (`q`, `r`, `b`, `n`). -/
def parsePromo? : Char → Option PromoPiece
  | 'q' | 'Q' => some .queen
  | 'r' | 'R' => some .rook
  | 'b' | 'B' => some .bishop
  | 'n' | 'N' => some .knight
  | _ => none

/-- Parse a UCI coordinate move such as `"e2e4"` or `"e7e8q"`. -/
def parse? (s : String) : Option Move :=
  match s.toList with
  | [f1, r1, f2, r2] => do
    let fromSq ← Square.fromChars? f1 r1
    let toSq ← Square.fromChars? f2 r2
    pure { fromSq, toSq }
  | [f1, r1, f2, r2, p] => do
    let fromSq ← Square.fromChars? f1 r1
    let toSq ← Square.fromChars? f2 r2
    let promo ← parsePromo? p
    pure { fromSq, toSq, promotion := some promo }
  | _ => none

/-- Format a move in UCI notation. -/
def toUCI (m : Move) : String :=
  let base := m.fromSq.toAlgebraic ++ m.toSq.toAlgebraic
  match m.promotion with
  | none => base
  | some .queen => base ++ "q"
  | some .rook => base ++ "r"
  | some .bishop => base ++ "b"
  | some .knight => base ++ "n"

end Move

/-- Castling availability for both sides. -/
structure CastlingRights where
  whiteKingside : Bool := true
  whiteQueenside : Bool := true
  blackKingside : Bool := true
  blackQueenside : Bool := true
deriving Repr, BEq, Inhabited

/-- 64-square board stored as a flat array (`index = row * 8 + col`). -/
abbrev BoardArray := Array (Option Piece)

namespace BoardArray

/-- Empty 8×8 board. -/
def empty : BoardArray := Array.replicate 64 none

/-- Read the piece at `sq`, if any. -/
def get? (b : BoardArray) (sq : Square) : Option Piece :=
  if sq.inBounds then
    (b[sq.toIndex]?).join
  else
    none

/-- Place or clear a piece at `sq`. -/
def set (b : BoardArray) (sq : Square) (p : Option Piece) : BoardArray :=
  if sq.inBounds then
    b.setIfInBounds sq.toIndex p
  else
    b

/-- Build a board from a list of `(row, col, Piece)` placements. -/
def ofPlacements (ps : List (Nat × Nat × Piece)) : BoardArray :=
  ps.foldl (fun b (r, c, p) => b.set { row := r, col := c } (some p)) empty

/-- All 64 squares of the board, in rank-major order (`a1` .. `h8`). -/
def allSquares : List Square :=
  (List.range 8).flatMap fun row =>
    (List.range 8).map fun col => { row, col }

/-- Locate the king of `color` on `b`. -/
def findKing? (b : BoardArray) (color : PieceColor) : Option Square :=
  allSquares.find? fun sq =>
    match b.get? sq with
    | some p => p.pieceType == .king && p.color == color
    | none => false

end BoardArray

/-- Complete state of a chess game. `history` is stored in reverse chronological order. -/
structure GameState where
  board : BoardArray
  turn : PieceColor := .white
  castling : CastlingRights := {}
  enPassant : Option Square := none
  lastMove : Option Move := none
  history : List Move := []
  halfMoveClock : Nat := 0
  fullMoveNumber : Nat := 1
deriving Repr, BEq, Inhabited

/-- High-level status of the current position. -/
inductive GameStatus where
  | ongoing
  | check
  | checkmate (winner : PieceColor)
  | stalemate
deriving Repr, BEq, Inhabited

/-- Standard chess starting position. -/
def initialBoard : BoardArray :=
  let backRank : List PieceType :=
    [.rook, .knight, .bishop, .queen, .king, .bishop, .knight, .rook]
  let whiteBack := backRank.zipIdx.map fun (pt, c) =>
    (0, c, { pieceType := pt, color := .white : Piece })
  let whitePawns := (List.range 8).map fun c =>
    (1, c, { pieceType := .pawn, color := .white : Piece })
  let blackPawns := (List.range 8).map fun c =>
    (6, c, { pieceType := .pawn, color := .black : Piece })
  let blackBack := backRank.zipIdx.map fun (pt, c) =>
    (7, c, { pieceType := pt, color := .black : Piece })
  BoardArray.ofPlacements (whiteBack ++ whitePawns ++ blackPawns ++ blackBack)

/-- Standard chess initial game state. -/
def initialState : GameState := { board := initialBoard }

/-! ### Attack Detection -/

private def knightOffsets : List (Int × Int) :=
  [(-2, -1), (-2, 1), (-1, -2), (-1, 2), (1, -2), (1, 2), (2, -1), (2, 1)]

private def kingOffsets : List (Int × Int) :=
  [(-1, -1), (-1, 0), (-1, 1), (0, -1), (0, 1), (1, -1), (1, 0), (1, 1)]

private def rookDirs : List (Int × Int) :=
  [(-1, 0), (1, 0), (0, -1), (0, 1)]

private def bishopDirs : List (Int × Int) :=
  [(-1, -1), (-1, 1), (1, -1), (1, 1)]

private def queenDirs : List (Int × Int) :=
  rookDirs ++ bishopDirs

/-- Walk along a ray `(dr, dc)` from `sq` (at most `steps` squares) and check if the first
occupied square contains an attacker of `byColor` with type `slider` or `.queen`. -/
private def rayAttacked (b : BoardArray) (sq : Square) (dr dc : Int)
    (byColor : PieceColor) (slider : PieceType) : Nat → Bool
  | 0 => false
  | steps + 1 =>
    match sq.offset? dr dc with
    | none => false
    | some next =>
      match b.get? next with
      | none => rayAttacked b next dr dc byColor slider steps
      | some p => p.color == byColor && (p.pieceType == slider || p.pieceType == .queen)

private def isPieceAt (b : BoardArray) (sq : Square) (dr dc : Int) (target : Piece) : Bool :=
  match sq.offset? dr dc with
  | some src => b.get? src == some target
  | none => false

/-- Return `true` if `sq` is attacked by any piece of `byColor` on `b`. -/
def isSquareAttacked (b : BoardArray) (sq : Square) (byColor : PieceColor) : Bool :=
  let pawnDir : Int := match byColor with | .white => -1 | .black => 1
  let pawnTarget : Piece := { pieceType := .pawn, color := byColor }
  let knightTarget : Piece := { pieceType := .knight, color := byColor }
  let kingTarget : Piece := { pieceType := .king, color := byColor }
  isPieceAt b sq pawnDir (-1) pawnTarget
    || isPieceAt b sq pawnDir 1 pawnTarget
    || knightOffsets.any (fun (dr, dc) => isPieceAt b sq dr dc knightTarget)
    || kingOffsets.any (fun (dr, dc) => isPieceAt b sq dr dc kingTarget)
    || rookDirs.any (fun (dr, dc) => rayAttacked b sq dr dc byColor .rook 7)
    || bishopDirs.any (fun (dr, dc) => rayAttacked b sq dr dc byColor .bishop 7)

/-- Return `true` if `color`'s king is currently in check on `b`. -/
def inCheck (b : BoardArray) (color : PieceColor) : Bool :=
  match b.findKing? color with
  | some kingSq => isSquareAttacked b kingSq color.opposite
  | none => false

/-! ### Move Execution (Board Level) -/

/-- Identify the rook's `(fromSq, toSq)` if `m` is a castling move by `piece`. -/
def castlingRookMove? (piece : Piece) (m : Move) : Option (Square × Square) :=
  if piece.pieceType == .king && m.fromSq.col == 4 && m.toSq.col == 6 then
    some ({ row := m.fromSq.row, col := 7 }, { row := m.fromSq.row, col := 5 })
  else if piece.pieceType == .king && m.fromSq.col == 4 && m.toSq.col == 2 then
    some ({ row := m.fromSq.row, col := 0 }, { row := m.fromSq.row, col := 3 })
  else
    none

/-- Identify the captured square (normal capture or en passant) for `m` in `before`, if any. -/
def capturedSquare? (before : GameState) (piece : Piece) (m : Move) : Option Square :=
  if piece.pieceType == .pawn && before.enPassant == some m.toSq
      && m.fromSq.col != m.toSq.col then
    some { row := m.fromSq.row, col := m.toSq.col }
  else if (before.board.get? m.toSq).isSome then
    some m.toSq
  else
    none

/-- Apply a move directly to `state.board` (handling captures, en passant, castling, and
promotion) without checking legality. -/
private def executeMoveOnBoard (state : GameState) (m : Move) (piece : Piece) : BoardArray :=
  let b1 := state.board.set m.fromSq none
  -- En passant capture removes the pawn beside `fromSq`
  let b2 :=
    match capturedSquare? state piece m with
    | some capSq => if capSq != m.toSq then b1.set capSq none else b1
    | none => b1
  -- Castling moves the rook as well
  let b3 :=
    match castlingRookMove? piece m with
    | some (rookFrom, rookTo) =>
      let rook := b2.get? rookFrom
      (b2.set rookFrom none).set rookTo rook
    | none => b2
  -- Pawn promotion
  let finalPiece :=
    match m.promotion with
    | some pt => { piece with pieceType := pt.toPieceType }
    | none => piece
  b3.set m.toSq (some finalPiece)

/-! ### Legal Move Generation -/

private def slideMoves (b : BoardArray) (origin curr : Square) (dr dc : Int)
    (color : PieceColor) : Nat → List Move
  | 0 => []
  | steps + 1 =>
    match curr.offset? dr dc with
    | none => []
    | some next =>
      match b.get? next with
      | none =>
        { fromSq := origin, toSq := next } :: slideMoves b origin next dr dc color steps
      | some p =>
        if p.color != color then [{ fromSq := origin, toSq := next }] else []

private def pawnMovesFrom (state : GameState) (sq : Square) (color : PieceColor) : List Move :=
  let dir : Int := match color with | .white => 1 | .black => -1
  let startRow : Nat := match color with | .white => 1 | .black => 6
  let promoRow : Nat := match color with | .white => 7 | .black => 0
  let expandPromo (toSq : Square) : List Move :=
    if toSq.row == promoRow then
      PromoPiece.all.map fun pt => { fromSq := sq, toSq, promotion := some pt }
    else
      [{ fromSq := sq, toSq }]
  -- Single push and double push
  let pushes :=
    match sq.offset? dir 0 with
    | some oneStep =>
      if state.board.get? oneStep == none then
        let single := expandPromo oneStep
        let double :=
          if sq.row == startRow then
            match sq.offset? (2 * dir) 0 with
            | some twoStep =>
              if state.board.get? twoStep == none then
                [{ fromSq := sq, toSq := twoStep }]
              else []
            | none => []
          else []
        single ++ double
      else []
    | none => []
  -- Diagonal captures (normal + en passant)
  let captures := [(-1 : Int), 1].flatMap fun dc =>
    match sq.offset? dir dc with
    | none => []
    | some target =>
      let normalCapture :=
        match state.board.get? target with
        | some p => p.color != color
        | none => false
      let epCapture := state.enPassant == some target
      if normalCapture || epCapture then expandPromo target else []
  pushes ++ captures

private def stepMovesFrom (b : BoardArray) (sq : Square) (color : PieceColor)
    (offsets : List (Int × Int)) : List Move :=
  offsets.filterMap fun (dr, dc) =>
    match sq.offset? dr dc with
    | none => none
    | some target =>
      match b.get? target with
      | none => some { fromSq := sq, toSq := target }
      | some p => if p.color != color then some { fromSq := sq, toSq := target } else none

private def castlingMoves (state : GameState) (sq : Square) (color : PieceColor) : List Move :=
  let r : Nat := match color with | .white => 0 | .black => 7
  let opp := color.opposite
  let b := state.board
  let kingSq : Square := { row := r, col := 4 }
  if sq != kingSq
      || b.get? kingSq != some { pieceType := .king, color }
      || isSquareAttacked b kingSq opp then
    []
  else
    let canKing := match color with
      | .white => state.castling.whiteKingside
      | .black => state.castling.blackKingside
    let canQueen := match color with
      | .white => state.castling.whiteQueenside
      | .black => state.castling.blackQueenside
    let ks :=
      if canKing
          && b.get? { row := r, col := 5 } == none
          && b.get? { row := r, col := 6 } == none
          && b.get? { row := r, col := 7 } == some { pieceType := .rook, color }
          && !isSquareAttacked b { row := r, col := 5 } opp
          && !isSquareAttacked b { row := r, col := 6 } opp then
        [{ fromSq := kingSq, toSq := { row := r, col := 6 } }]
      else []
    let qs :=
      if canQueen
          && b.get? { row := r, col := 3 } == none
          && b.get? { row := r, col := 2 } == none
          && b.get? { row := r, col := 1 } == none
          && b.get? { row := r, col := 0 } == some { pieceType := .rook, color }
          && !isSquareAttacked b { row := r, col := 3 } opp
          && !isSquareAttacked b { row := r, col := 2 } opp then
        [{ fromSq := kingSq, toSq := { row := r, col := 2 } }]
      else []
    ks ++ qs

private def pseudoLegalMovesForPiece (state : GameState) (sq : Square)
    (p : Piece) : List Move :=
  match p.pieceType with
  | .pawn => pawnMovesFrom state sq p.color
  | .knight => stepMovesFrom state.board sq p.color knightOffsets
  | .bishop => bishopDirs.flatMap fun (dr, dc) => slideMoves state.board sq sq dr dc p.color 7
  | .rook => rookDirs.flatMap fun (dr, dc) => slideMoves state.board sq sq dr dc p.color 7
  | .queen => queenDirs.flatMap fun (dr, dc) => slideMoves state.board sq sq dr dc p.color 7
  | .king =>
    stepMovesFrom state.board sq p.color kingOffsets ++ castlingMoves state sq p.color

/-- Pseudo-legal moves originating at `sq` (may leave own king in check). -/
def pseudoLegalMovesFrom (state : GameState) (sq : Square) : List Move :=
  match state.board.get? sq with
  | none => []
  | some p =>
    if p.color != state.turn then []
    else pseudoLegalMovesForPiece state sq p

private def isLegalAfter (state : GameState) (piece : Piece)
    (kingSq? : Option Square) (opp : PieceColor) (m : Move) : Bool :=
  let nextBoard := executeMoveOnBoard state m piece
  match if piece.pieceType == .king then some m.toSq else kingSq? with
  | some kSq => !isSquareAttacked nextBoard kSq opp
  | none => true

/-- Legal moves originating at `sq` (filtered so own king is not left in check). -/
def legalMovesFrom (state : GameState) (sq : Square) : List Move :=
  match state.board.get? sq with
  | none => []
  | some piece =>
    if piece.color != state.turn then []
    else
      let kingSq? := state.board.findKing? state.turn
      let opp := state.turn.opposite
      (pseudoLegalMovesForPiece state sq piece).filter (isLegalAfter state piece kingSq? opp)

/-- All legal moves for the side to move in `state`. -/
def allLegalMoves (state : GameState) : List Move :=
  let kingSq? := state.board.findKing? state.turn
  let opp := state.turn.opposite
  BoardArray.allSquares.flatMap fun sq =>
    match state.board.get? sq with
    | none => []
    | some piece =>
      if piece.color != state.turn then []
      else
        (pseudoLegalMovesForPiece state sq piece).filter
          (isLegalAfter state piece kingSq? opp)

/-- Return `true` if the side to move has at least one legal move (short-circuiting). -/
def hasAnyLegalMove (state : GameState) : Bool :=
  let kingSq? := state.board.findKing? state.turn
  let opp := state.turn.opposite
  BoardArray.allSquares.any fun sq =>
    match state.board.get? sq with
    | none => false
    | some piece =>
      piece.color == state.turn
        && (pseudoLegalMovesForPiece state sq piece).any
             (isLegalAfter state piece kingSq? opp)

/-- Current status of `state` (`ongoing`, `check`, `checkmate`, or `stalemate`). -/
def gameStatus (state : GameState) : GameStatus :=
  let hasLegal := hasAnyLegalMove state
  let checked := inCheck state.board state.turn
  if hasLegal then
    if checked then .check else .ongoing
  else
    if checked then .checkmate state.turn.opposite else .stalemate

/-! ### Applying Moves and Replaying Games -/

private def updateCastling (cr : CastlingRights) (m : Move) : CastlingRights :=
  let touched (sq : Square) : Bool := m.fromSq == sq || m.toSq == sq
  {
    whiteKingside := cr.whiteKingside
      && !touched { row := 0, col := 4 } && !touched { row := 0, col := 7 },
    whiteQueenside := cr.whiteQueenside
      && !touched { row := 0, col := 4 } && !touched { row := 0, col := 0 },
    blackKingside := cr.blackKingside
      && !touched { row := 7, col := 4 } && !touched { row := 7, col := 7 },
    blackQueenside := cr.blackQueenside
      && !touched { row := 7, col := 4 } && !touched { row := 7, col := 0 },
  }

/-- Validate and apply `m` to `state`, returning the updated `GameState` or an error. -/
def applyMove (state : GameState) (m : Move) : Except String GameState := do
  let piece ← match state.board.get? m.fromSq with
    | some p => .ok p
    | none => .error s!"No piece at {m.fromSq.toAlgebraic}"
  if piece.color != state.turn then
    .error s!"It is {state.turn}'s turn, cannot move piece at {m.fromSq.toAlgebraic}"
  let pseudo := pseudoLegalMovesForPiece state m.fromSq piece
  if !pseudo.contains m then
    .error s!"Illegal move: {m.toUCI}"
  let nextBoard := executeMoveOnBoard state m piece
  if inCheck nextBoard state.turn then
    .error s!"Illegal move: {m.toUCI}"
  let captured := (capturedSquare? state piece m).isSome
  let nextEP : Option Square :=
    if piece.pieceType == .pawn && m.fromSq.row == 1 && m.toSq.row == 3 then
      some { row := 2, col := m.fromSq.col }
    else if piece.pieceType == .pawn && m.fromSq.row == 6 && m.toSq.row == 4 then
      some { row := 5, col := m.fromSq.col }
    else
      none
  let nextHalfMove :=
    if piece.pieceType == .pawn || captured then 0 else state.halfMoveClock + 1
  let nextFullMove :=
    if state.turn == .black then state.fullMoveNumber + 1 else state.fullMoveNumber
  .ok {
    board := nextBoard,
    turn := state.turn.opposite,
    castling := updateCastling state.castling m,
    enPassant := nextEP,
    lastMove := some m,
    history := m :: state.history,
    halfMoveClock := nextHalfMove,
    fullMoveNumber := nextFullMove,
  }

/-- Parse and apply a single UCI move string (e.g. `"e2e4"`). -/
def applyUCI (state : GameState) (uci : String) : Except String GameState := do
  let m ← match Move.parse? uci with
    | some mv => .ok mv
    | none => .error s!"Invalid UCI move syntax: {uci}"
  applyMove state m

/-- Replay a sequence of UCI moves from `start`, returning every state as an `Array`. -/
def playMovesArray (ucis : List String) (start : GameState := initialState) :
    Except String (Array GameState) := do
  let (states, _) ← ucis.foldlM
    (fun (acc, curr) uci => do
      let next ← applyUCI curr uci
      pure (acc.push next, next))
    (#[start], start)
  pure states

/-- Replay a sequence of UCI moves from `start`, returning every state along the game
(including `start`). Useful for inspecting positions and driving animations. -/
def playMoves (ucis : List String) (start : GameState := initialState) :
    Except String (List GameState) :=
  (playMovesArray ucis start).map Array.toList

/-- Replay a sequence of UCI moves and return only the final state. -/
def playFinal (ucis : List String) (start : GameState := initialState) :
    Except String GameState :=
  ucis.foldlM applyUCI start

/-! ### Rule Validation Guards -/

-- Initial position has exactly 20 legal moves (16 pawn pushes + 4 knight jumps)
#guard (allLegalMoves initialState).length == 20
#guard hasAnyLegalMove initialState == true

-- Castling rook helper identifies kingside and queenside castling
#guard castlingRookMove? { pieceType := .king, color := .white }
    { fromSq := { row := 0, col := 4 }, toSq := { row := 0, col := 6 } }
  == some ({ row := 0, col := 7 }, { row := 0, col := 5 })
#guard castlingRookMove? { pieceType := .king, color := .black }
    { fromSq := { row := 7, col := 4 }, toSq := { row := 7, col := 2 } }
  == some ({ row := 7, col := 0 }, { row := 7, col := 3 })

-- Illegal move is rejected
#guard (applyUCI initialState "e2e5").isOk == false

-- Scholar's Mate reaches checkmate for White in 7 plies
#guard match playFinal ["e2e4", "e7e5", "d1h5", "b8c6", "f1c4", "g8f6", "h5f7"] with
  | .ok st => gameStatus st == .checkmate .white && !hasAnyLegalMove st
  | .error _ => false

-- En passant capture works and clears the captured pawn
#guard match playFinal ["e2e4", "a7a6", "e4e5", "d7d5", "e5d6"] with
  | .ok st =>
    st.board.get? { row := 4, col := 3 } == none
    && st.board.get? { row := 5, col := 3 } == some { pieceType := .pawn, color := .white }
  | .error _ => false

-- Pawn promotion (queen and underpromotion to knight)
#guard
  let st : GameState := {
    board := BoardArray.ofPlacements [
      (0, 4, { pieceType := .king, color := .white }),
      (7, 0, { pieceType := .king, color := .black }),
      (6, 4, { pieceType := .pawn, color := .white }),
    ],
    castling := { whiteKingside := false, whiteQueenside := false,
                  blackKingside := false, blackQueenside := false },
  }
  let okQueen := match applyUCI st "e7e8q" with
    | .ok next =>
      next.board.get? { row := 7, col := 4 } == some { pieceType := .queen, color := .white }
      && gameStatus next == .check
    | .error _ => false
  let okKnight := match applyUCI st "e7e8n" with
    | .ok next =>
      next.board.get? { row := 7, col := 4 } == some { pieceType := .knight, color := .white }
    | .error _ => false
  okQueen && okKnight

-- Stalemate: Black king on a8 is not in check but has no legal moves (Wc7, Qb6)
#guard
  let st : GameState := {
    board := BoardArray.ofPlacements [
      (7, 0, { pieceType := .king, color := .black }),
      (6, 2, { pieceType := .king, color := .white }),
      (5, 1, { pieceType := .queen, color := .white }),
    ],
    turn := .black,
    castling := { whiteKingside := false, whiteQueenside := false,
                  blackKingside := false, blackQueenside := false },
  }
  gameStatus st == .stalemate && !hasAnyLegalMove st

end Chess
