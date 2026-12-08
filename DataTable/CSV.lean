/-
Copyright (c) 2026 Vizagrams contributors. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.
-/
import DataTable.Basic

/-!
# Reading CSV

`DataTable.ofCSV` reads comma-separated text whose first line holds the column names. Fields
may be quoted with `"`, with `""` for a quote inside a quoted field; quoted fields cannot span
lines. Each column gets one data type, inferred from all its non-empty cells following the defaults
described in CSV.jl's documentation (not yet checked against CSV.jl itself):
`Int` if every cell is an integer, else `Bool` if every cell is one of `true True TRUE T 1`
or `false False FALSE F 0`, else `Float` if every cell is a number, else `String`. So a column
of only `0` and `1` is an `Int` column. Empty cells (after trimming spaces) are missing.
-/

namespace DataTable

namespace CSV

private def digitsToNat (ds : List Char) : Nat :=
  ds.foldl (fun n c => 10 * n + (c.toNat - '0'.toNat)) 0

/-- An optional sign followed by digits. -/
def parseInt? (s : String) : Option Int :=
  let (neg, cs) := match s.toList with
    | '-' :: r => (true, r)
    | '+' :: r => (false, r)
    | r => (false, r)
  if cs.isEmpty || !cs.all Char.isDigit then none
  else
    let n : Int := digitsToNat cs
    some (if neg then -n else n)

/-- A decimal number: optional sign, digits with an optional fraction (`1`, `1.5`, `.5`,
`1.`), and an optional exponent (`1e-3`, `2.5E+4`). -/
def parseFloat? (s : String) : Option Float := do
  let (neg, cs) := match s.toList with
    | '-' :: r => (true, r)
    | '+' :: r => (false, r)
    | r => (false, r)
  let (intDs, cs) := cs.span Char.isDigit
  let (fracDs, cs) := match cs with
    | '.' :: r => r.span Char.isDigit
    | r => ([], r)
  guard (!(intDs.isEmpty && fracDs.isEmpty))
  let e ← match cs with
    | [] => some (0 : Int)
    | c :: r => if c == 'e' || c == 'E' then parseInt? (String.ofList r) else none
  let m := digitsToNat (intDs ++ fracDs)
  let exp := e - fracDs.length
  let x := if exp ≥ 0 then Float.ofScientific m false exp.toNat
           else Float.ofScientific m true (-exp).toNat
  return if neg then -x else x

/-- The boolean strings of CSV.jl (`truestrings`, `falsestrings`). -/
def parseBool? (s : String) : Option Bool :=
  if ["true", "True", "TRUE", "T", "1"].contains s then some true
  else if ["false", "False", "FALSE", "F", "0"].contains s then some false
  else none

/-- The fields of one line, unquoted. -/
def splitLine (line : String) : Array String := Id.run do
  let mut fields : Array String := #[]
  let mut cur : List Char := []
  let mut quoted := false
  let mut cs := line.toList
  while !cs.isEmpty do
    match cs with
    | '"' :: '"' :: r =>
      if quoted then cur := '"' :: cur else quoted := !quoted
      cs := r
    | '"' :: r => quoted := !quoted; cs := r
    | ',' :: r =>
      if quoted then cur := ',' :: cur
      else fields := fields.push (String.ofList cur.reverse); cur := []
      cs := r
    | c :: r => cur := c :: cur; cs := r
    | [] => pure ()
  return fields.push (String.ofList cur.reverse)

/-- The column of the given cells, with the data type inferred as described above. -/
def inferColumn (cells : Array String) : Column :=
  let ts := cells.map String.trimAscii |>.map (·.toString)
  let parse {α : Type} (f : String → Option α) : Option (Array (Option α)) :=
    ts.mapM fun s => if s.isEmpty then some none else (f s).map some
  if let some a := parse parseInt? then .int a
  else if let some a := parse parseBool? then .bool a
  else if let some a := parse parseFloat? then .float a
  else .string ((cells.zip ts).map fun (c, t) => if t.isEmpty then none else some c)

end CSV

/-- Read a table from CSV text (see the module documentation). Blank lines are skipped; a
line with a different number of fields than the header is an error. -/
def ofCSV (text : String) : Except String DataTable := do
  -- the lines with their numbers (from 1), blank lines skipped
  let lines := (text.splitOn "\n").zipIdx.map (fun (l, i) => (l.dropEndWhile (· == '\r') |>.toString, i + 1))
    |>.filter (!·.1.trimAscii.isEmpty)
  match lines with
  | [] => return empty
  | (header, _) :: body =>
    let names := (CSV.splitLine header).map (·.trimAscii.toString)
    let rows := body.toArray.map fun (l, _) => CSV.splitLine l
    for ((_, n), fields) in body.toArray.zip rows do
      if fields.size != names.size then
        throw s!"line {n} has {fields.size} fields, the header has {names.size}"
    let cols := (Array.range names.size).map fun j => CSV.inferColumn (rows.map (·[j]!))
    if body.isEmpty then
      -- no rows: the types cannot be inferred, so the columns are empty string columns
      ofColumns (names.map (·, .string #[]))
    else
      ofColumns (names.zip cols)

end DataTable
