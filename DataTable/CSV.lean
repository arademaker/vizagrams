/-
Copyright (c) 2026 Vizagrams contributors. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.
-/
import DataTable.Basic

/-!
# Reading CSV

`DataTable.ofCSV` reads comma-separated text whose first record holds the column names. It
follows the defaults of CSV.jl (checked against CSV.jl 1.3.0, see `Test/Reference/csv.jl`):

- Records end at `\n`, `\r\n` or `\r`. Empty lines are skipped.
- Fields may be quoted with `"`, with `""` for a quote inside a quoted field. A quoted field
  may contain commas and line breaks.
- An empty, unquoted field is missing. A quoted empty field (`""`) or a field of spaces is
  a string.
- Each column gets one data type, inferred from all its non-missing cells: `Int` if every
  cell is an integer, else `Bool` if every cell is `true`, `True`, `TRUE`, `false`, `False`
  or `FALSE`, else `Float` if every cell is a number (including `NaN`, `Inf`, `Infinity`, in
  any case), else `String`. So a column of only `0` and `1` is an `Int` column. Spaces and
  tabs around numbers and booleans are ignored; strings are kept as they are.
- Column names are kept as they are. An empty name becomes `Column<j>` (`j` counted from 1),
  and a repeated name `a` becomes `a_1`, `a_2`, … (CSV.jl's `makeunique`).

Differences from CSV.jl (see `DEVIATIONS.md`): a record with a different number of fields
than the header is an error (CSV.jl pads or truncates it with a warning), and the columns of
a file with no records are `String` columns (CSV.jl: `Missing`).
-/

namespace DataTable

namespace CSV

private def digitsToNat (ds : List Char) : Nat :=
  ds.foldl (fun n c => 10 * n + (c.toNat - '0'.toNat)) 0

private def splitSign (s : String) : Bool × List Char :=
  match s.toList with
  | '-' :: r => (true, r)
  | '+' :: r => (false, r)
  | r => (false, r)

/-- An optional sign followed by digits. -/
def parseInt? (s : String) : Option Int :=
  let (neg, cs) := splitSign s
  if cs.isEmpty || !cs.all Char.isDigit then none
  else
    let n : Int := digitsToNat cs
    some (if neg then -n else n)

/-- A decimal number: optional sign, digits with an optional fraction (`1`, `1.5`, `.5`,
`1.`), and an optional exponent (`1e-3`, `2.5E+4`); or `NaN`, `Inf`, `Infinity` in any case,
with an optional sign. -/
def parseFloat? (s : String) : Option Float := do
  let (neg, cs) := splitSign s
  let word := (String.ofList cs).toLower
  if word == "nan" then return (0 : Float) / 0
  if word == "inf" || word == "infinity" then return if neg then -(1 : Float) / 0 else 1 / 0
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

/-- The default boolean strings of CSV.jl. -/
def parseBool? (s : String) : Option Bool :=
  if ["true", "True", "TRUE"].contains s then some true
  else if ["false", "False", "FALSE"].contains s then some false
  else none

/-- A record: its fields (`none` for an empty unquoted field) and the line it starts on. -/
structure Record where
  fields : Array (Option String)
  line : Nat
deriving Repr, BEq

/-- The records of the text (see the module documentation). -/
def records (text : String) : Array Record := Id.run do
  let mut out : Array Record := #[]
  let mut fields : Array (Option String) := #[]
  let mut cur : List Char := []      -- the current field, reversed
  let mut wasQuoted := false         -- the current field had quotes
  let mut quoted := false            -- inside quotes
  let mut line := 1
  let mut start := 1                 -- the line of the current record
  let mut cs := text.toList
  while true do
    match cs, quoted with
    | [], _ => break
    | '"' :: '"' :: r, true => cur := '"' :: cur; cs := r
    | '"' :: r, true => quoted := false; cs := r
    | c :: r, true =>
      if c == '\n' || (c == '\r' && r.head? != some '\n') then line := line + 1
      cur := c :: cur; cs := r
    | '"' :: r, false => quoted := true; wasQuoted := true; cs := r
    | ',' :: r, false =>
      fields := fields.push (if cur.isEmpty && !wasQuoted then none else some (String.ofList cur.reverse))
      cur := []; wasQuoted := false; cs := r
    | c :: r, false =>
      if c == '\n' || c == '\r' then
        let r := if c == '\r' && r.head? == some '\n' then r.tail else r
        fields := fields.push (if cur.isEmpty && !wasQuoted then none else some (String.ofList cur.reverse))
        if fields != #[none] then out := out.push ⟨fields, start⟩
        fields := #[]; cur := []; wasQuoted := false
        line := line + 1; start := line; cs := r
      else
        cur := c :: cur; cs := r
  if !cur.isEmpty || wasQuoted || !fields.isEmpty then
    fields := fields.push (if cur.isEmpty && !wasQuoted then none else some (String.ofList cur.reverse))
    if fields != #[none] then out := out.push ⟨fields, start⟩
  return out

/-- Column names from the header fields: empty ones become `Column<j>`, repeated ones get a
suffix `_k` (CSV.jl's `makeunique!`). -/
def columnNames (header : Array (Option String)) : Array String := Id.run do
  let names := header.mapIdx fun j f => match f with
    | some s => if s.isEmpty then s!"Column{j + 1}" else s
    | none => s!"Column{j + 1}"
  let mut taken := names
  let mut seen : Array String := #[]
  let mut nextk : List (String × Nat) := []
  let mut out : Array String := #[]
  for nm in names do
    if seen.contains nm then
      let mut k := (nextk.lookup nm).getD 1
      while taken.contains s!"{nm}_{k}" do k := k + 1
      let newnm := s!"{nm}_{k}"
      nextk := (nm, k + 1) :: nextk
      taken := taken.push newnm
      seen := seen.push newnm
      out := out.push newnm
    else
      seen := seen.push nm
      out := out.push nm
  return out

/-- The column of the given cells (`none` for missing), with the data type inferred as
described in the module documentation. -/
def inferColumn (cells : Array (Option String)) : Column :=
  let parse {α : Type} (f : String → Option α) : Option (Array (Option α)) :=
    cells.mapM fun
      | none => some none
      | some s => (f (s.trimAscii.toString)).map some
  if let some a := parse parseInt? then .int a
  else if let some a := parse parseBool? then .bool a
  else if let some a := parse parseFloat? then .float a
  else .string cells

end CSV

/-- Read a table from CSV text (see the module documentation). -/
def ofCSV (text : String) : Except String DataTable := do
  let recs := CSV.records text
  match recs.toList with
  | [] => return empty
  | header :: body =>
    let names := CSV.columnNames header.fields
    for r in body do
      if r.fields.size != names.size then
        throw s!"line {r.line} has {r.fields.size} fields, the header has {names.size}"
    if body.isEmpty then
      -- no records: the types cannot be inferred, so the columns are empty string columns
      ofColumns (names.map (·, .string #[]))
    else
      let rows := body.toArray.map (·.fields)
      ofColumns (names.mapIdx fun j n => (n, CSV.inferColumn (rows.map (·[j]!))))

end DataTable
