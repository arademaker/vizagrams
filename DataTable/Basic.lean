/-
Copyright (c) 2026 Vizagrams contributors. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.
-/
import DataTable.Column

/-!
# Data tables

A `DataTable` is a list of named, typed columns of equal length (columnar storage, as in
pandaman64/tables, StructArrays.jl or DataFrames.jl). The operations that a data-driven
visualization needs (thesis §4.7) are here: reading a column or a cell, splitting the table
into rows, grouping by a column (`groupBy`, groups in order of first appearance as in Julia's
Query.jl), sorting by a column (`orderBy`, stable) and the distinct values of a column
(`unique`).

Constructors check that the names are distinct and the columns have the same length, and
report a violation with `Except`.
-/

/-- A table of named, typed columns. Invariant (kept by every function in this file): `names`
and `columns` have the same size, the names are distinct and every column has `nrows` rows. -/
structure DataTable where
  names : Array String := #[]
  columns : Array DataTable.Column := #[]
  nrows : Nat := 0
deriving BEq, Inhabited

namespace DataTable

/-- The table with no columns and no rows. -/
def empty : DataTable := {}

def ncols (t : DataTable) : Nat := t.names.size

def columnNames (t : DataTable) : Array String := t.names

/-- The column called `name`, if any. -/
def column? (t : DataTable) (name : String) : Option Column := do
  let k ← t.names.findIdx? (· == name)
  t.columns[k]?

def hasColumn (t : DataTable) (name : String) : Bool := t.names.contains name

/-- The data type of the column called `name`, if any. -/
def dataType? (t : DataTable) (name : String) : Option DataType :=
  (t.column? name).map Column.dataType

/-- Add a column at the end, or replace the column of the same name. Its length must be the
number of rows, unless the table has no columns yet. -/
def addColumn (t : DataTable) (name : String) (c : Column) : Except String DataTable :=
  if t.ncols != 0 && c.size != t.nrows then
    .error s!"column '{name}' has {c.size} rows, the table has {t.nrows}"
  else
    match t.names.findIdx? (· == name) with
    | some k => .ok { t with columns := t.columns.set! k c, nrows := c.size }
    | none => .ok { names := t.names.push name, columns := t.columns.push c, nrows := c.size }

/-- The table with the given columns, in order. Fails if two have the same name or the
lengths differ. -/
def ofColumns (cols : Array (String × Column)) : Except String DataTable := do
  let mut t := empty
  for (name, c) in cols do
    if t.hasColumn name then throw s!"duplicate column '{name}'"
    t ← t.addColumn name c
  return t

/-- `ofColumns`, panicking on invalid input; for literal tables. -/
def ofColumns! (cols : Array (String × Column)) : DataTable :=
  match ofColumns cols with
  | .ok t => t
  | .error e => panic! e

/-- The value in row `i` of column `name`, or `none` if it is missing or does not exist. -/
def get? (t : DataTable) (i : Nat) (name : String) : Option Value :=
  (t.column? name).bind (·.get? i)

/-- The value in row `i` of column `name`, or `default` if it is missing or does not exist. -/
def getD (t : DataTable) (i : Nat) (name : String) (default : Value) : Value :=
  (t.get? i name).getD default

/-- The value in row `i` of column `name` as a number (integers converted), or `default`. -/
def getFloatD (t : DataTable) (i : Nat) (name : String) (default : Float := 0) : Float :=
  ((t.get? i name).bind Value.toFloat?).getD default

/-- Row `i` as `(name, value)` pairs, `none` for missing values. -/
def row (t : DataTable) (i : Nat) : Array (String × Option Value) :=
  t.names.zip (t.columns.map (·.get? i))

/-- The rows at the given indices, in that order. Indices must be in range. -/
def gather (t : DataTable) (idx : Array Nat) : DataTable :=
  { t with columns := t.columns.map (·.gather idx), nrows := idx.size }

/-- Each row as a table of one row. -/
def rows (t : DataTable) : Array DataTable :=
  (Array.range t.nrows).map fun i => t.gather #[i]

/-- The rows for which `p` holds. `p` receives the table and the row index; read cells with
`get?`, `getD` or `getFloatD`. -/
def filter (t : DataTable) (p : DataTable → Nat → Bool) : DataTable :=
  t.gather ((Array.range t.nrows).filter (p t))

/-- The given columns, in the given order; names that do not exist are skipped. -/
def select (t : DataTable) (names : Array String) : DataTable :=
  let cols := names.filterMap fun n => (t.column? n).map (n, ·)
  { names := cols.map (·.1), columns := cols.map (·.2), nrows := t.nrows }

/-- The table split by the values of column `name`: one table per distinct value, in order of
first appearance, rows kept in their order; missing values form a group of their own.
`none` if the column does not exist. -/
def groupBy (t : DataTable) (name : String) : Option (Array DataTable) :=
  (t.column? name).map fun c => c.groupIndices.map t.gather

/-- The table sorted by column `name`, ascending or descending, with ties in their original
order. Missing values come last when ascending and first when descending. Unchanged if the
column does not exist. -/
def orderBy (t : DataTable) (name : String) (descend : Bool := false) : DataTable :=
  match t.column? name with
  | some c => t.gather (c.sortIndices descend)
  | none => t

/-- The distinct values of column `name`, in order of first appearance. -/
def unique (t : DataTable) (name : String) : Option Column :=
  (t.column? name).map Column.unique

/-! ### Display -/

private def padRight (s : String) (w : Nat) : String :=
  s ++ String.ofList (List.replicate (w - s.length) ' ')

/-- The table as text: a header with names and types, then one line per row; missing values
are shown as `missing`. -/
def display (t : DataTable) : String :=
  let cell (c : Column) (i : Nat) : String := match c.get? i with
    | some v => toString v
    | none => "missing"
  let cols := (t.names.zip t.columns).map fun (n, c) =>
    let cells := (Array.range t.nrows).map (cell c)
    let header := #[n, toString c.dataType]
    let w := (header ++ cells).foldl (fun (w : Nat) (s : String) => max w s.length) 0
    (header ++ cells).map (padRight · w)
  let line (i : Nat) : String :=
    (" ".intercalate (cols.map (·[i]!)).toList).trimAsciiEnd.toString
  let lines := (List.range (t.nrows + 2)).map line
  s!"{t.nrows}×{t.ncols} DataTable\n" ++ "\n".intercalate lines

instance : ToString DataTable := ⟨display⟩
instance : Repr DataTable := ⟨fun t _ => display t⟩

end DataTable
