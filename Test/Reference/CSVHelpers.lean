import DataTable

/-! # Comparison of `DataTable.ofCSV` with the CSV.jl references (`CSV.lean`)

Imports only `DataTable`, like the other tests of that library. -/

namespace DataTable

/-- Equal values, with `NaN` equal to itself. -/
def sameValue : Option Value → Option Value → Bool
  | some (.float a), some (.float b) => a == b || (a.isNaN && b.isNaN)
  | a, b => a == b

/-- `ofCSV text` succeeds with these column names and columns (types and values). -/
def csvMatches (text : String) (names : Array String) (cols : Array Column) : Bool :=
  match ofCSV text with
  | .ok t =>
    t.columnNames == names && t.columns.size == cols.size &&
    (t.columns.zip cols).all fun (c, d) =>
      c.dataType == d.dataType && c.size == d.size &&
      (c.values.zip d.values).all fun (u, v) => sameValue u v
  | .error _ => false

end DataTable
