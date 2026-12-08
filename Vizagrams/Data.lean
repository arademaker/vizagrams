/-
Copyright (c) 2026 Vizagrams contributors. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.
-/
import DataTable

/-!
# Datasets

The thesis treats the dataset `D` of a graphic expression as abstract (Def. 4.7.1): a
coalgebra `D → [D]` splits it into rows (`∑ row ∈ D`) or into groups of rows with the same
value in a column (`∑ rows ∈ D_color`), and an expression reads whole columns (`rows[:x]`) or
single values (`rows[1, :color]`). The thesis also suggests going beyond dataframes (§6.2).

So Vizagrams reaches data only through the `Dataset` class below. `DataTable` (a separate
library, see `DataTable.lean`) is its first instance. In Vizagrams.jl the same role is played
by the Tables.jl interface, with StructArrays.jl and Query.jl (`table_coalg`,
`encoding/graphicalexpression.jl`).
-/

/-- A dataset that graphic expressions can split, sort and read by column name. -/
class Dataset (D : Type) where
  /-- Each row as a dataset of one row (`map(x -> x, Tables.rows(s))` in Julia). -/
  rows : D → List D
  /-- The rows grouped by the values of a column, in order of first appearance
  (`@groupby(_[i])` in Julia); `none` if the column does not exist. -/
  groupBy : D → String → Option (List D)
  /-- The rows sorted by a column, ascending or descending (`@orderby`,
  `@orderby_descending`); unchanged if the column does not exist. -/
  orderBy : D → String → (descend : Bool) → D
  /-- A column by name (`Tables.getcolumn`). -/
  column? : D → String → Option DataTable.Column

namespace Dataset

variable {D : Type} [Dataset D]

def hasColumn (d : D) (name : String) : Bool := (column? d name).isSome

/-- The data type of a column, used to infer scales (`infer_datatype` in Julia). -/
def dataType? (d : D) (name : String) : Option DataTable.DataType :=
  (column? d name).map DataTable.Column.dataType

end Dataset

instance : Dataset DataTable where
  rows t := t.rows.toList
  groupBy t name := (t.groupBy name).map Array.toList
  orderBy t name descend := t.orderBy name descend
  column? := DataTable.column?
