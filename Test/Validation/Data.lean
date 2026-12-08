import Vizagrams.Data

/-! # Tests for `Vizagrams.Data`: `DataTable` as a `Dataset` -/

def scores : DataTable := .ofColumns! #[
  ("x", .of #[3.0, 1.0, 2.0]),
  ("color", .of #["red", "blue", "red"])]

#guard (Dataset.rows scores).length == 3
#guard (Dataset.rows scores).map (·.getFloatD 0 "x") == [3, 1, 2]
#guard (Dataset.groupBy scores "color").map (·.map (·.nrows)) == some [2, 1]
#guard (Dataset.groupBy scores "size").isNone
#guard ((Dataset.orderBy scores "x" false).column? "x") == some (.of #[1.0, 2.0, 3.0])
#guard ((Dataset.orderBy scores "x" true).column? "x") == some (.of #[3.0, 2.0, 1.0])
#guard Dataset.orderBy scores "size" false == scores
#guard Dataset.hasColumn scores "color" && !Dataset.hasColumn scores "size"
#guard Dataset.dataType? scores "color" == some .string
#guard Dataset.dataType? scores "x" == some .float
