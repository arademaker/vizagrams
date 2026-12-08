import DataTable

/-! # Tests for `DataTable`

This file imports only `DataTable`, so it also checks that the library builds without
Vizagrams. -/

open DataTable

def people : DataTable := .ofColumns! #[
  ("name", .of #["João", "Maria", "Pedro", "Ana"]),
  ("age", .of #[25, 30, 28, 30]),
  ("salary", .of #[some 5000.0, none, some 5500.0, some 6000.0]),
  ("active", .of #[true, false, true, true])]

#guard people.ncols == 4
#guard people.nrows == 4
#guard people.columnNames == #["name", "age", "salary", "active"]
#guard people.dataType? "age" == some .int
#guard people.dataType? "salary" == some .float
#guard people.dataType? "nope" == none
#guard people.hasColumn "name" && !people.hasColumn "nope"

-- cells, with missing values and defaults
#guard people.get? 0 "name" == some (.string "João")
#guard people.get? 1 "salary" == none
#guard people.get? 9 "name" == none
#guard people.getD 1 "salary" (.float 0) == .float 0
#guard people.getFloatD 1 "age" == 30
#guard people.getFloatD 1 "salary" (-1) == -1
#guard people.row 1 == #[("name", some (.string "Maria")), ("age", some (.int 30)),
  ("salary", none), ("active", some (.bool false))]

-- construction errors instead of silently dropping columns
#guard (people.addColumn "bad" (.of #[1])).toOption.isNone
#guard (DataTable.ofColumns #[("x", .of #[1]), ("x", .of #[2])]).toOption.isNone
#guard (people.addColumn "age" (.of #[1.0, 2.0, 3.0, 4.0])).toOption.map (·.dataType? "age")
  == some (some .float)
#guard DataTable.empty.nrows == 0 && DataTable.empty.ncols == 0

-- rows, filter, select
#guard people.rows.size == 4
#guard people.rows.all (·.nrows == 1)
#guard (people.rows[2]!).get? 0 "name" == some (.string "Pedro")
#guard (people.filter fun t i => t.getFloatD i "age" > 26).getD 0 "name" (.string "") ==
  .string "Maria"
#guard (people.filter fun t i => t.getFloatD i "age" > 26).nrows == 3
#guard (people.select #["salary", "nope", "name"]).columnNames == #["salary", "name"]

-- groupBy: groups in order of first appearance, missing values in a group of their own
def nameCol (t : DataTable) : Array String :=
  (Array.range t.nrows).filterMap fun i => (t.get? i "name").bind Value.toString?

#guard (people.groupBy "age").map (·.map nameCol) ==
  some #[#["João"], #["Maria", "Ana"], #["Pedro"]]
#guard (people.groupBy "salary").map (·.size) == some 4
#guard (people.groupBy "nope").isNone

def withMissing : DataTable := .ofColumns! #[
  ("name", .of #["a", "b", "c", "d"]),
  ("k", .of #[some "x", none, some "x", none])]

#guard (withMissing.groupBy "k").map (·.map nameCol) == some #[#["a", "c"], #["b", "d"]]

-- orderBy: stable, missing last ascending and first descending
#guard nameCol (people.orderBy "age") == #["João", "Pedro", "Maria", "Ana"]
#guard nameCol (people.orderBy "age" (descend := true)) == #["Maria", "Ana", "Pedro", "João"]
#guard nameCol (people.orderBy "salary") == #["João", "Pedro", "Ana", "Maria"]
#guard nameCol (people.orderBy "salary" (descend := true)) == #["Maria", "Ana", "Pedro", "João"]
#guard nameCol (people.orderBy "name") == #["Ana", "João", "Maria", "Pedro"]
#guard nameCol (people.orderBy "active") == #["Maria", "João", "Pedro", "Ana"]
#guard people.orderBy "nope" == people

-- unique: first appearance, one missing value
#guard people.unique "age" == some (.of #[25, 30, 28])
#guard withMissing.unique "k" == some (.of #[some "x", none])

-- display
#guard toString (DataTable.ofColumns! #[("x", .of #[1, 22]), ("s", .of #[some "a", none])]) ==
  "2×2 DataTable\nx   s\nInt String\n1   a\n22  missing"

/-! ## CSV -/

#guard CSV.parseFloat? "-1.5" == some (-1.5)
#guard CSV.parseFloat? "2.5e3" == some 2500
#guard CSV.parseFloat? "1E-2" == some 0.01
#guard CSV.parseFloat? ".5" == some 0.5
#guard CSV.parseFloat? "+3." == some 3
#guard CSV.parseFloat? "." == none
#guard CSV.parseFloat? "1e" == none
#guard CSV.parseFloat? "abc" == none
#guard CSV.parseInt? "-42" == some (-42)
#guard CSV.parseInt? "4.2" == none
#guard CSV.parseFloat? "inf" == some Float.inf
#guard (CSV.parseFloat? "-NaN").map Float.isNaN == some true
#guard CSV.parseBool? "T" == none
#guard CSV.records "a,\"b, c\",\"say \"\"hi\"\"\",\n\n\"x\ny\",\"\"" ==
  #[⟨#[some "a", some "b, c", some "say \"hi\"", none], 1⟩, ⟨#[some "x\ny", some ""], 3⟩]
#guard CSV.columnNames #[some "a", none, some "a", some "a", some "a_1"] ==
  #["a", "Column2", "a_2", "a_3", "a_1"]

-- the comparison with CSV.jl is in `Test/Reference/CSV.lean`
def csv : DataTable :=
  match DataTable.ofCSV "name,age,salary,active,flag\r
João,25,5000.5,True,1\r
Maria,30,-6000,false,0\r
\r
Carlos,,1e3,TRUE,1\r
" with
  | .ok t => t
  | .error _ => DataTable.empty

#guard csv.nrows == 3
#guard csv.dataType? "name" == some .string
#guard csv.dataType? "age" == some .int
#guard csv.dataType? "salary" == some .float
#guard csv.dataType? "active" == some .bool
-- a column of 0 and 1 is an integer column, as in CSV.jl
#guard csv.dataType? "flag" == some .int
#guard csv.get? 1 "salary" == some (.float (-6000))
#guard csv.get? 2 "age" == none
#guard csv.get? 1 "active" == some (.bool false)
#guard csv.get? 0 "name" == some (.string "João")

#guard (DataTable.ofCSV "a,b\n1,2\n3").toOption.isNone
-- the error names the line of the text, counting empty lines and quoted line breaks
#guard match DataTable.ofCSV "a,b\n\n1,\"2\n\"\n3" with
  | .error e => e == "line 5 has 1 fields, the header has 2"
  | .ok _ => false
#guard (DataTable.ofCSV "a,b\n").toOption.map (·.columnNames) == some #["a", "b"]
#guard (DataTable.ofCSV "").toOption.map (·.ncols) == some 0

/-! ## `Column.ofValues` -/

#guard (Column.ofValues #[some (.float 1), none]).toOption == some (.float #[some 1, none])
#guard (Column.ofValues #[none, some (.string "a")]).toOption == some (.string #[none, some "a"])
#guard (Column.ofValues #[some (.float 1), some (.string "a")]).toOption.isNone
-- no values: a `String` column (#51)
#guard (Column.ofValues #[none, none]).toOption == some (.string #[none, none])
