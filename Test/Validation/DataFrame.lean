import Test.Helpers

/-! # Tests for `Vizagrams.DataFrame` -/

def dfExample : DataFrame :=
  DataFrame.empty
    |>.add_column "name" [.string "João", .string "Maria", .string "Pedro"]
    |>.add_column "age" [.int 25, .int 30, .int 28]
    |>.add_column "salary" [.float 5000.0, .float 6000.0, .float 5500.0]

#guard dfExample.ncols == 3
#guard dfExample.nrows == 3
#guard dfExample.column_names == ["name", "age", "salary"]
#guard dfExample.get_cell 0 "name" == some (.string "João")
#guard dfExample.get_cell 5 "name" == none
#guard dfExample.aggregate "age" DataFrame.sum == some (.int 83)
#guard dfExample.aggregate "age" DataFrame.count == some (.int 3)
-- a column of the wrong length is ignored
#guard (dfExample.add_column "bad" [.int 1]).ncols == 3

def ageAbove26 : DataFrame :=
  dfExample.filter fun row =>
    match row.find? (fun (name, _) => name = "age") with
    | some (_, .int age) => age > 26
    | _ => false

#guard ageAbove26.nrows == 2
#guard ageAbove26.get_cell 0 "name" == some (.string "Maria")

#guard (dfExample.select ["salary", "name"]).column_names == ["salary", "name"]

def raised : DataFrame :=
  dfExample.map_column "salary" fun
    | .float x => .float (x * 2)
    | v => v

#guard raised.get_cell 1 "salary" == some (.float 12000.0)

-- CSV parsing with type inference
def dfCsv : DataFrame :=
  DataFrame.from_csv "name,age,salary,active\nJoão,25,5000.5,true\nMaria,30,6000.0,false"

#guard dfCsv.nrows == 2
#guard dfCsv.get_cell 0 "age" == some (.int 25)
#guard dfCsv.get_cell 0 "salary" == some (.float 5000.5)
#guard dfCsv.get_cell 1 "active" == some (.bool false)

-- missing values become `none`
def dfMissing : DataFrame :=
  DataFrame.from_csv "name,age,city\nAna,25,São Paulo\nCarlos,,Rio de Janeiro"

#guard dfMissing.get_cell 1 "age" == some .none
