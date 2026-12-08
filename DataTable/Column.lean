/-
Copyright (c) 2026 Vizagrams contributors. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.
-/

/-!
# Typed columns

A column stores the values of one variable, all of the same data type: `int`, `float`,
`string` or `bool`. A missing value is `none`. A single cell, read out of a column, is a
`Value`.

This library is independent of Vizagrams: it imports nothing from it.
-/

namespace DataTable

/-- The data type of a column. -/
inductive DataType where
  | int
  | float
  | string
  | bool
deriving Repr, BEq, DecidableEq, Inhabited

instance : ToString DataType where
  toString
    | .int => "Int"
    | .float => "Float"
    | .string => "String"
    | .bool => "Bool"

/-- One cell value. -/
inductive Value where
  | int : Int → Value
  | float : Float → Value
  | string : String → Value
  | bool : Bool → Value
deriving Repr, BEq, Inhabited

namespace Value

instance : ToString Value where
  toString
    | .int i => toString i
    | .float x => toString x
    | .string s => s
    | .bool b => toString b

def dataType : Value → DataType
  | .int _ => .int
  | .float _ => .float
  | .string _ => .string
  | .bool _ => .bool

/-- The value as a number: integers are converted, strings and booleans give `none`. -/
def toFloat? : Value → Option Float
  | .int i => some (Float.ofInt i)
  | .float x => some x
  | _ => none

def toInt? : Value → Option Int
  | .int i => some i
  | _ => none

def toString? : Value → Option String
  | .string s => some s
  | _ => none

def toBool? : Value → Option Bool
  | .bool b => some b
  | _ => none

/-- Strict order between values of the same data type (`false < true` for booleans, code
point order for strings). Values of different types, which never share a column, are
ordered by type. -/
def lt : Value → Value → Bool
  | .int a, .int b => a < b
  | .float a, .float b => a < b
  | .string a, .string b => a < b
  | .bool a, .bool b => !a && b
  | a, b => a.dataType.ctorIdx < b.dataType.ctorIdx

end Value

/-- Strict order on possibly missing values, with `none` greater than every value, as
`missing` in Julia's `isless`. -/
def ltMissingLast : Option Value → Option Value → Bool
  | some a, some b => a.lt b
  | some _, none => true
  | none, _ => false

/-- A column: one array of possibly missing values of a single data type. -/
inductive Column where
  | int : Array (Option Int) → Column
  | float : Array (Option Float) → Column
  | string : Array (Option String) → Column
  | bool : Array (Option Bool) → Column
deriving Repr, BEq, Inhabited

/-- Types that can be stored in a column. -/
class ToColumn (α : Type) where
  toColumn : Array α → Column

instance : ToColumn Int := ⟨fun a => .int (a.map some)⟩
instance : ToColumn Nat := ⟨fun a => .int (a.map fun n => some (Int.ofNat n))⟩
instance : ToColumn Float := ⟨fun a => .float (a.map some)⟩
instance : ToColumn String := ⟨fun a => .string (a.map some)⟩
instance : ToColumn Bool := ⟨fun a => .bool (a.map some)⟩
instance : ToColumn (Option Int) := ⟨.int⟩
instance : ToColumn (Option Nat) := ⟨fun a => .int (a.map (·.map Int.ofNat))⟩
instance : ToColumn (Option Float) := ⟨.float⟩
instance : ToColumn (Option String) := ⟨.string⟩
instance : ToColumn (Option Bool) := ⟨.bool⟩

namespace Column

/-- The column holding the given values: `Column.of #[1.5, 2.0]`, `Column.of #["a", "b"]`,
`Column.of #[some 1, none]`. -/
def of {α : Type} [ToColumn α] (a : Array α) : Column := ToColumn.toColumn a

def dataType : Column → DataType
  | .int _ => .int
  | .float _ => .float
  | .string _ => .string
  | .bool _ => .bool

def size : Column → Nat
  | .int a => a.size
  | .float a => a.size
  | .string a => a.size
  | .bool a => a.size

/-- The value at row `i`, or `none` if it is missing or `i` is out of range. -/
def get? (c : Column) (i : Nat) : Option Value :=
  match c with
  | .int a => a[i]?.join.map .int
  | .float a => a[i]?.join.map .float
  | .string a => a[i]?.join.map .string
  | .bool a => a[i]?.join.map .bool

/-- The value at row `i`, or `default` if it is missing or `i` is out of range. -/
def getD (c : Column) (i : Nat) (default : Value) : Value :=
  (c.get? i).getD default

/-- All values, in order, as `Value`s. -/
def values (c : Column) : Array (Option Value) :=
  (Array.range c.size).map c.get?

/-- The rows at the given indices, in that order (indices out of range give missing values). -/
def gather (c : Column) (idx : Array Nat) : Column :=
  match c with
  | .int a => .int (idx.map fun i => a[i]?.join)
  | .float a => .float (idx.map fun i => a[i]?.join)
  | .string a => .string (idx.map fun i => a[i]?.join)
  | .bool a => .bool (idx.map fun i => a[i]?.join)

end Column

/-- The column of the given values, whose data type is that of its non-missing values. Fails
if they have different types. With no value at all, the column is a `String` column. -/
def Column.ofValues (vs : Array (Option Value)) : Except String Column :=
  match vs.findSome? id with
  | none => .ok (.string (vs.map fun _ => none))
  | some first =>
    let pick {α : Type} (f : Value → Option α) : Except String (Array (Option α)) :=
      vs.mapM fun
        | none => .ok none
        | some v => match f v with
          | some a => .ok (some a)
          | none => .error s!"values of types {first.dataType} and {v.dataType} in one column"
    match first.dataType with
    | .int => .int <$> pick Value.toInt?
    | .float => .float <$> pick fun | .float x => some x | _ => none
    | .string => .string <$> pick Value.toString?
    | .bool => .bool <$> pick Value.toBool?

namespace Column

/-- The row indices grouped by value, groups in order of the first appearance of their value
and indices in increasing order. Missing values form a group of their own. -/
def groupIndices (c : Column) : Array (Array Nat) := Id.run do
  let mut keys : Array (Option Value) := #[]
  let mut groups : Array (Array Nat) := #[]
  for i in [0:c.size] do
    let v := c.get? i
    match keys.findIdx? (· == v) with
    | some k => groups := groups.modify k (·.push i)
    | none =>
      keys := keys.push v
      groups := groups.push #[i]
  return groups

/-- The distinct values in order of first appearance (`unique` in Julia), including one
missing value if there is any. -/
def unique (c : Column) : Column :=
  c.gather ((c.groupIndices.filterMap (·[0]?)))

/-- The row indices sorted by value, ascending or descending, with ties in their original
order (a stable sort). Missing values come last when ascending and first when descending,
as with Julia's `isless`. -/
def sortIndices (c : Column) (descend : Bool := false) : Array Nat :=
  let lt := if descend then fun i j => ltMissingLast (c.get? j) (c.get? i)
            else fun i j => ltMissingLast (c.get? i) (c.get? j)
  -- `mergeSort le` is stable; "not j < i" is the matching `≤`.
  ((List.range c.size).mergeSort fun i j => !lt j i).toArray

end Column

end DataTable
