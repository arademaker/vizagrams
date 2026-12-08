/-
Copyright (c) 2026 Vizagrams contributors. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.
-/
import Test.Golden.Cases

/-!
# `lake exe golden <dir>`

Writes `<dir>/<name>.svg` and `<dir>/bboxes.tsv` (lines `<name> xmin ymin xmax ymax`) for the
golden test cases, in the format of `Test/Golden/reference.jl`.
-/

open Test.Golden

def main (args : List String) : IO Unit := do
  let dir : System.FilePath := args.headD ".lake/golden"
  IO.FS.createDirAll dir
  let mut lines := #[]
  for (name, t) in cases do
    VizBackend.save_svg (dir / s!"{name}.svg") t
    let bb := Envelope.bounding_box_𝕋 t
    lines := lines.push s!"{name} {bb.lower 0} {bb.lower 1} {bb.upper 0} {bb.upper 1}"
  IO.FS.writeFile (dir / "bboxes.tsv") (String.intercalate "\n" lines.toList ++ "\n")
