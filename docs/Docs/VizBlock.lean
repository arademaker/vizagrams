import VersoManual

/-!
The `viz` code block of `Docs.Viz`. A module of its own because it must not import Vizagrams:
Vizagrams' `←` notation (stacking to the left) breaks `let x ← e` in `do` blocks.
-/

open Lean Elab
open Verso ArgParse Doc Elab Genre.Manual
open Verso.Illuminate (elabAndStoreDiagram)
open Verso.Genre.Manual.InlineLean.Scopes (runWithOpenDecls runWithVariables)

namespace Docs

/--
Shows the code of a Vizagrams figure (a term of type `Illuminate.Diagram Illuminate.SVG`,
usually made with `fig`) and renders the figure below it as inline SVG, one diagram unit per
CSS pixel, and never wider than the page.
-/
@[code_block]
meta def viz : CodeBlockExpanderOf Unit
  | (), str => do
    let scope {α : Type} (act : TermElabM α) : TermElabM α :=
      runWithOpenDecls <| runWithVariables fun _ => act
    -- the code, highlighted as Verso's `leanTerm` blocks
    let code ← Verso.Genre.Manual.InlineLean.leanTerm
      { «show» := true, keep := true, name := none, error := false, fresh := false,
        type := none, universes := none } str
    let (svg, w) ← elabAndStoreDiagram str (scope := scope)
    let cssWidth := if w > 0 then s!"min(100%, {w}px)" else "100%"
    ``(Verso.Doc.Block.concat #[$code,
        Verso.Doc.Block.other
          (Verso.Genre.Manual.Block.diagram $(quote svg) $(quote cssWidth) "\\textwidth" false)
          #[]])

end Docs
