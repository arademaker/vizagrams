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
Renders a Vizagrams figure (a term of type `Illuminate.Diagram Illuminate.SVG`, usually made
with `fig`) as inline SVG, one diagram unit per CSS pixel, and never wider than the page.
-/
@[code_block]
meta def viz : CodeBlockExpanderOf Unit
  | (), str => do
    let scope {α : Type} (act : TermElabM α) : TermElabM α :=
      runWithOpenDecls <| runWithVariables fun _ => act
    let (svg, w) ← elabAndStoreDiagram str (scope := scope)
    let cssWidth := if w > 0 then s!"min(100%, {w}px)" else "100%"
    ``(Verso.Doc.Block.other
        (Verso.Genre.Manual.Block.diagram $(quote svg) $(quote cssWidth) "\\textwidth" false)
        #[Verso.Doc.Block.code $(quote str.getVersoCodeBlock)])

-- The Vizagrams.jl code that a part of a page translates, shown collapsed.
block_extension Block.vizagramsJl where
  traverse _ _ _ := pure none
  toHtml :=
    open Verso.Output.Html in
    some <| fun _ blockHtml _ _ content => do
      pure html%{
        <details class="vizagrams-jl">
          <summary>{.text "In Vizagrams.jl"}</summary>
          {← content.mapM blockHtml}
        </details>
      }
  toTeX := some <| fun _ go _ _ content => content.mapM go

/--
The Vizagrams.jl code of the examples above, in a collapsed block:

````
:::vizagramsJl
```
d = R(π/4)*Square()
```
:::
````
-/
@[directive]
meta def vizagramsJl : DirectiveExpanderOf Unit
  | (), stxs => do
    let args ← stxs.mapM elabBlock
    ``(Verso.Doc.Block.other Block.vizagramsJl #[ $[ $args ],* ])

end Docs
