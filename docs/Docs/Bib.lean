import VersoManual

/-!
# Bibliography

The works cited on the site (from the Google Scholar profile of Davi Barreira), with Verso's
`citep` and `citet` roles:

```
{citep Docs.Bib.barreira2025}[]
```
-/

open Verso.Genre.Manual

namespace Docs.Bib

/-- Davi Barreira's thesis, the theoretical framework of Vizagrams. -/
def barreira2025 : Thesis where
  title := inlines!"Data Visualization from a Category Theory Perspective"
  author := inlines!"Davi Sales Barreira"
  year := 2025
  university := inlines!"Escola de Matemática Aplicada, Fundação Getúlio Vargas"
  degree := inlines!"Doctorate in Applied Mathematics and Data Science"
  url := some "https://repositorio.fgv.br/items/3decea30-b940-4cdd-9327-39ab87c03e8f"

-- "Medeiros e Sá" is written with non-breaking spaces: Verso takes a surname to be the last
-- word of a name, so that "Medeiros e Sá" is not cited as "Sá".

/-- The paper on Vizagrams.jl. -/
def barreira2025joss : Article where
  title := inlines!"Vizagrams.jl: A Julia-based visualization framework that integrates diagramming and data visualization"
  authors := #[inlines!"Davi Sales Barreira", inlines!"Asla Medeiros e Sá",
    inlines!"Flávio Codeço Coelho"]
  journal := inlines!"Journal of Open Source Software"
  year := 2025
  month := some inlines!"October"
  volume := inlines!"10"
  number := inlines!"114"
  pages := none
  url := some "https://doi.org/10.21105/joss.09037"

/-- The paper on the categorical foundations of the diagrams (graphical primitives, marks and
the free monad over marks), at CICM 2025. -/
def barreira2026cicm : InProceedings where
  title := inlines!"Vector Graphics through Category Theory"
  authors := #[inlines!"Davi Sales Barreira", inlines!"Henrique Borges Carvalho",
    inlines!"Alexandre Rademaker", inlines!"Asla Medeiros e Sá", inlines!"Flávio Codeço Coelho"]
  year := 2026
  booktitle := inlines!"Intelligent Computer Mathematics (CICM 2025)"
  editors := some #[inlines!"Valeria de Paiva", inlines!"Peter Koepke"]
  series := some inlines!"Lecture Notes in Computer Science, vol. 16136, pp. 431–446"
  url := some "https://doi.org/10.1007/978-3-032-07021-0_24"

end Docs.Bib
