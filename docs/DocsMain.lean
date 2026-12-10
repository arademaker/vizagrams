import VersoManual
import Docs
import Docs.Theme

open Verso.Genre.Manual

def config : RenderConfig where
  extraCss := {Docs.themeCss}
  extraJs := {Docs.lineNumbersJs}
  sourceLink := some "https://github.com/arademaker/vizagrams"
  issueLink := some "https://github.com/arademaker/vizagrams/issues"

def main := manualMain (%doc Docs) (config := config)
