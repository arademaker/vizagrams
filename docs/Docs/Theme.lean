import VersoManual

/-!
# The look of the site

Added to Verso's defaults through `Config.extraCss` and `Config.extraJs` (see `DocsMain.lean`):

- code blocks (Lean code and plain blocks, such as the BibTeX entry) on a light gray
  background;
- the references in the margin in a smaller, gray font;
- line numbers on the left of the blocks of more than one line, added by a small script:
  Verso's highlighted code is one element per block, with no element per line, so CSS alone
  cannot number the lines.
-/

open Verso.Genre.Manual

namespace Docs

/-- Light gray code blocks with a column of line numbers. -/
def themeCss : Verso.Genre.Manual.CSS where
  css := r###"
:root {
  --vz-code-bg: #f4f5f7;
  --vz-code-border: #e1e4e8;
  --vz-gutter-bg: #eceef1;
  --vz-gutter-text: #9aa0a6;
}

main code.hl.lean.block {
  font-size: 0.9em;
}

/* the references in the margin, smaller and gray, so they stand apart from the text */
main .marginalia-note {
  font-size: 0.8rem;
  line-height: 1.35;
  color: #555;
}

.vz-numbered {
  display: flex;
  margin: 1em 0;
  background: var(--vz-code-bg);
  border: 1px solid var(--vz-code-border);
  border-radius: 6px;
  overflow-x: auto;
}

.vz-numbered > .vz-gutter {
  margin: 0;
  padding: 0.75em 0.6em;
  text-align: right;
  color: var(--vz-gutter-text);
  background: var(--vz-gutter-bg);
  border-right: 1px solid var(--vz-code-border);
  user-select: none;
  flex: none;
}

.vz-numbered > code.hl.lean.block,
.vz-numbered > pre {
  margin: 0;
  padding: 0.75em 1em;
  background: transparent;
  border: none;
  flex: 1;
}
"###

/--
Wraps each code block of a page (highlighted Lean, and plain `pre` blocks) with a column of
line numbers. The numbers take the font of the code, so they line up with its lines.
-/
def lineNumbersJs : Verso.Genre.Manual.JS where
  js := r###"
document.addEventListener("DOMContentLoaded", () => {
  const blocks = document.querySelectorAll("main code.hl.lean.block, main pre");
  for (const el of blocks) {
    if (el.closest(".vz-numbered, .lean-output, .hover-container, details summary")) continue;
    if (el.classList.contains("vz-gutter")) continue;
    const lines = el.textContent.replace(/\n+$/, "").split("\n").length;
    const wrap = document.createElement("div");
    wrap.className = "vz-numbered";
    el.parentNode.insertBefore(wrap, el);
    // a one-line block (such as `fig d`) keeps the background, without a number
    if (lines < 2) { wrap.append(el); continue; }
    const gutter = document.createElement("pre");
    gutter.className = "vz-gutter";
    gutter.setAttribute("aria-hidden", "true");
    gutter.textContent = Array.from({ length: lines }, (_, i) => i + 1).join("\n");
    const style = getComputedStyle(el);
    gutter.style.fontFamily = style.fontFamily;
    gutter.style.fontSize = style.fontSize;
    gutter.style.lineHeight = style.lineHeight;
    wrap.append(gutter, el);
  }
});
"###

end Docs
