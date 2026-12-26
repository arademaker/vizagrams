import Test.Helpers

/-! # Tests for `Vizagrams.FreeMonad` -/

open LinearAlgebra GeometricPrimitive GraphicalPrimitive FreeMonad Sty Test
open Sty

def p₀ : Prim := Prim.circle 1 ![0, 0]
def d₀ : Array Prim := #[p₀]

def tA : ℍ := (translate ![1, 0] : Mat2Vec2)
def tB : ℍ := (translate ![0, 7] : Mat2Vec2)
def red : ℍ := ({fill_color := Color.rgb 1 0 0} : Style)
def blue : ℍ := ({fill_color := Color.rgb 0 0 1} : Style)

/-- Shape of a tree, ignoring the leaves and the transformations. -/
def shape {α : Type} : 𝕋 α → String
  | .pure _ => "pure"
  | .liftBind .comp k => s!"comp({shape (k (0 : Fin 2))},{shape (k (1 : Fin 2))})"
  | .liftBind (.act _) k => s!"act({shape (k (0 : Fin 1))})"

/-! ## `ℍ` is a monoid acting on diagrams -/

-- both geometric parts are composed
#guard vapprox (tA * tB).g.b ![1, 7]
-- `x * y` applies `y` first
#guard vapprox (((rotate (π / 2) : ℍ) * tA).g ▷ ![0, 0]) ![0, 1]
#guard vapprox ((tA * (rotate (π / 2) : ℍ)).g ▷ ![0, 0]) ![1, 0]
-- the inner style wins, as when styles are applied one after the other
#guard (red * blue).s.fill_color.map (·.b) == some 1
-- act (x * y) t = act x (act y t)
#guard (alg_θ (.act (tA * red) (.pure d₀))).size == 1
#guard gapprox (alg_θ (.act (tA * tB) (.pure d₀)))[0]!.geom
               (alg_θ (.act tA (.act tB (.pure d₀))))[0]!.geom
#guard gapprox (alg_θ (.act ℍ.id (.pure d₀)))[0]!.geom p₀.geom

/-! ## μ keeps the transformations (regression: it used to drop `act h (pure _)`) -/

def nested : 𝕋 (𝕋 (Array Prim)) := .act tA (.pure (.pure d₀))
#guard shape (μ nested) == "act(pure)"
#guard gapprox (alg_θ (μ nested))[0]!.geom (.circle 1 ![1, 0])

def nested₂ : 𝕋 (𝕋 (Array Prim)) :=
  .comp (.act tA (.pure (.act tB (.pure d₀)))) (.pure (.comp (.pure d₀) (.pure d₀)))
#guard shape (μ nested₂) == "comp(act(act(pure)),comp(pure,pure))"
#guard (alg_θ (μ nested₂)).size == 3
#guard gapprox (alg_θ (μ nested₂))[0]!.geom (.circle 1 ![1, 7])

/-! ## Monad laws (checked on the rendered diagrams) -/

def t₀ : 𝕋 (Array Prim) := .comp (.act tA (.pure d₀)) (.act red (.pure (d₀ ++ d₀)))
def f₁ (d : Array Prim) : 𝕋 (Array Prim) := .act tB (.pure d)
def f₂ (d : Array Prim) : 𝕋 (Array Prim) := .comp (.pure d) (.act tA (.pure d))

def same (x y : 𝕋 (Array Prim)) : Bool :=
  shape x == shape y &&
  (alg_θ x).size == (alg_θ y).size &&
  ((alg_θ x).zip (alg_θ y)).all fun (p, q) => gapprox p.geom q.geom

-- the laws themselves, from CSLib
example : LawfulMonad 𝕋 := inferInstance

-- left identity, right identity, associativity
#guard same (pure d₀ >>= f₁) (f₁ d₀)
#guard same (t₀ >>= pure) t₀
-- `subst` is `>>=`, computed once
#guard same (t₀.subst f₂) (t₀ >>= f₂)
#guard same ((t₀ >>= f₁) >>= f₂) (t₀ >>= fun x => f₁ x >>= f₂)

/-! ## Catamorphisms -/

def countLeaves : 𝕋 (Array Prim) → Nat :=
  𝕋.mcata (fun _ => 1) fun | .comp a b => a + b | .act _ a => a
#guard countLeaves t₀ == 2
#guard (alg_θ t₀).size == 3
