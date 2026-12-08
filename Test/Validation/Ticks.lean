import Test.Reference.Helpers

/-!
# Tests for `Vizagrams.Ticks`

The comparison with Vizagrams.jl is in `Test/Reference/Ticks.lean` (generated). These are
the cases that differ on purpose, and checks of the helpers.
-/

open Ticks Test.Reference

-- exact remainder test (Julia's `rem(x, y) == 0`)
#guard rem_is_zero 0.25 0.25 && rem_is_zero 6 2 && rem_is_zero (-4) 2 && rem_is_zero 0 0.1
#guard !rem_is_zero 0.3 0.1 && !rem_is_zero 1 3 && !rem_is_zero 1 0

-- (1e-6, 3e-6): Julia's `10.0^-7.0` is 1 ulp off, so Vizagrams.jl chooses steps of 2.5e-7;
-- with a correctly rounded power the labels are 1.0, 1.2, …, 3.0 (× 1e-6) (DEVIATIONS.md)
#guard labels_close (wilk_ext 1e-6 3e-6 10) 1e-6 3e-6 2e-7 1 2 11
#guard ticks_close (generate_tick_labels 1e-6 3e-6 5) #[1e-6, 1.5e-6, 2e-6, 2.5e-6, 3e-6]

-- degenerate ranges, as in Vizagrams.jl
#guard generate_tick_labels 5 5 5 == #[5]
#guard ticks_close (generate_tick_labels 3 2 5) #[3, 2]
