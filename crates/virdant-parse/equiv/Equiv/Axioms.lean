import Equiv.Proof

/-!
Fails the build if the main theorem depends on anything beyond Lean's
standard axioms, e.g. `sorryAx` or `Lean.ofReduceBool` (from `native_decide`).
-/

/--
info: 'Equiv.Sublang.ref_sublang_prod' depends on axioms: [propext, Quot.sound]
-/
#guard_msgs in
#print axioms Equiv.Sublang.ref_sublang_prod
