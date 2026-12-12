import Equiv.Rx
import Equiv.Check
import Equiv.Generated.Ref
import Equiv.Generated.Prod
import Equiv.Generated.SameName

/-!
# `virdant.grammar` ⊆ `virdant.prod.grammar`

`τ` sends each reference nonterminal to an expression of the production
grammar. Most go to the production nonterminal of the same name. The rest are
helpers that the production grammar inlined, or nonterminals whose production
counterpart distributes them over its alternatives; for those, `τ` gives the
corresponding production expression directly.
-/

namespace Equiv.Sublang

open Rx

abbrev PRx := Rx Tok Prod.NT

def armBody : PRx :=
  alts (seqs [t .«=>», n .«Expr»]) [n .«ArmBlock», n .«If», n .«Match», n .«Let»]

def armCondition : PRx :=
  alts (seqs [t .«when», n .«Expr»]) [seqs [t .«with», n .«Pat»], t .«else»]

def τ : Ref.NT → PRx
  | .«SocketDir» => alts (t .«forward») [t .«reverse»]
  | .«DriverTarget» =>
    alts (n .«Path»)
      [seqs [n .«Path», t .«[», n .«Expr», t .«]»],
       seqs [n .«Path», t .«[», t .«dyn», n .«Expr», t .«]»]]
  | .«DriverOp» => alts (t .«:=») [t .«<=», t .«#=», t .«#-»]
  | .«ConnectOp» => alts (t .«:=:») [t .«#=#»]
  | .«Block» => seqs [t .«{», star (n .«ModDefStmt»), t .«}»]
  | .«Arm» => seqs [armCondition, armBody]
  | .«ArmCondition» => armCondition
  | .«ArmBody» => armBody
  | .«PatList» =>
    alts (seqs [n .«Pat», star (seqs [t .«,», n .«Pat»]), opt (t .«,»)]) [.eps]
  | .«AssignListInner» => seqs [n .«Assign», star (seqs [t .«,», n .«Assign»])]
  | .«Lit» => alts (n .«WordLit») [n .«BitLit», t .«Str»]
  | .«ExprAtom» => n .«ExprPostfix»
  | A => match sameName A with
    | some B => n B
    | none => .eps

def fuel : Nat := 400

/-- Production nonterminals the checker may case-split on the left. -/
def leftUnfold : Ref.NT → List Prod.NT
  | .«ExprPrimary» => [.«ExprPrimary»]
  | .«Path» => [.«Path»]
  | _ => []

def obligation (A : Ref.NT) : Bool :=
  check Prod.grammar (leftUnfold A) fuel ((Ref.rhs A).subst τ) (τ A)

def failures : List Ref.NT := Ref.all.filter fun A => !obligation A

end Equiv.Sublang
