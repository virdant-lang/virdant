import Equiv.Rx

/-!
# A sound inclusion checker

`check g fuel r s = true` implies `Le g r s`. The checker is a bounded
backtracking search over sequences of expressions; it can answer `false`
for true inclusions, but every `true` is justified by `check_sound`.
-/

namespace Equiv

variable {T N : Type}

namespace Rx

def beq [DecidableEq T] [DecidableEq N] : Rx T N → Rx T N → Bool
  | .eps, .eps => true
  | .sym (.t x), .sym (.t y) => decide (x = y)
  | .sym (.n A), .sym (.n B) => decide (A = B)
  | .seq a b, .seq c d => beq a c && beq b d
  | .alt a b, .alt c d => beq a c && beq b d
  | .star a, .star b => beq a b
  | _, _ => false

theorem eq_of_beq [DecidableEq T] [DecidableEq N] :
    ∀ {r s : Rx T N}, beq r s = true → r = s := by
  intro r
  induction r with
  | eps => intro s h; cases s <;> simp_all [beq]
  | sym x =>
    intro s h
    cases x <;> cases s <;> (try rename_i y; cases y) <;> simp_all [beq]
  | seq a b iha ihb =>
    intro s h
    cases s <;> simp only [beq, Bool.and_eq_true, reduceCtorEq] at h
    rw [iha h.1, ihb h.2]
  | alt a b iha ihb =>
    intro s h
    cases s <;> simp only [beq, Bool.and_eq_true, reduceCtorEq] at h
    rw [iha h.1, ihb h.2]
  | star a ih =>
    intro s h
    cases s <;> simp only [beq, reduceCtorEq] at h
    rw [ih h]

end Rx

/-- Sequential composition of a list of expressions. -/
def cat : List (Rx T N) → Rx T N
  | [] => .eps
  | r :: rs => .seq r (cat rs)

/-- Expand alternatives, sequences and `eps` outside of stars. -/
def dnf : Rx T N → List (List (Rx T N))
  | .eps => [[]]
  | .sym s => [[.sym s]]
  | .star r => [[.star r]]
  | .seq a b => (dnf a).flatMap fun p => (dnf b).map fun q => p ++ q
  | .alt a b => dnf a ++ dnf b

def LeL (g : Grammar T N) (L R : List (Rx T N)) : Prop :=
  ∀ w, Matches g (cat L) w → Matches g (cat R) w

section Soundness

variable {g : Grammar T N}

theorem cat_append {p q : List (Rx T N)} {u v : List T}
    (hu : Matches g (cat p) u) (hv : Matches g (cat q) v) :
    Matches g (cat (p ++ q)) (u ++ v) := by
  induction p generalizing u with
  | nil => simp only [cat] at hu; cases hu; simpa using hv
  | cons r p ih =>
    simp only [cat, List.cons_append] at hu ⊢
    cases hu with
    | seq h1 h2 => rw [List.append_assoc]; exact .seq h1 (ih h2)

theorem cat_split {p q : List (Rx T N)} {w : List T}
    (h : Matches g (cat (p ++ q)) w) :
    ∃ u v, w = u ++ v ∧ Matches g (cat p) u ∧ Matches g (cat q) v := by
  induction p generalizing w with
  | nil => exact ⟨[], w, rfl, .eps, h⟩
  | cons r p ih =>
    simp only [cat, List.cons_append] at h
    cases h with
    | seq h1 h2 =>
      obtain ⟨u, v, rfl, hu, hv⟩ := ih h2
      exact ⟨_ ++ u, v, by simp, .seq h1 hu, hv⟩

theorem cat_single {r : Rx T N} {w : List T} :
    Matches g (cat [r]) w ↔ Matches g r w := by
  constructor
  · intro h
    simp only [cat] at h
    cases h with
    | seq h1 h2 => cases h2; simpa using h1
  · intro h
    have := Matches.seq (g := g) h Matches.eps
    simpa [cat] using this

theorem dnf_sound {r : Rx T N} {w : List T} (h : Matches g r w) :
    ∃ p ∈ dnf r, Matches g (cat p) w := by
  induction r generalizing w with
  | eps => cases h; exact ⟨[], by simp [dnf], .eps⟩
  | sym s => exact ⟨[.sym s], by simp [dnf], cat_single.2 h⟩
  | star r _ => exact ⟨[.star r], by simp [dnf], cat_single.2 h⟩
  | seq a b iha ihb =>
    cases h with
    | seq h1 h2 =>
      obtain ⟨p, hp, m1⟩ := iha h1
      obtain ⟨q, hq, m2⟩ := ihb h2
      refine ⟨p ++ q, ?_, cat_append m1 m2⟩
      simp only [dnf, List.mem_flatMap, List.mem_map]
      exact ⟨p, hp, q, hq, rfl⟩
  | alt a b iha ihb =>
    cases h with
    | altL h =>
      obtain ⟨p, hp, m⟩ := iha h
      exact ⟨p, by simp [dnf, hp], m⟩
    | altR h =>
      obtain ⟨p, hp, m⟩ := ihb h
      exact ⟨p, by simp [dnf, hp], m⟩

theorem le_of_dnf {r s : Rx T N} (h : ∀ p ∈ dnf r, LeL g p [s]) : Le g r s := by
  intro w hw
  obtain ⟨p, hp, m⟩ := dnf_sound hw
  exact cat_single.1 (h p hp w m)

theorem star_app {b : Rx T N} {u v : List T}
    (hu : Matches g (.star b) u) (hv : Matches g (.star b) v) :
    Matches g (.star b) (u ++ v) := by
  generalize hr : Rx.star b = r at hu
  induction hu with
  | starNil => cases hr; simpa using hv
  | starCons h1 _ _ ih2 =>
    cases hr
    rw [List.append_assoc]
    exact .starCons h1 (ih2 rfl)
  | _ => cases hr

theorem star_le {a b : Rx T N} (hab : Le g a (.star b)) :
    Le g (.star a) (.star b) := by
  intro w h
  generalize hr : Rx.star a = r at h
  induction h with
  | starNil => exact .starNil
  | starCons h1 _ _ ih2 => cases hr; exact star_app (hab _ h1) (ih2 rfl)
  | _ => cases hr

theorem LeL.nil : LeL g ([] : List (Rx T N)) [] := fun _ h => h

theorem LeL.eps {L R : List (Rx T N)} (h : LeL g L R) : LeL g L (.eps :: R) := by
  intro w hw
  have := Matches.seq (g := g) Matches.eps (h w hw)
  simpa [cat] using this

theorem LeL.seq {L R : List (Rx T N)} {a b : Rx T N} (h : LeL g L (a :: b :: R)) :
    LeL g L (.seq a b :: R) := by
  intro w hw
  have h' := h w hw
  simp only [cat] at h' ⊢
  cases h' with
  | seq h1 h2 =>
    cases h2 with
    | seq h2 h3 => rw [← List.append_assoc]; exact .seq (.seq h1 h2) h3

theorem LeL.altL {L R : List (Rx T N)} {a b : Rx T N} (h : LeL g L (a :: R)) :
    LeL g L (.alt a b :: R) := by
  intro w hw
  have h' := h w hw
  simp only [cat] at h' ⊢
  cases h' with
  | seq h1 h2 => exact .seq (.altL h1) h2

theorem LeL.altR {L R : List (Rx T N)} {a b : Rx T N} (h : LeL g L (b :: R)) :
    LeL g L (.alt a b :: R) := by
  intro w hw
  have h' := h w hw
  simp only [cat] at h' ⊢
  cases h' with
  | seq h1 h2 => exact .seq (.altR h1) h2

theorem LeL.head {L R : List (Rx T N)} (r : Rx T N) (h : LeL g L R) :
    LeL g (r :: L) (r :: R) := by
  intro w hw
  simp only [cat] at hw ⊢
  cases hw with
  | seq h1 h2 => exact .seq h1 (h _ h2)

theorem LeL.unfold {L R : List (Rx T N)} {B : N} (h : LeL g L (g.rhs B :: R)) :
    LeL g L (.sym (.n B) :: R) := by
  intro w hw
  have h' := h w hw
  simp only [cat] at h' ⊢
  cases h' with
  | seq h1 h2 => exact .seq (.nt h1) h2

theorem LeL.star {L R : List (Rx T N)} {a b : Rx T N} (hab : Le g a (.star b))
    (h : LeL g L (.star b :: R)) : LeL g (.star a :: L) (.star b :: R) := by
  intro w hw
  simp only [cat] at hw
  cases hw with
  | seq h1 h2 =>
    have h' := h _ h2
    simp only [cat] at h' ⊢
    cases h' with
    | seq h3 h4 =>
      rw [← List.append_assoc]
      exact .seq (star_app (star_le hab _ h1) h3) h4

theorem LeL.starDrop {L R : List (Rx T N)} {b : Rx T N} (h : LeL g L R) :
    LeL g L (.star b :: R) := by
  intro w hw
  have := Matches.seq (g := g) (Matches.starNil (r := b)) (h w hw)
  simpa [cat] using this

theorem LeL.starUnroll {L R : List (Rx T N)} {b : Rx T N} (h : LeL g L (b :: .star b :: R)) :
    LeL g L (.star b :: R) := by
  intro w hw
  have h' := h w hw
  simp only [cat] at h' ⊢
  cases h' with
  | seq h1 h2 =>
    cases h2 with
    | seq h2 h3 => rw [← List.append_assoc]; exact .seq (.starCons h1 h2) h3

theorem LeL.split {L R : List (Rx T N)} {A : N}
    (h : ∀ p ∈ dnf (g.rhs A), LeL g (p ++ L) R) : LeL g (.sym (.n A) :: L) R := by
  intro w hw
  simp only [cat] at hw
  cases hw with
  | seq h1 h2 =>
    cases h1 with
    | nt h1 =>
      obtain ⟨p, hp, m⟩ := dnf_sound h1
      exact h p hp _ (cat_append m h2)

theorem LeL.starCases {L R : List (Rx T N)} {a : Rx T N} (h0 : LeL g L R)
    (h : ∀ p ∈ dnf a, LeL g (p ++ .star a :: L) R) : LeL g (.star a :: L) R := by
  intro w hw
  simp only [cat] at hw
  cases hw with
  | seq h1 h2 =>
    generalize hr : Rx.star a = r at h1
    cases h1 with
    | starNil => simpa using h0 _ h2
    | starCons h3 h4 =>
      cases hr
      obtain ⟨p, hp, m⟩ := dnf_sound h3
      have : Matches g (cat (.star a :: L)) _ := Matches.seq h4 h2
      have := h p hp _ (cat_append m this)
      simpa [List.append_assoc] using this
    | _ => cases hr

end Soundness

variable [DecidableEq T] [DecidableEq N]

mutual

def chk (g : Grammar T N) (al : List N) : Nat → List N → List N → List (Rx T N) → List (Rx T N) → Bool
  | 0, _, _, _, _ => false
  | _ + 1, _, _, L, [] => L.isEmpty
  | f + 1, vl, vr, L, .eps :: R => chk g al f vl vr L R
  | f + 1, vl, vr, L, .seq a b :: R => chk g al f vl vr L (a :: b :: R)
  | f + 1, vl, vr, L, .alt a b :: R =>
    chk g al f vl vr L (a :: R) || chk g al f vl vr L (b :: R) ||
      fallback g al f vl vr L (.alt a b :: R)
  | f + 1, vl, vr, L, .sym (.t x) :: R =>
    (match L with
      | .sym (.t y) :: L' => decide (y = x) && chk g al f [] [] L' R
      | _ => false) ||
      fallback g al f vl vr L (.sym (.t x) :: R)
  | f + 1, vl, vr, L, .sym (.n B) :: R =>
    (match L with
      | .sym (.n A) :: L' => decide (A = B) && chk g al f [] [] L' R
      | _ => false) ||
      (!(vr.contains B) && chk g al f vl (B :: vr) L (g.rhs B :: R)) ||
      fallback g al f vl vr L (.sym (.n B) :: R)
  | f + 1, vl, vr, L, .star b :: R =>
    (match L with
      | .star a :: L' =>
        (a.beq b || (dnf a).all fun p => chk g al f [] [] p [.star b]) &&
          chk g al f [] [] L' (.star b :: R)
      | _ => false) ||
      chk g al f vl vr L R ||
      (!L.isEmpty && chk g al f vl vr L (b :: .star b :: R)) ||
      fallback g al f vl vr L (.star b :: R)

def fallback (g : Grammar T N) (al : List N) : Nat → List N → List N → List (Rx T N) → List (Rx T N) → Bool
  | 0, _, _, _, _ => false
  | f + 1, vl, vr, .sym (.n A) :: L, R =>
    al.contains A && !(vl.contains A) && (dnf (g.rhs A)).all fun p => chk g al f (A :: vl) vr (p ++ L) R
  | f + 1, vl, vr, .star a :: L, R =>
    chk g al f vl vr L R && (dnf a).all fun p => chk g al f vl vr (p ++ .star a :: L) R
  | _, _, _, _, _ => false

end

/-- Inclusion check between two expressions; see `check_sound`. -/
def check (g : Grammar T N) (al : List N) (fuel : Nat) (r s : Rx T N) : Bool :=
  (dnf r).all fun p => chk g al fuel [] [] p [s]

section Soundness

theorem chk_sound (g : Grammar T N) (al : List N) : ∀ f,
    (∀ vl vr L R, chk g al f vl vr L R = true → LeL g L R) ∧
    (∀ vl vr L R, fallback g al f vl vr L R = true → LeL g L R) := by
  intro f
  induction f with
  | zero =>
    exact ⟨fun _ _ _ _ h => by simp [chk] at h, fun _ _ _ _ h => by simp [fallback] at h⟩
  | succ f ih =>
    obtain ⟨ihc, ihf⟩ := ih
    refine ⟨?_, ?_⟩
    · intro vl vr L R h
      match R, h with
      | [], h =>
        simp only [chk, List.isEmpty_iff] at h
        subst h
        exact LeL.nil
      | .eps :: R, h =>
        simp only [chk] at h
        exact (ihc _ _ _ _ h).eps
      | .seq a b :: R, h =>
        simp only [chk] at h
        exact (ihc _ _ _ _ h).seq
      | .alt a b :: R, h =>
        simp only [chk, Bool.or_eq_true] at h
        rcases h with (h | h) | h
        · exact (ihc _ _ _ _ h).altL
        · exact (ihc _ _ _ _ h).altR
        · exact ihf _ _ _ _ h
      | .sym (.t x) :: R, h =>
        simp only [chk, Bool.or_eq_true] at h
        rcases h with h | h
        · split at h
          · simp only [Bool.and_eq_true, decide_eq_true_eq] at h
            obtain ⟨rfl, h⟩ := h
            exact (ihc _ _ _ _ h).head _
          · simp at h
        · exact ihf _ _ _ _ h
      | .sym (.n B) :: R, h =>
        simp only [chk, Bool.or_eq_true, Bool.and_eq_true] at h
        rcases h with (h | ⟨_, h⟩) | h
        · split at h
          · simp only [Bool.and_eq_true, decide_eq_true_eq] at h
            obtain ⟨rfl, h⟩ := h
            exact (ihc _ _ _ _ h).head _
          · simp at h
        · exact (ihc _ _ _ _ h).unfold
        · exact ihf _ _ _ _ h
      | .star b :: R, h =>
        simp only [chk, Bool.or_eq_true, Bool.and_eq_true] at h
        rcases h with ((h | h) | ⟨_, h⟩) | h
        · split at h
          · rename_i a L
            simp only [Bool.and_eq_true, Bool.or_eq_true, List.all_eq_true] at h
            obtain ⟨hab, h⟩ := h
            refine LeL.star ?_ (ihc _ _ _ _ h)
            rcases hab with hab | hab
            · rw [Rx.eq_of_beq hab]
              intro w hw
              have := Matches.starCons (g := g) hw (Matches.starNil (r := b))
              simpa using this
            · exact le_of_dnf fun p hp => ihc _ _ _ _ (hab p hp)
          · simp at h
        · exact (ihc _ _ _ _ h).starDrop
        · exact (ihc _ _ _ _ h).starUnroll
        · exact ihf _ _ _ _ h
    · intro vl vr L R h
      match L, h with
      | [], h => simp [fallback] at h
      | .eps :: _, h => simp [fallback] at h
      | .seq _ _ :: _, h => simp [fallback] at h
      | .alt _ _ :: _, h => simp [fallback] at h
      | .sym (.t _) :: _, h => simp [fallback] at h
      | .sym (.n A) :: L, h =>
        simp only [fallback, Bool.and_eq_true, List.all_eq_true] at h
        exact LeL.split fun p hp => ihc _ _ _ _ (h.2 p hp)
      | .star a :: L, h =>
        simp only [fallback, Bool.and_eq_true, List.all_eq_true] at h
        exact LeL.starCases (ihc _ _ _ _ h.1) fun p hp => ihc _ _ _ _ (h.2 p hp)

theorem check_sound {g : Grammar T N} {al : List N} {fuel : Nat} {r s : Rx T N}
    (h : check g al fuel r s = true) : Le g r s := by
  simp only [check, List.all_eq_true] at h
  exact le_of_dnf fun p hp => (chk_sound g al fuel).1 _ _ _ _ (h p hp)

end Soundness

end Equiv
