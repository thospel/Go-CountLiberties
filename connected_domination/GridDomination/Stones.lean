import Mathlib.Data.Finset.Card
import Mathlib.Data.Finset.Image
import Mathlib.Data.Int.Interval
import Mathlib.Tactic.Linarith

/-!
# Stones on a grid, next to lines that are already filled

The vertices of the grid are called points, and the vertices in the connected dominating set are called
stones (both after the game of Go).

The proof makes a smallest connected dominating set regular line by line. The lines that are already
filled never change again. So they are not counted anymore: they are the *base*, and only the other
stones are in the finite set `S`.
-/

namespace GridDomination

/-- A point: its column `x` and its row `y`. -/
abbrev Point := ℤ × ℤ

/-- Two points are next to each other in a row or in a column. -/
def NextTo (p q : Point) : Prop :=
  (p.1 = q.1 ∧ (p.2 = q.2 + 1 ∨ q.2 = p.2 + 1)) ∨ (p.2 = q.2 ∧ (p.1 = q.1 + 1 ∨ q.1 = p.1 + 1))

theorem NextTo.symm {p q : Point} (h : NextTo p q) : NextTo q p := by
  unfold NextTo at *; omega

/-- A point is covered if it is a stone or is next to a stone. The base consists of stones too. -/
def Covered (B : Point → Prop) (S : Finset Point) (p : Point) : Prop :=
  ∃ q, (B q ∨ q ∈ S) ∧ (q = p ∨ NextTo q p)

/-- A path of stones leads from the base to the point. -/
inductive Reached (B : Point → Prop) (S : Finset Point) : Point → Prop
  | base {p} : B p → Reached B S p
  | step {p q} : Reached B S p → NextTo p q → q ∈ S → Reached B S q

/-- The stones `S` lie inside the part `R` of the grid and outside the base `B`. Together with the base
they cover every point of `R`, and every stone is connected to the base. -/
structure Valid (B R : Point → Prop) (S : Finset Point) : Prop where
  inside : ∀ p ∈ S, R p
  not_base : ∀ p ∈ S, ¬ B p
  covered : ∀ p, R p → Covered B S p
  reached : ∀ p ∈ S, Reached B S p

/-- The base: row 0, column 0 if `c` is true, and row 3 from column 1 to column `p`. -/
def Base (c : Prop) (p : ℤ) (q : Point) : Prop :=
  q.2 = 0 ∨ (c ∧ q.1 = 0) ∨ (q.2 = 3 ∧ 1 ≤ q.1 ∧ q.1 ≤ p)

/-- The columns 1 to `m` and the rows `l` to `n`. -/
def Rect (l m n : ℤ) (q : Point) : Prop := 1 ≤ q.1 ∧ q.1 ≤ m ∧ l ≤ q.2 ∧ q.2 ≤ n

variable {B B' R : Point → Prop} {S T : Finset Point} {p q : Point}

/-- A point that is reached from `B` is reached from `B'` too, if every point of `B` is. -/
theorem Reached.trans (h : Reached B S p) (sub : ∀ q ∈ S, q ∈ T) (base : ∀ q, B q → Reached B' T q) :
    Reached B' T p := by
  induction h with
  | base hb => exact base _ hb
  | step _ next hq ih => exact ih.step next (sub _ hq)

/-- Stones that are exchanged for others: a point stays covered if it is covered again wherever it
was next to a removed stone. -/
theorem Covered.exchange (h : Covered B S p)
    (again : ∀ q ∈ S, q ∉ T → (q = p ∨ NextTo q p) → Covered B T p) : Covered B T p := by
  obtain ⟨q, hq, next⟩ := h
  by_cases hT : B q ∨ q ∈ T
  · exact ⟨q, hT, next⟩
  · exact again q (by tauto) (by tauto) next

/-- Stones that are exchanged for others: everything stays connected if the remaining stones next to
a removed stone, and the new stones, are connected. -/
theorem reached_exchange (h : ∀ p ∈ S, Reached B S p)
    (old : ∀ p ∈ S, p ∈ T → ∀ q ∈ S, q ∉ T → NextTo q p → Reached B T p)
    (new : ∀ p ∈ T, p ∉ S → Reached B T p) : ∀ p ∈ T, Reached B T p := by
  have key : ∀ p, Reached B S p → p ∈ T ∨ B p → Reached B T p := by
    intro p hp
    induction hp with
    | base hb => exact fun _ => .base hb
    | @step r q hr next hq ih =>
      rintro (hT | hb)
      · by_cases hrT : r ∈ T ∨ B r
        · exact (ih hrT).step next hT
        · cases hr with
          | base hb => exact absurd (Or.inr hb) hrT
          | step _ _ hrS => exact old q hq hT r hrS (by tauto) next
      · exact .base hb
  intro p hp
  by_cases hS : p ∈ S
  · exact key p (h p hS) (Or.inl hp)
  · exact new p hp hS

/-- A stone `z` that is not next to the base and has only one other stone `r` next to it can be
removed without breaking a connection. -/
theorem reached_erase_end {z r : Point} (h : ∀ p ∈ S, Reached B S p) (hz : ∀ q, B q → ¬ NextTo q z)
    (zb : ¬ B z) (only : ∀ q ∈ S, NextTo q z → q = r) (rz : r ≠ z) :
    ∀ p ∈ S.erase z, Reached B (S.erase z) p := by
  have key : ∀ p, Reached B S p → (p ≠ z → Reached B (S.erase z) p) ∧
      (p = z → Reached B (S.erase z) r) := by
    intro p hp
    induction hp with
    | @base p hb => exact ⟨fun _ => .base hb, fun e => absurd (e ▸ hb) zb⟩
    | @step s q hs next hq ih =>
      constructor
      · intro hqz
        by_cases hsz : s = z
        · have : q = r := only q hq (hsz ▸ next.symm)
          exact this ▸ ih.2 hsz
        · exact (ih.1 hsz).step next (Finset.mem_erase.2 ⟨hqz, hq⟩)
      · intro hqz
        subst hqz
        cases hs with
        | base hb => exact absurd next (hz _ hb)
        | step _ _ hsS =>
          have e := only s hsS next
          exact e ▸ ih.1 (e ▸ rz)
  intro p hp
  obtain ⟨hpz, hpS⟩ := Finset.mem_erase.1 hp
  exact (key p (h p hpS)).1 hpz

/-- From every stone a path leads to the base. Seen from a stone `w` that is not next to the base: `v`
is the last stone on the path from the base to `w` that is next to the base, and `t` is the stone
after it. From `t` the path to `w` has only stones that are not next to the base. -/
theorem exists_last_next_to_base {w : Point} (free : ∀ p ∈ S, ¬ B p) (hw : w ∈ S)
    (h : Reached B S w) (far : ∀ q, B q → ¬ NextTo q w) :
    ∃ v ∈ S, (∃ u, B u ∧ NextTo u v) ∧ ∃ t, NextTo v t ∧
      Relation.ReflTransGen (fun a b => NextTo a b ∧ b ∈ S ∧ ∀ q, B q → ¬ NextTo q b) t w ∧
      t ∈ S ∧ ∀ q, B q → ¬ NextTo q t := by
  have key : ∀ p, Reached B S p → p ∈ S → (∀ q, B q → ¬ NextTo q p) → ∃ v ∈ S,
      (∃ u, B u ∧ NextTo u v) ∧ ∃ t, NextTo v t ∧
      Relation.ReflTransGen (fun a b => NextTo a b ∧ b ∈ S ∧ ∀ q, B q → ¬ NextTo q b) t p ∧
      t ∈ S ∧ ∀ q, B q → ¬ NextTo q t := by
    intro p hp
    induction hp with
    | base hb => exact fun hS => absurd hb (free _ hS)
    | @step r q hr next hq ih =>
      intro _ farq
      have hrS : r ∈ S := by
        cases hr with
        | base hb => exact absurd next (farq _ hb)
        | step _ _ hrS => exact hrS
      by_cases near : ∃ u, B u ∧ NextTo u r
      · exact ⟨r, hrS, near, q, next, .refl, hq, farq⟩
      · push_neg at near
        obtain ⟨v, hv, hu, t, ht, path, rest⟩ := ih hrS near
        exact ⟨v, hv, hu, t, ht, path.tail ⟨next, hq, farq⟩, rest⟩
  exact key w h hw far

/-- Removes the stone `v` of `exists_last_next_to_base`. `B'` is the base with `w` and possibly more
points. Every remaining stone is connected to `B'`, if the stones next to `v` are connected to it as soon
as `t` is. -/
theorem reached_erase_last {v t w : Point} (h : ∀ p ∈ S, Reached B S p) (sub : ∀ q, B q → B' q)
    (near : ∃ u, B u ∧ NextTo u v) (tv : NextTo v t)
    (path : Relation.ReflTransGen (fun a b => NextTo a b ∧ b ∈ S ∧ ∀ q, B q → ¬ NextTo q b) t w)
    (tS : t ∈ S) (tfar : ∀ q, B q → ¬ NextTo q t) (hw : B' w)
    (sides : ∀ r ∈ S.erase v, NextTo v r → Reached B' (S.erase v) t → Reached B' (S.erase v) r) :
    ∀ p ∈ S.erase v, Reached B' (S.erase v) p := by
  have back : ∀ a, Relation.ReflTransGen (fun a b => NextTo a b ∧ b ∈ S ∧ ∀ q, B q → ¬ NextTo q b) a w →
      a ∈ S → (∀ q, B q → ¬ NextTo q a) → Reached B' (S.erase v) a := by
    intro a ha
    induction ha using Relation.ReflTransGen.head_induction_on with
    | refl => exact fun _ _ => .base hw
    | @head a b hab _ ih =>
      intro haS afar
      refine (ih hab.2.1 hab.2.2).step hab.1.symm (Finset.mem_erase.2 ⟨?_, haS⟩)
      rintro rfl
      obtain ⟨u, hu, hn⟩ := near
      exact afar u hu hn
  have ht := back t path tS tfar
  have key : ∀ p, Reached B S p → p ≠ v → Reached B' (S.erase v) p := by
    intro p hp
    induction hp with
    | base hb => exact fun _ => .base (sub _ hb)
    | @step r q hr next hq ih =>
      intro hqv
      have hq' := Finset.mem_erase.2 ⟨hqv, hq⟩
      by_cases hrv : r = v
      · subst hrv
        exact sides q hq' next ht
      · exact (ih hrv).step next hq'
  intro p hp
  obtain ⟨hpv, hpS⟩ := Finset.mem_erase.1 hp
  exact key p (h p hpS) hpv

/-- A property of sets of stones that stays true when a stone is added next to the base or to another
stone, is true for every set that is connected to the base. -/
theorem reached_induction {P : Finset Point → Prop} (h : ∀ p ∈ S, Reached B S p)
    (free : ∀ p ∈ S, ¬ B p) (empty : P ∅)
    (add : ∀ T ⊆ S, ∀ s ∈ S, s ∉ T → (∃ q, (B q ∨ q ∈ T) ∧ NextTo q s) → P T → P (insert s T)) :
    P S := by
  have key : ∀ k, ∀ T ⊆ S, (S \ T).card = k → P T → P S := by
    intro k
    induction k with
    | zero =>
      intro T hT hk hP
      have : S ⊆ T := Finset.sdiff_eq_empty_iff_subset.1 (Finset.card_eq_zero.1 hk)
      rwa [Finset.Subset.antisymm this hT]
    | succ k ih =>
      intro T hT hk hP
      have hex : ∃ s ∈ S, s ∉ T ∧ ∃ q, (B q ∨ q ∈ T) ∧ NextTo q s := by
        by_contra hno
        push_neg at hno
        have all : ∀ p, Reached B S p → B p ∨ p ∈ T := by
          intro p hp
          induction hp with
          | base hb => exact Or.inl hb
          | @step r q _ next hq ih =>
            by_contra hqT
            push_neg at hqT
            exact hno q hq hqT.2 r ih next
        have hne : (S \ T).Nonempty := Finset.card_pos.1 (by omega)
        obtain ⟨s, hs⟩ := hne
        obtain ⟨hsS, hsT⟩ := Finset.mem_sdiff.1 hs
        exact (all s (h s hsS)).elim (free s hsS) hsT
      obtain ⟨s, hs, hsT, near⟩ := hex
      refine ih (insert s T) (Finset.insert_subset hs hT) ?_ (add T hT s hs hsT near hP)
      have e : S \ insert s T = (S \ T).erase s := by ext; simp; tauto
      rw [e, Finset.card_erase_of_mem (Finset.mem_sdiff.2 ⟨hs, hsT⟩), hk]
      rfl
  exact key _ ∅ (Finset.empty_subset _) rfl empty

end GridDomination
