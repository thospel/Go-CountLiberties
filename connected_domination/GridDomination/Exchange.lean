import GridDomination.Stones
import Mathlib.Tactic.CasesM

/-!
# Exchanging stones

Coordinates for covered and connected points, and tactics for a proof that changes a few stones.
-/

namespace GridDomination

variable {c : Prop} {p l m n : ℤ} {S : Finset Point}

/-! ### Covered and connected points, in coordinates -/

/-- Points next to the base are covered. -/
theorem covered_near_base {u v : ℤ} (hu : 1 ≤ u) (near : v = 1 ∨ (c ∧ u = 1) ∨
    (u ≤ p ∧ 2 ≤ v ∧ v ≤ 4) ∨ (v = 3 ∧ 1 ≤ p ∧ u = p + 1)) : Covered (Base c p) S (u, v) := by
  rcases near with h | h | h | h
  · exact ⟨(u, 0), Or.inl (by simp [Base]), Or.inr (by simp [NextTo]; omega)⟩
  · exact ⟨(0, v), Or.inl (by simp [Base, h.1]), Or.inr (by simp [NextTo]; omega)⟩
  · exact ⟨(u, 3), Or.inl (by simp [Base]; omega), by simp [NextTo]; omega⟩
  · exact ⟨(p, 3), Or.inl (by simp [Base]; omega), by simp [NextTo]; omega⟩

/-- Stones next to the base are connected to it. -/
theorem reached_near_base {u v : ℤ} (hS : ((u, v) : Point) ∈ S) (hu : 1 ≤ u)
    (near : v = 1 ∨ (c ∧ u = 1) ∨ (u ≤ p ∧ 2 ≤ v ∧ v ≤ 4) ∨ (v = 3 ∧ 1 ≤ p ∧ u = p + 1)) :
    Reached (Base c p) S (u, v) := by
  obtain ⟨q, _, hq⟩ := covered_near_base (S := ∅) hu near
  have hb : Base c p q := by simp_all
  rcases hq with rfl | hq
  · exact .base hb
  · exact (Reached.base hb).step hq hS

/-- A stone covers itself and the points next to it. -/
theorem covered_by {B : Point → Prop} {x y : ℤ} (h : ((x, y) : Point) ∈ S) (u v : ℤ)
    (near : (x = u ∧ (y = v ∨ y = v + 1 ∨ v = y + 1)) ∨ (y = v ∧ (x = u + 1 ∨ u = x + 1))) :
    Covered B S (u, v) := by
  refine ⟨(x, y), Or.inr h, ?_⟩
  simp only [NextTo, Prod.mk.injEq]; omega

/-- A stone next to a connected stone is connected. -/
theorem reached_by {B : Point → Prop} {x y : ℤ} (h : Reached B S (x, y)) (u v : ℤ)
    (hS : ((u, v) : Point) ∈ S)
    (near : (x = u ∧ (y = v ∨ y = v + 1 ∨ v = y + 1)) ∨ (y = v ∧ (x = u + 1 ∨ u = x + 1))) :
    Reached B S (u, v) := by
  by_cases e : x = u ∧ y = v
  · obtain ⟨rfl, rfl⟩ := e; exact h
  · exact h.step (by simp only [NextTo]; omega) hS

/-- Stones may be exchanged if every point around a removed stone is still covered, and every stone
around it and every new stone is connected to the base. Nothing has to be checked for points next to the
base. -/
theorem Valid.exchange {T : Finset Point} (V : Valid (Base c p) (Rect l m n) S)
    (inside : ∀ x y, (x, y) ∈ T → (x, y) ∉ S → Rect l m n (x, y) ∧ ¬ Base c p (x, y))
    (covered : ∀ x y, (x, y) ∈ S → (x, y) ∉ T → ∀ u v, Rect l m n (u, v) →
      ¬ (v = 1 ∨ (c ∧ u = 1) ∨ (u ≤ p ∧ 2 ≤ v ∧ v ≤ 4) ∨ (v = 3 ∧ 1 ≤ p ∧ u = p + 1)) →
      ((x = u ∧ (y = v ∨ y = v + 1 ∨ v = y + 1)) ∨ (y = v ∧ (x = u + 1 ∨ u = x + 1))) →
      Covered (Base c p) T (u, v))
    (reached : ∀ q ∈ T, Reached (Base c p) T q) : Valid (Base c p) (Rect l m n) T := by
  refine ⟨?_, ?_, ?_, reached⟩
  · rintro ⟨x, y⟩ h
    by_cases hS : (x, y) ∈ S
    · exact V.inside _ hS
    · exact (inside x y h hS).1
  · rintro ⟨x, y⟩ h
    by_cases hS : (x, y) ∈ S
    · exact V.not_base _ hS
    · exact (inside x y h hS).2
  · rintro ⟨u, v⟩ hq
    by_cases near : v = 1 ∨ (c ∧ u = 1) ∨ (u ≤ p ∧ 2 ≤ v ∧ v ≤ 4) ∨ (v = 3 ∧ 1 ≤ p ∧ u = p + 1)
    · exact covered_near_base hq.1 near
    refine (V.covered _ hq).exchange ?_
    rintro ⟨x, y⟩ hS hT next
    refine covered x y hS hT u v hq near ?_
    simp only [NextTo, Prod.mk.injEq] at next
    omega

/-- The same for the connections alone. -/
theorem reached_exchange_rect {T : Finset Point} (inside : ∀ q ∈ S, Rect l m n q)
    (h : ∀ q ∈ S, Reached (Base c p) S q)
    (old : ∀ u v, (u, v) ∈ S → (u, v) ∈ T → Rect l m n (u, v) →
      ¬ (v = 1 ∨ (c ∧ u = 1) ∨ (u ≤ p ∧ 2 ≤ v ∧ v ≤ 4) ∨ (v = 3 ∧ 1 ≤ p ∧ u = p + 1)) →
      ∀ x y, (x, y) ∈ S → (x, y) ∉ T →
      ((x = u ∧ (y = v + 1 ∨ v = y + 1)) ∨ (y = v ∧ (x = u + 1 ∨ u = x + 1))) →
      Reached (Base c p) T (u, v))
    (new : ∀ u v, (u, v) ∈ T → (u, v) ∉ S → Reached (Base c p) T (u, v)) :
    ∀ q ∈ T, Reached (Base c p) T q := by
  refine reached_exchange h ?_ (fun q => new q.1 q.2)
  rintro ⟨u, v⟩ hS hT ⟨x, y⟩ hxS hxT next
  have hq := inside _ hS
  by_cases near : v = 1 ∨ (c ∧ u = 1) ∨ (u ≤ p ∧ 2 ≤ v ∧ v ≤ 4) ∨ (v = 3 ∧ 1 ≤ p ∧ u = p + 1)
  · exact reached_near_base hT hq.1 near
  · exact old u v hS hT hq near x y hxS hxT next

/-- The stones next to the base. -/
theorem near_base {x y : ℤ} {q : Point} (hb : Base c p q) (next : NextTo q (x, y)) (hx : 1 ≤ x)
    (hy : 1 ≤ y) (free : ¬ Base c p (x, y)) : y = 1 ∨ (c ∧ x = 1) ∨ (x ≤ p ∧ (y = 2 ∨ y = 4)) ∨
      (y = 3 ∧ 1 ≤ p ∧ x = p + 1) := by
  grind [Base, NextTo]

set_option hygiene false in
/-- Uses the facts about covered points and connected points that are in the context under the names
`ca`, `ra` and so on: `a`, `b`, `c` for `(p+1, 3)`, `(p+2, 3)`, `(p+3, 3)` and other letters for other
stones. -/
macro "use_stone" : tactic => `(tactic| first
  | omega
  | exact ca _ _ (by omega) | exact cb _ _ (by omega) | exact cc _ _ (by omega)
  | exact cn _ _ (by omega) | exact ct _ _ (by omega)
  | exact ra _ _ hT (by omega) | exact rb _ _ hT (by omega) | exact rc _ _ hT (by omega)
  | exact rn _ _ hT (by omega) | exact rt _ _ hT (by omega))

set_option hygiene false in
/-- Proves a list of removed or added stones from the definition of `T`. -/
macro "exchange_list" : tactic => `(tactic| (
  intro x y h1 h2
  simp only [defT, Finset.mem_insert, Finset.mem_erase, Prod.mk.injEq, ne_eq] at h1 h2
  first
    | (simp only [h1, and_true] at h2; omega)
    | (simp only [h2, and_false, or_false] at h1; omega)))

set_option hygiene false in
/-- Proves that removed stones are not in `T`, from the definition of `T`. -/
macro "gone_stones" : tactic => `(tactic| (
  intro x y h1
  simp only [defT, Finset.mem_insert, Finset.mem_erase, Prod.mk.injEq, ne_eq] at h1
  omega))

/-- Proves a list of points without a stone. -/
macro "no_stones" : tactic => `(tactic| (
  intro x y hS
  (repeat' apply And.intro) <;>
    (intro h'; rw [h'.1, h'.2] at hS; contradiction)))

set_option hygiene false in
/-- The tactic for the 4 goals that are left when the stones `S` are exchanged for `T`: the new stones
are at allowed places, every point around a removed stone is covered, every remaining stone around a
removed stone is connected, and every new stone is connected. The context has `removed` and `added`, the
lists of these stones, `gone`, which says that the removed stones are not in `T`, and `none`, a list of points
without a stone. -/
macro "check_exchange" V:term : tactic => `(tactic| (
  refine Valid.exchange $V ?_ ?_ (reached_exchange_rect (Valid.inside $V) (Valid.reached $V) ?_ ?_)
  · intro x y hT hS
    have h := added x y hT hS
    simp only [Rect, Base]
    refine ⟨by omega, ?_⟩
    rintro (h' | ⟨_, h'⟩ | h') <;> omega
  · intro x y hS hT u v hq far near
    have h := removed x y hS hT
    simp only [Rect, not_or] at hq far
    obtain ⟨f1, -, f2, f3⟩ := far
    clear hS hT
    (try casesm* _ ∨ _, _ ∧ _) <;> use_stone
  · intro u v hS hT hq far x y hxS hxT near
    have h := removed x y hxS hxT
    have h' := none u v hS
    have h'' := gone u v hT
    simp only [Rect, not_or] at hq far
    obtain ⟨f1, -, f2, f3⟩ := far
    clear hS hxS hxT
    (try casesm* _ ∨ _, _ ∧ _) <;> use_stone
  · intro u v hT hS
    have h := added u v hT hS
    clear hS
    (try casesm* _ ∨ _, _ ∧ _) <;> use_stone))

set_option hygiene false in
/-- Proves that a point is in `T`, from the definition of `T`. -/
macro "is_stone" : tactic => `(tactic| (simp [defT] <;> assumption))

theorem card_erase_2 {a b : Point} (ha : a ∈ S) (hb : b ∈ S) (ab : b ≠ a) :
    ((S.erase a).erase b).card + 2 = S.card := by
  have := Finset.card_erase_add_one ha
  have := Finset.card_erase_add_one (Finset.mem_erase.2 ⟨ab, hb⟩)
  omega

theorem card_erase_3 {a b d : Point} (ha : a ∈ S) (hb : b ∈ S) (hd : d ∈ S) (ab : b ≠ a) (ad : d ≠ a)
    (bd : d ≠ b) : (((S.erase a).erase b).erase d).card + 3 = S.card := by
  have := Finset.card_erase_add_one ha
  have := card_erase_2 (Finset.mem_erase.2 ⟨ab, hb⟩) (Finset.mem_erase.2 ⟨ad, hd⟩) bd
  omega

theorem card_insert_2 (a b : Point) (T : Finset Point) :
    (insert a (insert b T)).card ≤ T.card + 2 :=
  (Finset.card_insert_le _ _).trans (Nat.succ_le_succ (Finset.card_insert_le _ _))

theorem card_insert_3 (a b d : Point) (T : Finset Point) :
    (insert a (insert b (insert d T))).card ≤ T.card + 3 :=
  (Finset.card_insert_le _ _).trans (Nat.succ_le_succ (card_insert_2 _ _ _))

theorem card_insert_4 (a b d e : Point) (T : Finset Point) :
    (insert a (insert b (insert d (insert e T)))).card ≤ T.card + 4 :=
  (Finset.card_insert_le _ _).trans (Nat.succ_le_succ (card_insert_3 _ _ _ _))

end GridDomination
