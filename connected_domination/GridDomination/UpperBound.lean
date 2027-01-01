import GridDomination.Corner
import Mathlib.Tactic.Ring

/-!
# Corners with few stones

The sets of section 3 of the paper, made row by row and column by column.
-/

namespace GridDomination

variable {a b : ℤ} {S : Finset Point}

/-- A corner can get 3 more rows at the bottom. The highest of them is full. -/
theorem add_rows (ha : 0 ≤ a) (hb : 0 ≤ b) (V : Valid (Base True 0) (Rect 1 a b) S) :
    ∃ T, Valid (Base True 0) (Rect 1 a (b + 3)) T ∧ (T.card : ℤ) ≤ S.card + a := by
  let T := (Finset.Icc 1 a).image (fun x => ((x, 3) : Point)) ∪
    S.image fun q => ((q.1, q.2 + 3) : Point)
  have memT : ∀ x y, ((x, y) : Point) ∈ T ↔ (1 ≤ x ∧ x ≤ a ∧ y = 3) ∨ ((x, y - 3) : Point) ∈ S := by
    intro x y
    simp only [T, Finset.mem_union, Finset.mem_image, Finset.mem_Icc, Prod.mk.injEq, Prod.exists]
    constructor
    · rintro (⟨u, hu, rfl, rfl⟩ | ⟨u, v, h, rfl, rfl⟩)
      · exact Or.inl ⟨hu.1, hu.2, rfl⟩
      · exact Or.inr (by rwa [add_sub_cancel_right])
    · rintro (⟨h1, h2, rfl⟩ | h)
      · exact Or.inl ⟨x, ⟨h1, h2⟩, rfl, rfl⟩
      · exact Or.inr ⟨x, y - 3, h, rfl, by omega⟩
  have row : ∀ k : ℕ, (k : ℤ) + 1 ≤ a → Reached (Base True 0) T ((k : ℤ) + 1, 3) := by
    intro k hk
    induction k with
    | zero =>
      exact reached_near_base ((memT _ _).2 (Or.inl (by omega))) (by omega)
        (Or.inr (Or.inl ⟨trivial, by omega⟩))
    | succ k ih =>
      exact reached_by (ih (by omega)) _ _ ((memT _ _).2 (Or.inl (by omega))) (by omega)
  have row : ∀ x, 1 ≤ x → x ≤ a → Reached (Base True 0) T (x, 3) := by
    intro x h1 h2
    have := row (x - 1).toNat (by omega)
    rwa [show (((x - 1).toNat : ℕ) : ℤ) + 1 = x by omega] at this
  have up : ∀ q, Reached (Base True 0) S q → q ∈ S → Reached (Base True 0) T (q.1, q.2 + 3) := by
    intro q hq
    induction hq with
    | base hb => exact fun h => absurd hb (V.not_base _ h)
    | @step r q hr next hq ih =>
      intro _
      have iq := V.inside _ hq
      have mq : ((q.1, q.2 + 3) : Point) ∈ T := (memT _ _).2 (Or.inr (by rwa [add_sub_cancel_right]))
      cases hr with
      | base hb =>
        have nq := V.not_base _ hq
        rcases near_base (x := q.1) (y := q.2) hb next iq.1 iq.2.2.1 nq with h | h | h | h
        · exact reached_by (row q.1 iq.1 iq.2.1) _ _ mq (by omega)
        · exact reached_near_base mq iq.1 (Or.inr (Or.inl h))
        · have := iq.1; omega
        · omega
      | step _ _ hr =>
        refine (ih hr).step ?_ mq
        simp only [NextTo] at next ⊢; omega
  refine ⟨T, ⟨?_, ?_, ?_, ?_⟩, ?_⟩
  · rintro ⟨x, y⟩ h
    rcases (memT x y).1 h with h | h
    · simp only [Rect]; omega
    · have := V.inside _ h
      simp only [Rect] at *; omega
  · rintro ⟨x, y⟩ h
    rcases (memT x y).1 h with h | h
    · simp only [Base, true_and]; omega
    · have := V.inside _ h
      simp only [Rect, Base, true_and] at *; omega
  · rintro ⟨u, v⟩ hq
    by_cases h1 : v = 1
    · exact covered_near_base hq.1 (Or.inl h1)
    by_cases h4 : v ≤ 4
    · have := hq.2.2.1
      refine covered_by ((memT u 3).2 (Or.inl ⟨hq.1, hq.2.1, rfl⟩)) u v ?_
      simp only at this; omega
    · simp only [Rect] at hq
      obtain ⟨⟨x, y⟩, hr, next⟩ := V.covered (u, v - 3) (by simp only [Rect]; omega)
      simp only [NextTo, Prod.mk.injEq] at next
      refine ⟨(x, y + 3), hr.imp ?_ ?_, by simp only [NextTo, Prod.mk.injEq]; omega⟩
      · simp only [Base, true_and]; omega
      · exact fun h => (memT _ _).2 (Or.inr (by rwa [add_sub_cancel_right]))
  · rintro ⟨x, y⟩ h
    rcases (memT x y).1 h with h | h
    · rw [h.2.2]; exact row x h.1 h.2.1
    · simpa using up _ (V.reached _ h) h
  · have h1 := Finset.card_union_le ((Finset.Icc 1 a).image (fun x => ((x, 3) : Point)))
      (S.image fun q => ((q.1, q.2 + 3) : Point))
    have h2 := Finset.card_image_le (s := Finset.Icc 1 a) (f := fun x => ((x, 3) : Point))
    have h3 := Finset.card_image_le (s := S) (f := fun q => ((q.1, q.2 + 3) : Point))
    rw [Int.card_Icc] at h2
    change ((_ ∪ _ : Finset Point).card : ℤ) ≤ _
    omega

theorem empty_corner (h : a ≤ 1 ∨ b ≤ 1) : Valid (Base True 0) (Rect 1 a b) ∅ := by
  refine ⟨by simp, by simp, ?_, by simp⟩
  rintro ⟨u, v⟩ hq
  simp only [Rect] at hq
  refine covered_near_base hq.1 ?_
  by_cases v = 1
  · tauto
  · exact Or.inr (Or.inl ⟨trivial, by omega⟩)

/-- The smallest corners: `h` stones in the last column. -/
theorem last_column {h : ℕ} (ha : a = 3 ∧ (h : ℤ) = b ∨ a = 2 ∧ (h : ℤ) = b - 1) (hb : 2 ≤ b)
    (hb3 : b ≤ 3) : Valid (Base True 0) (Rect 1 a b) (pile a 0 h) := by
  have reached : ∀ k : ℕ, k + 1 ≤ h → Reached (Base True 0) (pile a 0 h) (a, (k : ℤ) + 1) := by
    intro k hk
    induction k with
    | zero => exact reached_near_base (mem_pile.2 (by omega)) (by omega) (by omega)
    | succ k ih => exact reached_by (ih (by omega)) _ _ (mem_pile.2 (by omega)) (by omega)
  refine ⟨?_, ?_, ?_, ?_⟩
  · rintro ⟨x, y⟩ hq
    have := mem_pile.1 hq
    simp only [Rect]; omega
  · rintro ⟨x, y⟩ hq
    have := mem_pile.1 hq
    simp only [Base, true_and]; omega
  · rintro ⟨u, v⟩ hq
    simp only [Rect] at hq
    by_cases e : u = 1
    · exact covered_near_base hq.1 (Or.inr (Or.inl ⟨trivial, e⟩))
    by_cases e' : v ≤ h
    · exact covered_by (mem_pile.2 (show a = a ∧ 1 + 0 ≤ v ∧ v ≤ h + 0 by omega)) u v (by omega)
    · exact covered_by (mem_pile.2 (show a = a ∧ 1 + 0 ≤ (h : ℤ) ∧ (h : ℤ) ≤ h + 0 by omega)) u v
        (by omega)
  · rintro ⟨x, y⟩ hq
    obtain ⟨rfl, h1, h2⟩ := mem_pile.1 hq
    have := reached (y - 1).toNat (by omega)
    rwa [show (((y - 1).toNat : ℕ) : ℤ) + 1 = y by omega] at this

/-- The number of stones that a corner needs. With `m = a + 2` and `n = b + 2` it is the
number in the theorem, without the `a + b + 2` stones in the first full row and column. -/
def cornerBound (a b : ℤ) : ℤ :=
  if a % 3 = 1 ∧ b % 3 = 1 then ((a - 1) * (b - 1) + min (a - 1) (b - 1)) / 3
  else if a % 3 = 1 then (a - 1) * b / 3
  else if b % 3 = 1 then (b - 1) * a / 3
  else if a % 3 = 2 ∧ b % 3 = 2 then (a * b - 1) / 3
  else a * b / 3

theorem cornerBound_comm (a b : ℤ) : cornerBound a b = cornerBound b a := by
  unfold cornerBound
  rw [mul_comm (a - 1) (b - 1), min_comm (a - 1) (b - 1), mul_comm a b]
  split_ifs <;> first | rfl | omega

theorem cornerBound_row_eq (ha : 2 ≤ a) (hb : 4 ≤ b) (h : a % 3 = 1 → b % 3 = 1 ∧ b ≤ a) :
    cornerBound a (b - 3) + a ≤ cornerBound a b := by
  unfold cornerBound
  have e1 : (a - 1) * (b - 1) = a * b - a - b + 1 := by ring
  have e2 : (a - 1) * (b - 3 - 1) = a * b - 4 * a - b + 4 := by ring
  have e3 : (a - 1) * b = a * b - b := by ring
  have e4 : (a - 1) * (b - 3) = a * b - 3 * a - b + 3 := by ring
  have e5 : (b - 1) * a = a * b - a := by ring
  have e6 : (b - 3 - 1) * a = a * b - 4 * a := by ring
  have e7 : a * (b - 3) = a * b - 3 * a := by ring
  rw [e1, e2, e3, e4, e5, e6, e7]
  generalize a * b = z
  split_ifs <;> omega

theorem cornerBound_nonneg (ha : 1 ≤ a) (hb : 1 ≤ b) : 0 ≤ cornerBound a b := by
  unfold cornerBound
  have e1 : 0 ≤ (a - 1) * (b - 1) := mul_nonneg (by omega) (by omega)
  have e3 : 0 ≤ (a - 1) * b := mul_nonneg (by omega) (by omega)
  have e5 : 0 ≤ (b - 1) * a := mul_nonneg (by omega) (by omega)
  have e7 : 0 ≤ a * b := mul_nonneg (by omega) (by omega)
  have e8 : a % 3 = 2 → b % 3 = 2 → 1 ≤ a * b := fun _ _ => by nlinarith
  split_ifs <;> omega

/-- **Corners with as few stones as the lower bound allows.** -/
theorem exists_corner (k : ℕ) : ∀ (a b : ℤ), 1 ≤ a → 1 ≤ b → a + b ≤ k →
    ∃ S, Valid (Base True 0) (Rect 1 a b) S ∧ (S.card : ℤ) ≤ cornerBound a b := by
  induction k with
  | zero => intro a b _ _ _; omega
  | succ k ih =>
    have row : ∀ (a b : ℤ), 2 ≤ a → 4 ≤ b → a + b ≤ k + 1 → (a % 3 = 1 → b % 3 = 1 ∧ b ≤ a) →
        ∃ S, Valid (Base True 0) (Rect 1 a b) S ∧ (S.card : ℤ) ≤ cornerBound a b := by
      intro a b ha hb hab h
      obtain ⟨S, V, card⟩ := ih a (b - 3) (by omega) (by omega) (by omega)
      obtain ⟨T, VT, cardT⟩ := add_rows (by omega) (by omega) V
      have := cornerBound_row_eq ha hb h
      exact ⟨T, by rwa [sub_add_cancel] at VT, by omega⟩
    have turn : ∀ (a b : ℤ), (∃ S, Valid (Base True 0) (Rect 1 b a) S ∧
        (S.card : ℤ) ≤ cornerBound b a) →
        ∃ S, Valid (Base True 0) (Rect 1 a b) S ∧ (S.card : ℤ) ≤ cornerBound a b := by
      rintro a b ⟨S, V, card⟩
      obtain ⟨V', card'⟩ := exchange_rows_and_columns V
      exact ⟨_, V', by rw [card', cornerBound_comm]; exact card⟩
    intro a b ha hb hab
    push_cast at hab
    by_cases small : a ≤ 1 ∨ b ≤ 1
    · exact ⟨∅, empty_corner small, by simpa using cornerBound_nonneg ha hb⟩
    push_neg at small
    by_cases h1 : 4 ≤ b ∧ (a % 3 = 1 → b % 3 = 1 ∧ b ≤ a)
    · exact row a b (by omega) h1.1 hab h1.2
    by_cases h2 : 4 ≤ a ∧ (b % 3 = 1 → a % 3 = 1 ∧ a ≤ b)
    · exact turn a b (row b a (by omega) h2.1 (by omega) h2.2)
    have h3 : (a = 2 ∨ a = 3) ∧ (b = 2 ∨ b = 3) := by omega
    obtain ⟨rfl | rfl, rfl | rfl⟩ := h3
    · exact ⟨_, last_column (h := 1) (by omega) (by omega) (by omega), by rw [card_pile]; decide⟩
    · exact ⟨_, last_column (h := 2) (by omega) (by omega) (by omega), by rw [card_pile]; decide⟩
    · exact ⟨_, last_column (h := 2) (by omega) (by omega) (by omega), by rw [card_pile]; decide⟩
    · exact ⟨_, last_column (h := 3) (by omega) (by omega) (by omega), by rw [card_pile]; decide⟩

end GridDomination
