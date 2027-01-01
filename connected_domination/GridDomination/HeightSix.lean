import GridDomination.FullRow
import Mathlib.Order.Interval.Finset.Basic
import Mathlib.Data.Finset.Prod

/-!
# Four rows above a full row

The case `n = 6` of lemma B: above a full row 2 the other 4 rows need at least `m + 2` stones.
-/

namespace GridDomination

variable {m n : ℤ} {S T : Finset Point}

/-- The 4 points next to a point. -/
def neighbours (q : Point) : Finset Point :=
  {(q.1 + 1, q.2), (q.1 - 1, q.2), (q.1, q.2 + 1), (q.1, q.2 - 1)}

theorem mem_neighbours {q r : Point} : r ∈ neighbours q ↔ NextTo q r := by
  obtain ⟨x, y⟩ := q
  obtain ⟨u, v⟩ := r
  simp only [neighbours, NextTo, Finset.mem_insert, Finset.mem_singleton, Prod.mk.injEq]
  omega

/-- The points from row 2 up that are covered by the stones, also points outside the grid. -/
def coveredFromRow2 (S : Finset Point) : Finset Point :=
  (S.biUnion fun q => insert q (neighbours q)).filter fun r => 2 ≤ r.2

theorem mem_coveredFromRow2 {r : Point} :
    r ∈ coveredFromRow2 S ↔ (∃ q ∈ S, q = r ∨ NextTo q r) ∧ 2 ≤ r.2 := by
  simp only [coveredFromRow2, Finset.mem_filter, Finset.mem_biUnion, Finset.mem_insert,
    mem_neighbours, eq_comm]

/-- Every stone covers at most 3 new points from row 2 up, and a stone in row 1 covers only 1. -/
theorem card_coveredFromRow2 (inside : ∀ q ∈ S, 1 ≤ q.2)
    (V : ∀ q ∈ S, Reached (Base False 0) S q) (free : ∀ q ∈ S, ¬ Base False 0 q) :
    (coveredFromRow2 S).card + 2 * (S.filter fun q => q.2 = 1).card ≤ 3 * S.card := by
  refine reached_induction (P := fun T => (coveredFromRow2 T).card +
    2 * (T.filter fun q => q.2 = 1).card ≤ 3 * T.card) V free (by simp [coveredFromRow2]) ?_
  rintro T sub ⟨x, y⟩ hs hsT ⟨r, hr, next⟩ ih
  have hy := inside _ hs
  simp only at hy
  rw [Finset.card_insert_of_notMem hsT]
  by_cases h1 : y = 1
  · subst h1
    have c1 : coveredFromRow2 (insert (x, 1) T) ⊆ insert (x, 2) (coveredFromRow2 T) := by
      rintro ⟨u, v⟩ h
      obtain ⟨⟨q, hq, hn⟩, hv⟩ := mem_coveredFromRow2.1 h
      rcases Finset.mem_insert.1 hq with rfl | hq
      · refine Finset.mem_insert.2 (Or.inl ?_)
        simp only [NextTo, Prod.mk.injEq] at hn hv ⊢
        omega
      · exact Finset.mem_insert_of_mem (mem_coveredFromRow2.2 ⟨⟨q, hq, hn⟩, hv⟩)
    have c1 := (Finset.card_le_card c1).trans (Finset.card_insert_le _ _)
    have c2 : ((insert ((x, 1) : Point) T).filter fun q => q.2 = 1).card ≤
        (T.filter fun q => q.2 = 1).card + 1 := by
      rw [Finset.filter_insert, if_pos rfl]
      exact Finset.card_insert_le _ _
    omega
  · have hrT : r ∈ T := by
      refine hr.resolve_left ?_
      obtain ⟨u, v⟩ := r
      simp only [Base, NextTo, false_and, false_or] at next ⊢
      omega
    have c1 : coveredFromRow2 (insert (x, y) T) ⊆
        coveredFromRow2 T ∪ (neighbours (x, y)).erase r := by
      rintro ⟨u, v⟩ h
      obtain ⟨⟨q, hq, hn⟩, hv⟩ := mem_coveredFromRow2.1 h
      rcases Finset.mem_insert.1 hq with rfl | hq
      · rcases hn with e | hn
        · exact Finset.mem_union_left _ (mem_coveredFromRow2.2 ⟨⟨r, hrT, Or.inr (e ▸ next)⟩, hv⟩)
        · by_cases e : ((u, v) : Point) = r
          · exact Finset.mem_union_left _ (mem_coveredFromRow2.2 ⟨⟨r, hrT, Or.inl e.symm⟩, hv⟩)
          · exact Finset.mem_union_right _ (Finset.mem_erase.2 ⟨e, mem_neighbours.2 hn⟩)
      · exact Finset.mem_union_left _ (mem_coveredFromRow2.2 ⟨⟨q, hq, hn⟩, hv⟩)
    have c1 := (Finset.card_le_card c1).trans (Finset.card_union_le _ _)
    have c2 := Finset.card_erase_add_one (mem_neighbours.2 next.symm)
    have c3 : (neighbours (x, y)).card ≤ 4 := Finset.card_le_four
    have c4 : ((insert ((x, y) : Point) T).filter fun q => q.2 = 1) = T.filter fun q => q.2 = 1 := by
      rw [Finset.filter_insert, if_neg h1]
    rw [c4]
    omega

/-- Four rows above a full row need at least `m + 2` stones. -/
theorem four_rows (hm : 4 ≤ m) (V : Valid (Base False 0) (Rect 1 m 4) S) : m + 2 ≤ S.card := by
  have count := card_coveredFromRow2 (fun q hq => (V.inside q hq).2.2.1) V.reached V.not_base
  -- there is a stone in row 1
  have low : ∀ q, Reached (Base False 0) S q → q ∈ S → ∃ s ∈ S, s.2 = 1 := by
    intro q hq
    induction hq with
    | base hb => exact fun h => absurd hb (V.not_base _ h)
    | @step r q hr next hq ih =>
      intro _
      cases hr with
      | base hb =>
        refine ⟨q, hq, ?_⟩
        have := (V.inside q hq).2.2.1
        simp only [Base, NextTo, false_and, false_or] at hb next
        omega
      | step _ _ h => exact ih h
  have inS : ∀ u v, Rect 1 m 4 (u, v) → 2 ≤ v → ∃ q ∈ S, q = (u, v) ∨ NextTo q (u, v) := by
    intro u v h h2
    obtain ⟨⟨x, y⟩, hq | hq, next⟩ := V.covered _ h
    · simp only [Base, NextTo, false_and, false_or, Prod.mk.injEq] at hq next
      omega
    · exact ⟨_, hq, next⟩
  have row1 : 1 ≤ (S.filter fun q => q.2 = 1).card := by
    obtain ⟨q, hq, _⟩ := inS 1 4 (by simp only [Rect]; omega) (by omega)
    obtain ⟨s, hs, h⟩ := low q (V.reached q hq) hq
    exact Finset.card_pos.2 ⟨s, Finset.mem_filter.2 ⟨hs, h⟩⟩
  -- the stones that cover the 2 highest corners also cover a point outside the grid
  obtain ⟨⟨x, y⟩, hx, hx'⟩ : ∃ q ∈ coveredFromRow2 S, q.1 ≤ 2 ∧ (q.2 = 5 ∨ q.1 = 0) := by
    obtain ⟨⟨x, y⟩, hq, next⟩ := inS 1 4 (by simp only [Rect]; omega) (by omega)
    have iq := V.inside _ hq
    simp only [Rect, NextTo, Prod.mk.injEq] at iq next
    by_cases e : y = 4
    · have next' : NextTo (x, y) (x, 5) := by simp only [NextTo, true_and]; omega
      have high : (2 : ℤ) ≤ ((x, 5) : Point).2 := by norm_num
      refine ⟨(x, 5), mem_coveredFromRow2.2 ⟨⟨_, hq, Or.inr next'⟩, high⟩, ?_⟩
      simp only [true_or, and_true]; omega
    · have next' : NextTo (x, y) (0, y) := by simp only [NextTo, true_and]; omega
      have high : (2 : ℤ) ≤ ((0, y) : Point).2 := by simp only; omega
      refine ⟨(0, y), mem_coveredFromRow2.2 ⟨⟨_, hq, Or.inr next'⟩, high⟩, ?_⟩
      simp only [or_true, and_true]; omega
  obtain ⟨⟨u, v⟩, hu, hu'⟩ : ∃ q ∈ coveredFromRow2 S, m - 1 ≤ q.1 ∧ (q.2 = 5 ∨ q.1 = m + 1) := by
    obtain ⟨⟨x, y⟩, hq, next⟩ := inS m 4 (by simp only [Rect]; omega) (by omega)
    have iq := V.inside _ hq
    simp only [Rect, NextTo, Prod.mk.injEq] at iq next
    by_cases e : y = 4
    · have next' : NextTo (x, y) (x, 5) := by simp only [NextTo, true_and]; omega
      have high : (2 : ℤ) ≤ ((x, 5) : Point).2 := by norm_num
      refine ⟨(x, 5), mem_coveredFromRow2.2 ⟨⟨_, hq, Or.inr next'⟩, high⟩, ?_⟩
      simp only [true_or, and_true]; omega
    · have next' : NextTo (x, y) (m + 1, y) := by simp only [NextTo, true_and]; omega
      have high : (2 : ℤ) ≤ ((m + 1, y) : Point).2 := by simp only; omega
      refine ⟨(m + 1, y), mem_coveredFromRow2.2 ⟨⟨_, hq, Or.inr next'⟩, high⟩, ?_⟩
      simp only [or_true, and_true]; omega
  simp only at hx' hu'
  have sub : insert (x, y) (insert (u, v) (Finset.Icc 1 m ×ˢ Finset.Icc 2 4)) ⊆
      coveredFromRow2 S := by
    intro q hq
    rcases Finset.mem_insert.1 hq with rfl | hq
    · exact hx
    rcases Finset.mem_insert.1 hq with rfl | hq
    · exact hu
    obtain ⟨a, b⟩ := q
    simp only [Finset.mem_product, Finset.mem_Icc] at hq
    exact mem_coveredFromRow2.2 ⟨inS a b (by simp only [Rect]; omega) hq.2.1, hq.2.1⟩
  have card := Finset.card_le_card sub
  rw [Finset.card_insert_of_notMem, Finset.card_insert_of_notMem, Finset.card_product,
    Int.card_Icc, Int.card_Icc] at card
  · rw [show (4 + 1 - 2 : ℤ).toNat = 3 from rfl] at card
    omega
  · simp only [Finset.mem_product, Finset.mem_Icc]; omega
  · simp only [Finset.mem_insert, Finset.mem_product, Finset.mem_Icc, Prod.mk.injEq]; omega

end GridDomination
