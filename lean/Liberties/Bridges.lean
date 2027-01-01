import Liberties.LowestStones

/-!
# Bridges

Lemma 11 and 12 of COUNT_PROOF.md. The stones are one group that covers a board of `3 * w` columns of points
with the lowest number of stones. Then in each of the columns 3, 6, ..., `3 * w - 3` of the corners exactly
2 corners are touched, and the group crosses each of these columns in only one place.
-/

namespace Liberties

open Finset

variable {h n w : ℕ} {stones : Finset Point}

/-- In each of the columns 3, 6, ..., `3 * w - 3` of the corners exactly 2 corners are touched: the upper
and the lower corner of the points in some row `g`. -/
def TwoTouched (h w : ℕ) (stones : Finset Point) : Prop :=
  ∀ k, 0 < k → k < w → ∃ g, (1 ≤ g ∧ g ≤ h) ∧
    ∀ i ≤ h, untouched stones i (3 * k) = 1 ↔ i + 1 ≠ g ∧ i ≠ g

/-- If each of these columns has at least `h - 1` untouched corners, it has exactly 2 touched ones, next to
each other. -/
lemma IsGroup.twoTouched_of_many (G : IsGroup h (3 * w) stones) (C : Covers h (3 * w) stones)
    (many : ∀ k, 0 < k → k < w → h ≤ count (untouched stones) 0 (3 * k) (h + 1) 1 + 1) :
    TwoTouched h w stones := by
  intro k pos lt
  obtain ⟨g, hg, upper, lower⟩ := G.touched_pair_in_column C (c := 3 * k) (by omega)
  have count_le := (cornerRules G.on_board C).mirror.count_of_touched_pair (y := 3 * k) (by omega)
    upper lower
  rw [count_mirror] at count_le
  exact ⟨g, hg, fun i hi => count_le.2 (by have := many k pos lt; omega) i (by omega)⟩

/-- Lemma 11. -/
theorem IsGroup.twoTouched (G : IsGroup h (3 * w) stones) (C : Covers h (3 * w) stones)
    (hw : 2 ≤ w) (sides : h % 3 ≠ 0 ∨ 3 * w ≤ h) (lowest : #stones = (h + 1) * w) :
    TwoTouched h w stones ∨ h = 3 * w ∧ TwoTouched h w (Liberties.mirror stones) := by
  have R := cornerRules G.on_board C
  have corners_le := G.lemma_2
  rw [lowest] at corners_le
  by_cases regular : ∃ c < 3 * w + 1, Regular (untouched stones) (h + 1) c ∧ h % 3 = 0
  swap
  · left
    refine G.twoTouched_of_many C fun k pos lt => ?_
    have := R.all_but_one_column (w := w) (m := k) rfl lt.le fun one c hc H =>
      regular ⟨c, hc, H, by omega⟩
    linarith
  -- With a regular column the board is a square, and the rows have only 2 touched corners
  right
  obtain ⟨c, hc, regular, h3⟩ := regular
  obtain ⟨v, rfl⟩ : ∃ v, h = 3 * v := ⟨h / 3, by omega⟩
  have row (m : ℕ) (lt : m < v) :
      2 * v + w ≤ count (untouched stones) (3 * m) 0 1 (3 * w + 1) + 1 := by
    have := R.all_but_one_row (w := w) (m := m) rfl rfl lt.le hc regular
    linarith
  have square : v = w := by
    obtain ⟨g, hg, left, right⟩ := G.touched_pair_in_row C (r := 3 * 1) (by omega)
    have := (R.count_of_touched_pair (by omega) left right).1
    have := row 1 (by omega)
    omega
  subst square
  refine ⟨rfl, G.mirror.twoTouched_of_many C.mirror fun k pos lt => ?_⟩
  have := row k lt
  have e : count (untouched (Liberties.mirror stones)) 0 (3 * k) (3 * v + 1) 1 =
      count (untouched stones) (3 * k) 0 1 (3 * v + 1) := by
    rw [← count_mirror]
    simp only [untouched_mirror]
  omega

/-- If a group has stones inside and outside some area, then somewhere a stone inside it is next to a
stone outside it. -/
lemma IsGroup.exists_border (G : IsGroup h n stones) (area : Point → Prop) {s t : Point}
    (hs : s ∈ stones) (inside : area s) (ht : t ∈ stones) (outside : ¬ area t) :
    ∃ i j i' j', (i, j) ∈ stones ∧ (i', j') ∈ stones ∧ area (i, j) ∧ ¬ area (i', j') ∧
      NextTo (i, j) (i', j') := by
  classical
  obtain ⟨a, ha, b, hb, out, next⟩ := G.exists_next (filter_subset area stones)
    ⟨s, mem_filter.2 ⟨hs, inside⟩⟩ (fun e => outside (mem_filter.1 (e ▸ ht)).2)
  have ha := mem_filter.1 ha
  exact ⟨a.1, a.2, b.1, b.2, ha.1, hb, ha.2, fun H => out (mem_filter.2 ⟨hb, H⟩), next⟩

/-- What lemma 12 says about the columns of points around column `3 * k` of the corners. Columns `3 * k` and
`3 * k + 1` only have the 2 stones of the bridge, in row `g`. The columns at both sides of these have a stone
in every row that is at least 2 away from row `g`. -/
structure IsBridge (h : ℕ) (stones : Finset Point) (k g : ℕ) : Prop where
  on_board : 1 ≤ g ∧ g ≤ h
  at_left : ∀ i, (i, 3 * k) ∈ stones ↔ i = g
  at_right : ∀ i, (i, 3 * k + 1) ∈ stones ↔ i = g
  far_left : ∀ i j, j + 1 = 3 * k → 1 ≤ i → i ≤ h → i + 2 ≤ g ∨ g + 2 ≤ i → (i, j) ∈ stones
  far_right : ∀ i, 1 ≤ i → i ≤ h → i + 2 ≤ g ∨ g + 2 ≤ i → (i, 3 * k + 2) ∈ stones

/-- Lemma 12. -/
lemma IsGroup.exists_bridge (G : IsGroup h (3 * w) stones) (C : Covers h (3 * w) stones) (hh : 4 ≤ h)
    (two_touched : TwoTouched h w stones) {k : ℕ} (pos : 0 < k) (lt : k < w) :
    ∃ g, IsBridge h stones k g := by
  obtain ⟨g, hg, only⟩ := two_touched k pos lt
  have on {i j : ℕ} (H : (i, j) ∈ stones) := mem_board.1 (G.on_board H)
  have empty (i : ℕ) (hi : i ≠ g) : (i, 3 * k) ∉ stones ∧ (i, 3 * k + 1) ∉ stones := by
    by_cases out : 1 ≤ i ∧ i ≤ h
    swap
    · exact ⟨fun H => out (on H).1, fun H => out (on H).1⟩
    by_cases directly_above : i + 1 = g
    · -- The upper corner is untouched
      obtain ⟨m, rfl⟩ : ∃ m, i = m + 1 := ⟨i - 1, by omega⟩
      have := untouched_eq_one.1 ((only m (by omega)).2 (by omega))
      exact ⟨this.2.2.1, this.2.2.2⟩
    · have := untouched_eq_one.1 ((only i (by omega)).2 (by omega))
      exact ⟨this.1, this.2.1⟩
  have far_left (i j : ℕ) (hj : j + 1 = 3 * k) (h1 : 1 ≤ i) (hi : i ≤ h)
      (far : i + 2 ≤ g ∨ g + 2 ≤ i) : (i, j) ∈ stones := by
    obtain ⟨⟨a, b⟩, hq, next⟩ := C (i, 3 * k) (mem_board.2 (by simp; omega)) (empty i (by omega)).1
    simp only [NextTo] at next
    rcases next with ⟨rfl, e | e⟩ | ⟨rfl, e⟩
    · rw [← e] at hq; exact absurd hq (empty i (by omega)).2
    · obtain rfl : b = j := by omega
      exact hq
    · exact absurd hq (empty a (by omega)).1
  have far_right (i : ℕ) (h1 : 1 ≤ i) (hi : i ≤ h) (far : i + 2 ≤ g ∨ g + 2 ≤ i) :
      (i, 3 * k + 2) ∈ stones := by
    obtain ⟨⟨a, b⟩, hq, next⟩ :=
      C (i, 3 * k + 1) (mem_board.2 (by simp; omega)) (empty i (by omega)).2
    simp only [NextTo] at next
    rcases next with ⟨rfl, e | e⟩ | ⟨rfl, e⟩
    · rw [← e] at hq; exact hq
    · obtain rfl : b = 3 * k := by omega
      exact absurd hq (empty i (by omega)).1
    · exact absurd hq (empty a (by omega)).2
  -- The group has stones at both sides, so it crosses these columns in row `g`
  obtain ⟨r, hr⟩ : ∃ r, (1 ≤ r ∧ r ≤ h) ∧ (r + 2 ≤ g ∨ g + 2 ≤ r) := by
    by_cases g ≤ 2
    · exact ⟨h, by omega⟩
    · exact ⟨1, by omega⟩
  obtain ⟨i, j, i', j', stone, stone', inside, outside, next⟩ :=
    G.exists_border (fun q => q.2 ≤ 3 * k) (far_left r (3 * k - 1) (by omega) hr.1.1 hr.1.2 hr.2)
      (by simp) (far_right r hr.1.1 hr.1.2 hr.2) (by simp)
  simp only [NextTo] at inside outside next
  obtain ⟨rfl, rfl, rfl⟩ : i' = i ∧ j = 3 * k ∧ j' = 3 * k + 1 := by omega
  have e : i' = g := by
    by_contra ne
    exact (empty i' ne).1 stone
  subst e
  exact ⟨i', hg, fun i => ⟨fun H => by_contra fun ne => (empty i ne).1 H, fun e => e ▸ stone⟩,
    fun i => ⟨fun H => by_contra fun ne => (empty i ne).2 H, fun e => e ▸ stone'⟩, far_left, far_right⟩

end Liberties
