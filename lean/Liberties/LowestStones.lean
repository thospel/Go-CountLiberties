import Liberties.Mirror

/-!
# The lowest number of stones on every board

Part 5 of PROOF.md. The stones are always one group that covers the board.

The numbers `v` and `w` say how many whole threes fit in the height `h` and in the width `n`.
-/

namespace Liberties

open Finset

namespace CornerRules

variable {rows columns : ℕ} {u b : ℕ → ℕ → ℕ}

/-- Lemma 7 for `k` strips next to each other. -/
lemma strips (R : CornerRules rows columns u b)
    (not_regular : rows % 3 = 1 → ∀ c < columns, ¬ Regular u rows c) {j : ℕ} (k : ℕ)
    (hj : j + 3 * k ≤ columns) :
    count u 0 j rows (3 * k) ≤ rows * k + count b 0 j rows (3 * k) := by
  induction k with
  | zero => simp [count]
  | succ k ih =>
    rw [Nat.mul_succ, count_add_columns, count_add_columns, Nat.mul_succ]
    have := ih (by omega)
    have := R.strip (j := j + 3 * k) (by omega) fun one => not_regular one _ (by omega)
    -- The middle column is one of the 3 columns of the strip
    have : count b 0 (j + 3 * k) rows 3 = count b 0 (j + 3 * k) rows 1 +
        count b 0 (j + 3 * k + 1) rows 1 + count b 0 (j + 3 * k + 2) rows 1 := by
      rw [show 3 = 1 + 1 + 1 from rfl, count_add_columns, count_add_columns]
    omega

/-- Lemma 6 for `k` times 3 rows below each other. -/
lemma three_rows_times (R : CornerRules rows columns u b) {t : ℕ} (ht : 3 * t + 2 ≤ columns)
    (most : ∀ i < rows, ¬ StartsWithTriples u i (t + 1)) {i : ℕ} (k : ℕ) (hi : i + 3 * k ≤ rows) :
    count u i 0 (3 * k) (3 * t + 2) ≤ k * (3 * t + 2) + count b i 0 (3 * k) (3 * t + 2) := by
  induction k with
  | zero => simp [count]
  | succ k ih =>
    rw [Nat.mul_succ, count_add_rows, count_add_rows, Nat.succ_mul k]
    have := ih (by omega)
    have := R.three_rows (i := i + 3 * k) (by omega) ht
      (fun all => most _ (by omega) (all 0 (by omega)))
    have : count b (i + 3 * k) 0 3 (3 * t + 2) = count b (i + 3 * k) 0 1 (3 * t + 2) +
        count b (i + 3 * k + 1) 0 1 (3 * t + 2) + count b (i + 3 * k + 2) 0 1 (3 * t + 2) := by
      rw [show 3 = 1 + 1 + 1 from rfl, count_add_rows, count_add_rows]
    omega

/-- Both sides are 1 more than a multiple of 3: how many corners can be untouched. -/
lemma both_one_more (R : CornerRules rows columns u b) {v w : ℕ} (hv : rows = 3 * v + 2)
    (hw : columns = 3 * w + 2) :
    count u 0 0 rows columns ≤ 3 * v * w + 2 * v + 2 * w + 2 + count b 0 0 rows columns := by
  -- Row `y` starts with the most triples, and `t` is their number
  obtain ⟨t, ⟨y, hy, triples⟩, most⟩ : ∃ t, (∃ y < rows, StartsWithTriples u y t) ∧
      ∀ i < rows, ¬ StartsWithTriples u i (t + 1) := by
    classical
    have bound (t : ℕ) (H : ∃ y < rows, StartsWithTriples u y t) : t ≤ w := by
      obtain ⟨y, hy, triples⟩ := H
      exact R.triples_le hy hw triples
    have zero : ∃ y < rows, StartsWithTriples u y 0 := ⟨0, by omega, fun k hk => by omega⟩
    refine ⟨Nat.findGreatest (fun t => ∃ y < rows, StartsWithTriples u y t) w,
      Nat.findGreatest_spec (P := fun t => ∃ y < rows, StartsWithTriples u y t) (Nat.zero_le w) zero,
      fun i hi more => ?_⟩
    have := Nat.le_findGreatest (P := fun t => ∃ y < rows, StartsWithTriples u y t)
      (bound _ ⟨i, hi, more⟩) ⟨i, hi, more⟩
    omega
  have t_le := R.triples_le hy hw triples
  -- The 2 separate rows are `3 * a` and `3 * a + 1`
  obtain ⟨a, ha, near⟩ : ∃ a ≤ v, 3 * a = y ∨ 3 * a + 1 = y ∨ 3 * a + 2 = y :=
    ⟨y / 3, by omega, by omega⟩
  have two := R.two_rows hy (p := 3 * a) (by omega) (by omega) near triples
  have above := R.three_rows_times (t := t) (by omega) most (i := 0) a (by omega)
  have below := R.three_rows_times (t := t) (by omega) most (i := 0 + 3 * a + 2) (v - a) (by omega)
  have right := R.strips (j := 0 + (3 * t + 2)) (fun _ => by omega) (w - t) (by omega)
  have left (f : ℕ → ℕ → ℕ) : count f 0 0 rows (3 * t + 2) = count f 0 0 (3 * a) (3 * t + 2) +
      count f (0 + 3 * a) 0 2 (3 * t + 2) +
      count f (0 + 3 * a + 2) 0 (3 * (v - a)) (3 * t + 2) := by
    rw [show rows = 3 * a + 2 + 3 * (v - a) by omega, count_add_rows, count_add_rows, Nat.add_assoc 0]
  have all (f : ℕ → ℕ → ℕ) : count f 0 0 rows columns = count f 0 0 rows (3 * t + 2) +
      count f 0 (0 + (3 * t + 2)) rows (3 * (w - t)) := by
    rw [show columns = 3 * t + 2 + 3 * (w - t) by omega, count_add_columns]
  have left_u := left u
  have left_b := left b
  rw [all u, all b]
  simp only [Nat.zero_add] at *
  obtain ⟨a', rfl⟩ := Nat.exists_eq_add_of_le ha
  obtain ⟨t', rfl⟩ := Nat.exists_eq_add_of_le t_le
  simp only [Nat.add_sub_cancel_left] at *
  subst hv
  nlinarith

/-- `n` is a multiple of 3 and no column of corners is regular: how many corners can be untouched, with
column `3 * m` counted separately. Here `w` strips are left. -/
lemma all_but_one_column (R : CornerRules rows columns u b) {w m : ℕ} (hw : columns = 3 * w + 1)
    (hm : m ≤ w) (not_regular : rows % 3 = 1 → ∀ c < columns, ¬ Regular u rows c) :
    count u 0 0 rows columns ≤
      rows * w + count b 0 0 rows columns + count u 0 (3 * m) rows 1 := by
  have left := R.strips not_regular (j := 0) m (by omega)
  have right := R.strips not_regular (j := 3 * m + 1) (w - m) (by omega)
  have split (f : ℕ → ℕ → ℕ) : count f 0 0 rows columns = count f 0 0 rows (3 * m) +
      count f 0 (3 * m) rows 1 + count f 0 (3 * m + 1) rows (3 * (w - m)) := by
    rw [show columns = 3 * m + 1 + 3 * (w - m) by omega, count_add_columns, count_add_columns]
    simp only [Nat.zero_add]
  rw [split u, split b]
  obtain ⟨m', rfl⟩ := Nat.exists_eq_add_of_le hm
  simp only [Nat.add_sub_cancel_left] at *
  nlinarith

/-- `k` strips have `k * v` squares of 3x3 outside row `3 * m`. -/
lemma strips_and_row (R : CornerRules rows columns u b) {v m : ℕ} (hv : rows = 3 * v + 1)
    (hm : m ≤ v) {j : ℕ} (k : ℕ) (hj : j + 3 * k ≤ columns) :
    count u 0 j rows (3 * k) ≤ k * (3 * v) + count u (3 * m) j 1 (3 * k) := by
  induction k with
  | zero => simp [count]
  | succ k ih =>
    rw [Nat.mul_succ, count_add_columns, count_add_columns, Nat.succ_mul k]
    have := ih (by omega)
    have := R.squares_in_columns (j := j + 3 * k) (by omega) m 0 (by omega)
    have := R.squares_in_columns (j := j + 3 * k) (by omega) (v - m) (3 * m + 1) (by omega)
    have : count u 0 (j + 3 * k) rows 3 = count u 0 (j + 3 * k) (3 * m) 3 +
        count u (3 * m) (j + 3 * k) 1 3 +
          count u (3 * m + 1) (j + 3 * k) (3 * (v - m)) 3 := by
      rw [show rows = 3 * m + 1 + 3 * (v - m) by omega, count_add_rows, count_add_rows]
      simp only [Nat.zero_add]
    omega

/-- A column that can only be untouched in rows 0, 3, 6, ... has at most `v` untouched corners outside row
`3 * m`. -/
lemma separate_column (R : CornerRules rows columns u b) {v m j : ℕ} (hv : rows = 3 * v + 1)
    (hm : m ≤ v) (only : ∀ i < rows, i % 3 ≠ 0 → u i j = 0) :
    count u 0 j rows 1 ≤ v + count u (3 * m) j 1 1 := by
  have threes (i k : ℕ) (hi : i % 3 ≤ 1) (hk : i + 3 * k ≤ rows) : count u i j (3 * k) 1 ≤ k := by
    induction k with
    | zero => simp [count]
    | succ k ih =>
      rw [Nat.mul_succ, count_add_rows, count_3x1]
      have := ih (by omega)
      have := only (i + 3 * k)
      have := only (i + 3 * k + 1) (by omega)
      have := only (i + 3 * k + 2) (by omega)
      have := R.le_one (i + 3 * k) j
      have := R.le_one (i + 3 * k + 2) j
      omega
  have := threes 0 m (by omega) (by omega)
  have := threes (3 * m + 1) (v - m) (by omega) (by omega)
  rw [show rows = 3 * m + 1 + 3 * (v - m) by omega, count_add_rows, count_add_rows]
  simp only [Nat.zero_add] at *
  omega

/-- Both sides are a multiple of 3 and some column of corners is regular: how many corners can be
untouched, with row `3 * m` counted separately. -/
lemma all_but_one_row (R : CornerRules rows columns u b) {v w m c : ℕ} (hv : rows = 3 * v + 1)
    (hw : columns = 3 * w + 1) (hm : m ≤ v) (hc : c < columns) (regular : Regular u rows c) :
    count u 0 0 rows columns ≤ 3 * v * w + v + count u (3 * m) 0 1 columns := by
  -- The separate column `3 * a` is column `c` or is next to it
  obtain ⟨a, ha, near⟩ : ∃ a ≤ w, 3 * a = c ∨ 3 * a = c + 1 ∨ 3 * a + 1 = c :=
    ⟨(c + 1) / 3, by omega, by omega⟩
  have only (i : ℕ) (hi : i < rows) (hi' : i % 3 ≠ 0) : u i (3 * a) = 0 := by
    have here := regular i hi
    rw [if_neg hi'] at here
    -- The row directly above or directly below is untouched in column `c`
    rcases near with near | near | near
    · rw [near]; exact here
    · rw [near]
      rcases (by omega : i % 3 = 1 ∨ i % 3 = 2) with one | two
      · obtain ⟨r, rfl⟩ : ∃ r, i = r + 1 := ⟨i - 1, by omega⟩
        have := R.diagonal_down r c hi (by omega)
        have := regular r (by omega)
        rw [if_pos (by omega)] at this
        omega
      · have := R.diagonal_up i c (by omega) (by omega)
        have := regular (i + 1) (by omega)
        rw [if_pos (by omega)] at this
        omega
    · subst near
      rcases (by omega : i % 3 = 1 ∨ i % 3 = 2) with one | two
      · obtain ⟨r, rfl⟩ : ∃ r, i = r + 1 := ⟨i - 1, by omega⟩
        have := R.diagonal_up r (3 * a) hi (by omega)
        have := regular r (by omega)
        rw [if_pos (by omega)] at this
        omega
      · have := R.diagonal_down i (3 * a) (by omega) (by omega)
        have := regular (i + 1) (by omega)
        rw [if_pos (by omega)] at this
        omega
  have left := R.strips_and_row hv hm (j := 0) a (by omega)
  have separate := R.separate_column hv hm only
  have right := R.strips_and_row hv hm (j := 3 * a + 1) (w - a) (by omega)
  have split (i height : ℕ) : count u i 0 height columns = count u i 0 height (3 * a) +
      count u i (3 * a) height 1 + count u i (3 * a + 1) height (3 * (w - a)) := by
    rw [show columns = 3 * a + 1 + 3 * (w - a) by omega, count_add_columns, count_add_columns]
    simp only [Nat.zero_add]
  rw [split, split]
  obtain ⟨a', rfl⟩ := Nat.exists_eq_add_of_le ha
  simp only [Nat.add_sub_cancel_left] at *
  nlinarith

/-- If a row of corners is not completely untouched, 2 touched corners in it are next to each other. -/
lemma exists_touched_pair (R : CornerRules rows columns u b) {y j : ℕ} (hy : y < rows)
    (two_le : 2 ≤ columns) (hj : j < columns) (touched : u y j ≠ 1) :
    ∃ g, (1 ≤ g ∧ g < columns) ∧ u y (g - 1) = 0 ∧ u y g = 0 := by
  have le := R.le_one y
  have := le j
  by_cases next : j + 1 < columns ∧ u y (j + 1) ≠ 1
  · have := le (j + 1)
    exact ⟨j + 1, by omega, by rw [Nat.add_sub_cancel]; omega, by omega⟩
  have : j ≠ 0 := by
    rintro rfl
    have := R.no_single_at_left y hy two_le
    rw [Nat.zero_add] at next
    omega
  obtain ⟨i, rfl⟩ : ∃ i, j = i + 1 := ⟨j - 1, by omega⟩
  refine ⟨i + 1, by omega, ?_, by omega⟩
  rw [Nat.add_sub_cancel]
  have := le i
  by_contra one
  by_cases last : i + 2 = columns
  · exact touched (R.no_single_at_right y i hy last (by omega))
  · exact touched (R.no_single_in_row y i hy (by omega) (by omega) (by
      by_contra H
      exact next ⟨by omega, H⟩))

/-- A row with 2 touched corners next to each other has at most `columns - 2` untouched ones. If it has
that many, all other corners in it are untouched. -/
lemma count_of_touched_pair (R : CornerRules rows columns u b) {y g : ℕ} (hg : 1 ≤ g ∧ g < columns)
    (left : u y (g - 1) = 0) (right : u y g = 0) : count u y 0 1 columns + 2 ≤ columns ∧
      (columns ≤ count u y 0 1 columns + 2 → ∀ j < columns, u y j = 1 ↔ j + 1 ≠ g ∧ j ≠ g) := by
  obtain ⟨touched, touched_eq⟩ : ∃ touched, touched = (range columns).filter fun j => ¬ u y j = 1 :=
    ⟨_, rfl⟩
  have mem (j : ℕ) : j ∈ touched ↔ j < columns ∧ u y j ≠ 1 := by simp [touched_eq]
  have total : count u y 0 1 columns + #touched = columns := by
    have : count u y 0 1 columns = #((range columns).filter fun j => u y j = 1) := by
      rw [count_one_row, card_filter]
      refine sum_congr rfl fun j _ => ?_
      have := R.le_one y j
      rw [Nat.zero_add]
      split_ifs <;> omega
    rw [this, touched_eq, card_filter_add_card_filter_not, card_range]
  have pair : ({g - 1, g} : Finset ℕ) ⊆ touched := fun k hk => by
    rcases mem_insert.1 hk with rfl | hk
    · exact (mem _).2 (by omega)
    · rw [mem_singleton.1 hk]; exact (mem _).2 (by omega)
  have two : #({g - 1, g} : Finset ℕ) = 2 := card_pair (by omega)
  have := card_le_card pair
  refine ⟨by omega, fun many j hj => ?_⟩
  have := mem j
  rw [← eq_of_subset_of_card_le pair (by omega), mem_insert, mem_singleton] at this
  have := R.le_one y j
  omega

end CornerRules

variable {h n : ℕ} {stones : Finset Point}

/-! ### No side is a multiple of 3, and `n` is 2 more than a multiple of 3 -/

theorem IsGroup.stones_two_more (G : IsGroup h n stones) (C : Covers h n stones) {w : ℕ}
    (hh : h % 3 ≠ 0) (hn : n = 3 * w + 2) : (h + 1) * (w + 1) ≤ #stones + 1 := by
  have corners_le := G.lemma_2
  have strips := (cornerRules G.on_board C).strips (fun _ => by omega) (j := 0) (w + 1) (by omega)
  rw [show n + 1 = 3 * (w + 1) by omega] at corners_le
  nlinarith

/-! ### `n` is a multiple of 3, and if `h` is one too, `n ≤ h` -/

/-- Lemma 9 for rows: every row of corners inside the board has 2 touched corners next to each
other. -/
theorem IsGroup.touched_pair_in_row (G : IsGroup h n stones) (C : Covers h n stones) {r : ℕ}
    (hr : 0 < r ∧ r < h) : ∃ g, (1 ≤ g ∧ g ≤ n) ∧
      untouched stones r (g - 1) = 0 ∧ untouched stones r g = 0 := by
  have R := cornerRules G.on_board C
  have one_le : 1 ≤ n := by
    obtain ⟨s, hs⟩ := G.nonempty
    have := mem_board.1 (G.on_board hs)
    omega
  suffices ∃ j < n + 1, untouched stones r j ≠ 1 by
    obtain ⟨j, hj, touched⟩ := this
    obtain ⟨g, hg, pair⟩ := R.exists_touched_pair (by omega) (by omega) hj touched
    exact ⟨g, by omega, pair⟩
  by_contra! full
  -- The points directly above and below this row are empty
  have empty {p : Point} (hp : p ∈ stones) : p.1 ≠ r ∧ p.1 ≠ r + 1 := by
    obtain ⟨i, j⟩ := p
    have := mem_board.1 (G.on_board hp)
    have := untouched_eq_one.1 (full j (by simp only at this; omega))
    constructor <;> rintro rfl <;> tauto
  -- So the group is completely at one side of it
  obtain ⟨s, hs⟩ := G.nonempty
  have one_side (p : Point) (hp : p ∈ stones) : p.1 < r ↔ s.1 < r := by
    have way := G.connected s hs p hp
    clear hp
    suffices p ∈ stones ∧ (p.1 < r ↔ s.1 < r) from this.2
    induction way with
    | refl => exact ⟨hs, .rfl⟩
    | tail _ step ih =>
      refine ⟨step.1, ?_⟩
      have := empty ih.1
      have := empty step.1
      have next := step.2
      unfold NextTo at next
      rw [← ih.2]
      omega
  -- The next row of corners at the other side is then untouched too
  by_cases above : s.1 < r
  · have : untouched stones (r + 1) 1 = 1 := by
      rw [untouched_eq_one]
      refine ⟨?_, ?_, ?_, ?_⟩ <;> intro H <;> have := (one_side _ H).2 above <;>
        simp only at this <;> omega
    have := R.diagonal_down r 0 (by omega) (by omega)
    have := full 0 (by omega)
    simp only [Nat.zero_add] at *
    omega
  · obtain ⟨q, rfl⟩ : ∃ q, r = q + 1 := ⟨r - 1, by omega⟩
    have : untouched stones q 0 = 1 := by
      rw [untouched_eq_one]
      refine ⟨?_, ?_, ?_, ?_⟩ <;> intro H <;> have := empty H <;>
        have := mt (one_side _ H).1 above <;> simp only at * <;> omega
    have := R.diagonal_down q 0 (by omega) (by omega)
    have := full 1 (by omega)
    simp only [Nat.zero_add] at *
    omega

/-- Lemma 9 for columns. -/
theorem IsGroup.touched_pair_in_column (G : IsGroup h n stones) (C : Covers h n stones) {c : ℕ}
    (hc : 0 < c ∧ c < n) : ∃ g, (1 ≤ g ∧ g ≤ h) ∧
      untouched stones (g - 1) c = 0 ∧ untouched stones g c = 0 := by
  have := G.mirror.touched_pair_in_row C.mirror hc
  simpa only [untouched_mirror] using this

theorem IsGroup.stones_multiple (G : IsGroup h n stones) (C : Covers h n stones) {w : ℕ}
    (hn : n = 3 * w) (two_le : 2 ≤ w) (sides : h % 3 ≠ 0 ∨ n ≤ h) : (h + 1) * w ≤ #stones := by
  have R := cornerRules G.on_board C
  have corners_le := G.lemma_2
  by_cases regular : ∃ c < n + 1, Regular (untouched stones) (h + 1) c ∧ h % 3 = 0
  · -- Row 3 separately
    obtain ⟨c, hc, regular, h3⟩ := regular
    obtain ⟨v, hv⟩ : ∃ v, h = 3 * v := ⟨h / 3, by omega⟩
    have all := R.all_but_one_row (v := v) (w := w) (m := 1) (by omega) (by omega) (by omega) hc regular
    obtain ⟨g, hg, left, right⟩ := G.touched_pair_in_row C (r := 3 * 1) (by omega)
    have row_3 := (R.count_of_touched_pair (by omega) left right).1
    have w_le : w ≤ v := by omega
    subst hv hn
    nlinarith
  · -- Column 3 separately
    have all := R.all_but_one_column (w := w) (m := 1) (by omega) (by omega)
      fun one c hc H => regular ⟨c, hc, H, by omega⟩
    obtain ⟨g, hg, left, right⟩ := G.touched_pair_in_column C (c := 3 * 1) (by omega)
    have column_3 := (R.mirror.count_of_touched_pair (by omega) left right).1
    rw [count_mirror] at column_3
    subst hn
    nlinarith

/-! ### Both sides are 1 more than a multiple of 3 -/

theorem IsGroup.stones_both_one_more (G : IsGroup h n stones) (C : Covers h n stones) {v w : ℕ}
    (hh : h = 3 * v + 1) (hn : n = 3 * w + 1) : 3 * v * w + 2 * v + 2 * w ≤ #stones := by
  have corners_le := G.lemma_2
  have := (cornerRules G.on_board C).both_one_more (v := v) (w := w) (by omega) (by omega)
  subst hh hn
  nlinarith

end Liberties
