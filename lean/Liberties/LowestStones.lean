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
lemma strips (R : CornerRules rows columns u b) (height : rows % 3 ≠ 1) {j : ℕ} (k : ℕ)
    (hj : j + 3 * k ≤ columns) :
    count u 0 j rows (3 * k) ≤ rows * k + count b 0 j rows (3 * k) := by
  induction k with
  | zero => simp [count]
  | succ k ih =>
    rw [Nat.mul_succ, count_add_columns, count_add_columns, Nat.mul_succ]
    have := ih (by omega)
    have := R.strip (j := j + 3 * k) (by omega) height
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
  have right := R.strips (j := 0 + (3 * t + 2)) (by omega) (w - t) (by omega)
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

/-- Row `y` is regular: exactly columns 0, 3, 6, ... are untouched. -/
def Regular (u : ℕ → ℕ → ℕ) (columns y : ℕ) : Prop :=
  ∀ j < columns, u y j = if j % 3 = 0 then 1 else 0

/-- If 3 rows of `3 * w + 1` corners are not around a regular row, they have at most `3 * w + 1`
untouched corners. -/
lemma three_rows_not_regular (R : CornerRules rows columns u b) {i w : ℕ} (hi : i + 2 < rows)
    (hw : columns = 3 * w + 1) (not_regular : ¬ Regular u columns (i + 1)) :
    count u i 0 3 columns ≤ 3 * w + 1 := by
  by_contra! many
  -- Take column `3 * k` apart: it has at least 2 untouched corners
  have two (k : ℕ) (hk : k ≤ w) : 2 ≤ u i (3 * k) + u (i + 1) (3 * k) + u (i + 2) (3 * k) := by
    have := R.squares_in_rows hi k 0 (by omega)
    have := R.squares_in_rows hi (w - k) (0 + 3 * k + 1) (by omega)
    rw [show columns = 3 * k + 1 + 3 * (w - k) by omega, count_add_columns, count_add_columns,
      count_3x1] at many
    simp only [Nat.zero_add] at *
    omega
  have middle (k : ℕ) (hk : k ≤ w) : u (i + 1) (3 * k) = 1 ∧
      (u i (3 * k) = 1 ∨ u (i + 2) (3 * k) = 1) := by
    have := two k hk
    have := R.le_one i (3 * k)
    have := R.le_one (i + 1) (3 * k)
    have := R.le_one (i + 2) (3 * k)
    have := R.no_single_in_column i (3 * k) hi (by omega)
    omega
  refine not_regular fun j hj => ?_
  obtain ⟨k, rfl | rfl | rfl⟩ : ∃ k, j = 3 * k ∨ j = 3 * k + 1 ∨ j = 3 * k + 2 :=
    ⟨j / 3, by omega⟩
  · rw [if_pos (by omega)]; exact (middle k (by omega)).1
  · rw [if_neg (by omega)]
    have := (middle k (by omega)).2
    have := R.diagonal_down i (3 * k) (by omega) (by omega)
    have := R.diagonal_up (i + 1) (3 * k) (by omega) (by omega)
    simp only [Nat.add_assoc, Nat.reduceAdd] at *
    omega
  · rw [if_neg (by omega)]
    have := (middle (k + 1) (by omega)).2
    have := R.diagonal_up i (3 * k + 2) (by omega) (by omega)
    have := R.diagonal_down (i + 1) (3 * k + 2) (by omega) (by omega)
    simp only [Nat.mul_add, Nat.add_assoc, Nat.reduceAdd, Nat.mul_one] at *
    omega

/-- There is no regular row: `k` times 3 rows. -/
lemma times_not_regular (R : CornerRules rows columns u b) {w : ℕ} (hw : columns = 3 * w + 1)
    (not_regular : ∀ y < rows, ¬ Regular u columns y) {i : ℕ} (k : ℕ) (hi : i + 3 * k ≤ rows) :
    count u i 0 (3 * k) columns ≤ k * (3 * w + 1) := by
  induction k with
  | zero => simp [count]
  | succ k ih =>
    rw [Nat.mul_succ, count_add_rows, Nat.succ_mul k]
    have := ih (by omega)
    have := R.three_rows_not_regular (i := i + 3 * k) (by omega) hw (not_regular _ (by omega))
    omega

/-- `k` times 3 rows consist of column 3 and of `k * w` squares of 3x3. -/
lemma times_column_3 (R : CornerRules rows columns u b) {w : ℕ} (hw : columns = 3 * w + 1)
    (one_le : 1 ≤ w) {i : ℕ} (k : ℕ) (hi : i + 3 * k ≤ rows) :
    count u i 0 (3 * k) columns ≤ k * (3 * w) + count u i 3 (3 * k) 1 := by
  induction k with
  | zero => simp [count]
  | succ k ih =>
    rw [Nat.mul_succ, count_add_rows, count_add_rows, Nat.succ_mul k]
    have := ih (by omega)
    have := R.squares_in_rows (i := i + 3 * k) (by omega) 1 0 (by omega)
    have := R.squares_in_rows (i := i + 3 * k) (by omega) (w - 1) (0 + 3 + 1) (by omega)
    have : count u (i + 3 * k) 0 3 columns = count u (i + 3 * k) 0 3 3 +
        count u (i + 3 * k) (0 + 3) 3 1 + count u (i + 3 * k) (0 + 3 + 1) 3 (3 * (w - 1)) := by
      rw [show columns = 3 + 1 + 3 * (w - 1) by omega, count_add_columns, count_add_columns]
    simp only [Nat.zero_add, Nat.mul_one, Nat.reduceAdd] at *
    omega

/-- A row where only columns 0, 3, 6, ... can be untouched has at most `w` untouched corners
outside column 3. -/
lemma separate_row (R : CornerRules rows columns u b) {w y : ℕ} (hw : columns = 3 * w + 1)
    (one_le : 1 ≤ w) (only : ∀ j < columns, j % 3 ≠ 0 → u y j = 0) :
    count u y 0 1 columns ≤ w + count u y 3 1 1 := by
  have triples (j k : ℕ) (hj : j % 3 = 1) (hk : j + 3 * k ≤ columns) : count u y j 1 (3 * k) ≤ k := by
    induction k with
    | zero => simp [count]
    | succ k ih =>
      rw [Nat.mul_succ, count_add_columns, count_1x3]
      have := ih (by omega)
      have := only (j + 3 * k) (by omega) (by omega)
      have := only (j + 3 * k + 1) (by omega) (by omega)
      have := R.le_one y (j + 3 * k + 2)
      omega
  have := triples (0 + 3 + 1) (w - 1) rfl (by omega)
  rw [show columns = 3 + 1 + 3 * (w - 1) by omega, count_add_columns, count_add_columns, count_1x3]
  have := only 1 (by omega) (by omega)
  have := only 2 (by omega) (by omega)
  have := R.le_one y 0
  simp only [Nat.zero_add] at *
  omega

/-- Both sides are a multiple of 3: how many corners can be untouched. -/
lemma both_multiple (R : CornerRules rows columns u b) {v w : ℕ} (hv : rows = 3 * v + 1)
    (hw : columns = 3 * w + 1) (two_le : 2 ≤ v) (v_le : v ≤ w)
    (row_3 : count u 3 0 1 columns < columns) (column_3 : count u 0 3 rows 1 < rows) :
    count u 0 0 rows columns ≤ 3 * v * w + v + 3 * w := by
  have split (a : ℕ) (ha : a ≤ v) (j width : ℕ) : count u 0 j rows width =
      count u 0 j (3 * a) width + count u (3 * a) j 1 width +
        count u (3 * a + 1) j (3 * (v - a)) width := by
    rw [show rows = 3 * a + 1 + 3 * (v - a) by omega, count_add_rows, count_add_rows]
    simp only [Nat.zero_add]
  by_cases regular : ∃ y < rows, Regular u columns y
  · obtain ⟨y, hy, regular⟩ := regular
    -- The separate row `3 * a` is row `y` or is next to it
    obtain ⟨a, ha, near⟩ : ∃ a ≤ v, 3 * a = y ∨ 3 * a + 1 = y ∨ 3 * a = y + 1 :=
      ⟨(y + 1) / 3, by omega, by omega⟩
    have only (j : ℕ) (hj : j < columns) (hj' : j % 3 ≠ 0) : u (3 * a) j = 0 := by
      have left := regular (j - 1) (by omega)
      have right := regular (j + 1)
      have own := regular j hj
      rw [if_neg hj'] at own
      have : j % 3 = 1 ∨ j % 3 = 2 := by omega
      obtain ⟨i, rfl⟩ : ∃ i, j = i + 1 := ⟨j - 1, by omega⟩
      rcases near with rfl | rfl | near
      · exact own
      · rcases this with one | two
        · have := R.diagonal_up (3 * a) i (by omega) (by omega)
          rw [Nat.add_sub_cancel, if_pos (by omega)] at left
          omega
        · have := R.diagonal_down (3 * a) (i + 1) (by omega) (by omega)
          rw [if_pos (by omega)] at right
          have := right (by omega)
          omega
      · rw [near]
        rcases this with one | two
        · have := R.diagonal_down y i (by omega) (by omega)
          rw [Nat.add_sub_cancel, if_pos (by omega)] at left
          omega
        · have := R.diagonal_up y (i + 1) (by omega) (by omega)
          rw [if_pos (by omega)] at right
          have := right (by omega)
          omega
    have above := R.times_column_3 hw (by omega) (i := 0) a (by omega)
    have separate := R.separate_row hw (by omega) only
    have below := R.times_column_3 hw (by omega) (i := 3 * a + 1) (v - a) (by omega)
    rw [split a ha] at column_3 ⊢
    obtain ⟨a', rfl⟩ := Nat.exists_eq_add_of_le ha
    simp only [Nat.add_sub_cancel_left] at *
    nlinarith
  · push_neg at regular
    have above := R.times_not_regular hw regular (i := 0) 1 (by omega)
    have below := R.times_not_regular hw regular (i := 3 * 1 + 1) (v - 1) (by omega)
    rw [split 1 (by omega)]
    obtain ⟨v', rfl⟩ := Nat.exists_eq_add_of_le (show 1 ≤ v by omega)
    simp only [Nat.add_sub_cancel_left, Nat.mul_one] at *
    nlinarith

end CornerRules

variable {h n : ℕ} {stones : Finset Point}

/-! ### No side is a multiple of 3, and `n` is 2 more than a multiple of 3 -/

theorem IsGroup.stones_two_more (G : IsGroup h n stones) (C : Covers h n stones) {w : ℕ}
    (hh : h % 3 ≠ 0) (hn : n = 3 * w + 2) : (h + 1) * (w + 1) ≤ #stones + 1 := by
  have corners_le := G.lemma_2
  have strips := (cornerRules G.on_board C).strips (by omega) (j := 0) (w + 1) (by omega)
  rw [show n + 1 = 3 * (w + 1) by omega] at corners_le
  nlinarith

/-! ### Only `n` is a multiple of 3 -/

/-- Push column `c + 1` against column `c`. All columns after these move along. -/
def push (c : ℕ) (p : Point) : Point := (p.1, if p.2 ≤ c then p.2 else p.2 - 1)

lemma NextTo.push {p q : Point} (H : NextTo p q) (c : ℕ) (hp : 1 ≤ p.2) (hq : 1 ≤ q.2) :
    push c p = push c q ∨ NextTo (push c p) (push c q) := by
  obtain ⟨i, j⟩ := p
  obtain ⟨i', j'⟩ := q
  simp only [Liberties.push, NextTo, Prod.mk.injEq] at *
  split_ifs <;> omega

lemma IsGroup.push (G : IsGroup h (n + 1) stones) {c : ℕ} (one_le : 1 ≤ c) (hc : c ≤ n) :
    IsGroup h n (stones.image (push c)) where
  nonempty := G.nonempty.image _
  on_board := by
    intro p hp
    obtain ⟨q, hq, rfl⟩ := mem_image.1 hp
    have := mem_board.1 (G.on_board hq)
    simp only [mem_board, Liberties.push]
    split_ifs <;> omega
  connected := by
    intro p' hp' q' hq'
    obtain ⟨p, hp, rfl⟩ := mem_image.1 hp'
    obtain ⟨q, hq, rfl⟩ := mem_image.1 hq'
    have way := G.connected p hp q hq
    clear hq hq'
    have column {s : Point} (hs : s ∈ stones) : 1 ≤ s.2 := (mem_board.1 (G.on_board hs)).2.1
    suffices q ∈ stones ∧ Relation.ReflTransGen (Step (stones.image (Liberties.push c)))
        (Liberties.push c p) (Liberties.push c q) from this.2
    induction way with
    | refl => exact ⟨hp, .refl⟩
    | tail _ step ih =>
      refine ⟨step.1, ?_⟩
      rcases step.2.push c (column ih.1) (column step.1) with same | next
      · exact same ▸ ih.2
      · exact ih.2.tail ⟨mem_image_of_mem _ step.1, next⟩

lemma Covers.push (C : Covers h (n + 1) stones) (on_board : stones ⊆ board h (n + 1)) (c : ℕ) :
    Covers h n (stones.image (push c)) := by
  intro ⟨i, j⟩ hp empty
  have hp := mem_board.1 hp
  have not_from {q : Point} (hq : q ∈ stones) : Liberties.push c q ≠ (i, j) :=
    fun e => empty (e ▸ mem_image_of_mem _ hq)
  -- The point that `(i, j)` comes from. For the new column this is the left one of 2 points
  obtain ⟨j', hj', from_j'⟩ : ∃ j', (1 ≤ j' ∧ j' ≤ n + 1) ∧ j' = if j ≤ c then j else j + 1 := by
    refine ⟨_, ?_, rfl⟩
    simp only at hp
    split_ifs <;> omega
  have pushed : Liberties.push c (i, j') = (i, j) := by
    simp only [Liberties.push, Prod.mk.injEq, true_and]
    split_ifs at * <;> omega
  obtain ⟨q, hq, next⟩ := C (i, j') (mem_board.2 ⟨hp.1, hj'⟩) (fun H => not_from H pushed)
  refine ⟨_, mem_image_of_mem _ hq, ?_⟩
  have next_or_same := next.push c hj'.1 (mem_board.1 (on_board hq)).2.1
  rw [pushed] at next_or_same
  exact next_or_same.resolve_left (Ne.symm (not_from hq))

/-- A group that covers a board of at least 6 columns has 2 stones next to each other in a row. -/
lemma IsGroup.exists_pair (G : IsGroup h n stones) (C : Covers h n stones) (one_le : 1 ≤ h)
    (six_le : 6 ≤ n) : ∃ i c, (i, c) ∈ stones ∧ (i, c + 1) ∈ stones := by
  by_contra! none
  obtain ⟨s, hs⟩ := G.nonempty
  -- Then all stones are in the same column
  have same (p : Point) (hp : p ∈ stones) : p.2 = s.2 := by
    have way := G.connected s hs p hp
    clear hp
    suffices p ∈ stones ∧ p.2 = s.2 from this.2
    induction way with
    | refl => exact ⟨hs, rfl⟩
    | @tail q r _ step ih =>
      refine ⟨step.1, ?_⟩
      obtain ⟨i, j⟩ := q
      obtain ⟨i', j'⟩ := r
      rcases step.2 with ⟨rfl, e | e⟩ | ⟨e, -⟩
      · simp only at e; subst e
        exact absurd step.1 (none _ _ ih.1)
      · simp only at e; subst e
        exact absurd ih.1 (none _ _ step.1)
      · exact e.symm.trans ih.2
  have reached (j : ℕ) (hj : 1 ≤ j ∧ j ≤ n) : j ≤ s.2 + 1 ∧ s.2 ≤ j + 1 := by
    by_cases stone : (1, j) ∈ stones
    · have := same _ stone
      simp only at this
      omega
    · obtain ⟨q, hq, next⟩ := C (1, j) (mem_board.2 ⟨⟨le_rfl, one_le⟩, hj⟩) stone
      have := same q hq
      simp only [NextTo] at next
      omega
  have := reached 1 (by omega)
  have := reached n (by omega)
  omega

theorem IsGroup.stones_one_multiple (G : IsGroup h n stones) (C : Covers h n stones) {w : ℕ}
    (hh : h % 3 ≠ 0) (hn : n = 3 * w) (two_le : 2 ≤ w) : (h + 1) * w ≤ #stones := by
  obtain ⟨m, rfl⟩ : ∃ m, n = m + 1 := ⟨n - 1, by omega⟩
  obtain ⟨i, c, left, right⟩ := G.exists_pair C (by omega) (by omega)
  have hl := mem_board.1 (G.on_board left)
  have hr := mem_board.1 (G.on_board right)
  simp only at hl hr
  have smaller := (G.push hl.2.1 (by omega)).stones_two_more (C.push G.on_board c) hh
    (w := w - 1) (by omega)
  rw [Nat.sub_add_cancel (by omega)] at smaller
  -- The 2 stones next to each other become one
  have fewer : #(stones.image (Liberties.push c)) < #stones := by
    refine lt_of_le_of_ne card_image_le fun e => ?_
    have := card_image_iff.1 e left right (by simp [Liberties.push])
    simp at this
  omega

/-! ### Both sides are 1 more than a multiple of 3 -/

theorem IsGroup.stones_both_one_more (G : IsGroup h n stones) (C : Covers h n stones) {v w : ℕ}
    (hh : h = 3 * v + 1) (hn : n = 3 * w + 1) : 3 * v * w + 2 * v + 2 * w ≤ #stones := by
  have corners_le := G.lemma_2
  have := (cornerRules G.on_board C).both_one_more (v := v) (w := w) (by omega) (by omega)
  subst hh hn
  nlinarith

/-! ### Both sides are a multiple of 3 -/

/-- Inside the board no complete row of corners is untouched. -/
lemma IsGroup.row_not_untouched (G : IsGroup h n stones) (C : Covers h n stones) {r : ℕ}
    (one_le : 1 ≤ n) (hr : 0 < r ∧ r < h) : count (untouched stones) r 0 1 (n + 1) < n + 1 := by
  have R := cornerRules G.on_board C
  by_contra! many
  have full (j : ℕ) (hj : j < n + 1) : untouched stones r j = 1 := by
    by_contra not_one
    have := R.le_one r j
    have : ∑ k ∈ range (n + 1), untouched stones r k < n + 1 := by
      simpa using sum_lt_sum (g := fun _ => 1) (fun k _ => R.le_one r k)
        ⟨j, mem_range.2 hj, by show _ < 1; omega⟩
    rw [count_one_row] at many
    simp only [Nat.zero_add] at many
    omega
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

theorem IsGroup.stones_both_multiple (G : IsGroup h n stones) (C : Covers h n stones) {v w : ℕ}
    (hh : h = 3 * v) (hn : n = 3 * w) (two_le : 2 ≤ v) (v_le : v ≤ w) :
    3 * v * w + v ≤ #stones := by
  have corners_le := G.lemma_2
  have row_3 := G.row_not_untouched C (r := 3) (by omega) (by omega)
  have column_3 := G.mirror.row_not_untouched C.mirror (r := 3) (by omega) (by omega)
  have : count (untouched (Liberties.mirror stones)) 3 0 1 (h + 1) =
      count (untouched stones) 0 3 (h + 1) 1 := by
    simp only [count, untouched_mirror]
    exact sum_comm
  rw [this] at column_3
  have := (cornerRules G.on_board C).both_multiple (by omega) (by omega) two_le v_le row_3 column_3
  subst hh hn
  have key : 2 * (3 * v * w + v) ≤ 2 * #stones + 1 := by nlinarith
  omega

end Liberties
