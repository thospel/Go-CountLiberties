import Mathlib.Algebra.BigOperators.Intervals
import Mathlib.Algebra.Order.BigOperators.Group.Finset
import Mathlib.Tactic.Linarith
import Mathlib.Tactic.Ring
import Mathlib.Tactic.IntervalCases

/-!
# Where untouched corners can be

Lemma 4 to 8 of PROOF.md. A board has `rows` rows and `columns` columns of corners, both numbered
from 0. Only two facts about each corner matter here, and both are given as a number that is 0
or 1, so that adding the numbers counts them:

* `untouched i j` is 1 if no point around the corner in row `i` and column `j` has a stone;
* `block i j` is 1 if that corner is the centre of a block.
-/

namespace Liberties

open Finset

/-- The sum of `f` over the rectangle of `height` rows and `width` columns with upper left
corner `(i, j)`. -/
def count (f : ℕ → ℕ → ℕ) (i j height width : ℕ) : ℕ :=
  ∑ r ∈ range height, ∑ c ∈ range width, f (i + r) (j + c)

section count

variable (f : ℕ → ℕ → ℕ) (i j : ℕ)

lemma count_add_rows (a b width : ℕ) :
    count f i j (a + b) width = count f i j a width + count f (i + a) j b width := by
  simp only [count, sum_range_add, Nat.add_assoc]

lemma count_add_columns (height a b : ℕ) :
    count f i j height (a + b) = count f i j height a + count f i (j + a) height b := by
  simp only [count, sum_range_add, sum_add_distrib, Nat.add_assoc]

/-- Looking at the board in a mirror along the diagonal swaps rows and columns. -/
lemma count_mirror (height width : ℕ) :
    count (fun r c => f c r) j i width height = count f i j height width := by
  unfold count; exact sum_comm

lemma count_one_row (width : ℕ) : count f i j 1 width = ∑ c ∈ range width, f i (j + c) := by
  simp [count]

lemma count_1x3 : count f i j 1 3 = f i j + f i (j + 1) + f i (j + 2) := by
  simp [count, sum_range_succ]

lemma count_3x1 : count f i j 3 1 = f i j + f (i + 1) j + f (i + 2) j := by
  simp [count, sum_range_succ]

lemma count_2x2 : count f i j 2 2 =
    f i j + f i (j + 1) + (f (i + 1) j + f (i + 1) (j + 1)) := by
  simp [count, sum_range_succ]

lemma count_2x3 : count f i j 2 3 =
    f i j + f i (j + 1) + f i (j + 2) + (f (i + 1) j + f (i + 1) (j + 1) + f (i + 1) (j + 2)) := by
  simp [count, sum_range_succ]

lemma count_3x2 : count f i j 3 2 =
    f i j + f i (j + 1) + (f (i + 1) j + f (i + 1) (j + 1)) + (f (i + 2) j + f (i + 2) (j + 1)) := by
  simp [count, sum_range_succ]

lemma count_3x3 : count f i j 3 3 =
    f i j + f i (j + 1) + f i (j + 2) + (f (i + 1) j + f (i + 1) (j + 1) + f (i + 1) (j + 2))
      + (f (i + 2) j + f (i + 2) (j + 1) + f (i + 2) (j + 2)) := by
  simp [count, sum_range_succ]

end count

/-- What lemma 3 and the picture in the proof of lemma 6 say about the corners. The facts come in
pairs, one for rows and one for columns. -/
structure CornerRules (rows columns : ℕ) (untouched block : ℕ → ℕ → ℕ) : Prop where
  /-- A corner is untouched (1) or not (0). -/
  le_one : ∀ i j, untouched i j ≤ 1
  /-- Lemma 3, rule 1: untouched corners are never diagonal neighbours. -/
  diagonal_down : ∀ i j, i + 1 < rows → j + 1 < columns →
    untouched i j + untouched (i + 1) (j + 1) ≤ 1
  diagonal_up : ∀ i j, i + 1 < rows → j + 1 < columns →
    untouched i (j + 1) + untouched (i + 1) j ≤ 1
  /-- Lemma 3, rule 2: never `o + o`. -/
  no_single_in_row : ∀ i j, i < rows → j + 2 < columns →
    untouched i j = 1 → untouched i (j + 2) = 1 → untouched i (j + 1) = 1
  no_single_in_column : ∀ i j, i + 2 < rows → j < columns →
    untouched i j = 1 → untouched (i + 2) j = 1 → untouched (i + 1) j = 1
  /-- Lemma 3, rule 2 at the left, right, upper and lower edge: never a single `+`. -/
  no_single_at_left : ∀ i, i < rows → 2 ≤ columns → untouched i 1 = 1 → untouched i 0 = 1
  no_single_at_right : ∀ i j, i < rows → j + 2 = columns →
    untouched i j = 1 → untouched i (j + 1) = 1
  no_single_at_top : ∀ j, j < columns → 2 ≤ rows → untouched 1 j = 1 → untouched 0 j = 1
  no_single_at_bottom : ∀ i j, j < columns → i + 2 = rows →
    untouched i j = 1 → untouched (i + 1) j = 1
  /-- Two full columns of 3 untouched corners with 3 touched columns between them have a block in
  the middle. -/
  block_between_columns : ∀ i j, i + 2 < rows → j + 4 < columns →
    (∀ r < 3, untouched (i + r) j = 1 ∧ untouched (i + r) (j + 4) = 1) →
    block (i + 1) (j + 2) = 1
  block_between_rows : ∀ i j, i + 4 < rows → j + 2 < columns →
    (∀ c < 3, untouched i (j + c) = 1 ∧ untouched (i + 4) (j + c) = 1) →
    block (i + 2) (j + 1) = 1

namespace CornerRules

variable {rows columns : ℕ} {u b : ℕ → ℕ → ℕ}

/-- The rules are the same after swapping rows and columns. -/
lemma mirror (R : CornerRules rows columns u b) :
    CornerRules columns rows (fun i j => u j i) (fun i j => b j i) where
  le_one i j := R.le_one j i
  diagonal_down i j hi hj := R.diagonal_down j i hj hi
  diagonal_up i j hi hj := by have := R.diagonal_up j i hj hi; omega
  no_single_in_row i j hi hj := R.no_single_in_column j i hj hi
  no_single_in_column i j hi hj := R.no_single_in_row j i hj hi
  no_single_at_left := R.no_single_at_top
  no_single_at_right i j := R.no_single_at_bottom j i
  no_single_at_top := R.no_single_at_left
  no_single_at_bottom i j := R.no_single_at_right j i
  block_between_columns i j hi hj := R.block_between_rows j i hj hi
  block_between_rows i j hi hj := R.block_between_columns j i hj hi

/-- Lemma 4: if at least 2 of 3 corners next to each other in a row are untouched, the 3 corners
directly below them are touched. -/
lemma touched_below (R : CornerRules rows columns u b) {i j : ℕ} (hi : i + 1 < rows)
    (hj : j + 2 < columns) (two : 2 ≤ u i j + u i (j + 1) + u i (j + 2)) :
    u (i + 1) j = 0 ∧ u (i + 1) (j + 1) = 0 ∧ u (i + 1) (j + 2) = 0 := by
  have := R.le_one i j
  have := R.le_one i (j + 1)
  have := R.le_one i (j + 2)
  have := R.no_single_in_row i j (by omega) hj
  have := R.diagonal_down i j hi (by omega)
  have := R.diagonal_down i (j + 1) hi (by omega)
  have := R.diagonal_up i j hi (by omega)
  have := R.diagonal_up i (j + 1) hi (by omega)
  simp only [Nat.add_assoc, Nat.reduceAdd] at *
  omega

/-- Lemma 4 for the 3 corners directly above. -/
lemma touched_above (R : CornerRules rows columns u b) {i j : ℕ} (hi : i + 1 < rows)
    (hj : j + 2 < columns) (two : 2 ≤ u (i + 1) j + u (i + 1) (j + 1) + u (i + 1) (j + 2)) :
    u i j = 0 ∧ u i (j + 1) = 0 ∧ u i (j + 2) = 0 := by
  have := R.le_one (i + 1) j
  have := R.le_one (i + 1) (j + 1)
  have := R.le_one (i + 1) (j + 2)
  have := R.no_single_in_row (i + 1) j (by omega) hj
  have := R.diagonal_down i j hi (by omega)
  have := R.diagonal_down i (j + 1) hi (by omega)
  have := R.diagonal_up i j hi (by omega)
  have := R.diagonal_up i (j + 1) hi (by omega)
  simp only [Nat.add_assoc, Nat.reduceAdd] at *
  omega

/-- Lemma 5 for 2x2 corners. -/
lemma square_2x2 (R : CornerRules rows columns u b) {i j : ℕ} (hi : i + 1 < rows)
    (hj : j + 1 < columns) : count u i j 2 2 ≤ 2 := by
  have := R.diagonal_down i j hi hj
  have := R.diagonal_up i j hi hj
  rw [count_2x2]; omega

/-- Lemma 5 for 2 rows of 3 corners: at most 2, unless one of the rows is full. -/
lemma rectangle_2x3 (R : CornerRules rows columns u b) {i j : ℕ} (hi : i + 1 < rows)
    (hj : j + 2 < columns) (upper : u i j + u i (j + 1) + u i (j + 2) ≠ 3)
    (lower : u (i + 1) j + u (i + 1) (j + 1) + u (i + 1) (j + 2) ≠ 3) :
    count u i j 2 3 ≤ 2 := by
  have := R.le_one i j
  have := R.le_one i (j + 1)
  have := R.le_one i (j + 2)
  have := R.le_one (i + 1) j
  have := R.le_one (i + 1) (j + 1)
  have := R.le_one (i + 1) (j + 2)
  have := R.touched_below hi hj
  have := R.touched_above hi hj
  rw [count_2x3]; omega

/-- Lemma 5 for 3 rows of 2 corners: at most 3, and then one of the columns is full. -/
lemma rectangle_3x2 (R : CornerRules rows columns u b) {i j : ℕ} (hi : i + 2 < rows)
    (hj : j + 1 < columns) :
    count u i j 3 2 ≤ 2 ∨ count u i j 3 2 = 3 ∧
      ((∀ r < 3, u (i + r) j = 1) ∨ ∀ r < 3, u (i + r) (j + 1) = 1) := by
  have left (r : ℕ) := R.le_one (i + r) j
  have right (r : ℕ) := R.le_one (i + r) (j + 1)
  have := left 0; have := left 1; have := left 2
  have := right 0; have := right 1; have := right 2
  have := R.mirror.touched_below (i := j) (j := i) hj hi
  have := R.mirror.touched_above (i := j) (j := i) hj hi
  have three (P : ℕ → Prop) : (∀ r < 3, P r) ↔ P 0 ∧ P 1 ∧ P 2 :=
    ⟨fun H => ⟨H 0 (by omega), H 1 (by omega), H 2 (by omega)⟩, fun H r hr => by
      interval_cases r <;> tauto⟩
  rw [count_3x2, three, three]
  simp only [Nat.add_zero] at *
  omega

/-- Lemma 5 for 3x3 corners. -/
lemma square_3x3 (R : CornerRules rows columns u b) {i j : ℕ} (hi : i + 2 < rows)
    (hj : j + 2 < columns) : count u i j 3 3 ≤ 3 := by
  have one (r c : ℕ) := R.le_one (i + r) (j + c)
  have := one 0 0; have := one 0 1; have := one 0 2
  have := one 1 0; have := one 1 1; have := one 1 2
  have := one 2 0; have := one 2 1; have := one 2 2
  have := R.touched_below (i := i) (j := j) (by omega) hj
  have := R.touched_above (i := i) (j := j) (by omega) hj
  have := R.touched_below (i := i + 1) (j := j) (by omega) hj
  have := R.touched_above (i := i + 1) (j := j) (by omega) hj
  have := R.no_single_in_column i j hi (by omega)
  have := R.no_single_in_column i (j + 1) hi (by omega)
  have := R.no_single_in_column i (j + 2) hi (by omega)
  rw [count_3x3]
  simp only [Nat.add_zero, Nat.add_assoc, Nat.reduceAdd] at *
  omega

/-- 3 rows of `3 * w` corners are `w` squares of 3x3. -/
lemma squares_in_rows (R : CornerRules rows columns u b) {i : ℕ} (hi : i + 2 < rows) (w j : ℕ)
    (hj : j + 3 * w ≤ columns) : count u i j 3 (3 * w) ≤ 3 * w := by
  induction w with
  | zero => simp [count]
  | succ w ih =>
    rw [Nat.mul_succ, count_add_columns]
    have := ih (by omega)
    have := R.square_3x3 (i := i) (j := j + 3 * w) hi (by omega)
    omega

/-- `3 * v` rows of 3 corners are `v` squares of 3x3. -/
lemma squares_in_columns (R : CornerRules rows columns u b) {j : ℕ} (hj : j + 2 < columns) (v i : ℕ)
    (hi : i + 3 * v ≤ rows) : count u i j (3 * v) 3 ≤ 3 * v := by
  rw [← count_mirror]
  exact R.mirror.squares_in_rows hj v i hi

end CornerRules

/-- Column `j` of the corners is regular: exactly rows 0, 3, 6, ... are untouched. PROOF.md only uses
this word if the last row of corners is one of these. -/
def Regular (u : ℕ → ℕ → ℕ) (rows j : ℕ) : Prop :=
  ∀ i < rows, u i j = if i % 3 = 0 then 1 else 0

/-- A row of corners starts with `t` triples if it begins with `t` times `o + +`, where the very
last `+` may also be an `o`. -/
def StartsWithTriples (u : ℕ → ℕ → ℕ) (i t : ℕ) : Prop :=
  ∀ k < t, u i (3 * k) = 1 ∧ u i (3 * k + 1) = 0

namespace CornerRules

variable {rows columns : ℕ} {u b : ℕ → ℕ → ℕ}

/-- A row of `3 * w + 2` corners never starts with `w + 1` triples. -/
lemma triples_le (R : CornerRules rows columns u b) {i w t : ℕ} (hi : i < rows)
    (hw : columns = 3 * w + 2) (triples : StartsWithTriples u i t) : t ≤ w := by
  by_contra! more
  have := triples w more
  have := R.no_single_at_right i (3 * w) hi hw.symm
  omega

/-- Lemma 6. -/
lemma three_rows (R : CornerRules rows columns u b) {i t : ℕ} (hi : i + 2 < rows)
    (ht : 3 * t + 2 ≤ columns) (fewer : ¬ ∀ r < 3, StartsWithTriples u (i + r) (t + 1)) :
    count u i 0 3 (3 * t + 2) ≤ 3 * t + 2 + count b (i + 1) 0 1 (3 * t + 2) := by
  -- Take columns `3 * k` and `3 * k + 1` apart
  have split (k : ℕ) (hk : k ≤ t) :
      count u i 0 3 (3 * t + 2) ≤ 3 * t + count u i (3 * k) 3 2 := by
    have e : 3 * t + 2 = 3 * k + (2 + 3 * (t - k)) := by omega
    rw [e, count_add_columns, count_add_columns]
    have := R.squares_in_rows hi k 0 (by omega)
    have := R.squares_in_rows hi (t - k) (0 + 3 * k + 2) (by omega)
    simp only [Nat.zero_add] at *
    omega
  by_contra! many
  have full (k : ℕ) (hk : k ≤ t) :
      (∀ r < 3, u (i + r) (3 * k) = 1) ∨ ∀ r < 3, u (i + r) (3 * k + 1) = 1 := by
    have := split k hk
    rcases R.rectangle_3x2 (i := i) (j := 3 * k) hi (by omega) with few | ⟨-, full⟩
    · omega
    · exact full
  have total : count u i 0 3 (3 * t + 2) ≤ 3 * t + 3 := by
    have := split 0 (by omega)
    have := R.rectangle_3x2 (i := i) (j := 3 * 0) hi (by omega)
    omega
  have no_block (j : ℕ) (hj : j < 3 * t + 2) : b (i + 1) j ≠ 1 := by
    intro one
    have := single_le_sum (f := fun c => b (i + 1) (0 + c)) (fun _ _ => Nat.zero_le _)
      (mem_range.2 hj)
    rw [count_one_row] at many
    simp only [Nat.zero_add] at *
    omega
  -- The full columns are 0, 3, ..., because a first other one gives a block
  have left (k : ℕ) (hk : k ≤ t) : ∀ r < 3, u (i + r) (3 * k) = 1 := by
    induction k with
    | zero =>
      rcases full 0 hk with h | h
      · exact h
      · exact fun r hr => R.no_single_at_left (i + r) (by omega) (by omega) (h r hr)
    | succ k ih =>
      rcases full (k + 1) hk with h | h
      · exact h
      · refine absurd (R.block_between_columns i (3 * k) hi (by omega) fun r hr =>
          ⟨ih (by omega) r hr, ?_⟩) (no_block _ (by omega))
        exact h r hr
  refine fewer fun r hr k hk => ⟨left k (by omega) r hr, ?_⟩
  -- The columns next to a full column are touched
  have := R.le_one (i + r) (3 * k + 1)
  have h0 := left k (by omega) 0 (by omega)
  have h1 := left k (by omega) 1 (by omega)
  have h2 := left k (by omega) 2 (by omega)
  have := R.mirror.touched_below (i := 3 * k) (j := i) (by omega) hi
  simp only [Nat.add_zero] at *
  interval_cases r <;> simp_all

/-- Lemma 7: a strip of 3 columns over the full height. It needs that the middle column is not
regular, which is only possible if the number of rows of corners is 1 more than a multiple of 3. -/
lemma strip (R : CornerRules rows columns u b) {j : ℕ} (hj : j + 2 < columns)
    (not_regular : rows % 3 = 1 → ¬ Regular u rows (j + 1)) :
    count u 0 j rows 3 ≤ rows + count b 0 (j + 1) rows 1 := by
  obtain ⟨v, hv | hv | hv⟩ : ∃ v, rows = 3 * v ∨ rows = 3 * v + 2 ∨ rows = 3 * v + 1 :=
    ⟨rows / 3, by omega⟩
  · -- A pile of 3x3 squares
    have := R.squares_in_columns hj v 0 (by omega)
    rw [← hv] at this
    omega
  · -- Lemma 6, with rows and columns swapped
    have := R.mirror.three_rows (i := j) (t := v) hj hv.ge fun triples => by
      have := R.mirror.triples_le (by omega) hv (triples 0 (by omega))
      omega
    rw [← hv, count_mirror u 0 j rows 3, count_mirror b 0 (j + 1) rows 1] at this
    exact this
  · by_contra! many
    -- Take row `3 * i` apart: it has at least 2 untouched corners
    have two (i : ℕ) (hi : i ≤ v) :
        2 ≤ u (3 * i) j + u (3 * i) (j + 1) + u (3 * i) (j + 2) := by
      have := R.squares_in_columns hj i 0 (by omega)
      have := R.squares_in_columns hj (v - i) (3 * i + 1) (by omega)
      have : count u 0 j rows 3 = count u 0 j (3 * i) 3 + count u (3 * i) j 1 3 +
          count u (3 * i + 1) j (3 * (v - i)) 3 := by
        rw [show rows = 3 * i + 1 + 3 * (v - i) by omega, count_add_rows, count_add_rows]
        simp only [Nat.zero_add]
      rw [count_1x3] at this
      omega
    -- So the middle one is untouched, and has an untouched corner next to it
    have middle (i : ℕ) (hi : i ≤ v) : u (3 * i) (j + 1) = 1 ∧
        (u (3 * i) j = 1 ∨ u (3 * i) (j + 2) = 1) := by
      have := two i hi
      have := R.le_one (3 * i) j
      have := R.le_one (3 * i) (j + 1)
      have := R.le_one (3 * i) (j + 2)
      have := R.no_single_in_row (3 * i) j (by omega) hj
      omega
    refine not_regular (by omega) fun r hr => ?_
    obtain ⟨i, rfl | rfl | rfl⟩ : ∃ i, r = 3 * i ∨ r = 3 * i + 1 ∨ r = 3 * i + 2 :=
      ⟨r / 3, by omega⟩
    · rw [if_pos (by omega)]; exact (middle i (by omega)).1
    · rw [if_neg (by omega)]
      have := (middle i (by omega)).2
      have := R.diagonal_down (3 * i) j (by omega) (by omega)
      have := R.diagonal_up (3 * i) (j + 1) (by omega) (by omega)
      simp only [Nat.add_assoc, Nat.reduceAdd] at *
      omega
    · rw [if_neg (by omega)]
      have := (middle (i + 1) (by omega)).2
      have := R.diagonal_up (3 * i + 2) j (by omega) (by omega)
      have := R.diagonal_down (3 * i + 2) (j + 1) (by omega) (by omega)
      simp only [Nat.mul_add, Nat.add_assoc, Nat.reduceAdd, Nat.mul_one] at *
      omega

/-- Lemma 8. Row `y` starts with `t` triples, and rows `p` and `p + 1` are this row and one next to
it, or the 2 rows directly above it. -/
lemma two_rows (R : CornerRules rows columns u b) {y p t : ℕ} (hy : y < rows) (hp : p + 1 < rows)
    (ht : 3 * t + 2 ≤ columns) (near : p = y ∨ p + 1 = y ∨ p + 2 = y)
    (triples : StartsWithTriples u y t) : count u p 0 2 (3 * t + 2) ≤ 2 * t + 2 := by
  have squares (k : ℕ) (hk : k ≤ t) : count u p 0 2 (3 * k) ≤ 2 * k := by
    induction k with
    | zero => simp [count]
    | succ k ih =>
      rw [Nat.mul_succ, count_add_columns, Nat.zero_add]
      have := ih (by omega)
      have triple := triples k (by omega)
      have := R.le_one p (3 * k)
      have := R.le_one p (3 * k + 1)
      have := R.le_one p (3 * k + 2)
      have := R.le_one (p + 1) (3 * k)
      have := R.le_one (p + 1) (3 * k + 1)
      have := R.le_one (p + 1) (3 * k + 2)
      have : count u p (3 * k) 2 3 ≤ 2 := by
        rcases near with rfl | rfl | rfl
        · have := R.diagonal_down p (3 * k) hp (by omega)
          exact R.rectangle_2x3 hp (by omega) (by omega) (by omega)
        · have := R.diagonal_up p (3 * k) hp (by omega)
          exact R.rectangle_2x3 hp (by omega) (by omega) (by omega)
        · have := R.diagonal_up (p + 1) (3 * k) hy (by omega)
          have next_to_y : u (p + 1) (3 * k + 1) = 0 := by
            have : u (p + 1 + 1) (3 * k) = 1 := triple.1
            omega
          refine R.rectangle_2x3 hp (by omega) (fun full => ?_) (by omega)
          -- `o o o` in row `p` gives `o + o` in the first column
          have := R.touched_below (j := 3 * k) hp (by omega) (by omega)
          have := R.no_single_in_column p (3 * k) hy (by omega) (by omega) triple.1
          omega
      omega
  rw [count_add_columns, Nat.zero_add]
  have := squares t le_rfl
  have := R.square_2x2 (i := p) (j := 3 * t) hp (by omega)
  omega

end CornerRules

end Liberties
