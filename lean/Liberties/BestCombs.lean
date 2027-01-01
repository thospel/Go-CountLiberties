import Liberties.Combs
import Liberties.SmallBoards

/-!
# The best groups

Part 1 of COUNT_PROOF.md, on a board of `h` rows and `3 * w` columns. Each group is a comb: a bar in row
`p` from column 2 to the last column but one, and teeth in columns 2, 5, ..., `3 * w - 1`. If the bar is in
the second row or the last row but one, the teeth leave out the point between the bar and the edge of the
board. At the left end of the bar there can then be one extra stone: on the bar, or on the first tooth. At
the right end it is the same.

    . . . . .        . X . . .        . . . . .
    X X X X X        . X X X X        . X X X X
    . X . . X        . X . . X        . X . . X
    . X . . X        . X . . X        . X . . X

    left 0           left 1           left 2

These are the numbers for the 3 choices:

* 0: an extra stone on the bar;
* 1: an extra stone on the tooth;
* 2: no extra stone.

For the right end the same numbers are used.

The bar can only be in another row if the board has 6 columns. Then both teeth are full and there are no
extra stones, so the only choice for both ends is 0.
-/

namespace Liberties

open Finset Relation

/-- The bar is in row `p`, and row `r` is the one at the edge of the board next to it. -/
def EdgeNextToBar (h p r : ℕ) : Prop := p = 2 ∧ r = 1 ∨ p + 1 = h ∧ r = h

/-- The point in row `i` and column `j` has a stone in the comb. -/
def InBestComb (h w p left right i j : ℕ) : Prop :=
  (i = p ∧ 2 ≤ j ∧ j < 3 * w) ∨
  (j % 3 = 2 ∧ j < 3 * w ∧ (1 ≤ i ∧ i ≤ h) ∧ ¬ EdgeNextToBar h p i) ∨
  (EdgeNextToBar h p i ∧ (left = 0 ∧ j = 2 ∨ right = 0 ∧ j + 1 = 3 * w)) ∨
  (i = p ∧ (left = 1 ∧ j = 1 ∨ right = 1 ∧ j = 3 * w))

instance (h w p left right i j : ℕ) : Decidable (InBestComb h w p left right i j) := by
  unfold InBestComb EdgeNextToBar; infer_instance

/-- The stones of a comb. -/
def bestComb (h w p left right : ℕ) : Finset Point :=
  (board h (3 * w)).filter fun q => InBestComb h w p left right q.1 q.2

/-- The choices for the row `p` of the bar and for both ends of the bar that give a best group. The
number of choices for each end is `ends`: 3, or 2 if the group has to cover the board, because without an
extra stone a corner point of the board has no stone next to it. -/
structure IsChoice (h w ends p left right : ℕ) : Prop where
  bar : 1 ≤ p ∧ p ≤ h
  /-- From 9 columns up the bar is always next to an edge. -/
  wide : 2 < w → p = 2 ∨ p + 1 = h
  left_lt : left < ends
  right_lt : right < ends
  /-- There is only one choice for both ends if the bar is not next to an edge. -/
  not_next_to_edge : ¬ (p = 2 ∨ p + 1 = h) → left = 0 ∧ right = 0

variable {h w ends p left right : ℕ} {stones : Finset Point}

lemma IsChoice.mem (I : IsChoice h w ends p left right) (hw : 2 ≤ w) (hh : 4 ≤ h) {i j : ℕ} :
    (i, j) ∈ bestComb h w p left right ↔ InBestComb h w p left right i j := by
  have := I.bar
  simp only [bestComb, mem_filter, mem_board, and_iff_right_iff_imp]
  unfold InBestComb EdgeNextToBar
  omega

/-! ### The combs are groups -/

/-- Stones form a group if each of them except `s` has a stone next to it that is closer to `s`. -/
lemma isGroup_of_closer {n : ℕ} {s : Point} (hs : s ∈ stones) (on_board : stones ⊆ board h n)
    (distance : Point → ℕ) (closer : ∀ p ∈ stones, p ≠ s → ∃ q ∈ stones, NextTo q p ∧
      distance q < distance p) : IsGroup h n stones := by
  refine isGroup_of_ways hs on_board fun p hp => ?_
  induction e : distance p using Nat.strong_induction_on generalizing p with
  | _ d ih =>
    by_cases same : p = s
    · exact same ▸ .refl
    obtain ⟨q, hq, next, lt⟩ := closer p hp same
    exact (ih _ (e ▸ lt) q hq rfl).tail ⟨hp, next⟩

theorem IsChoice.isGroup (I : IsChoice h w ends p left right) (hw : 2 ≤ w) (hh : 4 ≤ h) :
    IsGroup h (3 * w) (bestComb h w p left right) := by
  have bar := I.bar
  refine isGroup_of_closer (s := (p, 2)) ((I.mem hw hh).2 (by unfold InBestComb; omega))
    (filter_subset _ _) (fun q => (q.2 - 2) + (2 - q.2) + (q.1 - p) + (p - q.1)) ?_
  intro ⟨i, j⟩ hq ne
  rw [I.mem hw hh] at hq
  have ne : j ≠ 2 ∨ i ≠ p := by
    by_contra! H
    exact ne (by rw [H.1, H.2])
  -- Walk along the tooth to the bar, and then along the bar to column 2
  have closer (i' j' : ℕ) (stone : InBestComb h w p left right i' j') (next : NextTo (i', j') (i, j))
      (lt : (j' - 2) + (2 - j') + (i' - p) + (p - i') < (j - 2) + (2 - j) + (i - p) + (p - i)) :
      ∃ q ∈ bestComb h w p left right, NextTo q (i, j) ∧
        (q.2 - 2) + (2 - q.2) + (q.1 - p) + (p - q.1) < (j - 2) + (2 - j) + (i - p) + (p - i) :=
    ⟨(i', j'), (I.mem hw hh).2 stone, next, lt⟩
  simp only [NextTo] at closer
  by_cases in_bar : i = p
  · subst in_bar
    have row : 1 ≤ j ∧ j ≤ 3 * w := by unfold InBestComb at hq; omega
    rcases lt_or_gt_of_ne (by omega : j ≠ 2) with lt | lt
    · exact closer i (j + 1) (.inl (by omega)) (by omega) (by omega)
    · exact closer i (j - 1) (.inl (by omega)) (by omega) (by omega)
  have column : j % 3 = 2 ∧ j < 3 * w ∧ 1 ≤ i ∧ i ≤ h := by
    unfold InBestComb EdgeNextToBar at hq; omega
  obtain ⟨i', one_closer⟩ : ∃ i', i < p ∧ i' = i + 1 ∨ p < i ∧ i' + 1 = i := by
    rcases lt_or_gt_of_ne in_bar with lt | lt
    · exact ⟨i + 1, by omega⟩
    · exact ⟨i - 1, by omega⟩
  refine closer i' j ?_ (by omega) (by omega)
  by_cases at_bar : i' = p
  · exact .inl (by omega)
  · exact .inr (.inl ⟨column.1, column.2.1, by omega, by unfold EdgeNextToBar; omega⟩)

/-! ### The number of stones in 3 columns -/

/-- The number of stones in columns `3 * k + 1`, `3 * k + 2` and `3 * k + 3`. -/
def inThreeColumns (stones : Finset Point) (k : ℕ) : ℕ :=
  inColumn stones (3 * k + 1) + inColumn stones (3 * k + 2) + inColumn stones (3 * k + 3)

lemma card_eq_sum_inThreeColumns (G : IsGroup h (3 * w) stones) :
    #stones = ∑ k ∈ range w, inThreeColumns stones k := by
  rw [card_eq_sum_inColumn G]
  clear G
  induction w with
  | zero => simp
  | succ w ih =>
    rw [Nat.mul_succ, sum_range_succ, sum_range_succ, sum_range_succ, ih, sum_range_succ, inThreeColumns]
    simp only [Nat.add_assoc, Nat.reduceAdd]

/-- If the stones of column `j` are only in some rows, there are at most as many as these rows. -/
lemma inColumn_le_card {j : ℕ} {rows : Finset ℕ} (only : ∀ i, (i, j) ∈ stones → i ∈ rows) :
    inColumn stones j ≤ #rows := by
  refine card_le_card_of_injOn Prod.fst ?_ ?_
  · intro ⟨i, c⟩ hp
    obtain ⟨hp, e⟩ := mem_filter.1 hp
    have e : c = j := e
    exact mem_coe.2 (only i (e ▸ hp))
  · intro p hp q hq e
    exact Prod.ext e ((mem_filter.1 hp).2.trans (mem_filter.1 hq).2.symm)

/-- If some rows all have a stone in column `j`, there are at least as many stones as these rows. -/
lemma card_le_inColumn {j : ℕ} {rows : Finset ℕ} (full : ∀ i ∈ rows, (i, j) ∈ stones) :
    #rows ≤ inColumn stones j := by
  refine card_le_card_of_injOn (fun i => (i, j)) ?_ ?_
  · exact fun i hi => mem_coe.2 (mem_filter.2 ⟨full i hi, rfl⟩)
  · exact fun a _ b _ e => (Prod.mk.inj e).1

lemma inColumn_empty {j : ℕ} (empty : ∀ i, (i, j) ∉ stones) : inColumn stones j = 0 :=
  Nat.le_zero.1 (inColumn_le_card (rows := ∅) fun i stone => absurd stone (empty i))

lemma inColumn_le_one {j r : ℕ} (only : ∀ i, (i, j) ∈ stones → i = r) : inColumn stones j ≤ 1 :=
  inColumn_le_card (rows := {r}) fun i stone => mem_singleton.2 (only i stone)

/-! ### The number of liberties -/

/-- 1 if there is no extra stone, else 0. -/
def withoutExtraStone (choice : ℕ) : ℕ := if choice = 2 then 1 else 0

lemma IsChoice.card_add_le (I : IsChoice h w ends p left right) (hw : 2 ≤ w) (hh : 4 ≤ h) :
    #(bestComb h w p left right) + (withoutExtraStone left + withoutExtraStone right) ≤
      (h + 1) * w := by
  have G := I.isGroup hw hh
  have bar := I.bar
  have no_edge := I.not_next_to_edge
  have mem {i j : ℕ} := I.mem hw hh (j := j) (i := i)
  unfold InBestComb EdgeNextToBar at mem
  have each (k : ℕ) (hk : k ∈ range w) : inThreeColumns (bestComb h w p left right) k +
      ((if k = 0 then withoutExtraStone left else 0) +
        if k = w - 1 then withoutExtraStone right else 0) ≤ h + 1 := by
    have hk := mem_range.1 hk
    have first : inColumn (bestComb h w p left right) (3 * k + 1) ≤
        if k = 0 ∧ left ≠ 1 then 0 else 1 := by
      split_ifs with H
      · exact (inColumn_empty fun i => by rw [mem]; omega).le
      · exact inColumn_le_one (r := p) fun i => by rw [mem]; omega
    have third : inColumn (bestComb h w p left right) (3 * k + 3) ≤
        if k = w - 1 ∧ right ≠ 1 then 0 else 1 := by
      split_ifs with H
      · exact (inColumn_empty fun i => by rw [mem]; omega).le
      · exact inColumn_le_one (r := p) fun i => by rw [mem]; omega
    have second : inColumn (bestComb h w p left right) (3 * k + 2) +
        (if (k = 0 ∧ left = 0) ∨ (k = w - 1 ∧ right = 0) then 0 else 1) ≤ h := by
      split_ifs with H
      · simpa using inColumn_le_card (rows := Icc 1 h) fun i stone =>
          mem_Icc.2 (mem_board.1 (G.on_board stone)).1
      · -- Column `3 * k + 2` leaves out the point at the edge next to the bar
        obtain ⟨r, hr, edge⟩ : ∃ r, r ∈ Icc 1 h ∧ EdgeNextToBar h p r := by
          have := I.wide
          unfold EdgeNextToBar
          by_cases top : p = 2
          · exact ⟨1, mem_Icc.2 (by omega), by omega⟩
          · exact ⟨h, mem_Icc.2 (by omega), by omega⟩
        have := inColumn_le_card (j := 3 * k + 2) (rows := (Icc 1 h).erase r) fun i stone => mem_erase.2
          ⟨by rintro rfl; rw [mem] at stone; unfold EdgeNextToBar at edge; omega,
            mem_Icc.2 (mem_board.1 (G.on_board stone)).1⟩
        rw [card_erase_of_mem hr, Nat.card_Icc] at this
        omega
    unfold inThreeColumns withoutExtraStone
    clear mem no_edge
    split_ifs at first second third ⊢ <;> omega
  have total : #(bestComb h w p left right) = _ := card_eq_sum_inThreeColumns G
  have := sum_le_sum each
  rw [sum_add_distrib, sum_add_distrib, sum_ite_eq' (range w) 0 (fun _ => withoutExtraStone left),
    sum_ite_eq' (range w) (w - 1) (fun _ => withoutExtraStone right), if_pos (mem_range.2 (by omega)),
    if_pos (mem_range.2 (by omega)), ← total, sum_const_nat (fun _ _ => rfl),
    card_range, Nat.mul_comm w] at this
  exact this

/-- All empty points have a stone next to them, except a corner point of the board if there is no extra
stone at that end of the bar. -/
lemma IsChoice.reached (I : IsChoice h w ends p left right) (hw : 2 ≤ w) (hh : 4 ≤ h) {i j : ℕ}
    (hj : 1 ≤ j ∧ j ≤ 3 * w) (hi : 1 ≤ i ∧ i ≤ h) (empty : (i, j) ∉ bestComb h w p left right) :
    (∃ q ∈ bestComb h w p left right, NextTo (i, j) q) ∨
      EdgeNextToBar h p i ∧ (2 ≤ left ∧ j = 1 ∨ 2 ≤ right ∧ j = 3 * w) := by
  have bar := I.bar
  have no_edge := I.not_next_to_edge
  rw [I.mem hw hh] at empty
  have stone (i' j' : ℕ) (H : InBestComb h w p left right i' j') (next : NextTo (i, j) (i', j')) :
      ∃ q ∈ bestComb h w p left right, NextTo (i, j) q := ⟨(i', j'), (I.mem hw hh).2 H, next⟩
  simp only [NextTo] at stone
  have not_in_bar : ¬ (i = p ∧ 2 ≤ j ∧ j < 3 * w) := fun H => empty (.inl H)
  have tooth (j' : ℕ) (H : j' % 3 = 2 ∧ j' < 3 * w) (not_edge : ¬ EdgeNextToBar h p i) :
      InBestComb h w p left right i j' := .inr (.inl ⟨H.1, H.2, hi, not_edge⟩)
  by_cases edge : EdgeNextToBar h p i
  swap
  · left
    have : j % 3 = 0 ∨ j % 3 = 1 ∨ j % 3 = 2 := by omega
    rcases this with i0 | i1 | i2
    · exact stone i (j - 1) (tooth _ (by omega) edge) (by omega)
    · exact stone i (j + 1) (tooth _ (by omega) edge) (by omega)
    · exact absurd (tooth j (by omega) edge) empty
  have next_to_bar : i + 1 = p ∨ p + 1 = i := by unfold EdgeNextToBar at edge; omega
  by_cases in_bar : 2 ≤ j ∧ j < 3 * w
  · exact .inl (stone p j (.inl ⟨rfl, in_bar⟩) (by omega))
  rcases (by omega : j = 1 ∨ j = 3 * w) with rfl | rfl
  · rcases (by omega : left = 0 ∨ left = 1 ∨ 2 ≤ left) with H | H | H
    · exact .inl (stone i 2 (.inr (.inr (.inl ⟨edge, .inl ⟨H, rfl⟩⟩))) (by omega))
    · exact .inl (stone p 1 (.inr (.inr (.inr ⟨rfl, .inl ⟨H, rfl⟩⟩))) (by omega))
    · exact .inr ⟨edge, .inl ⟨H, rfl⟩⟩
  · rcases (by omega : right = 0 ∨ right = 1 ∨ 2 ≤ right) with H | H | H
    · exact .inl (stone i (3 * w - 1) (.inr (.inr (.inl ⟨edge, .inr ⟨H, by omega⟩⟩))) (by omega))
    · exact .inl (stone p (3 * w) (.inr (.inr (.inr ⟨rfl, .inr ⟨H, rfl⟩⟩))) (by omega))
    · exact .inr ⟨edge, .inr ⟨H, rfl⟩⟩

theorem IsChoice.covers (I : IsChoice h w 2 p left right) (hw : 2 ≤ w) (hh : 4 ≤ h) :
    Covers h (3 * w) (bestComb h w p left right) := by
  intro ⟨i, j⟩ hq empty
  have hq := mem_board.1 hq
  have := I.left_lt
  have := I.right_lt
  rcases I.reached hw hh hq.2 hq.1 empty with H | H
  · exact H
  · omega

/-- With or without extra stones, a comb has at least `h * (3 * w) - (h + 1) * w` liberties. -/
theorem IsChoice.le_liberties (I : IsChoice h w 3 p left right) (hw : 2 ≤ w) (hh : 4 ≤ h) :
    h * (3 * w) ≤ (h + 1) * w + #(liberties h (3 * w) (bestComb h w p left right)) := by
  have stones_le := I.card_add_le hw hh
  have left_lt := I.left_lt
  have right_lt := I.right_lt
  let edge := if p = 2 then 1 else h
  let corner (choice column : ℕ) : Finset Point := if choice = 2 then {(edge, column)} else ∅
  have card_corner (choice column : ℕ) : #(corner choice column) ≤ withoutExtraStone choice := by
    simp only [corner, withoutExtraStone]
    split_ifs <;> simp
  have sub : board h (3 * w) ⊆ (bestComb h w p left right ∪
      liberties h (3 * w) (bestComb h w p left right)) ∪ (corner left 1 ∪ corner right (3 * w)) := by
    intro ⟨i, j⟩ hq
    have on := mem_board.1 hq
    by_cases stone : (i, j) ∈ bestComb h w p left right
    · exact mem_union_left _ (mem_union_left _ stone)
    rcases I.reached hw hh on.2 on.1 stone with H | ⟨at_edge, H⟩
    · exact mem_union_left _ (mem_union_right _ (mem_filter.2 ⟨hq, stone, H⟩))
    · refine mem_union_right _ (mem_union.2 ?_)
      have : i = edge := by
        simp only [edge]
        unfold EdgeNextToBar at at_edge
        split_ifs <;> omega
      subst this
      rcases H with ⟨two, rfl⟩ | ⟨two, rfl⟩
      · left; simp only [corner]; rw [if_pos (by omega)]; exact mem_singleton_self _
      · right; simp only [corner]; rw [if_pos (by omega)]; exact mem_singleton_self _
  have := card_le_card sub
  rw [card_board] at this
  have := card_union_le (bestComb h w p left right ∪
    liberties h (3 * w) (bestComb h w p left right)) (corner left 1 ∪ corner right (3 * w))
  have := card_union_le (bestComb h w p left right)
    (liberties h (3 * w) (bestComb h w p left right))
  have := card_union_le (corner left 1) (corner right (3 * w))
  have := card_corner left 1
  have := card_corner right (3 * w)
  omega

end Liberties
