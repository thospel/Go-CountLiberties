import Liberties.Combs
import Liberties.Mirror

/-!
# Boards with a side of 1, 2 or 3

Part 7 of PROOF.md. The board has `h` rows and `n` columns, and the stones are counted by column.
-/

namespace Liberties

open Finset Relation

variable {h n : ℕ} {stones : Finset Point}

/-- The number of stones in column `j`. -/
def inColumn (stones : Finset Point) (j : ℕ) : ℕ := #(stones.filter fun p => p.2 = j)

lemma inColumn_pos {i j : ℕ} (stone : (i, j) ∈ stones) : 1 ≤ inColumn stones j :=
  card_pos.2 ⟨(i, j), mem_filter.2 ⟨stone, rfl⟩⟩

lemma inColumn_full {j : ℕ} (full : ∀ i, 1 ≤ i → i ≤ h → (i, j) ∈ stones) :
    h ≤ inColumn stones j := by
  have : #((Icc 1 h).image fun i => ((i, j) : Point)) = h := by
    rw [card_image_of_injective _ fun a b e => (Prod.mk.inj e).1, Nat.card_Icc, Nat.add_sub_cancel]
  rw [← this]
  refine card_le_card fun p hp => ?_
  obtain ⟨i, hi, rfl⟩ := mem_image.1 hp
  have := mem_Icc.1 hi
  exact mem_filter.2 ⟨full i this.1 this.2, rfl⟩

lemma card_eq_sum_inColumn (G : IsGroup h n stones) :
    #stones = ∑ j ∈ range n, inColumn stones (j + 1) := by
  rw [card_eq_sum_card_fiberwise (f := Prod.snd) (t := (range n).image (· + 1)), sum_image]
  · rfl
  · intro a _ b _ e
    exact Nat.add_right_cancel e
  · intro p hp
    have := mem_board.1 (G.on_board hp)
    exact mem_coe.2 (mem_image.2 ⟨p.2 - 1, mem_range.2 (by omega), by omega⟩)

/-- If there is no stone in column `j`, all stones are at the same side of it. -/
lemma IsGroup.same_side (G : IsGroup h n stones) {j : ℕ} (none : ∀ i, (i, j) ∉ stones) :
    (∀ p ∈ stones, p.2 < j) ∨ ∀ p ∈ stones, j < p.2 := by
  obtain ⟨s, hs⟩ := G.nonempty
  have not_in {p : Point} (hp : p ∈ stones) : p.2 ≠ j := by
    rintro rfl
    exact none p.1 hp
  have side (p : Point) (hp : p ∈ stones) : p.2 < j ↔ s.2 < j := by
    have way := G.connected s hs p hp
    clear hp
    induction way with
    | refl => rfl
    | @tail a b way step ih =>
      have ha : a ∈ stones := by
        rcases way.cases_tail with rfl | ⟨_, _, last⟩
        · exact hs
        · exact last.1
      have := not_in ha
      have := not_in step.1
      have := step.2
      unfold NextTo at this
      omega
  rcases Nat.lt_or_gt_of_ne (not_in hs) with left | right
  · exact .inl fun p hp => (side p hp).2 left
  · refine .inr fun p hp => ?_
    have := side p hp
    have := not_in hp
    omega

/-- Lemma 10, part 1: every column except the first and the last one has a stone. -/
lemma IsGroup.inColumn_inside (G : IsGroup h n stones) (C : Covers h n stones) (hh : 1 ≤ h) {j : ℕ}
    (lo : 2 ≤ j) (hi : j < n) : 1 ≤ inColumn stones j := by
  by_contra empty
  have none (i : ℕ) : (i, j) ∉ stones := fun H => empty (inColumn_pos H)
  rcases G.same_side none with left | right
  · have no (i : ℕ) : (i, j + 1) ∉ stones := fun H => by have := left _ H; simp only at this; omega
    obtain ⟨q, hq, next⟩ := C (1, j + 1) (mem_board.2 ⟨⟨le_rfl, hh⟩, by simp, hi⟩) (no 1)
    have := left q hq
    unfold NextTo at next
    simp only at next
    omega
  · have no (i : ℕ) : (i, j - 1) ∉ stones := fun H => by have := right _ H; simp only at this; omega
    obtain ⟨q, hq, next⟩ := C (1, j - 1)
      (mem_board.2 ⟨⟨le_rfl, hh⟩, by simp only; omega, by simp only; omega⟩) (no 1)
    have := right q hq
    unfold NextTo at next
    simp only at next
    omega

/-- Lemma 10, part 2: if the first column has no stone, the second one is full. -/
lemma Covers.first (C : Covers h n stones) (G : IsGroup h n stones) (hn : 1 ≤ n) :
    1 ≤ inColumn stones 1 ∨ h ≤ inColumn stones 2 := by
  refine or_iff_not_imp_left.2 fun empty => inColumn_full fun i lo hi => ?_
  have none (i : ℕ) : (i, 1) ∉ stones := fun H => empty (inColumn_pos H)
  obtain ⟨⟨a, b⟩, hq, next⟩ := C (i, 1) (mem_board.2 ⟨⟨lo, hi⟩, le_rfl, hn⟩) (none i)
  have on := (mem_board.1 (G.on_board hq)).2.1
  have : b ≠ 1 := by rintro rfl; exact none a hq
  unfold NextTo at next
  simp only at next on
  obtain ⟨rfl, rfl⟩ : a = i ∧ b = 2 := by omega
  exact hq

/-- Lemma 10, part 2: if the last column has no stone, the one before it is full. -/
lemma Covers.last (C : Covers h (n + 1) stones) (G : IsGroup h (n + 1) stones) :
    1 ≤ inColumn stones (n + 1) ∨ h ≤ inColumn stones n := by
  refine or_iff_not_imp_left.2 fun empty => inColumn_full fun i lo hi => ?_
  have none (i : ℕ) : (i, n + 1) ∉ stones := fun H => empty (inColumn_pos H)
  obtain ⟨⟨a, b⟩, hq, next⟩ := C (i, n + 1) (mem_board.2 ⟨⟨lo, hi⟩, by simp, le_rfl⟩) (none i)
  have on := (mem_board.1 (G.on_board hq)).2.2
  have : b ≠ n + 1 := by rintro rfl; exact none a hq
  unfold NextTo at next
  simp only at next on
  obtain ⟨rfl, rfl⟩ : a = i ∧ b = n := by omega
  exact hq

/-- On a board of 1 row all points but 2 have a stone. -/
theorem IsGroup.stones_one_row (G : IsGroup 1 n stones) (C : Covers 1 n stones) :
    n ≤ #stones + 2 := by
  rcases Nat.lt_or_ge n 2 with small | large
  · omega
  obtain ⟨m, rfl⟩ := Nat.exists_eq_add_of_le' large
  rw [card_eq_sum_inColumn G, sum_range_succ, sum_range_succ']
  have : ∑ _j ∈ range m, 1 ≤ ∑ j ∈ range m, inColumn stones (j + 1 + 1) :=
    sum_le_sum fun j hj => G.inColumn_inside C le_rfl (by omega) (by have := mem_range.1 hj; omega)
  rw [← card_eq_sum_ones, card_range] at this
  omega

/-- On a board of 2 or more rows there are at least as many stones as columns, except on a board of
2 rows and 3 columns. -/
theorem IsGroup.stones_ge_columns (G : IsGroup h n stones) (C : Covers h n stones) (hh : 2 ≤ h)
    (hn : 2 ≤ n) (not_2x3 : n = 3 → 3 ≤ h) : n ≤ #stones := by
  have first := C.first G (by omega)
  obtain ⟨m, rfl⟩ := Nat.exists_eq_add_of_le' (show 1 ≤ n by omega)
  have last := C.last G
  rw [card_eq_sum_inColumn G]
  rcases (by omega : m = 1 ∨ m = 2 ∨ 3 ≤ m) with rfl | rfl | large
  · simp only [sum_range_succ, sum_range_zero, zero_add, Nat.reduceAdd] at *
    omega
  · have := not_2x3 rfl
    have := G.inColumn_inside C (by omega) (j := 2) le_rfl (by omega)
    simp only [sum_range_succ, sum_range_zero, zero_add, Nat.reduceAdd] at *
    omega
  · obtain ⟨k, rfl⟩ := Nat.exists_eq_add_of_le' large
    have second := G.inColumn_inside C (by omega) (j := 2) le_rfl (by omega)
    have before_last := G.inColumn_inside C (by omega) (j := k + 3) (by omega) (by omega)
    have : ∑ _j ∈ range k, 1 ≤ ∑ j ∈ range k, inColumn stones (j + 1 + 1 + 1) :=
      sum_le_sum fun j hj =>
        G.inColumn_inside C (by omega) (by omega) (by have := mem_range.1 hj; omega)
    rw [← card_eq_sum_ones, card_range] at this
    rw [sum_range_succ, sum_range_succ, sum_range_succ', sum_range_succ']
    simp only [zero_add, Nat.reduceAdd, add_assoc] at *
    omega

/-- On a board of 2 rows and 3 columns there are at least 2 stones. -/
theorem IsGroup.stones_2x3 (G : IsGroup 2 3 stones) (C : Covers 2 3 stones) : 2 ≤ #stones := by
  have first := C.first G (by omega)
  have := G.inColumn_inside C (by omega) (j := 2) le_rfl (by omega)
  rw [card_eq_sum_inColumn G]
  simp only [sum_range_succ, sum_range_zero, zero_add, Nat.reduceAdd] at *
  omega

/-! ### Groups with that many stones -/

/-- The stones in row `r` from column `a` to column `b`. -/
def row (r a b : ℕ) : Finset Point := (Icc a b).image fun j => (r, j)

lemma mem_row {r a b i j : ℕ} : (i, j) ∈ row r a b ↔ i = r ∧ a ≤ j ∧ j ≤ b := by
  simp only [row, mem_image, mem_Icc, Prod.mk.injEq]
  constructor
  · rintro ⟨_, H, rfl, rfl⟩; exact ⟨rfl, H⟩
  · rintro ⟨rfl, H⟩; exact ⟨j, H, rfl, rfl⟩

lemma card_row (r a b : ℕ) : #(row r a b) = b + 1 - a := by
  rw [row, card_image_of_injective _ fun x y e => (Prod.mk.inj e).2, Nat.card_Icc]

lemma isGroup_row {r a b : ℕ} (hr : 1 ≤ r) (hrh : r ≤ h) (ha : 1 ≤ a) (le : a ≤ b) (hb : b ≤ n) :
    IsGroup h n (row r a b) := by
  refine isGroup_of_ways (s := (r, a)) (mem_row.2 ⟨rfl, le_rfl, le⟩) ?_ ?_
  · rintro ⟨i, j⟩ hp
    have := mem_row.1 hp
    exact mem_board.2 ⟨by simp only; omega, by simp only; omega⟩
  · rintro ⟨i, j⟩ hp
    obtain ⟨rfl, lo, hi⟩ := mem_row.1 hp
    exact way_right .refl lo fun c lo' hi' => mem_row.2 ⟨rfl, by omega, by omega⟩

/-- On a board of 2 or 3 rows a full row covers the board. -/
lemma covers_full_row {r : ℕ} (near : ∀ i, 1 ≤ i → i ≤ h → i ≤ r + 1 ∧ r ≤ i + 1) :
    Covers h n (row r 1 n) := by
  rintro ⟨i, j⟩ hp empty
  have on := mem_board.1 hp
  have := near i on.1.1 on.1.2
  have : i ≠ r := fun e => empty (mem_row.2 ⟨e, on.2⟩)
  exact ⟨(r, j), mem_row.2 ⟨rfl, on.2⟩, .inr ⟨rfl, by simp only at *; omega⟩⟩

/-- On a board of 1 row all points but the first and the last one cover the board. -/
lemma covers_one_row (hn : 3 ≤ n) : Covers 1 n (row 1 2 (n - 1)) := by
  rintro ⟨i, j⟩ hp empty
  have on := mem_board.1 hp
  rw [mem_row] at empty
  simp only at on
  rcases (by omega : j = 1 ∨ j = n) with rfl | rfl
  · exact ⟨(1, 2), mem_row.2 (by omega), .inl ⟨by simp only; omega, .inl rfl⟩⟩
  · exact ⟨(1, j - 1), mem_row.2 (by omega), .inl ⟨by simp only; omega, .inr (by simp only; omega)⟩⟩

/-! ### The theorem for these boards -/

lemma small_le_formula (hh : 1 ≤ h) (le : h ≤ n) (small : h ≤ 3) (G : IsGroup h n stones)
    (C : Covers h n stones) : #(liberties h n stones) ≤ formula h n := by
  have total := card_liberties G C
  have some_stone := card_pos.2 G.nonempty
  unfold formula smallBoardFormula
  rw [if_pos (by omega), min_eq_left le, max_eq_right le]
  rcases (by omega : h = 1 ∨ h = 2 ∨ h = 3) with rfl | rfl | rfl
  · have := G.stones_one_row C
    simp only [if_true]
    omega
  · by_cases n3 : n = 3
    · subst n3
      have := G.stones_2x3 C
      simp
      omega
    · have := G.stones_ge_columns C le_rfl le (by omega)
      simp only [n3, if_false, if_true, OfNat.ofNat_ne_one]
      omega
  · have := G.stones_ge_columns C (by omega) (by omega) fun _ => le_rfl
    simp only [OfNat.ofNat_ne_one, if_false, Nat.reduceEqDiff]
    omega

lemma small_exists (hh : 1 ≤ h) (le : h ≤ n) (small : h ≤ 3) :
    ∃ stones, IsGroup h n stones ∧ formula h n ≤ #(liberties h n stones) := by
  unfold formula smallBoardFormula
  rw [if_pos (by omega), min_eq_left le, max_eq_right le]
  rcases (by omega : h = 1 ∨ h = 2 ∨ h = 3) with rfl | rfl | rfl
  · rcases (by omega : n = 1 ∨ n = 2 ∨ 3 ≤ n) with rfl | rfl | large
    · exact ⟨_, isGroup_row le_rfl le_rfl le_rfl le_rfl le_rfl, by simp⟩
    · exact ⟨row 1 1 1, isGroup_row le_rfl le_rfl le_rfl le_rfl (by omega), by decide⟩
    · have G := isGroup_row (h := 1) (n := n) (r := 1) (a := 2) (b := n - 1) le_rfl le_rfl
        (by omega) (by omega) (by omega)
      have := card_liberties G (covers_one_row large)
      rw [card_row] at this
      refine ⟨_, G, ?_⟩
      simp only [if_true]
      omega
  · by_cases n3 : n = 3
    · subst n3
      exact ⟨mirror (row 2 1 2), (isGroup_row (by omega) (by omega) le_rfl (by omega) le_rfl).mirror,
        by decide⟩
    · have G := isGroup_row (h := 2) (n := n) (r := 1) (a := 1) (b := n) le_rfl (by omega) le_rfl
        (by omega) le_rfl
      have := card_liberties G (covers_full_row (by omega))
      rw [card_row] at this
      refine ⟨_, G, ?_⟩
      simp only [n3, if_false, if_true, OfNat.ofNat_ne_one]
      omega
  · have G := isGroup_row (h := 3) (n := n) (r := 2) (a := 1) (b := n) (by omega) (by omega) le_rfl
      (by omega) le_rfl
    have := card_liberties G (covers_full_row (by omega))
    rw [card_row] at this
    refine ⟨_, G, ?_⟩
    simp only [OfNat.ofNat_ne_one, if_false, Nat.reduceEqDiff]
    omega

end Liberties
