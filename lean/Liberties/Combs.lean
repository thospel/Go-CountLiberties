import Liberties.Definitions
import Mathlib.Tactic.Ring
import Mathlib.Tactic.Linarith

/-!
# Combs

Part 6 of PROOF.md. The groups with the highest number of liberties are the patterns that
Ton Hospel found, see "Hypothesis" in the main README.md of this repository. Each is a comb: a bar
in row 2, and teeth that go down from it to the last row. These are combs on boards of width
`3 * w`, `3 * w + 2` and `3 * w + 1`:

    ......     ........     .......
    .XXXX.     .XXXXXX.     .XXXXXX
    .X..X.     .X..X.X.     .X..X..
    .X..X.     .X..X.X.     .X..X..
    .X..X.     .X..X.X.     .X..XXX
    .X..X.     .X..X.X.     .X..X..
    .X..X.     .X..X.X.     .X..X..
-/

namespace Liberties

open Finset Relation

/-- Row 2 from column 2 to column `last`. -/
def bar (last : ℕ) : Finset Point := (Icc 2 last).image fun j => (2, j)

/-- Column `j` from row 3 to row `h`. -/
def tooth (h j : ℕ) : Finset Point := (Icc 3 h).image fun i => (i, j)

/-- Teeth in columns 2, 5, ..., `3 * w - 1`. -/
def teeth (h w : ℕ) : Finset Point := (Icc 3 h ×ˢ range w).image fun p => (p.1, 3 * p.2 + 2)

/-- 2 stones at the right of the last tooth in rows 5, 8, ..., `3 * v - 1`. -/
def pairs (v w : ℕ) : Finset Point :=
  (range (v - 1) ×ˢ range 2).image fun p => (3 * p.1 + 5, 3 * w + p.2)

variable {h v w : ℕ} {stones : Finset Point}

lemma mem_bar {last i j : ℕ} : (i, j) ∈ bar last ↔ i = 2 ∧ 2 ≤ j ∧ j ≤ last := by
  simp only [bar, mem_image, mem_Icc, Prod.mk.injEq]
  constructor
  · rintro ⟨_, H, rfl, rfl⟩; exact ⟨rfl, H⟩
  · rintro ⟨rfl, H⟩; exact ⟨j, H, rfl, rfl⟩

lemma mem_tooth {i j k : ℕ} : (i, j) ∈ tooth h k ↔ (3 ≤ i ∧ i ≤ h) ∧ j = k := by
  simp only [tooth, mem_image, mem_Icc, Prod.mk.injEq]
  constructor
  · rintro ⟨_, H, rfl, rfl⟩; exact ⟨H, rfl⟩
  · rintro ⟨H, rfl⟩; exact ⟨i, H, rfl, rfl⟩

lemma mem_teeth {i j : ℕ} : (i, j) ∈ teeth h w ↔ (3 ≤ i ∧ i ≤ h) ∧ j % 3 = 2 ∧ j < 3 * w := by
  simp only [teeth, mem_image, mem_product, mem_Icc, mem_range, Prod.mk.injEq, Prod.exists]
  constructor
  · rintro ⟨_, k, ⟨H, hk⟩, rfl, rfl⟩; omega
  · rintro ⟨H, hj⟩; exact ⟨i, j / 3, ⟨H, by omega⟩, rfl, by omega⟩

lemma mem_pairs {i j : ℕ} : (i, j) ∈ pairs v w ↔
    (i % 3 = 2 ∧ 5 ≤ i ∧ i < 3 * v) ∧ (j = 3 * w ∨ j = 3 * w + 1) := by
  simp only [pairs, mem_image, mem_product, mem_range, Prod.mk.injEq, Prod.exists]
  constructor
  · rintro ⟨r, d, ⟨hr, hd⟩, rfl, rfl⟩; omega
  · rintro ⟨hi, hj⟩; exact ⟨(i - 5) / 3, j - 3 * w, ⟨by omega, by omega⟩, by omega, by omega⟩

lemma card_bar (last : ℕ) : #(bar last) ≤ last - 1 :=
  card_image_le.trans (by simp)

lemma card_tooth (j : ℕ) : #(tooth h j) ≤ h - 2 :=
  card_image_le.trans (by simp)

lemma card_teeth : #(teeth h w) ≤ (h - 2) * w :=
  card_image_le.trans (by simp)

lemma card_pairs : #(pairs v w) ≤ (v - 1) * 2 :=
  card_image_le.trans (by simp)

/-! ### The combs are groups -/

/-- Stones form a group if there is a way to each of them from one and the same stone. -/
lemma isGroup_of_ways {n : ℕ} {s : Point} (hs : s ∈ stones) (on_board : stones ⊆ board h n)
    (ways : ∀ p ∈ stones, ReflTransGen (Step stones) s p) : IsGroup h n stones := by
  refine ⟨⟨s, hs⟩, on_board, fun p hp q hq => ReflTransGen.trans ?_ (ways q hq)⟩
  -- Walk the way from `s` to `p` back
  suffices p ∈ stones ∧ ReflTransGen (Step stones) p s from this.2
  have way := ways p hp
  clear hp
  induction way with
  | refl => exact ⟨hs, .refl⟩
  | tail _ step ih =>
    refine ⟨step.1, .head ⟨ih.1, ?_⟩ ih.2⟩
    have := step.2
    unfold NextTo at *
    omega

lemma way_right {s : Point} {i j k : ℕ} (start : ReflTransGen (Step stones) s (i, j)) (le : j ≤ k)
    (row : ∀ c, j < c → c ≤ k → (i, c) ∈ stones) : ReflTransGen (Step stones) s (i, k) := by
  induction k, le using Nat.le_induction with
  | base => exact start
  | succ k le ih =>
    exact (ih fun c lo hi => row c lo (by omega)).tail
      ⟨row (k + 1) (by omega) le_rfl, .inl ⟨rfl, .inl rfl⟩⟩

lemma way_down {s : Point} {i j k : ℕ} (start : ReflTransGen (Step stones) s (i, j)) (le : i ≤ k)
    (column : ∀ r, i < r → r ≤ k → (r, j) ∈ stones) : ReflTransGen (Step stones) s (k, j) := by
  induction k, le using Nat.le_induction with
  | base => exact start
  | succ k le ih =>
    exact (ih fun r lo hi => column r lo (by omega)).tail
      ⟨column (k + 1) (by omega) le_rfl, .inr ⟨rfl, .inl rfl⟩⟩

/-- If only 2 points of the board are not a stone and not next to one, there are at least
`h * n - S - 2` liberties. -/
lemma liberties_of_two_others {n : ℕ} (a b : Point)
    (others : ∀ p ∈ board h n, p ∈ stones ∨ (∃ q ∈ stones, NextTo p q) ∨ p = a ∨ p = b) :
    h * n ≤ #stones + #(liberties h n stones) + 2 := by
  have sub : board h n ⊆ stones ∪ liberties h n stones ∪ {a, b} := by
    intro p hp
    simp only [mem_union, mem_insert, mem_singleton, liberties, mem_filter]
    by_cases stone : p ∈ stones
    · exact .inl (.inl stone)
    · rcases others p hp with H | H | H
      · exact absurd H stone
      · exact .inl (.inr ⟨hp, stone, H⟩)
      · exact .inr H
  have := card_le_card sub
  have := card_union_le (stones ∪ liberties h n stones) {a, b}
  have := card_union_le stones (liberties h n stones)
  have : #({a, b} : Finset Point) ≤ 2 := card_le_two
  have : #(board h n) = h * n := by simp [board]
  omega

/-- A point of the board, written as its row and its column. -/
lemma on_board_iff {n i j : ℕ} : (i, j) ∈ board h n ↔ (1 ≤ i ∧ i ≤ h) ∧ 1 ≤ j ∧ j ≤ n := by
  simp [board]

lemma next_left {i j : ℕ} (H : (i, j) ∈ stones) : ∃ q ∈ stones, NextTo (i, j + 1) q :=
  ⟨_, H, .inl ⟨rfl, .inr rfl⟩⟩
lemma next_right {i j : ℕ} (H : (i, j + 1) ∈ stones) : ∃ q ∈ stones, NextTo (i, j) q :=
  ⟨_, H, .inl ⟨rfl, .inl rfl⟩⟩
lemma next_up {i j : ℕ} (H : (i, j) ∈ stones) : ∃ q ∈ stones, NextTo (i + 1, j) q :=
  ⟨_, H, .inr ⟨rfl, .inr rfl⟩⟩
lemma next_down {i j : ℕ} (H : (i + 1, j) ∈ stones) : ∃ q ∈ stones, NextTo (i, j) q :=
  ⟨_, H, .inr ⟨rfl, .inl rfl⟩⟩

/-- The comb on a board of width `3 * w`. -/
theorem comb_multiple (hh : 4 ≤ h) (hw : 2 ≤ w) :
    ∃ stones, IsGroup h (3 * w) stones ∧
      2 * (h * w) ≤ #(liberties h (3 * w) stones) + w := by
  let comb := bar (3 * w - 1) ∪ teeth h w
  have mem {i j : ℕ} : (i, j) ∈ comb ↔ (i = 2 ∧ 2 ≤ j ∧ j ≤ 3 * w - 1) ∨
      ((3 ≤ i ∧ i ≤ h) ∧ j % 3 = 2 ∧ j < 3 * w) := by
    simp only [comb, mem_union, mem_bar, mem_teeth]
  refine ⟨comb, isGroup_of_ways (s := (2, 2)) (mem.2 (by omega)) ?_ ?_, ?_⟩
  · intro ⟨i, j⟩ hp
    have := mem.1 hp
    exact on_board_iff.2 (by omega)
  · intro ⟨i, j⟩ hp
    have := mem.1 hp
    exact way_down (way_right .refl (by omega) fun c _ _ => mem.2 (by omega)) (by omega)
      fun r _ _ => mem.2 (by omega)
  · have total := liberties_of_two_others (h := h) (n := 3 * w) (stones := comb) (1, 1) (1, 3 * w) (by
      intro ⟨i, j⟩ hp
      have := on_board_iff.1 hp
      obtain ⟨i, rfl⟩ : ∃ k, i = k + 1 := ⟨i - 1, by omega⟩
      obtain ⟨j, rfl⟩ : ∃ k, j = k + 1 := ⟨j - 1, by omega⟩
      by_cases stone : (i + 1, j + 1) ∈ comb
      · exact .inl stone
      right
      rw [mem] at stone
      simp only [Prod.mk.injEq]
      by_cases top : i = 0
      · by_cases corner : j = 0 ∨ j + 1 = 3 * w
        · right; omega
        · left; exact next_down (mem.2 (by omega))
      · left
        by_cases left : j = 0 ∨ (i ≠ 1 ∧ j % 3 = 0)
        · exact next_right (mem.2 (by omega))
        · exact next_left (mem.2 (by omega)))
    have := (card_union_le (bar (3 * w - 1)) (teeth h w)).trans
      (Nat.add_le_add (card_bar _) card_teeth)
    have : #comb ≤ 3 * w - 1 - 1 + (h - 2) * w := this
    obtain ⟨k, rfl⟩ := Nat.exists_eq_add_of_le (show 2 ≤ h by omega)
    rw [Nat.add_sub_cancel_left] at this
    have : #comb + 2 ≤ 3 * w + k * w := by omega
    nlinarith

/-- The comb on a board of width `3 * w + 2`. -/
theorem comb_two_more (hh : 4 ≤ h) (hw : 1 ≤ w) :
    ∃ stones, IsGroup h (3 * w + 2) stones ∧
      2 * (h * w) + h ≤ #(liberties h (3 * w + 2) stones) + w := by
  let comb := bar (3 * w + 1) ∪ teeth h w ∪ tooth h (3 * w + 1)
  have mem {i j : ℕ} : (i, j) ∈ comb ↔ ((i = 2 ∧ 2 ≤ j ∧ j ≤ 3 * w + 1) ∨
      ((3 ≤ i ∧ i ≤ h) ∧ j % 3 = 2 ∧ j < 3 * w)) ∨ (3 ≤ i ∧ i ≤ h) ∧ j = 3 * w + 1 := by
    simp only [comb, mem_union, mem_bar, mem_teeth, mem_tooth]
  refine ⟨comb, isGroup_of_ways (s := (2, 2)) (mem.2 (by omega)) ?_ ?_, ?_⟩
  · intro ⟨i, j⟩ hp
    have := mem.1 hp
    exact on_board_iff.2 (by omega)
  · intro ⟨i, j⟩ hp
    have := mem.1 hp
    exact way_down (way_right .refl (by omega) fun c _ _ => mem.2 (by omega)) (by omega)
      fun r _ _ => mem.2 (by omega)
  · have total := liberties_of_two_others (h := h) (n := 3 * w + 2) (stones := comb)
      (1, 1) (1, 3 * w + 2) (by
      intro ⟨i, j⟩ hp
      have := on_board_iff.1 hp
      obtain ⟨i, rfl⟩ : ∃ k, i = k + 1 := ⟨i - 1, by omega⟩
      obtain ⟨j, rfl⟩ : ∃ k, j = k + 1 := ⟨j - 1, by omega⟩
      by_cases stone : (i + 1, j + 1) ∈ comb
      · exact .inl stone
      right
      rw [mem] at stone
      simp only [Prod.mk.injEq]
      by_cases top : i = 0
      · by_cases corner : j = 0 ∨ j = 3 * w + 1
        · right; omega
        · left; exact next_down (mem.2 (by omega))
      · left
        by_cases left : j = 0 ∨ (i ≠ 1 ∧ j % 3 = 0)
        · exact next_right (mem.2 (by omega))
        · exact next_left (mem.2 (by omega)))
    have := (card_union_le (bar (3 * w + 1) ∪ teeth h w) (tooth h (3 * w + 1))).trans
      (Nat.add_le_add ((card_union_le _ _).trans (Nat.add_le_add (card_bar _) card_teeth))
        (card_tooth _))
    have : #comb ≤ 3 * w + 1 - 1 + (h - 2) * w + (h - 2) := this
    obtain ⟨k, rfl⟩ := Nat.exists_eq_add_of_le (show 2 ≤ h by omega)
    rw [Nat.add_sub_cancel_left] at this
    have : #comb ≤ 3 * w + k * w + k := by omega
    nlinarith

/-- The comb on a board with both sides 1 more than a multiple of 3. -/
theorem comb_both_one_more (hv : 1 ≤ v) (hw : 1 ≤ w) :
    ∃ stones, IsGroup (3 * v + 1) (3 * w + 1) stones ∧
      6 * (v * w) + v + w + 1 ≤ #(liberties (3 * v + 1) (3 * w + 1) stones) := by
  let comb := bar (3 * w + 1) ∪ teeth (3 * v + 1) w ∪ pairs v w
  have mem {i j : ℕ} : (i, j) ∈ comb ↔ ((i = 2 ∧ 2 ≤ j ∧ j ≤ 3 * w + 1) ∨
      ((3 ≤ i ∧ i ≤ 3 * v + 1) ∧ j % 3 = 2 ∧ j < 3 * w)) ∨
      (i % 3 = 2 ∧ 5 ≤ i ∧ i < 3 * v) ∧ (j = 3 * w ∨ j = 3 * w + 1) := by
    simp only [comb, mem_union, mem_bar, mem_teeth, mem_pairs]
  have way_tooth (i j : ℕ) (H : (2 ≤ i ∧ i ≤ 3 * v + 1) ∧ j % 3 = 2 ∧ j < 3 * w) :
      ReflTransGen (Step comb) (2, 2) (i, j) :=
    way_down (way_right .refl (by omega) fun c _ _ => mem.2 (by omega)) (by omega)
      fun r _ _ => mem.2 (by omega)
  refine ⟨comb, isGroup_of_ways (s := (2, 2)) (mem.2 (by omega)) ?_ ?_, ?_⟩
  · intro ⟨i, j⟩ hp
    have := mem.1 hp
    exact on_board_iff.2 (by omega)
  · intro ⟨i, j⟩ hp
    rcases mem.1 hp with (H | H) | H
    · obtain ⟨rfl, H⟩ := H
      exact way_right .refl (by omega) fun c _ _ => mem.2 (by omega)
    · exact way_tooth i j (by omega)
    · exact way_right (way_tooth i (3 * w - 1) (by omega)) (by omega) fun c _ _ => mem.2 (by omega)
  · have total := liberties_of_two_others (h := 3 * v + 1) (n := 3 * w + 1) (stones := comb)
      (1, 1) (3 * v + 1, 3 * w + 1) (by
      intro ⟨i, j⟩ hp
      have := on_board_iff.1 hp
      obtain ⟨i, rfl⟩ : ∃ k, i = k + 1 := ⟨i - 1, by omega⟩
      obtain ⟨j, rfl⟩ : ∃ k, j = k + 1 := ⟨j - 1, by omega⟩
      by_cases stone : (i + 1, j + 1) ∈ comb
      · exact .inl stone
      right
      rw [mem] at stone
      simp only [Prod.mk.injEq]
      by_cases corner : i = 0 ∧ j = 0 ∨ i = 3 * v ∧ j = 3 * w
      · right; omega
      left
      by_cases top : i = 0
      · exact next_down (mem.2 (by omega))
      by_cases last : j = 3 * w
      · -- In the last column one of every 3 rows has a stone
        by_cases below : i % 3 = 0
        · exact next_down (mem.2 (by omega))
        · exact next_up (mem.2 (by omega))
      · by_cases left : j = 0 ∨ (i ≠ 1 ∧ j % 3 = 0)
        · exact next_right (mem.2 (by omega))
        · exact next_left (mem.2 (by omega)))
    have := (card_union_le (bar (3 * w + 1) ∪ teeth (3 * v + 1) w) (pairs v w)).trans
      (Nat.add_le_add ((card_union_le _ _).trans (Nat.add_le_add (card_bar _) card_teeth))
        card_pairs)
    have : #comb ≤ 3 * w + 1 - 1 + (3 * v + 1 - 2) * w + (v - 1) * 2 := this
    obtain ⟨k, rfl⟩ := Nat.exists_eq_add_of_le hv
    rw [show 3 * (1 + k) + 1 - 2 = 3 * k + 2 by omega, show 1 + k - 1 = k by omega] at this
    have : #comb ≤ 3 * w + (3 * k + 2) * w + k * 2 := by omega
    nlinarith

end Liberties
