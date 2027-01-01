import Liberties.Definitions
import Liberties.Corners
import Mathlib.Algebra.BigOperators.Ring.Finset
import Mathlib.Algebra.Order.BigOperators.Group.Finset
import Mathlib.Data.Fintype.Prod

/-!
# From stones to corners

Lemma 1 to 3 of PROOF.md, the definitions of touched corners and blocks that they need, and the
proof that these obey the rules in `CornerRules`.
-/

namespace Liberties

open Finset

variable {h n : ℕ} {stones : Finset Point}

/-- A set of stones covers the board if every empty point has a stone next to it. -/
def Covers (h n : ℕ) (stones : Finset Point) : Prop :=
  ∀ p ∈ board h n, p ∉ stones → ∃ q ∈ stones, NextTo p q

lemma mem_board {p : Point} : p ∈ board h n ↔ (1 ≤ p.1 ∧ p.1 ≤ h) ∧ 1 ≤ p.2 ∧ p.2 ≤ n := by
  simp [board]

lemma card_board : #(board h n) = h * n := by simp [board]

lemma NextTo.symm {p q : Point} (H : NextTo p q) : NextTo q p := by
  unfold NextTo at *; omega

/-- The 4 points around the corner in row `c.1` and column `c.2` of the corners. -/
def around (c : ℕ × ℕ) : Finset Point :=
  {(c.1, c.2), (c.1, c.2 + 1), (c.1 + 1, c.2), (c.1 + 1, c.2 + 1)}

/-- A corner is touched if at least one of the points around it has a stone. -/
def Touched (stones : Finset Point) (c : ℕ × ℕ) : Prop := ∃ p ∈ around c, p ∈ stones

/-- The corner is the centre of a block: the 4 points around it have a stone, and each of these
stones is next to an empty point. -/
def IsBlock (h n : ℕ) (stones : Finset Point) (c : ℕ × ℕ) : Prop :=
  ∀ p ∈ around c, p ∈ stones ∧ ∃ q ∈ board h n, q ∉ stones ∧ NextTo p q

instance : DecidablePred (Touched stones) := fun c => by unfold Touched; infer_instance
instance : DecidablePred (IsBlock h n stones) := fun c => by unfold IsBlock; infer_instance

/-- 1 for an untouched corner and 0 for a touched one. -/
def untouched (stones : Finset Point) (i j : ℕ) : ℕ := if Touched stones (i, j) then 0 else 1

/-- 1 for the centre of a block and 0 for all other corners. -/
def block (h n : ℕ) (stones : Finset Point) (i j : ℕ) : ℕ := if IsBlock h n stones (i, j) then 1 else 0

/-- All corners of the points of the board. -/
def corners (h n : ℕ) : Finset (ℕ × ℕ) := range (h + 1) ×ˢ range (n + 1)

lemma untouched_eq_one {i j : ℕ} : untouched stones i j = 1 ↔
    (i, j) ∉ stones ∧ (i, j + 1) ∉ stones ∧ (i + 1, j) ∉ stones ∧ (i + 1, j + 1) ∉ stones := by
  simp [untouched, Touched, around]

/-! ### Lemma 1 -/

/-- Everything that contains a point of the board, and with each point also the points of the
board next to it, contains the complete board. -/
lemma board_subset_of_closed {R : Finset Point} (nonempty : ∃ p ∈ board h n, p ∈ R)
    (closed : ∀ p ∈ R, ∀ q ∈ board h n, NextTo p q → q ∈ R) : board h n ⊆ R := by
  obtain ⟨⟨r, c⟩, hp, hR⟩ := nonempty
  have hp := mem_board.1 hp
  -- Walk through column `c` first, then through the rows
  have down (k : ℕ) (hk : r + k ≤ h) : (r + k, c) ∈ R := by
    induction k with
    | zero => exact hR
    | succ k ih =>
      exact closed _ (ih (by omega)) _ (mem_board.2 (by simp; omega)) (by simp [NextTo]; omega)
  have up (k : ℕ) (hk : k < r) : (r - k, c) ∈ R := by
    induction k with
    | zero => exact hR
    | succ k ih =>
      exact closed _ (ih (by omega)) _ (mem_board.2 (by simp; omega)) (by simp [NextTo]; omega)
  intro ⟨i, j⟩ hq
  have hq := mem_board.1 hq
  simp only at hp hq
  have start : (i, c) ∈ R := by
    rcases le_total r i with le | le
    · have := down (i - r) (by omega)
      rwa [Nat.add_sub_cancel' le] at this
    · have := up (r - i) (by omega)
      rwa [Nat.sub_sub_self le] at this
  have right (k : ℕ) (hk : c + k ≤ n) : (i, c + k) ∈ R := by
    induction k with
    | zero => exact start
    | succ k ih =>
      exact closed _ (ih (by omega)) _ (mem_board.2 (by simp; omega)) (by simp [NextTo]; omega)
  have left (k : ℕ) (hk : k < c) : (i, c - k) ∈ R := by
    induction k with
    | zero => exact start
    | succ k ih =>
      exact closed _ (ih (by omega)) _ (mem_board.2 (by simp; omega)) (by simp [NextTo]; omega)
  rcases le_total c j with le | le
  · have := right (j - c) (by omega)
    rwa [Nat.add_sub_cancel' le] at this
  · have := left (c - j) (by omega)
    rwa [Nat.sub_sub_self le] at this

/-- A group stays a group if a stone is played on one of its liberties. -/
lemma IsGroup.play (G : IsGroup h n stones) {p : Point} (hp : p ∈ liberties h n stones) :
    IsGroup h n (insert p stones) := by
  obtain ⟨on_board, -, s, hs, next⟩ := mem_filter.1 hp
  have old {a b : Point} (ha : a ∈ stones) (hb : b ∈ stones) :
      Relation.ReflTransGen (Step (insert p stones)) a b :=
    (G.connected a ha b hb).mono fun _ _ step => ⟨mem_insert_of_mem step.1, step.2⟩
  refine ⟨insert_nonempty _ _, insert_subset on_board G.on_board, fun a ha b hb => ?_⟩
  rcases mem_insert.1 ha with rfl | ha' <;> rcases mem_insert.1 hb with rfl | hb'
  · exact .refl
  · exact .head ⟨mem_insert_of_mem hs, next⟩ (old hs hb')
  · exact (old ha' hs).tail ⟨mem_insert_self _ _, next.symm⟩
  · exact old ha' hb'

/-- If a group does not cover the board, a stone can be played on one of its liberties without losing
liberties. -/
lemma IsGroup.exists_play (G : IsGroup h n stones) (covers : ¬ Covers h n stones) :
    ∃ p ∈ liberties h n stones, #(liberties h n stones) ≤ #(liberties h n (insert p stones)) := by
  -- Some liberty `p` is next to an empty point `q` that is not a liberty
  obtain ⟨p, hp, q, hq, next⟩ : ∃ p ∈ liberties h n stones,
      ∃ q ∈ board h n \ (stones ∪ liberties h n stones), NextTo p q := by
    by_contra! none
    refine covers fun q hq empty => ?_
    have := board_subset_of_closed (h := h) (n := n) (R := stones ∪ liberties h n stones)
      (by obtain ⟨s, hs⟩ := G.nonempty; exact ⟨s, G.on_board hs, mem_union_left _ hs⟩)
      (fun a ha b hb next => by
        by_contra out
        rcases mem_union.1 ha with ha | ha
        · exact out (mem_union.2 (by
            by_cases b ∈ stones
            · left; assumption
            · right; exact mem_filter.2 ⟨hb, by assumption, a, ha, next.symm⟩))
        · exact none a ha b (mem_sdiff.2 ⟨hb, out⟩) next) hq
    rcases mem_union.1 this with hs | hl
    · exact absurd hs empty
    · exact (mem_filter.1 hl).2.2
  have hq' := mem_sdiff.1 hq
  have q_out : q ∉ stones ∧ q ∉ liberties h n stones := by simpa using hq'.2
  have q_ne_p : q ≠ p := fun e => q_out.2 (e ▸ hp)
  -- Playing on `p` loses the liberty `p` and gives the liberty `q`
  refine ⟨p, hp, ?_⟩
  have : insert q ((liberties h n stones).erase p) ⊆ liberties h n (insert p stones) := by
    intro a ha
    rcases mem_insert.1 ha with rfl | ha
    · exact mem_filter.2 ⟨hq'.1, by simp [q_out.1, q_ne_p], p, mem_insert_self _ _, next.symm⟩
    · obtain ⟨ne, ha⟩ := mem_erase.1 ha
      obtain ⟨on_board, empty, s, hs, near⟩ := mem_filter.1 ha
      exact mem_filter.2 ⟨on_board, by simp [empty, ne], s, mem_insert_of_mem hs, near⟩
  have := card_le_card this
  rw [card_insert_of_notMem (fun H => q_out.2 (mem_of_mem_erase H)), card_erase_of_mem hp] at this
  have := card_pos.2 ⟨p, hp⟩
  omega

/-- A group has fewer empty points after playing a stone on one of its liberties. -/
lemma IsGroup.fewer_empty (G : IsGroup h n stones) {p : Point} (hp : p ∈ liberties h n stones) :
    h * n - #(insert p stones) < h * n - #stones := by
  have p_empty : p ∉ stones := (mem_filter.1 hp).2.1
  have := card_le_card (G.play hp).on_board
  rw [card_board, card_insert_of_notMem p_empty] at this
  rw [card_insert_of_notMem p_empty]
  omega

/-- Lemma 1: there is a group with at least as many liberties that covers the board. -/
theorem exists_covering_group {stones : Finset Point} (G : IsGroup h n stones) :
    ∃ covering, IsGroup h n covering ∧ Covers h n covering ∧
      #(liberties h n stones) ≤ #(liberties h n covering) := by
  by_cases covers : Covers h n stones
  · exact ⟨stones, G, covers, le_rfl⟩
  obtain ⟨p, hp, more⟩ := G.exists_play covers
  have := G.fewer_empty hp
  obtain ⟨covering, H, C, le⟩ := exists_covering_group (G.play hp)
  exact ⟨covering, H, C, more.trans le⟩
termination_by h * n - #stones

/-- A group of `S` stones that covers the board has `h * n - S` liberties. -/
lemma card_liberties (G : IsGroup h n stones) (C : Covers h n stones) :
    #(liberties h n stones) + #stones = h * n := by
  have : liberties h n stones = board h n \ stones := by
    ext p
    simp only [liberties, mem_filter, mem_sdiff]
    exact ⟨fun H => ⟨H.1, H.2.1⟩, fun H => ⟨H.1, H.2, C p H.1 H.2⟩⟩
  rw [this, card_sdiff_add_card_eq_card G.on_board, card_board]

/-! ### Lemma 2 -/

/-- The corners that are touched by a part of the stones. -/
def touchedCorners (h n : ℕ) (part : Finset Point) : Finset (ℕ × ℕ) :=
  (corners h n).filter (Touched part)

/-- The blocks of the group that are complete if only a part of its stones has been played. -/
def completeBlocks (h n : ℕ) (stones part : Finset Point) : Finset (ℕ × ℕ) :=
  (corners h n).filter fun c => IsBlock h n stones c ∧ around c ⊆ part

/-- The 8 points around a new stone have an earlier stone or not:

    ul  up   ur
   left  N  right
    dl down  dr

If at least one of its 4 neighbours has an earlier stone, the number of new corners is at most 2.
If also one of its 4 neighbours has none, this is still true after adding the number of 2x2
squares of stones that `N` completes. -/
lemma new_corners : ∀ ul up ur left right dl down dr : Bool,
    (up ∨ down ∨ left ∨ right) →
    let new_ones := (if ul ∨ up ∨ left then 0 else 1) + (if up ∨ ur ∨ right then 0 else 1) +
      (if left ∨ dl ∨ down then 0 else 1) + (if right ∨ down ∨ dr then 0 else 1)
    let squares := (if ul ∧ up ∧ left then 1 else 0) + (if up ∧ ur ∧ right then 1 else 0) +
      (if left ∧ dl ∧ down then 1 else 0) + (if right ∧ down ∧ dr then 1 else 0)
    new_ones ≤ 2 ∧ (¬ (up ∧ down ∧ left ∧ right) → new_ones + squares ≤ 2) := by
  intro ul up ur left right dl down dr
  cases ul <;> cases up <;> cases ur <;> cases left <;> cases right <;> cases dl <;> cases down <;>
    cases dr <;> decide

/-- A stone that is played next to an earlier stone touches at most 2 new corners, minus the number
of blocks that it completes. -/
lemma play_next {part : Finset Point} {p s : Point} (part_of : part ⊆ stones)
    (on_board : stones ⊆ board h n) (hp : p ∈ stones) (new : p ∉ part) (hs : s ∈ part)
    (next : NextTo s p) :
    #(touchedCorners h n (insert p part)) + #(completeBlocks h n stones (insert p part)) ≤
      #(touchedCorners h n part) + #(completeBlocks h n stones part) + 2 := by
  obtain ⟨r, c, rfl⟩ : ∃ r c, p = (r + 1, c + 1) := by
    have := mem_board.1 (on_board hp)
    exact ⟨p.1 - 1, p.2 - 1, by ext <;> simp <;> omega⟩
  -- The 4 corners of the new stone
  let own : Finset (ℕ × ℕ) := {(r, c), (r, c + 1), (r + 1, c), (r + 1, c + 1)}
  have own_of_around {k : ℕ × ℕ} (hk : (r + 1, c + 1) ∈ around k) : k ∈ own := by
    obtain ⟨i, j⟩ := k
    simp only [around, own, mem_insert, mem_singleton, Prod.mk.injEq] at *
    omega
  have touched_new : touchedCorners h n (insert (r + 1, c + 1) part) ⊆
      touchedCorners h n part ∪ own.filter fun k => ¬ Touched part k := by
    intro k hk
    obtain ⟨on, q, hq, stone⟩ := mem_filter.1 hk
    by_cases old : Touched part k
    · exact mem_union_left _ (mem_filter.2 ⟨on, old⟩)
    · rcases mem_insert.1 stone with rfl | stone
      · exact mem_union_right _ (mem_filter.2 ⟨own_of_around hq, old⟩)
      · exact absurd ⟨q, hq, stone⟩ old
  have complete_new : completeBlocks h n stones (insert (r + 1, c + 1) part) ⊆
      completeBlocks h n stones part ∪ own.filter fun k =>
        (∃ q ∈ board h n, q ∉ stones ∧ NextTo (r + 1, c + 1) q) ∧
          ∀ q ∈ around k, q ≠ (r + 1, c + 1) → q ∈ part := by
    intro k hk
    obtain ⟨on, is_block, sub⟩ := mem_filter.1 hk
    by_cases mem : (r + 1, c + 1) ∈ around k
    · refine mem_union_right _ (mem_filter.2 ⟨own_of_around mem, (is_block _ mem).2, fun q hq ne => ?_⟩)
      exact (mem_insert.1 (sub hq)).resolve_left ne
    · refine mem_union_left _ (mem_filter.2 ⟨on, is_block, fun q hq => ?_⟩)
      exact (mem_insert.1 (sub hq)).resolve_left (fun e => mem (e ▸ hq))
  have touched_le := (card_le_card touched_new).trans (card_union_le _ _)
  have complete_le := (card_le_card complete_new).trans (card_union_le _ _)
  suffices #(own.filter fun k => ¬ Touched part k) + #(own.filter fun k =>
        (∃ q ∈ board h n, q ∉ stones ∧ NextTo (r + 1, c + 1) q) ∧
          ∀ q ∈ around k, q ≠ (r + 1, c + 1) → q ∈ part) ≤ 2 by omega
  -- The rest only depends on which of the 8 points around the new stone have an earlier stone
  have neighbour : (r, c + 1) ∈ part ∨ (r + 2, c + 1) ∈ part ∨ (r + 1, c) ∈ part ∨
      (r + 1, c + 2) ∈ part := by
    obtain ⟨i, j⟩ := s
    simp only [NextTo] at next
    rcases next with ⟨rfl, e | e⟩ | ⟨rfl, e | e⟩
    · obtain rfl : j = c := by omega
      tauto
    · obtain rfl : j = c + 2 := by omega
      tauto
    · obtain rfl : i = r := by omega
      tauto
    · obtain rfl : i = r + 2 := by omega
      tauto
  have empty (H : ∃ q ∈ board h n, q ∉ stones ∧ NextTo (r + 1, c + 1) q) :
      ¬ ((r, c + 1) ∈ part ∧ (r + 2, c + 1) ∈ part ∧ (r + 1, c) ∈ part ∧ (r + 1, c + 2) ∈ part) := by
    rintro ⟨up, down, left, right⟩
    obtain ⟨⟨i, j⟩, -, empty, next⟩ := H
    simp only [NextTo] at next
    rcases next with ⟨rfl, e | e⟩ | ⟨rfl, e | e⟩
    · obtain rfl : j = c + 2 := by omega
      exact empty (part_of right)
    · obtain rfl : j = c := by omega
      exact empty (part_of left)
    · obtain rfl : i = r + 2 := by omega
      exact empty (part_of down)
    · obtain rfl : i = r := by omega
      exact empty (part_of up)
  clear touched_new touched_le complete_new complete_le own_of_around
  have cases := new_corners (decide ((r, c) ∈ part)) (decide ((r, c + 1) ∈ part))
    (decide ((r, c + 2) ∈ part)) (decide ((r + 1, c) ∈ part)) (decide ((r + 1, c + 2) ∈ part))
    (decide ((r + 2, c) ∈ part)) (decide ((r + 2, c + 1) ∈ part)) (decide ((r + 2, c + 2) ∈ part))
    (by simpa using neighbour)
  simp only [decide_eq_true_eq] at cases
  have new_eq : #(own.filter fun k => ¬ Touched part k) =
      (if (r, c) ∈ part ∨ (r, c + 1) ∈ part ∨ (r + 1, c) ∈ part then 0 else 1) +
      (if (r, c + 1) ∈ part ∨ (r, c + 2) ∈ part ∨ (r + 1, c + 2) ∈ part then 0 else 1) +
      (if (r + 1, c) ∈ part ∨ (r + 2, c) ∈ part ∨ (r + 2, c + 1) ∈ part then 0 else 1) +
      (if (r + 1, c + 2) ∈ part ∨ (r + 2, c + 1) ∈ part ∨ (r + 2, c + 2) ∈ part then 0 else 1) := by
    simp only [card_filter, own]
    rw [sum_insert (by simp), sum_insert (by simp), sum_insert (by simp), sum_singleton]
    simp only [Touched, around, mem_insert, mem_singleton, exists_eq_or_imp, exists_eq_left, new,
      Nat.add_assoc, Nat.reduceAdd, false_or, or_false, ite_not]
  by_cases has_empty : ∃ q ∈ board h n, q ∉ stones ∧ NextTo (r + 1, c + 1) q
  · have squares_eq : #(own.filter fun k =>
        (∃ q ∈ board h n, q ∉ stones ∧ NextTo (r + 1, c + 1) q) ∧
          ∀ q ∈ around k, q ≠ (r + 1, c + 1) → q ∈ part) =
        (if (r, c) ∈ part ∧ (r, c + 1) ∈ part ∧ (r + 1, c) ∈ part then 1 else 0) +
        (if (r, c + 1) ∈ part ∧ (r, c + 2) ∈ part ∧ (r + 1, c + 2) ∈ part then 1 else 0) +
        (if (r + 1, c) ∈ part ∧ (r + 2, c) ∈ part ∧ (r + 2, c + 1) ∈ part then 1 else 0) +
        (if (r + 1, c + 2) ∈ part ∧ (r + 2, c + 1) ∈ part ∧ (r + 2, c + 2) ∈ part then 1 else 0) := by
      simp only [card_filter, own, has_empty, true_and]
      rw [sum_insert (by simp), sum_insert (by simp), sum_insert (by simp), sum_singleton]
      simp [around, Nat.add_assoc]
    rw [new_eq, squares_eq]
    exact cases.2 (by have := empty has_empty; tauto)
  · have squares_eq : #(own.filter fun k =>
        (∃ q ∈ board h n, q ∉ stones ∧ NextTo (r + 1, c + 1) q) ∧
          ∀ q ∈ around k, q ≠ (r + 1, c + 1) → q ∈ part) = 0 := by
      simp only [has_empty, false_and, filter_false, card_empty]
    rw [new_eq, squares_eq]
    exact cases.1

/-- If only a part of the group has been played, some other stone is next to a stone of that part. -/
lemma IsGroup.exists_next (G : IsGroup h n stones) {part : Finset Point} (part_of : part ⊆ stones)
    (nonempty : part.Nonempty) (ne : part ≠ stones) :
    ∃ s ∈ part, ∃ p ∈ stones, p ∉ part ∧ NextTo s p := by
  by_contra! none
  obtain ⟨s, hs⟩ := nonempty
  refine ne (part_of.antisymm fun p hp => ?_)
  have way := G.connected s (part_of hs) p hp
  clear hp
  induction way with
  | refl => exact hs
  | tail _ step ih =>
    by_contra out
    exact none _ ih _ step.1 out step.2

/-- The number of touched corners and blocks after playing `k` stones. -/
lemma IsGroup.play_stones (G : IsGroup h n stones) (k : ℕ) (hk : k + 1 ≤ #stones) :
    ∃ part ⊆ stones, #part = k + 1 ∧
      #(touchedCorners h n part) + #(completeBlocks h n stones part) ≤ 2 * (k + 1) + 2 := by
  induction k with
  | zero =>
    obtain ⟨p, hp⟩ := G.nonempty
    refine ⟨{p}, by simpa using hp, by simp, ?_⟩
    have no_block : completeBlocks h n stones {p} = ∅ := by
      refine filter_eq_empty_iff.2 fun c _ H => ?_
      have h1 := H.2 (show (c.1, c.2) ∈ around c by simp [around])
      have h2 := H.2 (show (c.1, c.2 + 1) ∈ around c by simp [around])
      rw [mem_singleton] at h1 h2
      simpa using congrArg Prod.snd (h1.trans h2.symm)
    have four : touchedCorners h n {p} ⊆
        {(p.1 - 1, p.2 - 1), (p.1 - 1, p.2), (p.1, p.2 - 1), (p.1, p.2)} := by
      intro ⟨i, j⟩ hc
      obtain ⟨-, q, hq, e⟩ := mem_filter.1 hc
      obtain rfl := mem_singleton.1 e
      simp only [around, mem_insert, mem_singleton] at hq ⊢
      rcases hq with rfl | rfl | rfl | rfl <;> simp
    have := (card_le_card four).trans card_le_four
    simp [no_block]; omega
  | succ k ih =>
    obtain ⟨part, part_of, card, le⟩ := ih (by omega)
    obtain ⟨s, hs, p, hp, new, next⟩ := G.exists_next part_of (card_pos.1 (by omega))
      (by rintro rfl; omega)
    refine ⟨insert p part, insert_subset hp part_of, by rw [card_insert_of_notMem new, card], ?_⟩
    have := play_next part_of G.on_board hp new hs next
    omega

lemma count_eq_card {P : ℕ × ℕ → Prop} [DecidablePred P] :
    count (fun i j => if P (i, j) then 1 else 0) 0 0 (h + 1) (n + 1) = #((corners h n).filter P) := by
  simp only [count, corners, card_filter, sum_product, Nat.zero_add]

/-- Lemma 2. -/
theorem IsGroup.lemma_2 (G : IsGroup h n stones) :
    (h + 1) * (n + 1) + count (block h n stones) 0 0 (h + 1) (n + 1) ≤
      2 * #stones + 2 + count (untouched stones) 0 0 (h + 1) (n + 1) := by
  have pos := card_pos.2 G.nonempty
  obtain ⟨part, part_of, card, le⟩ := G.play_stones (#stones - 1) (by omega)
  obtain rfl := eq_of_subset_of_card_le part_of (by omega)
  have blocks : count (block h n part) 0 0 (h + 1) (n + 1) = #(completeBlocks h n part part) := by
    unfold block completeBlocks
    rw [count_eq_card (P := IsBlock h n part)]
    congr 1
    refine filter_congr fun c _ => ⟨fun H => ⟨H, fun p hp => (H p hp).1⟩, fun H => H.1⟩
  have rest : count (untouched part) 0 0 (h + 1) (n + 1) + #(touchedCorners h n part) =
      (h + 1) * (n + 1) := by
    have : untouched part = fun i j => if ¬ Touched part (i, j) then 1 else 0 := by
      ext i j; by_cases T : Touched part (i, j) <;> simp [untouched, T]
    rw [this, count_eq_card (P := fun c => ¬ Touched part c), touchedCorners, add_comm,
      card_filter_add_card_filter_not, corners, card_product, card_range, card_range]
  omega

/-! ### Lemma 3 -/

/-- Lemma 3, and the block that has to be between two full columns or rows. -/
theorem cornerRules (on_board : stones ⊆ board h n) (C : Covers h n stones) :
    CornerRules (h + 1) (n + 1) (untouched stones) (block h n stones) := by
  have not_top (j : ℕ) : (0, j) ∉ stones := fun H => by simpa using mem_board.1 (on_board H)
  have not_left (i : ℕ) : (i, 0) ∉ stones := fun H => by simpa using mem_board.1 (on_board H)
  have not_bottom (j : ℕ) : (h + 1, j) ∉ stones := fun H => by simpa using mem_board.1 (on_board H)
  have not_right (i : ℕ) : (i, n + 1) ∉ stones := fun H => by simpa using mem_board.1 (on_board H)
  have reached (i j : ℕ) (hi : i < h) (hj : j < n) : (i + 1, j + 1) ∈ stones ∨
      (i, j + 1) ∈ stones ∨ (i + 2, j + 1) ∈ stones ∨ (i + 1, j) ∈ stones ∨
      (i + 1, j + 2) ∈ stones := by
    by_cases stone : (i + 1, j + 1) ∈ stones
    · exact .inl stone
    obtain ⟨⟨r, c⟩, hq, next⟩ := C (i + 1, j + 1) (mem_board.2 (by simp; omega)) stone
    simp only [NextTo] at next
    rcases next with ⟨rfl, e | e⟩ | ⟨rfl, e | e⟩
    · obtain rfl : c = j + 2 := by omega
      tauto
    · obtain rfl : c = j := by omega
      tauto
    · obtain rfl : r = i + 2 := by omega
      tauto
    · obtain rfl : r = i := by omega
      tauto
  have le_one (i j : ℕ) : untouched stones i j ≤ 1 := by unfold untouched; split_ifs <;> simp
  have not_both {i j i' j' : ℕ} (H : ¬ (untouched stones i j = 1 ∧ untouched stones i' j' = 1)) :
      untouched stones i j + untouched stones i' j' ≤ 1 := by
    have := le_one i j
    have := le_one i' j'
    omega
  exact {
    le_one := le_one
    diagonal_down := fun i j hi hj => not_both (by
      have := reached i j (by omega) (by omega)
      simp only [untouched_eq_one, Nat.add_assoc, Nat.reduceAdd]
      tauto)
    diagonal_up := fun i j hi hj => not_both (by
      have := reached i j (by omega) (by omega)
      simp only [untouched_eq_one, Nat.add_assoc, Nat.reduceAdd]
      tauto)
    no_single_in_row := fun i j hi hj => by
      simp only [untouched_eq_one, Nat.add_assoc, Nat.reduceAdd]
      tauto
    no_single_in_column := fun i j hi hj => by
      simp only [untouched_eq_one, Nat.add_assoc, Nat.reduceAdd]
      tauto
    no_single_at_left := fun i hi hj => by
      simp only [untouched_eq_one, Nat.zero_add]
      have := not_left i
      have := not_left (i + 1)
      tauto
    no_single_at_right := fun i j hi hj => by
      obtain rfl : n = j + 1 := by omega
      simp only [untouched_eq_one]
      have := not_right i
      have := not_right (i + 1)
      tauto
    no_single_at_top := fun j hi hj => by
      simp only [untouched_eq_one, Nat.zero_add]
      have := not_top j
      have := not_top (j + 1)
      tauto
    no_single_at_bottom := fun i j hi hj => by
      obtain rfl : h = i + 1 := by omega
      simp only [untouched_eq_one]
      have := not_bottom j
      have := not_bottom (j + 1)
      tauto
    block_between_columns := fun i j hi hj full => by
      obtain ⟨⟨a1, a2, a3, a4⟩, ⟨a5, a6, a7, a8⟩⟩ := by simpa [untouched_eq_one] using full 0
      obtain ⟨⟨b1, b2, b3, b4⟩, ⟨b5, b6, b7, b8⟩⟩ := by simpa [untouched_eq_one] using full 1
      obtain ⟨⟨c1, c2, c3, c4⟩, ⟨c5, c6, c7, c8⟩⟩ := by simpa [untouched_eq_one] using full 2
      -- The empty points at the left and at the right have a stone between them
      have s1 := by simpa [*] using reached i j (by omega) (by omega)
      have s2 := by simpa [*] using reached (i + 1) j (by omega) (by omega)
      have s3 := by simpa [*] using reached i (j + 3) (by omega) (by omega)
      have s4 := by simpa [*] using reached (i + 1) (j + 3) (by omega) (by omega)
      refine if_pos ?_
      simp only [IsBlock, around, mem_insert, mem_singleton, forall_eq_or_imp, forall_eq]
      exact ⟨⟨s1, (i + 1, j + 1), mem_board.2 (by simp; omega), a4, by simp [NextTo]⟩,
        ⟨s3, (i + 1, j + 4), mem_board.2 (by simp; omega), a7, by simp [NextTo]⟩,
        ⟨s2, (i + 2, j + 1), mem_board.2 (by simp; omega), b4, by simp [NextTo]⟩,
        ⟨s4, (i + 2, j + 4), mem_board.2 (by simp; omega), b7, by simp [NextTo]⟩⟩
    block_between_rows := fun i j hi hj full => by
      obtain ⟨⟨a1, a2, a3, a4⟩, ⟨a5, a6, a7, a8⟩⟩ := by simpa [untouched_eq_one] using full 0
      obtain ⟨⟨b1, b2, b3, b4⟩, ⟨b5, b6, b7, b8⟩⟩ := by simpa [untouched_eq_one] using full 1
      obtain ⟨⟨c1, c2, c3, c4⟩, ⟨c5, c6, c7, c8⟩⟩ := by simpa [untouched_eq_one] using full 2
      have s1 := by simpa [*] using reached i j (by omega) (by omega)
      have s2 := by simpa [*] using reached i (j + 1) (by omega) (by omega)
      have s3 := by simpa [*] using reached (i + 3) j (by omega) (by omega)
      have s4 := by simpa [*] using reached (i + 3) (j + 1) (by omega) (by omega)
      refine if_pos ?_
      simp only [IsBlock, around, mem_insert, mem_singleton, forall_eq_or_imp, forall_eq]
      exact ⟨⟨s1, (i + 1, j + 1), mem_board.2 (by simp; omega), a4, by simp [NextTo]⟩,
        ⟨s2, (i + 1, j + 2), mem_board.2 (by simp; omega), b4, by simp [NextTo]⟩,
        ⟨s3, (i + 4, j + 1), mem_board.2 (by simp; omega), a6, by simp [NextTo]⟩,
        ⟨s4, (i + 4, j + 2), mem_board.2 (by simp; omega), b6, by simp [NextTo]⟩⟩ }

end Liberties
