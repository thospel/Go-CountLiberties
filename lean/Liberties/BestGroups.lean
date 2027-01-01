import Liberties.OnlyCombs
import Liberties.Theorem

/-!
# The best groups on a board with a side that is a multiple of 3

Part 3 of COUNT_PROOF.md: a group with the highest number of liberties is one of the combs, or for a square
board one that is seen in the mirror.
-/

namespace Liberties

open Finset

variable {h n w ends p left right : ℕ} {stones : Finset Point}

/-- A group with the highest number of liberties. -/
def IsBest (h n : ℕ) (stones : Finset Point) : Prop :=
  IsGroup h n stones ∧ #(liberties h n stones) = formula h n

lemma IsBest.mirror (B : IsBest h n stones) : IsBest n h (mirror stones) :=
  ⟨B.1.mirror, by rw [card_liberties_mirror, B.2, formula_swap]⟩

/-- The formula on these boards, without a division. -/
lemma formula_add (hw : 2 ≤ w) (hh : 4 ≤ h) (sides : h % 3 ≠ 0 ∨ 3 * w ≤ h) :
    formula h (3 * w) + (h + 1) * w = h * (3 * w) := by
  have := formula_multiple (h := h) (w := w) hh (by omega) rfl sides
  nlinarith

/-- A best group that covers the board has the lowest number of stones. -/
lemma IsBest.card (B : IsBest h (3 * w) stones) (C : Covers h (3 * w) stones) (hw : 2 ≤ w) (hh : 4 ≤ h)
    (sides : h % 3 ≠ 0 ∨ 3 * w ≤ h) : #stones = (h + 1) * w := by
  have := formula_add hw hh sides
  have := card_liberties B.1 C
  have := B.2
  omega

/-- The combs are best groups. -/
theorem IsChoice.isBest (I : IsChoice h w 3 p left right) (hw : 2 ≤ w) (hh : 4 ≤ h)
    (sides : h % 3 ≠ 0 ∨ 3 * w ≤ h) : IsBest h (3 * w) (bestComb h w p left right) := by
  have G := I.isGroup hw hh
  refine ⟨G, (liberties_le_formula (by omega) (by omega) G).antisymm ?_⟩
  have := I.le_liberties hw hh
  have := formula_add hw hh sides
  omega

lemma IsChoice.of_covering (I : IsChoice h w 2 p left right) : IsChoice h w 3 p left right :=
  ⟨I.bar, I.wide, by have := I.left_lt; omega, by have := I.right_lt; omega, I.not_next_to_edge⟩

/-- The best groups that cover the board. -/
theorem IsBest.covering (B : IsBest h (3 * w) stones) (C : Covers h (3 * w) stones) (hw : 2 ≤ w)
    (hh : 4 ≤ h) (sides : h % 3 ≠ 0 ∨ 3 * w ≤ h) :
    (∃ p left right, IsChoice h w 2 p left right ∧ stones = bestComb h w p left right) ∨
      h = 3 * w ∧ ∃ p left right, IsChoice h w 2 p left right ∧
        Liberties.mirror stones = bestComb h w p left right := by
  have lowest := B.card C hw hh sides
  rcases B.1.twoTouched C hw sides lowest with two_touched | ⟨square, two_touched⟩
  · exact .inl (B.1.eq_bestComb C hw hh lowest two_touched)
  · refine .inr ⟨square, ?_⟩
    subst square
    exact B.1.mirror.eq_bestComb C.mirror hw hh (by rw [card_mirror, lowest]) two_touched

/-! ### Which stones can be taken away -/

/-- Columns 2, 5, ... are the only ones with a stone outside the bar. -/
lemma InBestComb.in_bar {i j : ℕ} (H : InBestComb h w p left right i j) (not_tooth : j % 3 ≠ 2) :
    i = p := by
  unfold InBestComb at H
  omega

/-- `stones` is a comb without its stone in row `a` and column `b`. -/
def IsCombWithout (h w p left right a b : ℕ) (stones : Finset Point) : Prop :=
  InBestComb h w p left right a b ∧
    ∀ i j, (i, j) ∈ stones ↔ InBestComb h w p left right i j ∧ ¬ (i = a ∧ j = b)

variable {a b : ℕ}

/-- The stone where the bar and a tooth cross can't be taken away: the rest of the tooth is not connected to
the other columns. -/
lemma IsCombWithout.not_crossing (W : IsCombWithout h w p left right a b stones) (hw : 2 ≤ w)
    (hh : 4 ≤ h) (bar : 1 ≤ p ∧ p ≤ h) (G : IsGroup h n stones) (in_bar : a = p)
    (tooth : b % 3 = 2) : False := by
  have column : b < 3 * w := by
    have := W.1
    unfold InBestComb at this
    omega
  obtain ⟨r, hr, ne⟩ : ∃ r, InBestComb h w p left right r b ∧ r ≠ a := by
    by_cases p ≤ 2
    · exact ⟨p + 1, .inr (.inl ⟨tooth, column, by omega, by unfold EdgeNextToBar; omega⟩), by omega⟩
    · exact ⟨p - 1, .inr (.inl ⟨tooth, column, by omega, by unfold EdgeNextToBar; omega⟩), by omega⟩
  obtain ⟨d, hd, other⟩ : ∃ d, InBestComb h w p left right p d ∧ d ≠ b := by
    by_cases b = 2
    · exact ⟨3, .inl (by omega), by omega⟩
    · exact ⟨2, .inl (by omega), by omega⟩
  obtain ⟨i, j, i', j', stone, stone', inside, outside, next⟩ := G.exists_border (fun s => s.2 = b)
    ((W.2 r b).2 ⟨hr, by omega⟩) rfl ((W.2 p d).2 ⟨hd, by omega⟩) other
  have stone := ((W.2 _ _).1 stone).2
  have stone' := ((W.2 _ _).1 stone').1.in_bar
  simp only [NextTo] at inside outside next
  omega

/-- A stone of the bar between 2 teeth can't be taken away: the columns at its left are not connected to the
columns at its right. -/
lemma IsCombWithout.not_between (W : IsCombWithout h w p left right a b stones) (G : IsGroup h n stones)
    (in_bar : a = p) (between : 2 < b ∧ b + 1 < 3 * w) (not_tooth : b % 3 ≠ 2) : False := by
  obtain ⟨i, j, i', j', stone, stone', inside, outside, next⟩ := G.exists_border (fun s => s.2 < b)
    ((W.2 p 2).2 ⟨.inl (by omega), by omega⟩) (by simp; omega)
    ((W.2 p (3 * w - 1)).2 ⟨.inl (by omega), by omega⟩) (by simp; omega)
  have stone' := (W.2 _ _).1 stone'
  have := stone'.1.in_bar
  simp only [NextTo] at inside outside next
  omega

/-- A stone of a tooth between the bar and the end of that tooth can't be taken away: the stones at the other
side of it are not connected to the bar. -/
lemma IsCombWithout.not_inner (W : IsCombWithout h w p left right a b stones) (G : IsGroup h n stones)
    (ne : a ≠ p) (tooth : b % 3 = 2 ∧ b < 3 * w) (inner : 1 < a ∧ a < h) : False := by
  obtain ⟨r, hr, beyond⟩ : ∃ r, (1 ≤ r ∧ r ≤ h) ∧ (p < a ∧ r = a + 1 ∨ a < p ∧ r + 1 = a) := by
    by_cases p < a
    · exact ⟨a + 1, by omega⟩
    · exact ⟨a - 1, by omega⟩
  by_cases edge : EdgeNextToBar h p r
  · unfold EdgeNextToBar at edge; omega
  obtain ⟨i, j, i', j', stone, stone', inside, outside, next⟩ :=
    G.exists_border (fun s => s.2 = b ∧ (p < a ∧ a < s.1 ∨ a < p ∧ s.1 < a))
      ((W.2 r b).2 ⟨.inr (.inl ⟨tooth.1, tooth.2, hr, edge⟩), by omega⟩) (by simp; omega)
      ((W.2 p b).2 ⟨.inl (by omega), by omega⟩) (by simp; omega)
  have stone' := (W.2 _ _).1 stone'
  have := stone'.1.in_bar
  simp only [NextTo] at inside outside next
  omega

/-- If the end of a tooth is taken away, 2 liberties are lost and only 1 is won. -/
lemma IsCombWithout.fewer_liberties (W : IsCombWithout h w p left right a b stones) (hh : 4 ≤ h)
    (mem : ∀ i j, (i, j) ∈ bestComb h w p left right ↔ InBestComb h w p left right i j)
    (tooth : b % 3 = 2 ∧ b < 3 * w) (far : a = 1 ∧ 3 ≤ p ∨ a = h ∧ p + 2 ≤ h) :
    #(liberties h (3 * w) stones) < #(liberties h (3 * w) (bestComb h w p left right)) := by
  have lost (j : ℕ) (hj : j + 1 = b ∨ j = b + 1) :
      (a, j) ∈ liberties h (3 * w) (bestComb h w p left right) ∧
        (a, j) ∉ liberties h (3 * w) stones := by
    constructor
    · refine mem_filter.2 ⟨mem_board.2 (by simp; omega), fun H => ?_, (a, b), (mem a b).2 W.1,
        .inl ⟨rfl, by simp; omega⟩⟩
      have := ((mem a j).1 H).in_bar
      omega
    · intro H
      obtain ⟨-, -, ⟨i', j'⟩, stone, next⟩ := mem_filter.1 H
      have stone := (W.2 _ _).1 stone
      have := stone.1.in_bar
      simp only [NextTo] at next
      omega
  have sub : liberties h (3 * w) stones ⊆
      insert (a, b) (((liberties h (3 * w) (bestComb h w p left right)).erase (a, b - 1)).erase
        (a, b + 1)) := by
    intro ⟨i, j⟩ hq
    by_cases same : i = a ∧ j = b
    · rw [same.1, same.2]; exact mem_insert_self _ _
    obtain ⟨on, empty, t, ht, next⟩ := mem_filter.1 hq
    refine mem_insert_of_mem (mem_erase.2 ⟨fun e => ?_, mem_erase.2 ⟨fun e => ?_,
      mem_filter.2 ⟨on, fun H => ?_, t, ?_, next⟩⟩⟩)
    · rw [e] at hq; exact (lost (b + 1) (.inr rfl)).2 hq
    · rw [e] at hq; exact (lost (b - 1) (by omega)).2 hq
    · exact empty ((W.2 i j).2 ⟨(mem i j).1 H, same⟩)
    · exact (mem _ _).2 ((W.2 _ _).1 ht).1
  have := card_le_card sub
  have := card_insert_le (a, b) (((liberties h (3 * w) (bestComb h w p left right)).erase
    (a, b - 1)).erase (a, b + 1))
  have first := (lost (b - 1) (by omega)).1
  have second := mem_erase.2 ⟨show (a, b + 1) ≠ (a, b - 1) by simp; omega, (lost (b + 1) (.inr rfl)).1⟩
  have := card_erase_add_one first
  have := card_erase_add_one second
  omega

/-- Without its extra stone at the left a comb is the one with the third choice for the left end. -/
lemma IsCombWithout.of_left (W : IsCombWithout h w p left right a b stones) (hw : 2 ≤ w) (hh : 4 ≤ h)
    (extra : EdgeNextToBar h p a ∧ left = 0 ∧ b = 2 ∨ a = p ∧ left = 1 ∧ b = 1) (i j : ℕ) :
    (i, j) ∈ stones ↔ InBestComb h w p 2 right i j := by
  rw [W.2]
  clear W
  constructor
  · rintro ⟨H | H | ⟨edge, H | H⟩ | ⟨in_bar, H | H⟩, other⟩
    · exact .inl H
    · exact .inr (.inl H)
    · unfold EdgeNextToBar at *; omega
    · exact .inr (.inr (.inl ⟨edge, .inr H⟩))
    · omega
    · exact .inr (.inr (.inr ⟨in_bar, .inr H⟩))
  · rintro (H | H | ⟨edge, H | H⟩ | ⟨in_bar, H | H⟩)
    · exact ⟨.inl H, by unfold EdgeNextToBar at *; omega⟩
    · exact ⟨.inr (.inl H), by unfold EdgeNextToBar at *; omega⟩
    · omega
    · exact ⟨.inr (.inr (.inl ⟨edge, .inr H⟩)), by omega⟩
    · omega
    · exact ⟨.inr (.inr (.inr ⟨in_bar, .inr H⟩)), by omega⟩

/-- The same for the right end. -/
lemma IsCombWithout.of_right (W : IsCombWithout h w p left right a b stones) (hw : 2 ≤ w) (hh : 4 ≤ h)
    (extra : EdgeNextToBar h p a ∧ right = 0 ∧ b + 1 = 3 * w ∨ a = p ∧ right = 1 ∧ b = 3 * w)
    (i j : ℕ) : (i, j) ∈ stones ↔ InBestComb h w p left 2 i j := by
  rw [W.2]
  clear W
  constructor
  · rintro ⟨H | H | ⟨edge, H | H⟩ | ⟨in_bar, H | H⟩, other⟩
    · exact .inl H
    · exact .inr (.inl H)
    · exact .inr (.inr (.inl ⟨edge, .inl H⟩))
    · unfold EdgeNextToBar at *; omega
    · exact .inr (.inr (.inr ⟨in_bar, .inl H⟩))
    · omega
  · rintro (H | H | ⟨edge, H | H⟩ | ⟨in_bar, H | H⟩)
    · exact ⟨.inl H, by unfold EdgeNextToBar at *; omega⟩
    · exact ⟨.inr (.inl H), by unfold EdgeNextToBar at *; omega⟩
    · exact ⟨.inr (.inr (.inl ⟨edge, .inl H⟩)), by omega⟩
    · omega
    · exact ⟨.inr (.inr (.inr ⟨in_bar, .inl H⟩)), by omega⟩
    · omega

/-- If a stone is taken away from a comb, and what is left is a group with as many liberties, then
it was an extra stone. -/
theorem IsChoice.take_away (I : IsChoice h w 3 p left right) (hw : 2 ≤ w) (hh : 4 ≤ h) {s : Point}
    (new : s ∉ stones) (comb : insert s stones = bestComb h w p left right)
    (G : IsGroup h (3 * w) stones) (as_many : #(liberties h (3 * w) (bestComb h w p left right)) ≤
      #(liberties h (3 * w) stones)) :
    ∃ left' right', IsChoice h w 3 p left' right' ∧ stones = bestComb h w p left' right' := by
  obtain ⟨a, b⟩ := s
  have bar := I.bar
  have W : IsCombWithout h w p left right a b stones := by
    refine ⟨by rw [← I.mem hw hh, ← comb]; exact mem_insert_self _ _, fun i j => ?_⟩
    rw [← I.mem hw hh, ← comb, mem_insert, Prod.mk.injEq]
    constructor
    · refine fun H => ⟨.inr H, ?_⟩
      rintro ⟨rfl, rfl⟩
      exact new H
    · rintro ⟨H | H, ne⟩
      · exact absurd H ne
      · exact H
  -- An extra stone
  have at_left (extra : EdgeNextToBar h p a ∧ left = 0 ∧ b = 2 ∨ a = p ∧ left = 1 ∧ b = 1) :
      ∃ left' right', IsChoice h w 3 p left' right' ∧ stones = bestComb h w p left' right' := by
    have J : IsChoice h w 3 p 2 right := ⟨bar, I.wide, by omega, I.right_lt, fun no => by
      have := I.not_next_to_edge no
      unfold EdgeNextToBar at extra
      omega⟩
    exact ⟨2, right, J, ext fun ⟨i, j⟩ => by rw [W.of_left hw hh extra, J.mem hw hh]⟩
  have at_right (extra : EdgeNextToBar h p a ∧ right = 0 ∧ b + 1 = 3 * w ∨
      a = p ∧ right = 1 ∧ b = 3 * w) :
      ∃ left' right', IsChoice h w 3 p left' right' ∧ stones = bestComb h w p left' right' := by
    have J : IsChoice h w 3 p left 2 := ⟨bar, I.wide, I.left_lt, by omega, fun no => by
      have := I.not_next_to_edge no
      unfold EdgeNextToBar at extra
      omega⟩
    exact ⟨left, 2, J, ext fun ⟨i, j⟩ => by rw [W.of_right hw hh extra, J.mem hw hh]⟩
  rcases W.1 with ⟨in_bar, H⟩ | ⟨b3, lt, ha, not_edge⟩ | ⟨edge, H | H⟩ | ⟨in_bar, H | H⟩
  · exfalso
    by_cases tooth : b % 3 = 2
    · exact W.not_crossing hw hh bar G in_bar tooth
    · exact W.not_between G in_bar (by omega) tooth
  · exfalso
    by_cases in_bar : a = p
    · exact W.not_crossing hw hh bar G in_bar b3
    by_cases inner : 1 < a ∧ a < h
    · exact W.not_inner G in_bar ⟨b3, lt⟩ inner
    · have := W.fewer_liberties hh (fun _ _ => I.mem hw hh) ⟨b3, lt⟩
        (by unfold EdgeNextToBar at not_edge; omega)
      omega
  · exact at_left (.inl ⟨edge, H⟩)
  · exact at_right (.inl ⟨edge, H⟩)
  · exact at_left (.inr ⟨in_bar, H⟩)
  · exact at_right (.inr ⟨in_bar, H⟩)

/-- Every best group is one of the combs, or for a square board one that is seen in the mirror. -/
theorem IsBest.eq_bestComb {stones : Finset Point} (B : IsBest h (3 * w) stones) (hw : 2 ≤ w)
    (hh : 4 ≤ h) (sides : h % 3 ≠ 0 ∨ 3 * w ≤ h) :
    (∃ p left right, IsChoice h w 3 p left right ∧ stones = bestComb h w p left right) ∨
      h = 3 * w ∧ ∃ p left right, IsChoice h w 3 p left right ∧
        Liberties.mirror stones = bestComb h w p left right := by
  by_cases C : Covers h (3 * w) stones
  · rcases B.covering C hw hh sides with ⟨p, left, right, I, e⟩ | ⟨square, p, left, right, I, e⟩
    · exact .inl ⟨p, left, right, I.of_covering, e⟩
    · exact .inr ⟨square, p, left, right, I.of_covering, e⟩
  -- Play one stone without losing liberties. The larger group is a comb, and now take that stone away
  obtain ⟨s, hs, more⟩ := B.1.exists_play C
  have := B.1.fewer_empty hs
  have new : s ∉ stones := (mem_filter.1 hs).2.1
  have H := B.1.play hs
  have D : IsBest h (3 * w) (insert s stones) :=
    ⟨H, (liberties_le_formula (by omega) (by omega) H).antisymm (B.2 ▸ more)⟩
  rcases IsBest.eq_bestComb D hw hh sides with
    ⟨p, left, right, I, e⟩ | ⟨square, p, left, right, I, e⟩
  · obtain ⟨left', right', J, e'⟩ := I.take_away hw hh new e B.1 (by rw [← e, D.2, B.2])
    exact .inl ⟨p, left', right', J, e'⟩
  · refine .inr ⟨square, p, ?_⟩
    subst square
    refine I.take_away hw hh (s := s.swap) (stones := Liberties.mirror stones) ?_ ?_ B.1.mirror ?_
    · rintro H
      exact new (mem_mirror.1 H)
    · rw [← e, Liberties.mirror, Liberties.mirror, image_insert]
    · rw [← e, card_liberties_mirror, card_liberties_mirror, D.2, B.2]
termination_by h * (3 * w) - #stones

end Liberties
