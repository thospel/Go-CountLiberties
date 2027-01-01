import Liberties.BestGroups
import Liberties.GraphTheory
import Mathlib.Data.Set.Card

/-!
# The number of best groups

The theorems of COUNT_PROOF.md, for boards with both sides at least 4 and at least one side a multiple
of 3. Groups that are the same after turning or mirroring the board are counted separately.

The first part has the 2 numbers that are needed to read the theorems at the end of this file:

* `number_of_best_groups`: how many groups have the highest number of liberties;
* `number_of_smallest_dominating_sets`: how many connected dominating sets of the grid graph have the
  smallest size. In Go: how many groups cover the board with the lowest number of stones.

Everything else in these theorems comes from `Liberties/Definitions.lean`, from the start of
`Liberties/GraphTheory.lean` and from Mathlib. `Set.ncard` is the number of elements of a set.
-/

namespace Liberties

open Finset

/-- The number of groups with the highest number of liberties on a board of `h` rows and `n`
columns. -/
def numberOfBestGroups (h n : ℕ) : ℕ :=
  if h = n then if h = 6 then 44 else 36
  else if h = 6 then n + 16
  else if n = 6 then h + 16
  else 18

/-- The number of smallest connected dominating sets of the grid with `h` rows of `n` vertices. -/
def numberOfSmallestDominatingSets (h n : ℕ) : ℕ :=
  if h = n then if h = 6 then 24 else 16
  else if h = 6 then n + 6
  else if n = 6 then h + 6
  else 8

variable {h n w ends : ℕ} {stones : Finset Point}

/-! ### Count the combs -/

/-- All choices for the row of the bar and for both ends of it. -/
def choices (h w ends : ℕ) : Finset (ℕ × ℕ × ℕ) :=
  ({2, h - 1} ×ˢ range ends ×ˢ range ends) ∪
    if w = 2 then (Icc 1 h \ {2, h - 1}) ×ˢ {(0, 0)} else ∅

lemma mem_choices (hw : 2 ≤ w) (hh : 4 ≤ h) (ends_pos : 0 < ends) {p left right : ℕ} :
    (p, left, right) ∈ choices h w ends ↔ IsChoice h w ends p left right := by
  have : (p, left, right) ∈ choices h w ends ↔
      (p = 2 ∨ p = h - 1) ∧ left < ends ∧ right < ends ∨
        w = 2 ∧ ((1 ≤ p ∧ p ≤ h) ∧ ¬ (p = 2 ∨ p = h - 1)) ∧ left = 0 ∧ right = 0 := by
    unfold choices
    split_ifs with two
    · simp [two]; omega
    · simp [two]
  rw [this]
  constructor
  · intro H
    exact ⟨by omega, by omega, by omega, by omega, by omega⟩
  · rintro ⟨bar, wide, left_lt, right_lt, no_edge⟩
    omega

lemma card_choices (hh : 4 ≤ h) :
    #(choices h w ends) = 2 * (ends * ends) + if w = 2 then h - 2 else 0 := by
  have pair : #({2, h - 1} : Finset ℕ) = 2 := card_pair (by omega)
  unfold choices
  split_ifs
  · rw [card_union_of_disjoint, card_product, card_product, card_product, card_range, pair,
      card_singleton, card_sdiff_of_subset, pair, Nat.card_Icc]
    · omega
    · intro i hi
      simp only [mem_insert, mem_singleton] at hi
      exact mem_Icc.2 (by omega)
    · refine disjoint_left.2 fun q hq hq' => ?_
      exact (mem_sdiff.1 (mem_product.1 hq').1).2 (mem_product.1 hq).1
  · rw [union_empty, card_product, card_product, card_range, pair]; omega

/-! These 4 points show which choice was made for the ends of the bar. -/

lemma in_column_2 {p c l r : ℕ} (hw : 2 ≤ w) (hh : 4 ≤ h) (edge : EdgeNextToBar h p c) :
    InBestComb h w p l r c 2 ↔ l = 0 := by
  unfold InBestComb EdgeNextToBar at *; omega

lemma in_column_1 {p l r : ℕ} : InBestComb h w p l r p 1 ↔ l = 1 := by
  unfold InBestComb; omega

lemma in_column_before_last {p c l r : ℕ} (hw : 2 ≤ w) (hh : 4 ≤ h) (edge : EdgeNextToBar h p c) :
    InBestComb h w p l r c (3 * w - 1) ↔ r = 0 := by
  unfold InBestComb EdgeNextToBar at *; omega

lemma in_last_column {p l r : ℕ} (hw : 2 ≤ w) : InBestComb h w p l r p (3 * w) ↔ r = 1 := by
  unfold InBestComb; omega

/-- Different choices give different combs. -/
lemma bestComb_injOn (hw : 2 ≤ w) (hh : 4 ≤ h) (pos : 0 < ends) (le : ends ≤ 3) :
    Set.InjOn (fun c : ℕ × ℕ × ℕ => bestComb h w c.1 c.2.1 c.2.2) (choices h w ends) := by
  rintro ⟨p, l, r⟩ hc ⟨p', l', r'⟩ hc' same
  have I := (mem_choices hw hh pos).1 (mem_coe.1 hc)
  have I' := (mem_choices hw hh pos).1 (mem_coe.1 hc')
  simp only at same
  have iff (i j : ℕ) : InBestComb h w p l r i j ↔ InBestComb h w p' l' r' i j := by
    rw [← I.mem hw hh, ← I'.mem hw hh, same]
  obtain rfl : p = p' := ((iff p 3).1 (.inl (by omega))).in_bar (by omega)
  have l_lt := I.left_lt
  have r_lt := I.right_lt
  have l_lt' := I'.left_lt
  have r_lt' := I'.right_lt
  have bar := I.bar
  by_cases next_to_edge : p = 2 ∨ p + 1 = h
  swap
  · have := I.not_next_to_edge next_to_edge
    have := I'.not_next_to_edge next_to_edge
    rw [Prod.mk.injEq, Prod.mk.injEq]
    omega
  obtain ⟨c, edge⟩ : ∃ c, EdgeNextToBar h p c := by
    rcases next_to_edge with H | H
    · exact ⟨1, .inl ⟨H, rfl⟩⟩
    · exact ⟨h, .inr ⟨H, rfl⟩⟩
  have left_0 := iff c 2
  have left_1 := iff p 1
  have right_0 := iff c (3 * w - 1)
  have right_1 := iff p (3 * w)
  rw [in_column_2 hw hh edge, in_column_2 hw hh edge] at left_0
  rw [in_column_1, in_column_1] at left_1
  rw [in_column_before_last hw hh edge, in_column_before_last hw hh edge] at right_0
  rw [in_last_column hw, in_last_column hw] at right_1
  rw [Prod.mk.injEq, Prod.mk.injEq]
  omega

/-- Column 3 of the points has only 1 stone in a comb, but at least 2 if the comb is seen in
the mirror. -/
lemma bestComb_ne_mirror {p l r p' l' r' : ℕ} (hw : 2 ≤ w) (I : IsChoice (3 * w) w ends p l r)
    (I' : IsChoice (3 * w) w ends p' l' r') :
    mirror (bestComb (3 * w) w p' l' r') ≠ bestComb (3 * w) w p l r := by
  intro same
  have iff (i j : ℕ) : InBestComb (3 * w) w p' l' r' j i ↔ InBestComb (3 * w) w p l r i j := by
    rw [← I.mem hw (by omega), ← I'.mem hw (by omega), ← same, mem_mirror]
  have tooth (j : ℕ) (H : j % 3 = 2 ∧ j < 3 * w) : InBestComb (3 * w) w p l r j 3 :=
    (iff j 3).1 (.inr (.inl ⟨H.1, H.2, by omega, by unfold EdgeNextToBar; omega⟩))
  have := (tooth 2 (by omega)).in_bar (by omega)
  have := (tooth 5 (by omega)).in_bar (by omega)
  omega

/-- The number of groups that are a comb, or for a square board one that is seen in the mirror. -/
lemma ncard_combs (hw : 2 ≤ w) (hh : 4 ≤ h) (pos : 0 < ends) (le : ends ≤ 3)
    (P : Finset Point → Prop) (combs : ∀ stones, P stones ↔
      (∃ p l r, IsChoice h w ends p l r ∧ stones = bestComb h w p l r) ∨
        h = 3 * w ∧ ∃ p l r, IsChoice h w ends p l r ∧ mirror stones = bestComb h w p l r) :
    {stones | P stones}.ncard = (if h = 3 * w then 2 else 1) *
      (2 * (ends * ends) + if w = 2 then h - 2 else 0) := by
  obtain ⟨standing, standing_eq⟩ : ∃ standing, standing =
    (choices h w ends).image fun c => bestComb h w c.1 c.2.1 c.2.2 := ⟨_, rfl⟩
  have card_standing : #standing = 2 * (ends * ends) + if w = 2 then h - 2 else 0 := by
    rw [standing_eq, card_image_of_injOn (bestComb_injOn hw hh pos le), card_choices hh]
  have mem_standing (stones : Finset Point) : stones ∈ standing ↔
      ∃ p l r, IsChoice h w ends p l r ∧ stones = bestComb h w p l r := by
    simp only [standing_eq, mem_image, Prod.exists, mem_choices hw hh pos, eq_comm]
  by_cases square : h = 3 * w
  · have : {stones | P stones} = ↑(standing ∪ standing.image mirror) := by
      ext stones
      rw [Set.mem_setOf_eq, combs, mem_coe, mem_union, mem_image, mem_standing]
      refine or_congr .rfl ⟨fun ⟨_, H⟩ => ⟨_, (mem_standing _).2 H, mirror_mirror⟩, ?_⟩
      rintro ⟨s, hs, rfl⟩
      rw [mirror_mirror]
      exact ⟨square, (mem_standing _).1 hs⟩
    rw [this, Set.ncard_coe_finset, card_union_of_disjoint, card_image_of_injective, card_standing,
      if_pos square]
    · omega
    · exact Function.LeftInverse.injective fun _ => mirror_mirror
    · refine disjoint_left.2 fun s hs hs' => ?_
      obtain ⟨s', stands, rfl⟩ := mem_image.1 hs'
      obtain ⟨p, l, r, I, e⟩ := (mem_standing _).1 hs
      obtain ⟨p', l', r', I', rfl⟩ := (mem_standing _).1 stands
      subst square
      exact bestComb_ne_mirror hw I I' e
  · have : {stones | P stones} = ↑standing := by
      ext stones
      rw [Set.mem_setOf_eq, combs, mem_coe, mem_standing]
      simp only [square, false_and, or_false]
    rw [this, Set.ncard_coe_finset, card_standing, if_neg square, Nat.one_mul]

/-! ### Both directions of the board -/

lemma ncard_best (hw : 2 ≤ w) (hh : 4 ≤ h) (sides : h % 3 ≠ 0 ∨ 3 * w ≤ h) :
    {stones | IsBest h (3 * w) stones}.ncard = numberOfBestGroups h (3 * w) := by
  rw [ncard_combs hw hh (ends := 3) (by omega) le_rfl]
  · unfold numberOfBestGroups
    split_ifs <;> omega
  · refine fun stones => ⟨fun B => B.eq_bestComb hw hh sides, ?_⟩
    rintro (⟨p, l, r, I, rfl⟩ | ⟨square, p, l, r, I, e⟩)
    · exact I.isBest hw hh sides
    · subst square
      rw [← mirror_mirror (stones := stones), e]
      exact (I.isBest hw hh sides).mirror

lemma ncard_covering (hw : 2 ≤ w) (hh : 4 ≤ h) (sides : h % 3 ≠ 0 ∨ 3 * w ≤ h) :
    {stones | IsBest h (3 * w) stones ∧ Covers h (3 * w) stones}.ncard =
      numberOfSmallestDominatingSets h (3 * w) := by
  rw [ncard_combs hw hh (ends := 2) (by omega) (by omega)]
  · unfold numberOfSmallestDominatingSets
    split_ifs <;> omega
  · refine fun stones => ⟨fun B => B.1.covering B.2 hw hh sides, ?_⟩
    rintro (⟨p, l, r, I, rfl⟩ | ⟨square, p, l, r, I, e⟩)
    · exact ⟨I.of_covering.isBest hw hh sides, I.covers hw hh⟩
    · subst square
      rw [← mirror_mirror (stones := stones), e]
      exact ⟨(I.of_covering.isBest hw hh sides).mirror, (I.covers hw hh).mirror⟩

/-- Swapping the sides of the board does not change a number of groups. -/
lemma ncard_mirror {P Q : Finset Point → Prop} (PQ : ∀ stones, P stones → Q (mirror stones))
    (QP : ∀ stones, Q stones → P (mirror stones)) :
    {stones | P stones}.ncard = {stones | Q stones}.ncard := by
  have : {stones | Q stones} = mirror '' {stones | P stones} := by
    ext stones
    exact ⟨fun H => ⟨_, QP _ H, mirror_mirror⟩, by rintro ⟨s, hs, rfl⟩; exact PQ _ hs⟩
  rw [this, Set.ncard_image_of_injective]
  exact Function.LeftInverse.injective fun _ => mirror_mirror

/-- After swapping the sides if needed, the number of columns is a multiple of 3, and it is the smaller side
if both are one. -/
lemma columns_multiple (P : ℕ → ℕ → Prop) (swap : ∀ h n, P n h → P h n)
    (columns : ∀ h w, 4 ≤ h → 2 ≤ w → (h % 3 ≠ 0 ∨ 3 * w ≤ h) → P h (3 * w))
    (hh : 4 ≤ h) (hn : 4 ≤ n) (multiple : h % 3 = 0 ∨ n % 3 = 0) : P h n := by
  by_cases smaller : n % 3 = 0 ∧ (h % 3 ≠ 0 ∨ n ≤ h)
  · obtain ⟨w, rfl⟩ : ∃ w, n = 3 * w := ⟨n / 3, by omega⟩
    exact columns h w hh (by omega) smaller.2
  · obtain ⟨w, rfl⟩ : ∃ w, h = 3 * w := ⟨h / 3, by omega⟩
    exact swap _ _ (columns n w hn (by omega) (by omega))

/-! ### The theorems -/

/-- **Theorem.** If both sides of the board are at least 4 and at least one is a multiple of 3, exactly
`numberOfBestGroups h n` groups have the highest number of liberties, which is `formula h n`. -/
theorem number_of_best_groups (h n : ℕ) (hh : 4 ≤ h) (hn : 4 ≤ n) (multiple : h % 3 = 0 ∨ n % 3 = 0) :
    {stones | IsGroup h n stones ∧ #(liberties h n stones) = formula h n}.ncard =
      numberOfBestGroups h n := by
  refine columns_multiple (fun h n => {stones | IsBest h n stones}.ncard = numberOfBestGroups h n)
    (fun h n swapped => ?_) (fun h w hh hw => ncard_best hw hh) hh hn multiple
  simp only at swapped ⊢
  rw [ncard_mirror (Q := IsBest n h) (fun _ B => B.mirror) (fun _ B => B.mirror), swapped]
  unfold numberOfBestGroups
  split_ifs <;> omega

/-- **Theorem.** If both sides of the grid are at least 4 and at least one is a multiple of 3, exactly
`numberOfSmallestDominatingSets h n` connected dominating sets have the smallest size, which is
`dominationFormula h n`. -/
theorem number_of_smallest_dominating_sets (h n : ℕ) (hh : 4 ≤ h) (hn : 4 ≤ n)
    (multiple : h % 3 = 0 ∨ n % 3 = 0) :
    {D | IsConnectedDominating (grid h n) D ∧ #D = dominationFormula h n}.ncard =
      numberOfSmallestDominatingSets h n := by
  have covering : {stones | IsBest h n stones ∧ Covers h n stones}.ncard =
      numberOfSmallestDominatingSets h n := by
    refine columns_multiple (fun h n => {stones | IsBest h n stones ∧ Covers h n stones}.ncard =
      numberOfSmallestDominatingSets h n) (fun h n swapped => ?_) (fun h w hh hw => ncard_covering hw hh)
      hh hn multiple
    simp only at swapped ⊢
    rw [ncard_mirror (Q := fun stones => IsBest n h stones ∧ Covers n h stones)
      (fun _ B => ⟨B.1.mirror, B.2.mirror⟩) (fun _ B => ⟨B.1.mirror, B.2.mirror⟩), swapped]
    unfold numberOfSmallestDominatingSets
    split_ifs <;> omega
  have total := formula_add_dominationFormula (h := h) (n := n) (by omega) (by omega)
  rw [← covering, ← Set.ncard_image_of_injective _ (map_injective point)]
  congr 1
  ext stones
  constructor
  · rintro ⟨D, ⟨dominating, size⟩, rfl⟩
    obtain ⟨G, C⟩ := group_of_dominating dominating
    have := card_liberties G C
    rw [card_map, size] at this
    exact ⟨⟨G, by omega⟩, C⟩
  · rintro ⟨⟨G, best⟩, C⟩
    obtain ⟨D, dominating, rfl⟩ := dominating_of_group G C
    have := card_liberties G C
    rw [card_map] at this
    exact ⟨D, ⟨dominating, by omega⟩, rfl⟩

end Liberties
