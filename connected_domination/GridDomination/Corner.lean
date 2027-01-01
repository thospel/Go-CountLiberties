import GridDomination.FirstStone

/-!
# The next row or column of a corner

A corner is a grid of `a` columns and `b` rows with a full column at its left and a full row below it.
Lemmas 4.14 and 4.15 of the paper: the next row or column can get its first stone.
-/

namespace GridDomination

variable {a b : ℤ} {S : Finset Point}

/-- A stone that is not next to the base has another stone next to it. -/
theorem exists_next_stone {B R : Point → Prop} (V : Valid B R S) {q : Point} (hq : q ∈ S)
    (far : ∀ r, B r → ¬ NextTo r q) : ∃ r ∈ S, NextTo r q := by
  cases V.reached q hq with
  | base hb => exact absurd hb (V.not_base q hq)
  | @step r _ hr next _ =>
    cases hr with
    | base hb => exact absurd next (far _ hb)
    | step _ _ hr => exact ⟨r, hr, next⟩

/-- Something that can be done for the columns of every corner can be done for the rows. -/
theorem by_exchange {x y : ℤ} (V : Valid (Base True 0) (Rect 1 a b) S)
    (h : ∀ S' : Finset Point, Valid (Base True 0) (Rect 1 b a) S' → S' = S.image Prod.swap →
      ∃ T, Valid (Base True 0) (Rect 1 b a) T ∧ ((y, x) : Point) ∈ T ∧ T.card ≤ S'.card) :
    ∃ T, Valid (Base True 0) (Rect 1 a b) T ∧ ((x, y) : Point) ∈ T ∧ T.card ≤ S.card := by
  obtain ⟨V', card⟩ := exchange_rows_and_columns V
  obtain ⟨T, VT, hT, cardT⟩ := h _ V' rfl
  obtain ⟨V'', card'⟩ := exchange_rows_and_columns VT
  exact ⟨_, V'', Finset.mem_image.2 ⟨(y, x), hT, rfl⟩, by omega⟩

theorem mem_swap {x y : ℤ} : ((x, y) : Point) ∈ S.image Prod.swap ↔ ((y, x) : Point) ∈ S := by
  constructor
  · intro h
    obtain ⟨⟨u, v⟩, h', e⟩ := Finset.mem_image.1 h
    simp only [Prod.swap_prod_mk, Prod.mk.injEq] at e
    obtain ⟨rfl, rfl⟩ := e
    exact h'
  · exact fun h => Finset.mem_image.2 ⟨_, h, rfl⟩

/-- The point `(2, 2)` of a corner is covered by one of 4 stones. -/
theorem corner_stones (V : Valid (Base True 0) (Rect 1 a b) S) (ha : 2 ≤ a) (hb : 2 ≤ b) :
    ((2, 1) : Point) ∈ S ∨ ((1, 2) : Point) ∈ S ∨ ((3, 2) : Point) ∈ S ∨ ((2, 3) : Point) ∈ S := by
  have find : ∀ x y : ℤ, ((x, y) : Point) ∈ S → NextTo (x, y) (2, 2) →
      ((2, 1) : Point) ∈ S ∨ ((1, 2) : Point) ∈ S ∨ ((3, 2) : Point) ∈ S ∨ ((2, 3) : Point) ∈ S := by
    intro x y h next
    have : (x = 2 ∧ y = 1) ∨ (x = 1 ∧ y = 2) ∨ (x = 3 ∧ y = 2) ∨ (x = 2 ∧ y = 3) := by
      simp only [NextTo] at next; omega
    rcases this with ⟨rfl, rfl⟩ | ⟨rfl, rfl⟩ | ⟨rfl, rfl⟩ | ⟨rfl, rfl⟩ <;> tauto
  have far : ∀ r, Base True 0 r → ¬ NextTo r (2, 2) := by
    rintro ⟨x, y⟩ h next
    simp only [Base, NextTo] at h next
    omega
  obtain ⟨⟨x, y⟩, h, next⟩ := V.covered (2, 2) (by simp only [Rect]; omega)
  rcases next with e | next
  · rw [e] at h
    rcases h with h | h
    · simp only [Base] at h; omega
    · obtain ⟨⟨u, v⟩, hr, next⟩ := exists_next_stone V h far
      exact find u v hr next
  · rcases h with h | h
    · exact absurd next (far _ h)
    · exact find x y h next

/-- Lemma 4.14: the next row or the next column can get its first stone. -/
theorem next_row_or_column (V : Valid (Base True 0) (Rect 1 a b) S) (ha : 3 ≤ a) (hb : 3 ≤ b) :
    (∃ T, Valid (Base True 0) (Rect 1 a b) T ∧ ((3, 1) : Point) ∈ T ∧ T.card ≤ S.card) ∨
    (∃ T, Valid (Base True 0) (Rect 1 a b) T ∧ ((1, 3) : Point) ∈ T ∧ T.card ≤ S.card) := by
  rcases corner_stones V (by omega) (by omega) with h | h | h | h
  · exact Or.inl (move_right V (k := 3) h (by simp) ha)
  · refine Or.inr (by_exchange V ?_)
    rintro S' V' rfl
    exact move_right V' (k := 3) (mem_swap.2 h) (by simp) hb
  · exact Or.inl (move_below V h (by simp))
  · refine Or.inr (by_exchange V ?_)
    rintro S' V' rfl
    exact move_below V' (mem_swap.2 h) (by simp)

/-- Lemma 4.15 (ii): if there are only 2 rows, the next column can get its first stone. -/
theorem next_column_of_2 (V : Valid (Base True 0) (Rect 1 a 2) S) (ha : 3 ≤ a) :
    ∃ T, Valid (Base True 0) (Rect 1 a 2) T ∧ ((3, 1) : Point) ∈ T ∧ T.card ≤ S.card := by
  rcases corner_stones V (by omega) le_rfl with h | h | h | h
  · exact move_right V (k := 3) h (by simp) ha
  · by_cases h' : ((2, 1) : Point) ∈ S
    · exact move_right V (k := 3) h' (by simp) ha
    · -- `(1, 2)` moves to `(2, 1)`
      let T := insert (2, 1) (S.erase (1, 2))
      have mt : ((2, 1) : Point) ∈ T := Finset.mem_insert_self _ _
      have rt : Reached (Base True 0) T (2, 1) := reached_near_base mt (by omega) (Or.inl rfl)
      have gone : ∀ x y, ((x, y) : Point) ∈ S → ((x, y) : Point) ∉ T → x = 1 ∧ y = 2 := by
        intro x y h1 h2
        by_contra e
        exact h2 (Finset.mem_insert_of_mem (Finset.mem_erase.2 ⟨by rwa [Ne, Prod.mk.injEq], h1⟩))
      have VT : Valid (Base True 0) (Rect 1 a 2) T := by
        refine V.exchange ?_ ?_ (reached_exchange_rect V.inside V.reached ?_ ?_)
        · intro x y hT hS
          have e : ((x, y) : Point) = (2, 1) := by
            rcases Finset.mem_insert.1 hT with e | e
            · exact e
            · exact absurd (Finset.mem_of_mem_erase e) hS
          rw [e]; simp only [Rect, Base, true_and]; omega
        · intro x y hS hT u v hq far near
          have := gone x y hS hT
          have u1 : u ≠ 1 := fun e => far (Or.inr (Or.inl ⟨trivial, e⟩))
          simp only [Rect] at hq
          exact covered_by mt u v (by omega)
        · intro u v hS hT hq far x y hxS hxT near
          have := gone x y hxS hxT
          simp only [Rect] at hq
          exact reached_by rt u v hT (by omega)
        · intro x y hT hS
          rcases Finset.mem_insert.1 hT with e | e
          · exact e ▸ rt
          · exact absurd (Finset.mem_of_mem_erase e) hS
      obtain ⟨W, VW, hW, card⟩ := move_right VT (k := 3) mt (by simp) ha
      have := Finset.card_insert_le ((2, 1) : Point) (S.erase (1, 2))
      have := Finset.card_erase_add_one h
      exact ⟨W, VW, hW, by change W.card ≤ (insert (2, 1) (S.erase (1, 2))).card at card; omega⟩
  · exact move_below V h (by simp)
  · have := (V.inside _ h).2.2.2
    simp only at this; omega

/-- A point that is reached from row 3 up to column 3 is reached from the other lines too, if `(3, 1)`,
`(3, 2)` and `(3, 3)` are stones. -/
theorem reached_without_row_3 {T : Finset Point} (sub : ∀ q ∈ S, q ∈ T) (inside : ∀ q ∈ S, Rect 1 a b q)
    (h1 : ((3, 1) : Point) ∈ T) (h2 : ((3, 2) : Point) ∈ T) (h3 : ((3, 3) : Point) ∈ T) (hb : b ≤ 3)
    {q : Point} (h : Reached (Base True 3) S q) (hq : q ∈ S) : Reached (Base True 0) T q := by
  have r1 : Reached (Base True 0) T (3, 1) := reached_near_base h1 (by omega) (Or.inl rfl)
  have r2 := reached_by r1 3 2 h2 (by omega)
  have r3 := reached_by r2 3 3 h3 (by omega)
  induction h with
  | @base q hb =>
    obtain ⟨x, y⟩ := q
    have iq := inside _ hq
    simp only [Rect] at iq
    simp only [Base, true_and] at hb
    by_cases c : x = 1
    · exact reached_near_base (sub _ hq) (by omega) (Or.inr (Or.inl ⟨trivial, c⟩))
    · exact reached_by r3 x y (sub _ hq) (by omega)
  | @step r q hr next hq' ih =>
    have iq := inside _ hq
    cases hr with
    | step _ _ hr => exact (ih hr).step next (sub _ hq)
    | base hb =>
      obtain ⟨x, y⟩ := q
      obtain ⟨u, v⟩ := r
      simp only [Rect] at iq
      simp only [Base, true_and] at hb
      simp only [NextTo] at next
      by_cases c : x = 1 ∨ y = 1
      · exact reached_near_base (sub _ hq) (by omega) (by simp only [true_and]; omega)
      by_cases c' : y = 2
      · exact reached_by r2 x y (sub _ hq) (by omega)
      · exact reached_by r3 x y (sub _ hq) (by omega)

/-- Lemma 4.15 (ii): if there are only 3 rows, the next column can get its first stone. -/
theorem next_column_of_3 (V : Valid (Base True 0) (Rect 1 a 3) S) (ha : 4 ≤ a) :
    ∃ T, Valid (Base True 0) (Rect 1 a 3) T ∧ ((3, 1) : Point) ∈ T ∧ T.card ≤ S.card := by
  rcases next_row_or_column V (by omega) le_rfl with h | ⟨T, VT, h, card⟩
  · exact h
  -- row 3 gets 3 stones, and `(1, 3)` and `(2, 3)` move to `(3, 1)` and `(3, 2)`
  have V1 := VT.stone_to_base le_rfl
  obtain ⟨T1, VT1, h1, card1⟩ := longer_row (by omega) (by omega) le_rfl (by omega) le_rfl V1
  have V2 := VT1.stone_to_base (by omega)
  obtain ⟨T2, VT2, h2, card2⟩ := longer_row (by omega) (by omega) le_rfl (by omega) le_rfl V2
  have V3 := VT2.stone_to_base (by omega)
  have c0 := Finset.card_erase_add_one h
  have c1 := Finset.card_erase_add_one h1
  have c2 := Finset.card_erase_add_one h2
  norm_num at V3 card1 card2 c0 c1 c2
  generalize T2.erase (3, 3) = U at V3 c2
  let W := insert (3, 1) (insert (3, 2) (insert (3, 3) U))
  have w1 : ((3, 1) : Point) ∈ W := by simp [W]
  have w2 : ((3, 2) : Point) ∈ W := by simp [W]
  have w3 : ((3, 3) : Point) ∈ W := by simp [W]
  have sub : ∀ q ∈ U, q ∈ W := fun q hq => by simp [W, hq]
  have r1 : Reached (Base True 0) W (3, 1) := reached_near_base w1 (by omega) (Or.inl rfl)
  have r2 := reached_by r1 3 2 w2 (by omega)
  have r3 := reached_by r2 3 3 w3 (by omega)
  have memW : ∀ q ∈ W, q = (3, 1) ∨ q = (3, 2) ∨ q = (3, 3) ∨ q ∈ U := fun q hq => by simpa [W] using hq
  refine ⟨W, ⟨?_, ?_, ?_, ?_⟩, w1, ?_⟩
  · intro q hq
    rcases memW q hq with rfl | rfl | rfl | h
    · simp only [Rect]; omega
    · simp only [Rect]; omega
    · simp only [Rect]; omega
    · exact V3.inside q h
  · intro q hq hb
    rcases memW q hq with rfl | rfl | rfl | h
    · simp [Base] at hb
    · simp [Base] at hb
    · simp [Base] at hb
    · refine V3.not_base q h ?_
      rcases hb with hb | hb | hb
      · exact Or.inl hb
      · exact Or.inr (Or.inl hb)
      · omega
  · rintro ⟨u, v⟩ hq
    obtain ⟨⟨x, y⟩, hr, next⟩ := V3.covered (u, v) hq
    simp only [Rect] at hq
    simp only [NextTo, Prod.mk.injEq] at next
    by_cases c : u = 1 ∨ v = 1
    · exact covered_near_base hq.1 (by simp only [true_and]; omega)
    rcases hr with hb | hr
    · simp only [Base, true_and] at hb
      by_cases c' : v = 2
      · exact covered_by w2 _ _ (by omega)
      · exact covered_by w3 _ _ (by omega)
    · exact covered_by (sub _ hr) _ _ (by omega)
  · intro q hq
    rcases memW q hq with rfl | rfl | rfl | h
    · exact r1
    · exact r2
    · exact r3
    · exact reached_without_row_3 sub V3.inside w1 w2 w3 le_rfl (V3.reached q h) h
  · have := Finset.card_insert_le ((3, 1) : Point) (insert (3, 2) (insert (3, 3) U))
    have := Finset.card_insert_le ((3, 2) : Point) (insert (3, 3) U)
    have := Finset.card_insert_le ((3, 3) : Point) U
    change (insert ((3, 1) : Point) (insert (3, 2) (insert (3, 3) U))).card ≤ S.card
    omega

/-- The smallest corners need `a + b - 3` stones: 1, 2 or 3. -/
theorem card_smallest_corner (V : Valid (Base True 0) (Rect 1 a b) S) (ha : 2 ≤ a ∧ a ≤ 3)
    (hb : 2 ≤ b ∧ b ≤ 3) : a + b - 3 ≤ S.card := by
  have row : ∀ (a b : ℤ) (S T : Finset Point), 2 ≤ a → b = 3 → Valid (Base True 0) (Rect 1 a b) T →
      ((1, 3) : Point) ∈ T → T.card ≤ S.card → a ≤ S.card := by
    intro a b S T ha hb V h card
    obtain ⟨U, -, cardU⟩ := take_off_rows (by omega) le_rfl (by omega) (by omega) V h
    omega
  have column : ∀ (a b : ℤ) (S T : Finset Point), a = 3 → 2 ≤ b → Valid (Base True 0) (Rect 1 a b) T →
      ((3, 1) : Point) ∈ T → T.card ≤ S.card → b ≤ S.card := by
    intro a b S T ha hb V h card
    obtain ⟨V', card'⟩ := exchange_rows_and_columns V
    exact row b a S _ hb ha V' (mem_swap.2 h) (by omega)
  obtain rfl | rfl : b = 2 ∨ b = 3 := by omega
  · obtain rfl | rfl : a = 2 ∨ a = 3 := by omega
    · have : 0 < S.card := by
        rcases corner_stones V le_rfl le_rfl with h | h | h | h <;> exact Finset.card_pos.2 ⟨_, h⟩
      omega
    · obtain ⟨T, VT, h, card⟩ := next_column_of_2 V le_rfl
      exact column 3 2 S T rfl le_rfl VT h card
  · obtain rfl | rfl : a = 2 ∨ a = 3 := by omega
    · obtain ⟨V', card'⟩ := exchange_rows_and_columns V
      obtain ⟨T, VT, h, card⟩ := next_column_of_2 V' le_rfl
      exact column 3 2 S T rfl le_rfl VT h (by omega)
    · rcases next_row_or_column V le_rfl le_rfl with ⟨T, VT, h, card⟩ | ⟨T, VT, h, card⟩
      · exact column 3 3 S T rfl (by omega) VT h card
      · exact row 3 3 S T (by omega) rfl VT h card

end GridDomination
