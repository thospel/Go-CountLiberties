import GridDomination.Corner
import GridDomination.Definitions
import GridDomination.HeightSix
import GridDomination.Regularity

/-!
# Lemma B: the lower bound

Every connected dominating set of the `m × n` grid has at least as many stones as the formula says. Row 2 is
full here, and the strip above it is a grid of `n - 2` rows above a full row 0. Either column 2 can get its
first stone, and then the routine can go on until it is finished. Or row 5, which is row 3 of the strip, can
be filled and taken off the grid.
-/

namespace GridDomination

variable {m n b : ℤ} {S : Finset Point}

/-- If `w` is in the base it does not have to be in the set of stones. -/
theorem Reached.erase {B : Point → Prop} {w q : Point} (hw : B w) (h : Reached B S q) :
    Reached B (S.erase w) q := by
  induction h with
  | base hb => exact .base hb
  | @step r q _ next hq ih =>
    by_cases e : q = w
    · exact .base (e ▸ hw)
    · exact ih.step next (Finset.mem_erase.2 ⟨e, hq⟩)

/-- The repaired part of lemma 4.13. If `(1, 3)` is a stone, one stone that connects it to row 0 can be
removed, because `(1, 3)` becomes a part of the base. Then row 3 is filled and taken off the grid. -/
theorem smaller_strip (hm : 1 ≤ m) (hb : 3 ≤ b) (V : Valid (Base False 0) (Rect 1 m b) S)
    (h : ((1, 3) : Point) ∈ S) :
    ∃ T, Valid (Base False 0) (Rect 1 m (b - 3)) T ∧ (T.card + m + 1 : ℤ) ≤ S.card := by
  obtain ⟨v, hv, ne, cov, rea⟩ := exists_mobile V h (by simp) (by simp)
  have sub : ∀ q, Base False 0 q → Base False 1 q := by
    intro q; simp only [Base, false_and, false_or]; omega
  have hw : Base False 1 (1, 3) := by simp [Base]
  have V1 : Valid (Base False 1) (Rect 1 m b) ((S.erase v).erase (1, 3)) := by
    refine ⟨?_, ?_, ?_, ?_⟩
    · exact fun q hq => V.inside q (Finset.mem_of_mem_erase (Finset.mem_of_mem_erase hq))
    · rintro ⟨x, y⟩ hq hb
      obtain ⟨e, hq⟩ := Finset.mem_erase.1 hq
      refine V.not_base _ (Finset.mem_of_mem_erase hq) ?_
      rw [Ne, Prod.mk.injEq] at e
      simp only [Base, false_and, false_or] at hb ⊢
      omega
    · intro q hq
      obtain ⟨r, hr, next⟩ := cov q hq
      by_cases e : r = (1, 3)
      · exact ⟨r, Or.inl (e ▸ hw), next⟩
      · exact ⟨r, hr.imp (sub r) fun h => Finset.mem_erase.2 ⟨e, h⟩, next⟩
    · exact fun q hq => (rea _ sub hw q (Finset.mem_of_mem_erase hq)).erase hw
  obtain ⟨T, VT, card⟩ := fill_row (m := m) le_rfl (by omega) hb (m - 1).toNat le_rfl (by omega) V1
  obtain ⟨U, VU, card'⟩ := above_full_row (by omega) VT
  have := Finset.card_erase_add_one hv
  have := Finset.card_erase_add_one (Finset.mem_erase.2 ⟨Ne.symm ne, h⟩)
  exact ⟨U, VU, by omega⟩

/-- Lemma 4.13: `(2, 1)` can become a stone, or `(1, 3)` is a stone. -/
theorem first_stone_or (V : Valid (Base False 0) (Rect 1 m b) S) (hm : 2 ≤ m) (hb : 2 ≤ b) :
    (∃ T, Valid (Base False 0) (Rect 1 m b) T ∧ ((2, 1) : Point) ∈ T ∧ T.card ≤ S.card) ∨
      ((1, 3) : Point) ∈ S := by
  by_cases h1 : ((2, 1) : Point) ∈ S
  · exact Or.inl ⟨S, V, h1, le_rfl⟩
  by_cases h2 : ((1, 1) : Point) ∈ S
  · exact Or.inl (move_right V (k := 2) h2 (by omega) hm)
  by_cases h3 : ((2, 2) : Point) ∈ S
  · exact Or.inl (move_below V h3 (by simp))
  right
  have find : ∀ q ∈ S, NextTo q (1, 2) → ((1, 3) : Point) ∈ S := by
    rintro ⟨x, y⟩ hq next
    have iq := V.inside _ hq
    have : (x = 1 ∧ y = 1) ∨ (x = 2 ∧ y = 2) ∨ (x = 1 ∧ y = 3) := by
      simp only [NextTo, Rect] at next iq; omega
    rcases this with ⟨rfl, rfl⟩ | ⟨rfl, rfl⟩ | ⟨rfl, rfl⟩
    · exact absurd hq h2
    · exact absurd hq h3
    · exact hq
  have far : ∀ r, Base False 0 r → r ≠ (1, 2) ∧ ¬ NextTo r (1, 2) := by
    rintro ⟨x, y⟩ hr
    simp only [Base, NextTo, Ne, Prod.mk.injEq, false_and, false_or] at hr ⊢
    omega
  obtain ⟨q, hq, next⟩ := V.covered (1, 2) (by simp only [Rect]; omega)
  rcases next with rfl | next
  · have hq := hq.resolve_left fun h => (far _ h).1 rfl
    obtain ⟨r, hr, next⟩ := exists_next_stone V hq fun r hr => (far r hr).2
    exact find r hr next
  · exact find q (hq.resolve_left fun h => (far _ h).2 next) next

/-- Lemma 4.7 for `r`: at the end there are at least so many stones that are not regular. -/
theorem card_others {p' q' p q : ℤ} {R : Finset Point} (hm : 4 ≤ m) (hn : 4 ≤ n)
    (r : Routine m n p' q' p q R) (f : Finished m n p' q' p q)
    (V : Valid (Base True 0) (Rect 1 (m - p') (n - q')) S) :
    (if m % 3 = 0 ∨ n % 3 = 0 then 0 else m % 3 + n % 3 - 1) ≤ (S.card : ℤ) := by
  have res := (r.facts hm hn).residues
  have f := f.2
  split_ifs with h
  · omega
  · have := card_smallest_corner V (by omega) (by omega)
    omega

/-- Lemma 4.2: the 3 equations of section 4.2 give the formula. `R` are the regular stones at the end, and
`S` are the other stones. -/
theorem formula_le_card {m n : ℕ} {p' q' p q : ℤ} {R : Finset Point} (hm : 4 ≤ m) (hn : 4 ≤ n)
    (r : Routine m n p' q' p q R) (f : Finished m n p' q' p q)
    (V : Valid (Base True 0) (Rect 1 (m - p') (n - q')) S) :
    connectedDominationNumber m n ≤ R.card + S.card := by
  have hm' : (4 : ℤ) ≤ m := by omega
  have hn' : (4 : ℤ) ≤ n := by omega
  have c := card_connectors hm' hn' r f
  have s := card_others hm' hn' r f V
  obtain ⟨d, card⟩ := card_regular hm' hn' r f
  generalize (dominators m n R).card = nr_dominators at d card
  generalize (connectors m n R).card = nr_connectors at c card
  generalize S.card = nr_others at s ⊢
  rw [card]
  have d' : m * n = 3 * nr_dominators + (m % 3) * (n % 3) := by exact_mod_cast d
  unfold connectedDominationNumber a' r' c'
  rw [d']
  have residue : ∀ k : ℕ, (k % 3 = 0 ∧ (k : ℤ) % 3 = 0) ∨ (k % 3 = 1 ∧ (k : ℤ) % 3 = 1) ∨
      (k % 3 = 2 ∧ (k : ℤ) % 3 = 2) := by omega
  rcases residue m with ⟨h, i⟩ | ⟨h, i⟩ | ⟨h, i⟩ <;>
    rcases residue n with ⟨h', i'⟩ | ⟨h', i'⟩ | ⟨h', i'⟩ <;>
    simp [h, h', i, i'] at c s ⊢ <;> omega

/-! ### The routine can always go on -/

section feasible

variable {p' q' p q : ℤ} {R : Finset Point}

/-- Case 1 until the row is full. -/
theorem Routine.fill_row (k : ℕ) : ∀ {p : ℤ} {R : Finset Point}, Routine m n p' q p q R → p' < p →
    p + k = m → ∃ R', Routine m n p' q m q R' ∧ R'.card ≤ R.card + k := by
  induction k with
  | zero =>
    intro p R r _ h
    obtain rfl : p = m := by simpa using h
    exact ⟨R, r, le_rfl⟩
  | succ k ih =>
    intro p R r h1 h2
    push_cast at h2
    obtain ⟨R', r', card⟩ := ih (r.longer_row (by omega) (by omega)) (by omega) (by omega)
    have := Finset.card_insert_le ((p + 1, q) : Point) R
    exact ⟨R', r', by omega⟩

/-- Case 2 until the column is full. -/
theorem Routine.fill_column (k : ℕ) : ∀ {q : ℤ} {R : Finset Point}, Routine m n p q' p q R → q' < q →
    q + k = n → ∃ R', Routine m n p q' p n R' ∧ R'.card ≤ R.card + k := by
  induction k with
  | zero =>
    intro q R r _ h
    obtain rfl : q = n := by simpa using h
    exact ⟨R, r, le_rfl⟩
  | succ k ih =>
    intro q R r h1 h2
    push_cast at h2
    obtain ⟨R', r', card⟩ := ih (r.longer_column (by omega) (by omega)) (by omega) (by omega)
    have := Finset.card_insert_le ((p, q + 1) : Point) R
    exact ⟨R', r', by omega⟩

/-- Case 3.2 and then case 1 until the row is full. -/
theorem Routine.whole_row (r : Routine m n p' q' p q R) (h : (q' = q ∧ p = m) ∨ (p' = p ∧ q = n))
    (h0 : p' ≠ 0) (h1 : p' ≤ m - 2) (h2 : q' ≤ n - 4) :
    ∃ R', Routine m n p' (q' + 3) m (q' + 3) R' ∧ (R'.card : ℤ) ≤ R.card + (m - p') := by
  obtain ⟨R', r', card⟩ := (r.next_row h h0 h1 h2).fill_row (m - p' - 1).toNat (by omega) (by omega)
  have := Finset.card_insert_le ((p' + 1, q' + 3) : Point) R
  exact ⟨R', r', by omega⟩

/-- Case 3.3 and then case 2 until the column is full. -/
theorem Routine.whole_column (r : Routine m n p' q' p q R) (h : (q' = q ∧ p = m) ∨ (p' = p ∧ q = n))
    (h0 : p' ≠ 0) (h1 : p' ≤ m - 4) (h2 : q' ≤ n - 2) :
    ∃ R', Routine m n (p' + 3) q' (p' + 3) n R' ∧ (R'.card : ℤ) ≤ R.card + (n - q') := by
  obtain ⟨R', r', card⟩ :=
    (r.next_column h h0 h1 h2).fill_column (n - q' - 1).toNat (by omega) (by omega)
  have := Finset.card_insert_le ((p' + 3, q' + 1) : Point) R
  exact ⟨R', r', by omega⟩

/-- From the moment that row 2 and column 2 are full, lemmas 4.14 and 4.15 let the routine go on until it
is finished. The stones `S` that are not regular are in the corner to the right of column `p'` and above
row `q'`, and have the coordinates of that corner. The number of stones does not increase. -/
theorem Routine.finish (hm : 4 ≤ m) (hn : 4 ≤ n) (k : ℕ) : ∀ {p' q' p q : ℤ} {R S : Finset Point},
    Routine m n p' q' p q R → (q' = q ∧ p = m) ∨ (p' = p ∧ q = n) → p' ≠ 0 →
    Valid (Base True 0) (Rect 1 (m - p') (n - q')) S → (m - p') + (n - q') ≤ k →
    ∃ p' q' p q R' S', Routine m n p' q' p q R' ∧ Finished m n p' q' p q ∧
      Valid (Base True 0) (Rect 1 (m - p') (n - q')) S' ∧ R'.card + S'.card ≤ R.card + S.card := by
  induction k using Nat.strong_induction_on with
  | _ k ih =>
    intro p' q' p q R S r full h0 V hk
    have F := r.facts hm hn
    have res := F.residues
    have sizes : p' ≤ m - 1 ∧ q' ≤ n - 1 := by
      rcases F.row_or_column with ⟨rfl, _, _, H, _⟩ | ⟨rfl, _, _, _, H, _⟩
      · have := H.sizes; omega
      · have := H.sizes; omega
    have row : ∀ T : Finset Point, Valid (Base True 0) (Rect 1 (m - p') (n - q')) T →
        ((1, 3) : Point) ∈ T → T.card ≤ S.card → p' ≤ m - 2 → q' ≤ n - 4 →
        ∃ p' q' p q R' S', Routine m n p' q' p q R' ∧ Finished m n p' q' p q ∧
          Valid (Base True 0) (Rect 1 (m - p') (n - q')) S' ∧ R'.card + S'.card ≤ R.card + S.card := by
      intro T VT h card h1 h2
      obtain ⟨U, VU, cardU⟩ := take_off_rows (by omega) le_rfl (by omega) (by omega) VT h
      obtain ⟨R1, r1, card1⟩ := r.whole_row full h0 h1 h2
      obtain ⟨p1, q1, p2, q2, R2, S2, r2, f2, V2, card2⟩ := ih (k - 3) (by omega) r1
        (Or.inl ⟨rfl, rfl⟩) h0 (by rwa [show n - (q' + 3) = n - q' - 3 by omega]) (by omega)
      exact ⟨p1, q1, p2, q2, R2, S2, r2, f2, V2, by omega⟩
    have column : ∀ T : Finset Point, Valid (Base True 0) (Rect 1 (m - p') (n - q')) T →
        ((3, 1) : Point) ∈ T → T.card ≤ S.card → p' ≤ m - 4 → q' ≤ n - 2 →
        ∃ p' q' p q R' S', Routine m n p' q' p q R' ∧ Finished m n p' q' p q ∧
          Valid (Base True 0) (Rect 1 (m - p') (n - q')) S' ∧ R'.card + S'.card ≤ R.card + S.card := by
      intro T VT h card h1 h2
      obtain ⟨V', card'⟩ := exchange_rows_and_columns VT
      obtain ⟨U, VU, cardU⟩ := take_off_rows (by omega) le_rfl (by omega) (by omega) V' (mem_swap.2 h)
      obtain ⟨VU, cardU'⟩ := exchange_rows_and_columns VU
      obtain ⟨R1, r1, card1⟩ := r.whole_column full h0 h1 h2
      obtain ⟨p1, q1, p2, q2, R2, S2, r2, f2, V2, card2⟩ := ih (k - 3) (by omega) r1
        (Or.inr ⟨rfl, rfl⟩) (by omega) (by rwa [show m - (p' + 3) = m - p' - 3 by omega]) (by omega)
      exact ⟨p1, q1, p2, q2, R2, S2, r2, f2, V2, by omega⟩
    by_cases f : Finished m n p' q' p q
    · exact ⟨p', q', p, q, R, S, r, f, V, le_rfl⟩
    have nf : ¬ (p' = m - 1 ∨ q' = n - 1 ∨ (m - 3 ≤ p' ∧ p' ≤ m - 2 ∧ n - 3 ≤ q' ∧ q' ≤ n - 2)) :=
      fun h => f ⟨full, h⟩
    by_cases h1 : m - 3 ≤ p'
    · -- lemma 4.15 (iii)
      obtain ⟨V', card'⟩ := exchange_rows_and_columns V
      have : ∃ T, Valid (Base True 0) (Rect 1 (n - q') (m - p')) T ∧ ((3, 1) : Point) ∈ T ∧
          T.card ≤ (S.image Prod.swap).card := by
        obtain e | e : m - p' = 2 ∨ m - p' = 3 := by omega
        · rw [e] at V' ⊢; exact next_column_of_2 V' (by omega)
        · rw [e] at V' ⊢; exact next_column_of_3 V' (by omega)
      obtain ⟨T, VT, h, card⟩ := this
      obtain ⟨VT, cardT⟩ := exchange_rows_and_columns VT
      exact row _ VT (mem_swap.2 h) (by omega) (by omega) (by omega)
    by_cases h2 : n - 3 ≤ q'
    · -- lemma 4.15 (ii)
      have : ∃ T, Valid (Base True 0) (Rect 1 (m - p') (n - q')) T ∧ ((3, 1) : Point) ∈ T ∧
          T.card ≤ S.card := by
        obtain e | e : n - q' = 2 ∨ n - q' = 3 := by omega
        · rw [e] at V ⊢; exact next_column_of_2 V (by omega)
        · rw [e] at V ⊢; exact next_column_of_3 V (by omega)
      obtain ⟨T, VT, h, card⟩ := this
      exact column T VT h card (by omega) (by omega)
    · -- lemma 4.15 (i), which is lemma 4.14
      rcases next_row_or_column V (by omega) (by omega) with ⟨T, VT, h, card⟩ | ⟨T, VT, h, card⟩
      · exact column T VT h card (by omega) (by omega)
      · exact row T VT h card (by omega) (by omega)

end feasible

/-- If `(2, 1)` is a stone of the strip above row 2, the routine can be executed from start to end. -/
theorem lower_bound_of_first_column {m n : ℕ} (hm : 4 ≤ m) (hn : 4 ≤ n)
    (V : Valid (Base False 0) (Rect 1 m (n - 2)) S) (h : ((2, 1) : Point) ∈ S) :
    connectedDominationNumber m n ≤ m + S.card := by
  have hm' : (4 : ℤ) ≤ m := by omega
  have hn' : (4 : ℤ) ≤ n := by omega
  obtain ⟨U, VU, cardU⟩ := take_off_columns (by omega) (by omega) V h
  obtain ⟨VU, cardU'⟩ := exchange_rows_and_columns VU
  -- row 2 and column 2
  obtain ⟨R1, r1, card1⟩ := (Routine.start (m := m) (n := n)).fill_row (m - 1) (by omega) (by omega)
  obtain ⟨R2, r2, card2⟩ := r1.first_column.fill_column (n - 3) (by omega) (by omega)
  have := Finset.card_insert_le ((2, 3) : Point) R1
  rw [Finset.card_singleton] at card1
  obtain ⟨p1, q1, p2, q2, R3, S3, r3, f3, V3, card3⟩ :=
    r2.finish hm' hn' (m + n) (Or.inr ⟨rfl, rfl⟩) (by omega) VU (by omega)
  have := formula_le_card hm hn r3 f3 V3
  omega

theorem connectedDominationNumber_comm (m n : ℕ) :
    connectedDominationNumber m n = connectedDominationNumber n m := by
  unfold connectedDominationNumber a' r' c'
  rw [Nat.mul_comm m n, Nat.mul_comm (m % 3), Nat.min_comm]
  split_ifs <;> omega

/-- 3 more rows need at most `m + 1` more stones. -/
theorem connectedDominationNumber_add_three (m n : ℕ) (hm : 4 ≤ m) (hn : 4 ≤ n) :
    connectedDominationNumber m (n + 3) ≤ connectedDominationNumber m n + (m + 1) := by
  have h3 : 3 ∣ m * n - a' m n := three_dvd m n
  have le : a' m n ≤ m * n := Nat.mul_le_mul (Nat.mod_le _ _) (Nat.mod_le _ _)
  have e : a' m (n + 3) = a' m n := by unfold a'; rw [Nat.add_mod_right]
  have e' : r' m (n + 3) = r' m n := by unfold r'; rw [Nat.add_mod_right]
  have e'' : c' m (n + 3) ≤ c' m n + 1 := by
    unfold c'; rw [Nat.add_mod_right]; split_ifs <;> omega
  unfold connectedDominationNumber
  rw [e, e', Nat.mul_add]
  omega

/-- **Lemma B**, for the strip above row 2: a grid of `m` columns and `n - 2` rows with a full row below it.
Together with the `m` stones in row 2 it has at least as many stones as the formula says. -/
theorem strip_lower_bound {m : ℕ} (hm : 4 ≤ m) (n : ℕ) : ∀ S : Finset Point, 4 ≤ n →
    Valid (Base False 0) (Rect 1 m (n - 2)) S → connectedDominationNumber m n ≤ m + S.card := by
  induction n using Nat.strong_induction_on with
  | _ n ih =>
    intro S hn V
    rcases first_stone_or V (by omega) (by omega) with ⟨T, VT, h, card⟩ | h
    · have := lower_bound_of_first_column hm hn VT h
      omega
    · have hn3 := (V.inside _ h).2.2.2
      simp only at hn3
      obtain ⟨T, VT, card⟩ := smaller_strip (by omega) (by omega) V h
      by_cases h7 : 7 ≤ n
      · obtain ⟨n, rfl⟩ : ∃ k, n = k + 3 := ⟨n - 3, by omega⟩
        have := ih n (by omega) T (by omega) (by convert VT using 2; push_cast; omega)
        have := connectedDominationNumber_add_three m n hm (by omega)
        omega
      · -- 5 or 6 rows
        have small : connectedDominationNumber m 5 ≤ 2 * m + 1 ∧
            connectedDominationNumber m 6 ≤ 2 * m + 2 := by
          unfold connectedDominationNumber a' r' c'
          obtain h | h | h : m % 3 = 0 ∨ m % 3 = 1 ∨ m % 3 = 2 := by omega
          all_goals simp [h]; omega
        obtain rfl | rfl : n = 5 ∨ n = 6 := by omega
        · omega
        · have := four_rows (m := m) (S := S) (by omega) (by simpa using V)
          omega

end GridDomination
