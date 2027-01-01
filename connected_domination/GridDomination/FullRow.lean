import GridDomination.LongerRow

/-!
# A full row can be taken off the grid

Lemma A fills row 3. After that the rows above row 3 are a smaller grid with a full row below it.
-/

namespace GridDomination

variable {c : Prop} {l m n : ℤ} {S : Finset Point}

/-- The next point of the row becomes a part of the base. If it is a stone, the stones that have to be
counted become one less. -/
theorem Valid.stone_to_base {p : ℤ} {R : Point → Prop} (hp : 0 ≤ p) (V : Valid (Base c p) R S) :
    Valid (Base c (p + 1)) R (S.erase (p + 1, 3)) := by
  have sub : ∀ q, Base c p q → Base c (p + 1) q := by
    rintro q (h | h | h)
    · exact Or.inl h
    · exact Or.inr (Or.inl h)
    · exact Or.inr (Or.inr ⟨h.1, h.2.1, by omega⟩)
  have new : Base c (p + 1) (p + 1, 3) := Or.inr (Or.inr ⟨rfl, by dsimp only; omega, le_rfl⟩)
  refine ⟨fun q hq => V.inside q (Finset.mem_of_mem_erase hq), ?_, ?_, ?_⟩
  · rintro ⟨x, y⟩ hq hb
    obtain ⟨ne, hq⟩ := Finset.mem_erase.1 hq
    refine V.not_base _ hq ?_
    rcases hb with h | h | h
    · exact Or.inl h
    · exact Or.inr (Or.inl h)
    · rw [Ne, Prod.mk.injEq] at ne
      simp only at h
      exact Or.inr (Or.inr ⟨h.1, h.2.1, by dsimp only; omega⟩)
  · intro q hq
    obtain ⟨r, hr, next⟩ := V.covered q hq
    by_cases e : r = (p + 1, 3)
    · exact ⟨r, Or.inl (e ▸ new), next⟩
    · exact ⟨r, hr.imp (sub r) fun h => Finset.mem_erase.2 ⟨e, h⟩, next⟩
  · have key : ∀ q, Reached (Base c p) S q → Reached (Base c (p + 1)) (S.erase (p + 1, 3)) q := by
      intro q hq
      induction hq with
      | base hb => exact .base (sub _ hb)
      | @step r q _ next hq ih =>
        by_cases e : q = (p + 1, 3)
        · rw [e]; exact .base new
        · exact ih.step next (Finset.mem_erase.2 ⟨e, hq⟩)
    exact fun q hq => key q (V.reached q (Finset.mem_of_mem_erase hq))

/-- Lemma A for every column: the whole row 3 is filled. -/
theorem fill_row (hl : 1 ≤ l) (hl2 : l ≤ 2) (hn : 3 ≤ n) (k : ℕ) :
    ∀ {p : ℤ} {S : Finset Point}, 1 ≤ p → p + k = m → Valid (Base c p) (Rect l m n) S →
      ∃ T, Valid (Base c m) (Rect l m n) T ∧ T.card + k ≤ S.card := by
  induction k with
  | zero =>
    intro p S _ e V
    obtain rfl : p = m := by simpa using e
    exact ⟨S, V, le_rfl⟩
  | succ k ih =>
    intro p S hp e V
    push_cast at e
    obtain ⟨T, VT, h, card⟩ := longer_row hp (by omega) hl hl2 hn V
    obtain ⟨U, VU, card'⟩ := ih (by omega) (by omega) (VT.stone_to_base (by omega))
    have := Finset.card_erase_add_one h
    exact ⟨U, VU, by omega⟩

/-- If row 3 is full, the rows above it are a grid with a full row 0. -/
theorem above_full_row (hl : l ≤ 2) (V : Valid (Base c m) (Rect l m n) S) :
    ∃ T, Valid (Base c 0) (Rect 1 m (n - 3)) T ∧ T.card ≤ S.card := by
  let T := (S.filter fun q => 4 ≤ q.2).image fun q => ((q.1, q.2 - 3) : Point)
  have memT : ∀ x y, ((x, y) : Point) ∈ T ↔ 1 ≤ y ∧ ((x, y + 3) : Point) ∈ S := by
    intro x y
    simp only [T, Finset.mem_image, Finset.mem_filter, Prod.mk.injEq, Prod.exists]
    constructor
    · rintro ⟨a, b, ⟨h, h4⟩, rfl, rfl⟩
      exact ⟨by omega, by rwa [sub_add_cancel]⟩
    · rintro ⟨h1, h⟩
      exact ⟨x, y + 3, ⟨h, by omega⟩, rfl, by omega⟩
  refine ⟨T, ⟨?_, ?_, ?_, ?_⟩, Finset.card_image_le.trans (Finset.card_filter_le _ _)⟩
  · rintro ⟨x, y⟩ h
    have := V.inside _ ((memT x y).1 h).2
    have := ((memT x y).1 h).1
    simp only [Rect] at *
    omega
  · rintro ⟨x, y⟩ h
    have := V.inside _ ((memT x y).1 h).2
    have := ((memT x y).1 h).1
    simp only [Rect, Base] at *
    rintro (h | ⟨_, h⟩ | h) <;> omega
  · rintro ⟨u, v⟩ hq
    simp only [Rect] at hq
    obtain ⟨⟨x, y⟩, hr, next⟩ := V.covered (u, v + 3) (by simp only [Rect]; omega)
    by_cases h1 : v = 1
    · exact covered_near_base hq.1 (Or.inl h1)
    simp only [NextTo, Prod.mk.injEq] at next
    refine ⟨(x, y - 3), hr.imp ?_ ?_, ?_⟩
    · rintro (h | h | h)
      · simp only at h; omega
      · exact Or.inr (Or.inl h)
      · simp only at h; omega
    · intro h
      exact (memT _ _).2 ⟨by omega, by rwa [sub_add_cancel]⟩
    · simp only [NextTo, Prod.mk.injEq]; omega
  · have key : ∀ q, Reached (Base c m) S q → 4 ≤ q.2 → Reached (Base c 0) T (q.1, q.2 - 3) := by
      intro q hq
      induction hq with
      | @base q hb =>
        intro h
        rcases hb with h' | h' | h'
        · omega
        · exact .base (Or.inr (Or.inl h'))
        · omega
      | @step r q _ next hq ih =>
        intro h
        have iq := V.inside _ hq
        have hT : ((q.1, q.2 - 3) : Point) ∈ T := (memT _ _).2 ⟨by omega, by rwa [sub_add_cancel]⟩
        by_cases h4 : 4 ≤ r.2
        · refine (ih h4).step ?_ hT
          simp only [NextTo] at next ⊢; omega
        · refine reached_near_base hT iq.1 (Or.inl ?_)
          simp only [NextTo] at next; omega
    rintro ⟨x, y⟩ h
    have := key _ (V.reached _ ((memT x y).1 h).2) (by have := ((memT x y).1 h).1; simp only; omega)
    simpa using this

/-- If `(1, 3)` is a stone, row 3 can be filled and taken off the grid, with everything below it. -/
theorem take_off_rows (hm : 1 ≤ m) (hl : 1 ≤ l) (hl2 : l ≤ 2) (hn : 3 ≤ n)
    (V : Valid (Base c 0) (Rect l m n) S) (h : ((1, 3) : Point) ∈ S) :
    ∃ T, Valid (Base c 0) (Rect 1 m (n - 3)) T ∧ (T.card + m : ℤ) ≤ S.card := by
  obtain ⟨T, VT, card⟩ := fill_row (m := m) hl hl2 hn (m - 1).toNat (p := 0 + 1) (by omega)
    (by omega) (V.stone_to_base le_rfl)
  obtain ⟨U, VU, card'⟩ := above_full_row hl2 VT
  have := Finset.card_erase_add_one (show ((0 + 1, 3) : Point) ∈ S by simpa using h)
  exact ⟨U, VU, by omega⟩

/-- The same stones in other coordinates. `f` and `g` are each other's inverse. -/
theorem Valid.map {B B' R R' : Point → Prop} (f g : Point → Point) (gf : ∀ q, g (f q) = q)
    (fg : ∀ q, f (g q) = q) (next : ∀ p q, NextTo p q → NextTo (f p) (f q))
    (hR : ∀ q, R' q ↔ R (g q)) (hB : ∀ q, B q → B' (f q)) (hB' : ∀ q, R q → B' (f q) → B q)
    (V : Valid B R S) : Valid B' R' (S.image f) ∧ (S.image f).card = S.card := by
  refine ⟨⟨?_, ?_, ?_, ?_⟩,
    Finset.card_image_of_injective _ (Function.LeftInverse.injective (g := g) gf)⟩
  · intro q hq
    obtain ⟨r, hr, rfl⟩ := Finset.mem_image.1 hq
    exact (hR _).2 (by rw [gf]; exact V.inside r hr)
  · intro q hq hb
    obtain ⟨r, hr, rfl⟩ := Finset.mem_image.1 hq
    exact V.not_base r hr (hB' r (V.inside r hr) hb)
  · intro q hq
    obtain ⟨r, hr, h⟩ := V.covered _ ((hR q).1 hq)
    refine ⟨f r, hr.imp (hB r) (Finset.mem_image_of_mem f), ?_⟩
    rcases h with rfl | h
    · exact Or.inl (fg q)
    · exact Or.inr (fg q ▸ next _ _ h)
  · intro q hq
    obtain ⟨r, hr, rfl⟩ := Finset.mem_image.1 hq
    have h := V.reached r hr
    clear hq hr
    induction h with
    | base hb => exact .base (hB _ hb)
    | step _ hn hq ih => exact ih.step (next _ _ hn) (Finset.mem_image_of_mem f hq)

/-- Rows and columns of a corner are exchanged. -/
theorem exchange_rows_and_columns {a b : ℤ} (V : Valid (Base True 0) (Rect 1 a b) S) :
    Valid (Base True 0) (Rect 1 b a) (S.image Prod.swap) ∧ (S.image Prod.swap).card = S.card := by
  refine V.map Prod.swap Prod.swap (by simp) (by simp) ?_ ?_ ?_ ?_
  · intro p q h; simp only [NextTo, Prod.fst_swap, Prod.snd_swap] at *; omega
  · intro q; simp only [Rect, Prod.fst_swap, Prod.snd_swap]; omega
  · intro q; simp only [Base, Prod.fst_swap, Prod.snd_swap, true_and]; omega
  · intro q h; simp only [Base, Prod.fst_swap, Prod.snd_swap, true_and, Rect] at *; omega

/-- If `(2, 1)` is a stone, column 2 can be filled. The columns to the right of it are a corner: a grid
with a full row 0 and a full column 0. -/
theorem take_off_columns {b : ℤ} (hm : 2 ≤ m) (hb : 1 ≤ b)
    (V : Valid (Base False 0) (Rect 1 m b) S) (h : ((2, 1) : Point) ∈ S) :
    ∃ T, Valid (Base True 0) (Rect 1 b (m - 2)) T ∧ (T.card + b : ℤ) ≤ S.card := by
  obtain ⟨V', card⟩ := V.map (B' := Base True 0) (R' := Rect 2 b (m + 1))
    (fun q => (q.2, q.1 + 1)) (fun q => (q.2 - 1, q.1)) (by simp) (by simp)
    (by intro p q h; simp only [NextTo] at *; omega)
    (by intro q; simp only [Rect]; omega)
    (by intro q; simp only [Base, true_and, false_and, false_or]; omega)
    (by intro q h; simp only [Base, true_and, false_and, false_or, Rect] at *; omega)
  obtain ⟨T, VT, cardT⟩ := take_off_rows hb (by omega) le_rfl (by omega) V'
    (Finset.mem_image.2 ⟨(2, 1), h, rfl⟩)
  rw [card] at cardT
  exact ⟨T, by rwa [show m + 1 - 3 = m - 2 by omega] at VT, cardT⟩

end GridDomination
