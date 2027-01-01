import GridDomination.LowerBound
import GridDomination.UpperBound

/-!
# Connected dominating sets as sets of points

Both bounds for the whole grid of the columns 1 to `m` and the rows 1 to `n`.
-/

namespace GridDomination

variable {m n : ℤ} {D : Finset Point}

/-- A connected dominating set of the points in columns 1 to `m` and rows 1 to `n`. -/
structure ConnectedCover (m n : ℤ) (D : Finset Point) : Prop where
  inside : ∀ q ∈ D, Rect 1 m n q
  covered : ∀ p, Rect 1 m n p → ∃ q ∈ D, q = p ∨ NextTo q p
  connected : ∀ p ∈ D, ∀ q ∈ D, Reached (· = p) D q

/-- The mirror image: columns and rows are exchanged. -/
theorem ConnectedCover.swap (C : ConnectedCover m n D) : ConnectedCover n m (D.image Prod.swap) := by
  have next : ∀ {p q : Point}, NextTo p q → NextTo p.swap q.swap := by
    intro p q h; simp only [NextTo, Prod.fst_swap, Prod.snd_swap] at *; omega
  refine ⟨?_, ?_, ?_⟩
  · rintro ⟨x, y⟩ h
    have := C.inside _ (mem_swap.1 h)
    simp only [Rect] at *; omega
  · rintro ⟨x, y⟩ h
    obtain ⟨q, hq, hn⟩ := C.covered (y, x) (by simp only [Rect] at *; omega)
    refine ⟨q.swap, Finset.mem_image_of_mem _ hq, ?_⟩
    rcases hn with rfl | hn
    · exact Or.inl rfl
    · exact Or.inr (next hn)
  · intro p' hp' q' hq'
    obtain ⟨p, hp, rfl⟩ := Finset.mem_image.1 hp'
    obtain ⟨q, hq, rfl⟩ := Finset.mem_image.1 hq'
    have h := C.connected p hp q hq
    clear hq hq'
    induction h with
    | base h => exact .base (congrArg Prod.swap h)
    | step _ hn hq ih => exact ih.step (next hn) (Finset.mem_image_of_mem _ hq)

/-- Lemma B for the whole grid, if `(1, 2)` is a stone. -/
theorem ConnectedCover.lower_bound_of_mem {m n : ℕ} (C : ConnectedCover m n D) (hm : 4 ≤ m)
    (hn : 4 ≤ n) (h : ((1, 2) : Point) ∈ D) : connectedDominationNumber m n ≤ D.card := by
  -- all rows go up by 1, and `(1, 2)` becomes the first stone of row 3
  let S := (D.erase (1, 2)).image fun q => ((q.1, q.2 + 1) : Point)
  have memS : ∀ x y, ((x, y) : Point) ∈ S ↔ ((x, y - 1) : Point) ∈ D ∧ ¬ (x = 1 ∧ y = 3) := by
    intro x y
    simp only [S, Finset.mem_image, Finset.mem_erase, Prod.mk.injEq, Prod.exists, ne_eq]
    constructor
    · rintro ⟨u, v, ⟨ne, h⟩, rfl, rfl⟩
      exact ⟨by rwa [add_sub_cancel_right], by omega⟩
    · rintro ⟨h, ne⟩
      exact ⟨x, y - 1, ⟨by omega, h⟩, rfl, by omega⟩
  have cardS : S.card + 1 = D.card := by
    rw [Finset.card_image_of_injective, Finset.card_erase_add_one h]
    rintro ⟨x, y⟩ ⟨u, v⟩ e
    simp only [Prod.mk.injEq] at e ⊢
    omega
  have V : Valid (Base False 1) (Rect 2 m (n + 1)) S := by
    refine ⟨?_, ?_, ?_, ?_⟩
    · rintro ⟨x, y⟩ hq
      have := C.inside _ ((memS x y).1 hq).1
      simp only [Rect] at *; omega
    · rintro ⟨x, y⟩ hq
      have h1 := C.inside _ ((memS x y).1 hq).1
      have h2 := ((memS x y).1 hq).2
      simp only [Base, Rect, false_and, false_or] at *; omega
    · rintro ⟨u, v⟩ hq
      obtain ⟨⟨x, y⟩, hxy, next⟩ := C.covered (u, v - 1) (by simp only [Rect] at *; omega)
      refine ⟨(x, y + 1), ?_, by simp only [NextTo, Prod.mk.injEq] at *; omega⟩
      by_cases e : x = 1 ∧ y = 2
      · exact Or.inl (Or.inr (Or.inr (by simp only; omega)))
      · exact Or.inr ((memS _ _).2 ⟨by rwa [add_sub_cancel_right], by omega⟩)
    · have key : ∀ q, Reached (· = ((1, 2) : Point)) D q →
          Reached (Base False 1) S (q.1, q.2 + 1) := by
        intro q hq
        induction hq with
        | base e => exact .base (by subst e; exact Or.inr (Or.inr (by simp)))
        | @step r q _ next hq ih =>
          by_cases e : q = (1, 2)
          · exact .base (by subst e; exact Or.inr (Or.inr (by simp)))
          · refine ih.step (by simp only [NextTo] at *; omega) ((memS _ _).2 ⟨?_, ?_⟩)
            · rwa [add_sub_cancel_right]
            · rintro ⟨h1, h2⟩
              exact e (Prod.ext h1 (by simp only; omega))
      rintro ⟨x, y⟩ hq
      simpa using key _ (C.connected _ h _ ((memS x y).1 hq).1)
  obtain ⟨T, VT, card⟩ := fill_row (m := m) (by omega) le_rfl (by omega) (m - 1) le_rfl
    (by omega) V
  obtain ⟨U, VU, card'⟩ := above_full_row le_rfl VT
  rw [show (n : ℤ) + 1 - 3 = n - 2 by omega] at VU
  have := strip_lower_bound hm n U hn VU
  omega

/-- **Lemma B** for the whole grid. By lemma 4.1 of the paper `(1, 2)` or `(2, 1)` is a stone, and the
second case is the mirror image of the first one. -/
theorem ConnectedCover.lower_bound {m n : ℕ} (C : ConnectedCover m n D) (hm : 4 ≤ m) (hn : 4 ≤ n) :
    connectedDominationNumber m n ≤ D.card := by
  have find : ((1, 2) : Point) ∈ D ∨ ((2, 1) : Point) ∈ D := by
    have near : ∀ x y, ((x, y) : Point) ∈ D → NextTo (x, y) (1, 1) →
        ((1, 2) : Point) ∈ D ∨ ((2, 1) : Point) ∈ D := by
      intro x y hq next
      have iq := C.inside _ hq
      have : (x = 1 ∧ y = 2) ∨ (x = 2 ∧ y = 1) := by
        simp only [NextTo, Rect] at next iq; omega
      rcases this with ⟨rfl, rfl⟩ | ⟨rfl, rfl⟩
      · exact Or.inl hq
      · exact Or.inr hq
    obtain ⟨⟨x, y⟩, hq, e | next⟩ := C.covered (1, 1) (by simp only [Rect]; omega)
    · -- a path leads from a stone that covers `(4, 4)` to `(1, 1)`
      rw [e] at hq
      obtain ⟨⟨u, v⟩, hr, hn⟩ := C.covered (4, 4) (by simp only [Rect]; omega)
      cases C.connected _ hr _ hq with
      | base e =>
        rw [← e] at hn
        simp [NextTo] at hn
      | @step r _ h next _ =>
        cases h with
        | base e =>
          rw [e] at next
          exact near _ _ hr next
        | step _ _ h => exact near r.1 r.2 h next
    · exact near x y hq next
  rcases find with h | h
  · exact C.lower_bound_of_mem hm hn h
  · have := C.swap.lower_bound_of_mem hn hm (mem_swap.2 h)
    rwa [Finset.card_image_of_injective _ Prod.swap_injective, connectedDominationNumber_comm] at this

/-- If a path leads from the stone `c` to every stone, then one leads from every stone to every other one:
paths can be followed backwards. -/
theorem connected_of_reached {c : Point} (hc : c ∈ D) (center : ∀ q ∈ D, Reached (· = c) D q) :
    ∀ p ∈ D, ∀ q ∈ D, Reached (· = p) D q := by
  intro p hp q hq
  have back : ∀ r, Reached (· = c) D r → r ∈ D → Reached (· = r) D c := by
    intro r hr
    induction hr with
    | base e => exact fun _ => .base e.symm
    | @step r s hr next hs ih =>
      intro _
      have hrD : r ∈ D := by
        cases hr with
        | base e => exact e ▸ hc
        | step _ _ h => exact h
      refine (ih hrD).trans (fun _ h => h) ?_
      rintro t rfl
      exact (Reached.base (B := (· = s)) rfl).step next.symm hrD
  refine (center q hq).trans (fun _ h => h) ?_
  rintro t rfl
  exact back p (center p hp) hp

/-- **The upper bound**: row 2, column 2 and a corner with as few stones as possible. Row 1 is empty. -/
theorem exists_connectedCover (hm : 4 ≤ m) (hn : 4 ≤ n) :
    ∃ D, ConnectedCover m n D ∧ (D.card : ℤ) ≤ m + n - 2 + cornerBound (m - 2) (n - 2) ∧
      (∀ x, 1 ≤ x → x ≤ m → ((x, 2) : Point) ∈ D) ∧ (∀ x, ((x, 1) : Point) ∉ D) ∧
      ((2, 3) : Point) ∈ D := by
  obtain ⟨S, V, card⟩ := exists_corner (m - 2 + (n - 2)).toNat (m - 2) (n - 2) (by omega) (by omega)
    (by omega)
  let row := (Finset.Icc 1 m).image fun x => ((x, 2) : Point)
  let column := (Finset.Icc 3 n).image fun y => ((2, y) : Point)
  let corner := S.image fun q => ((q.1 + 2, q.2 + 2) : Point)
  let D := row ∪ (column ∪ corner)
  have memD : ∀ x y, ((x, y) : Point) ∈ D ↔ (1 ≤ x ∧ x ≤ m ∧ y = 2) ∨ (3 ≤ y ∧ y ≤ n ∧ x = 2) ∨
      ((x - 2, y - 2) : Point) ∈ S := by
    intro x y
    simp only [D, row, column, corner, Finset.mem_union, Finset.mem_image, Finset.mem_Icc,
      Prod.mk.injEq, Prod.exists]
    constructor
    · rintro (⟨u, hu, rfl, rfl⟩ | ⟨v, hv, rfl, rfl⟩ | ⟨u, v, h, rfl, rfl⟩)
      · exact Or.inl ⟨hu.1, hu.2, rfl⟩
      · exact Or.inr (Or.inl ⟨hv.1, hv.2, rfl⟩)
      · exact Or.inr (Or.inr (by rwa [add_sub_cancel_right, add_sub_cancel_right]))
    · rintro (⟨h1, h2, rfl⟩ | ⟨h1, h2, rfl⟩ | h)
      · exact Or.inl ⟨x, ⟨h1, h2⟩, rfl, rfl⟩
      · exact Or.inr (Or.inl ⟨y, ⟨h1, h2⟩, rfl, rfl⟩)
      · exact Or.inr (Or.inr ⟨x - 2, y - 2, h, by omega, by omega⟩)
  -- every stone is connected to `(2, 2)`
  have right : ∀ k : ℕ, (k : ℤ) + 2 ≤ m → Reached (· = ((2, 2) : Point)) D ((k : ℤ) + 2, 2) := by
    intro k hk
    induction k with
    | zero => exact .base (by simp)
    | succ k ih =>
      exact reached_by (ih (by omega)) _ _ ((memD _ _).2 (Or.inl (by omega))) (by omega)
  have up : ∀ k : ℕ, (k : ℤ) + 2 ≤ n → Reached (· = ((2, 2) : Point)) D (2, (k : ℤ) + 2) := by
    intro k hk
    induction k with
    | zero => exact .base (by simp)
    | succ k ih =>
      exact reached_by (ih (by omega)) _ _ ((memD _ _).2 (Or.inr (Or.inl (by omega)))) (by omega)
  have row2 : ∀ x, 1 ≤ x → x ≤ m → Reached (· = ((2, 2) : Point)) D (x, 2) := by
    intro x h1 h2
    by_cases e : x = 1
    · subst e
      exact reached_by (right 0 (by omega)) 1 2 ((memD 1 2).2 (Or.inl (by omega))) (by omega)
    · have := right (x - 2).toNat (by omega)
      rwa [show (((x - 2).toNat : ℕ) : ℤ) + 2 = x by omega] at this
  have column2 : ∀ y, 2 ≤ y → y ≤ n → Reached (· = ((2, 2) : Point)) D (2, y) := by
    intro y h1 h2
    have := up (y - 2).toNat (by omega)
    rwa [show (((y - 2).toNat : ℕ) : ℤ) + 2 = y by omega] at this
  have inner : ∀ q, Reached (Base True 0) S q → q ∈ S →
      Reached (· = ((2, 2) : Point)) D (q.1 + 2, q.2 + 2) := by
    intro q hq
    induction hq with
    | base hb => exact fun h => absurd hb (V.not_base _ h)
    | @step r q hr next hq ih =>
      intro _
      have iq := V.inside _ hq
      have mq : ((q.1 + 2, q.2 + 2) : Point) ∈ D :=
        (memD _ _).2 (Or.inr (Or.inr (by rwa [add_sub_cancel_right, add_sub_cancel_right])))
      cases hr with
      | base hb =>
        have nq := V.not_base _ hq
        simp only [Rect] at iq
        rcases near_base (x := q.1) (y := q.2) hb next iq.1 iq.2.2.1 nq with h | h | h | h
        · exact reached_by (row2 (q.1 + 2) (by omega) (by omega)) _ _ mq (by omega)
        · exact reached_by (column2 (q.2 + 2) (by omega) (by omega)) _ _ mq (by omega)
        · omega
        · omega
      | step _ _ hr =>
        refine (ih hr).step ?_ mq
        simp only [NextTo] at next ⊢; omega
  have center : ∀ q ∈ D, Reached (· = ((2, 2) : Point)) D q := by
    rintro ⟨x, y⟩ h
    rcases (memD x y).1 h with ⟨h1, h2, rfl⟩ | ⟨h1, h2, rfl⟩ | h
    · exact row2 x h1 h2
    · exact column2 y (by omega) h2
    · simpa using inner _ (V.reached _ h) h
  refine ⟨D, ⟨?_, ?_, ?_⟩, ?_, fun x h1 h2 => (memD x 2).2 (Or.inl ⟨h1, h2, rfl⟩), ?_,
    (memD 2 3).2 (Or.inr (Or.inl (by omega)))⟩
  · rintro ⟨x, y⟩ h
    rcases (memD x y).1 h with h | h | h
    · simp only [Rect]; omega
    · simp only [Rect]; omega
    · have := V.inside _ h
      simp only [Rect] at *; omega
  · rintro ⟨u, v⟩ hq
    simp only [Rect] at hq
    by_cases h1 : v ≤ 3
    · exact ⟨(u, 2), (memD _ _).2 (Or.inl ⟨hq.1, hq.2.1, rfl⟩),
        by simp only [NextTo, Prod.mk.injEq, true_and]; omega⟩
    by_cases h2 : u ≤ 3
    · exact ⟨(2, v), (memD _ _).2 (Or.inr (Or.inl ⟨by omega, by omega, rfl⟩)),
        by simp only [NextTo, Prod.mk.injEq, true_and, and_true]; omega⟩
    obtain ⟨⟨x, y⟩, hr, next⟩ := V.covered (u - 2, v - 2) (by simp only [Rect]; omega)
    simp only [NextTo, Prod.mk.injEq] at next
    have hr : ((x, y) : Point) ∈ S := by
      refine hr.resolve_left ?_
      simp only [Base, true_and]; omega
    exact ⟨(x + 2, y + 2),
      (memD _ _).2 (Or.inr (Or.inr (by rwa [add_sub_cancel_right, add_sub_cancel_right]))),
      by simp only [NextTo, Prod.mk.injEq]; omega⟩
  · exact connected_of_reached ((memD 2 2).2 (Or.inl (by omega))) center
  · have h1 := Finset.card_union_le row (column ∪ corner)
    have h2 := Finset.card_union_le column corner
    have h3 : row.card ≤ _ := Finset.card_image_le
    have h4 : column.card ≤ _ := Finset.card_image_le
    have h5 : corner.card ≤ _ := Finset.card_image_le
    rw [Int.card_Icc] at h3 h4
    change ((row ∪ (column ∪ corner)).card : ℤ) ≤ _
    omega
  · intro x h
    rcases (memD x 1).1 h with h | h | h
    · omega
    · omega
    · have := V.inside _ h
      simp only [Rect] at this; omega

end GridDomination
