import GridDomination.PathStone

/-!
# Lemma A: a row can be made one stone longer
-/

namespace GridDomination

variable {c : Prop} {p l m n : ℤ} {S : Finset Point}

/-! ### The cases of lemma A -/

/-- Case 1: the stone below the last stone of the row moves to the end of the row. -/
theorem longer_row_case_1 (hp : 1 ≤ p) (hpm : p < m) (hl : 1 ≤ l) (hl2 : l ≤ 2) (hn : 3 ≤ n)
    (V : Valid (Base c p) (Rect l m n) S) :
    Valid (Base c p) (Rect l m n) (insert (p + 1, 3) (S.erase (p, 2))) := by
  let T := insert (p + 1, 3) (S.erase (p, 2))
  have defT : T = insert (p + 1, 3) (S.erase (p, 2)) := rfl
  change Valid _ _ T
  clear_value T
  have ma : ((p + 1, 3) : Point) ∈ T := by is_stone
  have ca := covered_by (B := Base c p) ma
  have ra := reached_by (reached_near_base (c := c) (p := p) ma (by omega) (by omega))
  have removed : ∀ x y, (x, y) ∈ S → (x, y) ∉ T → (x = p ∧ y = 2) := by exchange_list
  have gone : ∀ x y, (x, y) ∈ T → ¬ (x = p ∧ y = 2) := by gone_stones
  have added : ∀ x y, (x, y) ∈ T → (x, y) ∉ S → (x = p + 1 ∧ y = 3) := by exchange_list
  have none : ∀ x y, (x, y) ∈ S → True := by intros; trivial
  check_exchange V

/-- Case 2: the stone 2 rows below the new place moves to it. -/
theorem longer_row_case_2 (hp : 1 ≤ p) (hpm : p < m) (hl : 1 ≤ l) (hl2 : l ≤ 2) (hn : 3 ≤ n)
    (V : Valid (Base c p) (Rect l m n) S) :
    Valid (Base c p) (Rect l m n) (insert (p + 1, 3) (S.erase (p + 1, 1))) := by
  let T := insert (p + 1, 3) (S.erase (p + 1, 1))
  have defT : T = insert (p + 1, 3) (S.erase (p + 1, 1)) := rfl
  change Valid _ _ T
  clear_value T
  have ma : ((p + 1, 3) : Point) ∈ T := by is_stone
  have ca := covered_by (B := Base c p) ma
  have ra := reached_by (reached_near_base (c := c) (p := p) ma (by omega) (by omega))
  have removed : ∀ x y, (x, y) ∈ S → (x, y) ∉ T → (x = p + 1 ∧ y = 1) := by exchange_list
  have gone : ∀ x y, (x, y) ∈ T → ¬ (x = p + 1 ∧ y = 1) := by gone_stones
  have added : ∀ x y, (x, y) ∈ T → (x, y) ∉ S → (x = p + 1 ∧ y = 3) := by exchange_list
  have none : ∀ x y, (x, y) ∈ S → True := by intros; trivial
  check_exchange V

/-- A stone on `(p+1, 2)` is not needed if `(p, 2)`, `(p+1, 1)` and `(p+1, 3)` are empty: then it is
connected to the other stones only through `(p+2, 2)`. -/
theorem erase_below_new (hp : 1 ≤ p) (V : Valid (Base c p) (Rect l m n) S)
    (a : ((p + 1, 3) : Point) ∉ S) (h1 : ((p, 2) : Point) ∉ S) (h2 : ((p + 1, 1) : Point) ∉ S)
    (h : ((p + 1, 2) : Point) ∈ S) :
    ((p + 2, 2) : Point) ∈ S ∧ Valid (Base c p) (Rect l m n) (S.erase (p + 1, 2)) := by
  have far : ∀ q, Base c p q → ¬ NextTo q (p + 1, 2) := by grind [Base, NextTo]
  have only : ∀ q ∈ S, NextTo q (p + 1, 2) → q = (p + 2, 2) := by grind [NextTo]
  have hb : ((p + 2, 2) : Point) ∈ S := by
    cases V.reached _ h with
    | base hb => exact absurd hb (V.not_base _ h)
    | @step r _ hr next _ =>
      cases hr with
      | base hb => exact absurd next (far _ hb)
      | step _ _ hr => exact only r hr next ▸ hr
  refine ⟨hb, ?_⟩
  have cb := covered_by (B := Base c p) (S := S.erase (p + 1, 2)) (x := p + 2) (y := 2) (by grind)
  refine V.exchange (by grind) (by grind [Rect])
    (reached_erase_end V.reached far (V.not_base _ h) only (by simp))

section cases34

variable (hp : 1 ≤ p) (hpm : p < m) (hl : 1 ≤ l) (hl2 : l ≤ 2) (hn : 3 ≤ n)
  (V : Valid (Base c p) (Rect l m n) S) (a : ((p + 1, 3) : Point) ∉ S)
  (h1 : ((p, 2) : Point) ∉ S) (h2 : ((p + 1, 1) : Point) ∉ S) (h3 : ((p + 1, 2) : Point) ∉ S)
  (b : ((p + 2, 2) : Point) ∈ S)

include hp hpm hl hl2 hn V a h1 h2 h3 b

/-- Case 3: `(p+2, 3)` is a stone. -/
theorem longer_row_case_3 (b0 : ((p + 2, 3) : Point) ∈ S) :
    ∃ T, Valid (Base c p) (Rect l m n) T ∧ ((p + 1, 3) : Point) ∈ T ∧ T.card ≤ S.card := by
  have far : ∀ q, Base c p q → ¬ NextTo q (p + 2, 3) := by grind [Base, NextTo]
  have inside : ∀ q ∈ S, Rect 1 m n q := by have := V.inside; grind [Rect]
  have ib := V.inside _ b
  rcases exists_stone_on_path hp inside V.not_base V.reached a h1 b0 far (by simp) with
    ⟨v, hv, hvw, cov, rea⟩ | ⟨s1, s2, s3, s4, h5⟩
  · refine ⟨insert (p + 1, 3) (S.erase v), ?_, by simp, ?_⟩
    · have ma : ((p + 1, 3) : Point) ∈ insert (p + 1, 3) (S.erase v) := by simp
      have ra := reached_near_base (c := c) (p := p) ma (by omega) (by omega)
      have rb := reached_by ra (p + 2) 3 (by grind) (by omega)
      refine V.exchange (by grind [Rect, Base]) (by grind [Rect, NextTo]) ?_
      intro q hq
      rcases Finset.mem_insert.1 hq with rfl | hq
      · exact ra
      · refine (rea (fun q => Base c p q ∨ q = (p + 1, 3) ∨ q = (p + 2, 3)) (by tauto) (by tauto)
          (by tauto) q hq).trans (fun r hr => Finset.mem_insert_of_mem hr) ?_
        rintro r (hr | rfl | rfl)
        · exact .base hr
        · exact ra
        · exact rb
    · have := Finset.card_insert_le ((p + 1, 3) : Point) (S.erase v)
      have := Finset.card_erase_add_one hv
      omega
  · by_cases hc : p + 3 ≤ m
    · let T := insert (p + 1, 3) (insert (p + 1, 5) (insert (p + 3, 3)
        (((S.erase (p, 4)).erase (p + 2, 4)).erase (p + 2, 2))))
      have defT : T = insert (p + 1, 3) (insert (p + 1, 5) (insert (p + 3, 3)
        (((S.erase (p, 4)).erase (p + 2, 4)).erase (p + 2, 2)))) := rfl
      clear_value T
      have ra := reached_near_base (c := c) (p := p) (S := T) (u := p + 1) (v := 3) (by is_stone)
        (by omega) (by omega)
      have rb := reached_by ra (p + 2) 3 (by is_stone) (by omega)
      have rc := reached_by rb (p + 3) 3 (by is_stone) (by omega)
      have rt := reached_by ra (p + 1) 4 (by is_stone) (by omega)
      have rn := reached_by rt (p + 1) 5 (by is_stone) (by omega)
      have ra := reached_by ra
      have rb := reached_by rb
      have rc := reached_by rc
      have rt := reached_by rt
      have rn := reached_by rn
      have ca := covered_by (B := Base c p) (S := T) (x := p + 1) (y := 3) (by is_stone)
      have cb := covered_by (B := Base c p) (S := T) (x := p + 2) (y := 3) (by is_stone)
      have cc := covered_by (B := Base c p) (S := T) (x := p + 3) (y := 3) (by is_stone)
      have cn := covered_by (B := Base c p) (S := T) (x := p + 1) (y := 5) (by is_stone)
      refine ⟨T, ?_, by grind, ?_⟩
      · have removed : ∀ x y, (x, y) ∈ S → (x, y) ∉ T → (x = p ∧ y = 4) ∨ (x = p + 2 ∧ y = 4) ∨
          (x = p + 2 ∧ y = 2) := by exchange_list
        have gone : ∀ x y, (x, y) ∈ T → ¬ (x = p ∧ y = 4) ∧ ¬ (x = p + 2 ∧ y = 4) ∧
            ¬ (x = p + 2 ∧ y = 2) := by gone_stones
        have added : ∀ x y, (x, y) ∈ T → (x, y) ∉ S → (x = p + 1 ∧ y = 3) ∨ (x = p + 1 ∧ y = 5) ∨
            (x = p + 3 ∧ y = 3) := by exchange_list
        have none : ∀ x y, (x, y) ∈ S → ¬ (x = p + 1 ∧ y = 3) ∧ ¬ (x = p ∧ y = 2) ∧ ¬ (x = p + 1 ∧ y = 1) ∧
            ¬ (x = p + 1 ∧ y = 2) := by no_stones
        check_exchange V
      · have := card_erase_3 s1 s3 b (by simp) (by simp) (by simp)
        have := card_insert_3 (p + 1, 3) (p + 1, 5) (p + 3, 3)
          (((S.erase (p, 4)).erase (p + 2, 4)).erase (p + 2, 2))
        rw [defT]; omega
    · let T := insert (p + 1, 3) (insert (p + 1, 5) ((S.erase (p, 4)).erase (p + 2, 4)))
      have defT : T = insert (p + 1, 3) (insert (p + 1, 5) ((S.erase (p, 4)).erase (p + 2, 4))) := rfl
      clear_value T
      have ra := reached_near_base (c := c) (p := p) (S := T) (u := p + 1) (v := 3) (by is_stone)
        (by omega) (by omega)
      have rb := reached_by ra (p + 2) 3 (by is_stone) (by omega)
      have rt := reached_by ra (p + 1) 4 (by is_stone) (by omega)
      have rn := reached_by rt (p + 1) 5 (by is_stone) (by omega)
      have ra := reached_by ra
      have rb := reached_by rb
      have rt := reached_by rt
      have rn := reached_by rn
      have ca := covered_by (B := Base c p) (S := T) (x := p + 1) (y := 3) (by is_stone)
      have cb := covered_by (B := Base c p) (S := T) (x := p + 2) (y := 3) (by is_stone)
      have cn := covered_by (B := Base c p) (S := T) (x := p + 1) (y := 5) (by is_stone)
      refine ⟨T, ?_, by grind, ?_⟩
      · have removed : ∀ x y, (x, y) ∈ S → (x, y) ∉ T → (x = p ∧ y = 4) ∨ (x = p + 2 ∧ y = 4) :=
          by exchange_list
        have gone : ∀ x y, (x, y) ∈ T → ¬ (x = p ∧ y = 4) ∧ ¬ (x = p + 2 ∧ y = 4) := by gone_stones
        have added : ∀ x y, (x, y) ∈ T → (x, y) ∉ S → (x = p + 1 ∧ y = 3) ∨ (x = p + 1 ∧ y = 5) :=
            by exchange_list
        have none : ∀ x y, (x, y) ∈ S → ¬ (x = p + 1 ∧ y = 3) ∧ ¬ (x = p ∧ y = 2) ∧ ¬ (x = p + 1 ∧ y = 1) ∧
            ¬ (x = p + 1 ∧ y = 2) := by no_stones
        check_exchange V
      · have := card_erase_2 s1 s3 (by simp)
        have := card_insert_2 (p + 1, 3) (p + 1, 5) ((S.erase (p, 4)).erase (p + 2, 4))
        rw [defT]; omega

omit hpm in
/-- Case 4a: `(p+2, 3)` is empty and `(p+3, 2)` is a stone. -/
theorem longer_row_case_4a (b0 : ((p + 2, 3) : Point) ∉ S) (c1 : ((p + 3, 2) : Point) ∈ S) :
    ∃ T, Valid (Base c p) (Rect l m n) T ∧ ((p + 1, 3) : Point) ∈ T ∧ T.card ≤ S.card := by
  have ib := V.inside _ b
  have ic := V.inside _ c1
  simp only [Rect] at ib ic
  by_cases b2 : ((p + 2, 1) : Point) ∈ S
  · let T := insert (p + 1, 3) (insert (p + 3, 1) ((S.erase (p + 2, 2)).erase (p + 2, 1)))
    have defT : T = insert (p + 1, 3) (insert (p + 3, 1) ((S.erase (p + 2, 2)).erase (p + 2, 1))) := rfl
    clear_value T
    have i2 := V.inside _ b2
    simp only [Rect] at i2
    have ra := reached_by (reached_near_base (c := c) (p := p) (S := T) (u := p + 1) (v := 3)
      (by is_stone) (by omega) (by omega))
    have rc := reached_by (reached_near_base (c := c) (p := p) (S := T) (u := p + 3) (v := 1)
      (by is_stone) (by omega) (by omega))
    have ca := covered_by (B := Base c p) (S := T) (x := p + 1) (y := 3) (by is_stone)
    have cc := covered_by (B := Base c p) (S := T) (x := p + 3) (y := 2) (by is_stone)
    refine ⟨T, ?_, by grind, ?_⟩
    · have removed : ∀ x y, (x, y) ∈ S → (x, y) ∉ T → (x = p + 2 ∧ y = 2) ∨ (x = p + 2 ∧ y = 1) :=
        by exchange_list
      have gone : ∀ x y, (x, y) ∈ T → ¬ (x = p + 2 ∧ y = 2) ∧ ¬ (x = p + 2 ∧ y = 1) := by gone_stones
      have added : ∀ x y, (x, y) ∈ T → (x, y) ∉ S → (x = p + 1 ∧ y = 3) ∨ (x = p + 3 ∧ y = 1) :=
          by exchange_list
      have none : ∀ x y, (x, y) ∈ S → ¬ (x = p + 1 ∧ y = 3) ∧ ¬ (x = p ∧ y = 2) ∧ ¬ (x = p + 1 ∧ y = 1) ∧
          ¬ (x = p + 1 ∧ y = 2) ∧ ¬ (x = p + 2 ∧ y = 3) := by no_stones
      check_exchange V
    · have := card_erase_2 b b2 (by simp)
      have := card_insert_2 (p + 1, 3) (p + 3, 1) ((S.erase (p + 2, 2)).erase (p + 2, 1))
      rw [defT]; omega
  · have far : ∀ q, Base c p q → ¬ NextTo q (p + 2, 2) := by grind [Base, NextTo]
    have only : ∀ q ∈ S, NextTo q (p + 2, 2) → q = (p + 3, 2) := by grind [NextTo]
    have rea := reached_erase_end V.reached far (V.not_base _ b) only (by simp)
    have ma : ((p + 1, 3) : Point) ∈ insert (p + 1, 3) (S.erase (p + 2, 2)) := by simp
    have ca := covered_by (B := Base c p) ma
    have cc := covered_by (B := Base c p) (S := insert (p + 1, 3) (S.erase (p + 2, 2)))
      (x := p + 3) (y := 2) (by grind)
    refine ⟨_, V.exchange (by grind [Rect, Base]) (by grind [Rect]) ?_, ma, by grind⟩
    intro q hq
    rcases Finset.mem_insert.1 hq with rfl | hq
    · exact reached_near_base ma (by omega) (by omega)
    · exact (rea q hq).trans (fun r hr => Finset.mem_insert_of_mem hr) (fun r hr => .base hr)

omit hpm hl hl2 hn a h1 h2 in
/-- In case 4b and 4c `(p+2, 1)` is a stone, because `(p+2, 2)` is connected to the base. -/
theorem stone_below (b0 : ((p + 2, 3) : Point) ∉ S) (c1 : ((p + 3, 2) : Point) ∉ S) :
    ((p + 2, 1) : Point) ∈ S := by
  have far : ∀ q, Base c p q → ¬ NextTo q (p + 2, 2) := by grind [Base, NextTo]
  cases V.reached _ b with
  | base hb => exact absurd hb (V.not_base _ b)
  | @step r _ hr next _ =>
    cases hr with
    | base hb => exact absurd next (far _ hb)
    | step _ _ hr => grind [NextTo]

/-- Case 4b: `(p+2, 3)` and `(p+3, 2)` are empty, and `(p+3, 2)` is covered without `(p+2, 2)`. -/
theorem longer_row_case_4b (b0 : ((p + 2, 3) : Point) ∉ S) (c1 : ((p + 3, 2) : Point) ∉ S)
    (cov : p + 3 ≤ m → ((p + 3, 3) : Point) ∈ S ∨ ((p + 3, 1) : Point) ∈ S ∨
      ((p + 4, 2) : Point) ∈ S) :
    ∃ T, Valid (Base c p) (Rect l m n) T ∧ ((p + 1, 3) : Point) ∈ T ∧ T.card ≤ S.card := by
  have b2 := stone_below hp V h3 b b0 c1
  let T := insert (p + 1, 3) (S.erase (p + 2, 2))
  have defT : T = insert (p + 1, 3) (S.erase (p + 2, 2)) := rfl
  clear_value T
  have ra := reached_by (reached_near_base (c := c) (p := p) (S := T) (u := p + 1) (v := 3)
    (by is_stone) (by omega) (by omega))
  have ca := covered_by (B := Base c p) (S := T) (x := p + 1) (y := 3) (by is_stone)
  have cb := covered_by (B := Base c p) (S := T) (x := p + 2) (y := 1) (by is_stone)
  have cc : ∀ u v, (u = p + 3 ∧ v = 2) ∧ p + 3 ≤ m → Covered (Base c p) T (u, v) := by
    rintro u v ⟨⟨rfl, rfl⟩, hm⟩
    rcases cov hm with h | h | h
    · exact covered_by (x := p + 3) (y := 3) (by is_stone) _ _ (by omega)
    · exact covered_by (x := p + 3) (y := 1) (by is_stone) _ _ (by omega)
    · exact covered_by (x := p + 4) (y := 2) (by is_stone) _ _ (by omega)
  refine ⟨T, ?_, by grind, ?_⟩
  · have removed : ∀ x y, (x, y) ∈ S → (x, y) ∉ T → (x = p + 2 ∧ y = 2) := by exchange_list
    have gone : ∀ x y, (x, y) ∈ T → ¬ (x = p + 2 ∧ y = 2) := by gone_stones
    have added : ∀ x y, (x, y) ∈ T → (x, y) ∉ S → (x = p + 1 ∧ y = 3) := by exchange_list
    have none : ∀ x y, (x, y) ∈ S → ¬ (x = p + 1 ∧ y = 3) ∧ ¬ (x = p ∧ y = 2) ∧ ¬ (x = p + 1 ∧ y = 1) ∧
        ¬ (x = p + 1 ∧ y = 2) ∧ ¬ (x = p + 2 ∧ y = 3) ∧ ¬ (x = p + 3 ∧ y = 2) := by no_stones
    check_exchange V
  · grind

omit hpm hn in
set_option maxHeartbeats 1000000 in
/-- Case 4c for a path that runs above the row: the stones `(p, 4)`, `(p+2, 4)`, `(p+2, 2)` and
`(p+2, 1)` move to `(p+1, 3)`, `(p+2, 3)`, `(p+3, 3)` and `(p+1, 5)`. -/
theorem longer_row_case_4c_above (b0 : ((p + 2, 3) : Point) ∉ S) (c1 : ((p + 3, 2) : Point) ∉ S)
    (hc : p + 3 ≤ m) (c0 : ((p + 3, 3) : Point) ∉ S) (c2 : ((p + 3, 1) : Point) ∉ S)
    (d1 : ((p + 4, 2) : Point) ∉ S) (b2 : ((p + 2, 1) : Point) ∈ S) (s1 : ((p, 4) : Point) ∈ S)
    (s2 : ((p + 1, 4) : Point) ∈ S) (s3 : ((p + 2, 4) : Point) ∈ S)
    (h5 : 5 ≤ n) :
    ∃ T, Valid (Base c p) (Rect l m n) T ∧ ((p + 1, 3) : Point) ∈ T ∧ T.card ≤ S.card := by
  let T := insert (p + 1, 3) (insert (p + 2, 3) (insert (p + 3, 3) (insert (p + 1, 5)
    ((((S.erase (p + 2, 2)).erase (p + 2, 1)).erase (p, 4)).erase (p + 2, 4)))))
  have defT : T = insert (p + 1, 3) (insert (p + 2, 3) (insert (p + 3, 3) (insert (p + 1, 5)
    ((((S.erase (p + 2, 2)).erase (p + 2, 1)).erase (p, 4)).erase (p + 2, 4))))) := rfl
  clear_value T
  have ra := reached_near_base (c := c) (p := p) (S := T) (u := p + 1) (v := 3) (by is_stone)
    (by omega) (by omega)
  have rb := reached_by ra (p + 2) 3 (by is_stone) (by omega)
  have rc := reached_by rb (p + 3) 3 (by is_stone) (by omega)
  have rt := reached_by ra (p + 1) 4 (by is_stone) (by omega)
  have rn := reached_by rt (p + 1) 5 (by is_stone) (by omega)
  have ra := reached_by ra
  have rb := reached_by rb
  have rc := reached_by rc
  have rt := reached_by rt
  have rn := reached_by rn
  have ca := covered_by (B := Base c p) (S := T) (x := p + 1) (y := 3) (by is_stone)
  have cb := covered_by (B := Base c p) (S := T) (x := p + 2) (y := 3) (by is_stone)
  have cc := covered_by (B := Base c p) (S := T) (x := p + 3) (y := 3) (by is_stone)
  have cn := covered_by (B := Base c p) (S := T) (x := p + 1) (y := 5) (by is_stone)
  refine ⟨T, ?_, by grind, ?_⟩
  · have removed : ∀ x y, (x, y) ∈ S → (x, y) ∉ T → (x = p + 2 ∧ y = 2) ∨ (x = p + 2 ∧ y = 1) ∨
      (x = p ∧ y = 4) ∨ (x = p + 2 ∧ y = 4) := by exchange_list
    have gone : ∀ x y, (x, y) ∈ T → ¬ (x = p + 2 ∧ y = 2) ∧ ¬ (x = p + 2 ∧ y = 1) ∧ ¬ (x = p ∧ y = 4) ∧
        ¬ (x = p + 2 ∧ y = 4) := by gone_stones
    have added : ∀ x y, (x, y) ∈ T → (x, y) ∉ S → (x = p + 1 ∧ y = 3) ∨ (x = p + 2 ∧ y = 3) ∨
        (x = p + 3 ∧ y = 3) ∨ (x = p + 1 ∧ y = 5) := by exchange_list
    have none : ∀ x y, (x, y) ∈ S → ¬ (x = p + 1 ∧ y = 3) ∧ ¬ (x = p ∧ y = 2) ∧ ¬ (x = p + 1 ∧ y = 1) ∧
        ¬ (x = p + 1 ∧ y = 2) ∧ ¬ (x = p + 2 ∧ y = 3) ∧ ¬ (x = p + 3 ∧ y = 2) ∧ ¬ (x = p + 3 ∧ y = 3) ∧
        ¬ (x = p + 3 ∧ y = 1) ∧ ¬ (x = p + 4 ∧ y = 2) := by no_stones
    check_exchange V
  · have := card_erase_2 b b2 (by simp)
    have := card_erase_2 (S := (S.erase (p + 2, 2)).erase (p + 2, 1)) (a := (p, 4)) (b := (p + 2, 4))
      (by simp [s1]) (by simp [s3]) (by simp)
    have := card_insert_4 (p + 1, 3) (p + 2, 3) (p + 3, 3) (p + 1, 5)
      ((((S.erase (p + 2, 2)).erase (p + 2, 1)).erase (p, 4)).erase (p + 2, 4))
    rw [defT]; omega

omit hpm in
set_option maxHeartbeats 1000000 in
/-- Case 4c: `(p+2, 3)` and `(p+3, 2)` are empty, and only `(p+2, 2)` covers `(p+3, 2)`. -/
theorem longer_row_case_4c (b0 : ((p + 2, 3) : Point) ∉ S) (c1 : ((p + 3, 2) : Point) ∉ S)
    (hc : p + 3 ≤ m) (c0 : ((p + 3, 3) : Point) ∉ S) (c2 : ((p + 3, 1) : Point) ∉ S)
    (d1 : ((p + 4, 2) : Point) ∉ S) :
    ∃ T, Valid (Base c p) (Rect l m n) T ∧ ((p + 1, 3) : Point) ∈ T ∧ T.card ≤ S.card := by
  have b2 := stone_below hp V h3 b b0 c1
  -- `(p+2, 2)` and `(p+2, 1)` are a dead end, without them all other stones are still connected
  let U := (S.erase (p + 2, 2)).erase (p + 2, 1)
  have defU : U = (S.erase (p + 2, 2)).erase (p + 2, 1) := rfl
  clear_value U
  have memU : ∀ x y, (x, y) ∈ U ↔ (x, y) ∈ S ∧ ¬ (x = p + 2 ∧ y = 2) ∧ ¬ (x = p + 2 ∧ y = 1) := by
    intro x y
    simp only [defU, Finset.mem_erase, ne_eq, Prod.mk.injEq]; tauto
  have cardU : U.card + 2 = S.card := defU ▸ card_erase_2 b b2 (by simp)
  have reaU : ∀ q ∈ U, Reached (Base c p) U q :=
    reached_exchange_rect V.inside V.reached (by
      intro u v hS hU hq far x y hxS hxU near
      have e : (x = p + 2 ∧ y = 2) ∨ (x = p + 2 ∧ y = 1) := by grind
      have hU := ((memU u v).1 hU).2
      have none : ∀ x y, (x, y) ∈ S → ¬ (x = p + 1 ∧ y = 1) ∧ ¬ (x = p + 1 ∧ y = 2) ∧
        ¬ (x = p + 2 ∧ y = 3) ∧ ¬ (x = p + 3 ∧ y = 2) ∧ ¬ (x = p + 3 ∧ y = 1) := by no_stones
      have h := none u v hS
      simp only [Rect] at hq
      omega) (by grind)
  have insideU : ∀ q ∈ U, Rect 1 m n q := by have := V.inside; grind [Rect]
  have freeU : ∀ q ∈ U, ¬ Base c p q := by have := V.not_base; grind
  -- the stone that covers `(p+3, 3)`
  obtain ⟨w, hw, far, w_ne, next⟩ : ∃ w ∈ U, (∀ q, Base c p q → ¬ NextTo q w) ∧
      w ≠ (p + 1, 4) ∧ NextTo (p + 3, 3) w := by
    obtain ⟨⟨x, y⟩, hq, next⟩ := V.covered (p + 3, 3) (by simp [Rect]; omega)
    have hxy : ((x, y) : Point) = (p + 3, 4) ∨ ((x, y) : Point) = (p + 4, 3) := by
      grind [Base, NextTo]
    have hq : ((x, y) : Point) ∈ U := by grind [Base]
    rcases hxy with e | e
    · exact ⟨(p + 3, 4), e ▸ hq, by grind [Base, NextTo], by simp, by simp [NextTo]⟩
    · exact ⟨(p + 4, 3), e ▸ hq, by grind [Base, NextTo], by simp, by simp [NextTo]; omega⟩
  rcases exists_stone_on_path hp insideU freeU reaU (by grind) (by grind) hw far w_ne with
    ⟨v, hv, hvw, cov, rea⟩ | ⟨s1, s2, s3, s4, h5⟩
  · let T := insert (p + 1, 3) (insert (p + 2, 3) (insert (p + 3, 3) (U.erase v)))
    have defT : T = insert (p + 1, 3) (insert (p + 2, 3) (insert (p + 3, 3) (U.erase v))) := rfl
    clear_value T
    have ra := reached_near_base (c := c) (p := p) (S := T) (u := p + 1) (v := 3) (by is_stone)
      (by omega) (by omega)
    have rb := reached_by ra (p + 2) 3 (by is_stone) (by omega)
    have rc := reached_by rb (p + 3) 3 (by is_stone) (by omega)
    have rw' : Reached (Base c p) T w := rc.step next (by grind)
    have ca := covered_by (B := Base c p) (S := T) (x := p + 1) (y := 3) (by is_stone)
    have cb := covered_by (B := Base c p) (S := T) (x := p + 2) (y := 3) (by is_stone)
    have cc := covered_by (B := Base c p) (S := T) (x := p + 3) (y := 3) (by is_stone)
    have cov' : ∀ x y, Rect 1 m n (x, y) → (v = (x, y) ∨ NextTo v (x, y)) →
        Covered (Base c p) T (x, y) := by
      intro x y hq h
      obtain ⟨r, hr, hrn⟩ := cov x y hq h
      refine ⟨r, hr.imp id fun h => ?_, hrn⟩
      simp only [defT, Finset.mem_insert] at h ⊢
      tauto
    have memT : ∀ q ∈ T, q = (p + 1, 3) ∨ q = (p + 2, 3) ∨ q = (p + 3, 3) ∨ q ∈ U.erase v := by
      intro q hq; simpa only [defT, Finset.mem_insert] using hq
    refine ⟨T, V.exchange ?_ ?_ ?_, by is_stone, ?_⟩
    · intro x y hT hS
      simp only [Rect, Base]
      rcases memT _ hT with h | h | h | h
      · rw [Prod.mk.injEq] at h
        refine ⟨by omega, ?_⟩
        rintro (h' | ⟨_, h'⟩ | h') <;> omega
      · rw [Prod.mk.injEq] at h
        refine ⟨by omega, ?_⟩
        rintro (h' | ⟨_, h'⟩ | h') <;> omega
      · rw [Prod.mk.injEq] at h
        refine ⟨by omega, ?_⟩
        rintro (h' | ⟨_, h'⟩ | h') <;> omega
      · exact absurd ((memU x y).1 (Finset.mem_of_mem_erase h)).1 hS
    · intro x y hS hT' u z hq far' near
      by_cases e : v = (x, y)
      · have := V.inside
        refine cov' u z (by grind [Rect]) ?_
        subst e
        simp only [NextTo, Prod.mk.injEq]
        omega
      · have : (x = p + 2 ∧ y = 2) ∨ (x = p + 2 ∧ y = 1) := by grind
        grind [Rect]
    · intro q hq
      by_cases hqU : q ∈ U.erase v
      · refine (rea (fun q => Base c p q ∨ q = (p + 1, 3) ∨ q = w) (by tauto) (by tauto)
          (by tauto) q hqU).trans (fun r hr => by simp only [defT, Finset.mem_insert]; tauto) ?_
        rintro r (hr | rfl | rfl)
        · exact .base hr
        · exact ra
        · exact rw'
      · rcases memT _ hq with rfl | rfl | rfl | h
        · exact ra
        · exact rb
        · exact rc
        · exact absurd h hqU
    · have := Finset.card_erase_add_one hv
      have := card_insert_3 (p + 1, 3) (p + 2, 3) (p + 3, 3) (U.erase v)
      rw [defT]; omega
  · exact longer_row_case_4c_above hp hl hl2 V a h1 h2 h3 b b0 c1 hc c0 c2 d1 b2
      (by grind) (by grind) (by grind) h5

end cases34

/-- **Lemma A.** If row 3 is filled from column 1 to column `p`, the stones can be changed so that
`(p+1, 3)` is a stone too. The number of stones does not increase. -/
theorem longer_row (hp : 1 ≤ p) (hpm : p < m) (hl : 1 ≤ l) (hl2 : l ≤ 2) (hn : 3 ≤ n)
    (V : Valid (Base c p) (Rect l m n) S) :
    ∃ T, Valid (Base c p) (Rect l m n) T ∧ ((p + 1, 3) : Point) ∈ T ∧ T.card ≤ S.card := by
  by_cases a : ((p + 1, 3) : Point) ∈ S
  · exact ⟨S, V, a, le_rfl⟩
  by_cases h1 : ((p, 2) : Point) ∈ S
  · exact ⟨_, longer_row_case_1 hp hpm hl hl2 hn V, by simp, by grind⟩
  by_cases h2 : ((p + 1, 1) : Point) ∈ S
  · exact ⟨_, longer_row_case_2 hp hpm hl hl2 hn V, by simp, by grind⟩
  -- the cases 3 and 4, where `(p+1, 2)` is empty
  have main : ∀ S : Finset Point, Valid (Base c p) (Rect l m n) S → ((p + 1, 3) : Point) ∉ S →
      ((p, 2) : Point) ∉ S → ((p + 1, 1) : Point) ∉ S → ((p + 1, 2) : Point) ∉ S →
      ((p + 2, 2) : Point) ∈ S →
      ∃ T, Valid (Base c p) (Rect l m n) T ∧ ((p + 1, 3) : Point) ∈ T ∧ T.card ≤ S.card := by
    clear V a h1 h2
    intro S V a h1 h2 h3 b
    by_cases b0 : ((p + 2, 3) : Point) ∈ S
    · exact longer_row_case_3 hp hpm hl hl2 hn V a h1 h2 h3 b b0
    by_cases c1 : ((p + 3, 2) : Point) ∈ S
    · exact longer_row_case_4a hp hl hl2 hn V a h1 h2 h3 b b0 c1
    by_cases cov : p + 3 ≤ m → ((p + 3, 3) : Point) ∈ S ∨ ((p + 3, 1) : Point) ∈ S ∨
      ((p + 4, 2) : Point) ∈ S
    · exact longer_row_case_4b hp hpm hl hl2 hn V a h1 h2 h3 b b0 c1 cov
    · push_neg at cov
      exact longer_row_case_4c hp hl hl2 hn V a h1 h2 h3 b b0 c1 cov.1 cov.2.1 cov.2.2.1
        cov.2.2.2
  by_cases h3 : ((p + 1, 2) : Point) ∈ S
  · obtain ⟨b, V'⟩ := erase_below_new hp V a h1 h2 h3
    obtain ⟨T, hT, h, card⟩ := main _ V' (by grind) (by grind) (by grind) (by grind) (by grind)
    exact ⟨T, hT, h, card.trans (Finset.card_erase_le)⟩
  · refine main S V a h1 h2 h3 ?_
    obtain ⟨⟨x, y⟩, hq, next⟩ := V.covered (p + 1, 2) (by simp [Rect]; omega)
    have : ((x, y) : Point) = (p + 2, 2) := by grind [Base, NextTo]
    grind [Base]

end GridDomination
