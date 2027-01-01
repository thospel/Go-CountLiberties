import GridDomination.FullRow

/-!
# The first stone of the next row or column

Lemmas 4.9 to 4.11 of the paper. Row 0 is full, and column 0 too if `c` is true. The stones can be
changed so that a given point of row 1 is a stone.
-/

namespace GridDomination

variable {c : Prop} {m n : ℤ} {S : Finset Point}

/-- The points around the stone `v` of `exists_mobile`: next to the base, or `t`, the next stone on the
path. -/
theorem around_mobile {vx vy tx ty x y : ℤ} (nv : vy = 1 ∨ (c ∧ vx = 1)) (nt1 : ty ≠ 1)
    (nt2 : ¬ (c ∧ tx = 1)) (vt : NextTo (vx, vy) (tx, ty))
    (next : ((vx, vy) : Point) = (x, y) ∨ NextTo (vx, vy) (x, y)) (it : 1 ≤ tx ∧ 1 ≤ ty)
    (iq : 1 ≤ x ∧ 1 ≤ y) :
    (y = 1 ∨ (c ∧ x = 1)) ∨ (x = tx ∧ (ty = y ∨ ty = y + 1)) ∨ (y = ty ∧ tx = x + 1) := by
  simp only [NextTo, Prod.mk.injEq] at vt next
  rcases nv with h | ⟨hc, h⟩
  · have : tx = vx ∧ ty = 2 := by omega
    by_cases e : y = 1
    · exact Or.inl (Or.inl e)
    · right; omega
  · have : tx ≠ 1 := fun e => nt2 ⟨hc, e⟩
    have : ty = vy ∧ tx = 2 := by omega
    by_cases e : x = 1
    · exact Or.inl (Or.inr ⟨hc, e⟩)
    · right; omega

/-- Lemma 4.9: a stone `w` that is not next to the base is connected to it by a path. The path has a stone
`v` that can be removed if `w` gets another connection. The paper calls `v` a mobile. -/
theorem exists_mobile (V : Valid (Base c 0) (Rect 1 m n) S) {w : Point} (hw : w ∈ S) (h1 : w.2 ≠ 1)
    (h2 : ¬ (c ∧ w.1 = 1)) :
    ∃ v ∈ S, v ≠ w ∧ (∀ q, Rect 1 m n q → Covered (Base c 0) (S.erase v) q) ∧
      ∀ B' : Point → Prop, (∀ q, Base c 0 q → B' q) → B' w →
        ∀ q ∈ S.erase v, Reached B' (S.erase v) q := by
  have iw := V.inside w hw
  have far : ∀ q, Base c 0 q → ¬ NextTo q w := by
    intro q hq next
    rcases near_base hq next iw.1 iw.2.2.1 (V.not_base w hw) with h | h | h | h
    · exact h1 h
    · exact h2 h
    · have := iw.1; omega
    · omega
  obtain ⟨⟨vx, vy⟩, hv, ⟨u, hu, uv⟩, ⟨tx, ty⟩, vt, path, ht, tfar⟩ :=
    exists_last_next_to_base V.not_base hw (V.reached w hw) far
  have iv := V.inside _ hv
  have it := V.inside _ ht
  have nv : vy = 1 ∨ (c ∧ vx = 1) := by
    rcases near_base hu uv iv.1 iv.2.2.1 (V.not_base _ hv) with h | h | h | h
    · exact Or.inl h
    · exact Or.inr h
    · have := iv.1; simp only at this; omega
    · omega
  have nt1 : ty ≠ 1 := by
    rintro rfl
    exact tfar (tx, 0) (Or.inl rfl) (by simp [NextTo])
  have nt2 : ¬ (c ∧ tx = 1) := by
    rintro ⟨hc, rfl⟩
    exact tfar (0, ty) (Or.inr (Or.inl ⟨hc, rfl⟩)) (by simp [NextTo])
  have ne : ((tx, ty) : Point) ≠ (vx, vy) := by
    rintro e
    rw [Prod.mk.injEq] at e
    rcases nv with h | h
    · omega
    · exact nt2 ⟨h.1, by omega⟩
  have mt : ((tx, ty) : Point) ∈ S.erase (vx, vy) := Finset.mem_erase.2 ⟨ne, ht⟩
  have around : ∀ x y, Rect 1 m n (x, y) → ((vx, vy) : Point) = (x, y) ∨ NextTo (vx, vy) (x, y) →
      (y = 1 ∨ (c ∧ x = 1)) ∨ (x = tx ∧ (ty = y ∨ ty = y + 1)) ∨ (y = ty ∧ tx = x + 1) := by
    intro x y hq next
    exact around_mobile nv nt1 nt2 vt next ⟨it.1, it.2.2.1⟩ ⟨hq.1, hq.2.2.1⟩
  refine ⟨(vx, vy), hv, ?_, ?_, ?_⟩
  · rintro rfl
    exact far u hu uv
  · rintro ⟨x, y⟩ hq
    refine (V.covered _ hq).exchange ?_
    intro r hr hr' next
    have e : r = (vx, vy) := by
      by_contra e
      exact hr' (Finset.mem_erase.2 ⟨e, hr⟩)
    rcases around x y hq (e ▸ next) with (h | h) | h
    · exact covered_near_base hq.1 (Or.inl h)
    · exact covered_near_base hq.1 (Or.inr (Or.inl h))
    · exact covered_by mt x y (by omega)
  · intro B' sub hw'
    refine reached_erase_last V.reached sub ⟨u, hu, uv⟩ vt path ht tfar hw' ?_
    rintro ⟨x, y⟩ hq next rt
    have iq := V.inside _ (Finset.mem_of_mem_erase hq)
    have near : (y = 1 ∨ (c ∧ x = 1)) → Reached B' (S.erase (vx, vy)) (x, y) := by
      intro h
      refine (reached_near_base (c := c) (p := 0) hq iq.1 (by tauto)).trans (fun _ h => h) ?_
      exact fun q hq => .base (sub q hq)
    rcases around x y iq (Or.inr next) with h | h
    · exact near h
    · exact reached_by rt x y hq (by omega)

/-- Lemma 4.10: if `(k, 2)` is a stone, a stone can be moved to `(k, 1)`. -/
theorem move_below {k : ℤ} (V : Valid (Base c 0) (Rect 1 m n) S) (h : ((k, 2) : Point) ∈ S)
    (hk : ¬ (c ∧ k = 1)) :
    ∃ T, Valid (Base c 0) (Rect 1 m n) T ∧ ((k, 1) : Point) ∈ T ∧ T.card ≤ S.card := by
  have ik := V.inside _ h
  simp only [Rect] at ik
  obtain ⟨v, hv, _, cov, rea⟩ := exists_mobile V h (by simp) hk
  let T := insert (k, 1) (S.erase v)
  have mk : ((k, 1) : Point) ∈ T := Finset.mem_insert_self _ _
  have sub : ∀ q ∈ S.erase v, q ∈ T := fun q => Finset.mem_insert_of_mem
  have rk : Reached (Base c 0) T (k, 1) := reached_near_base mk ik.1 (Or.inl rfl)
  refine ⟨T, ⟨?_, ?_, ?_, ?_⟩, mk, ?_⟩
  · intro q hq
    rcases Finset.mem_insert.1 hq with rfl | hq
    · simp only [Rect]; omega
    · exact V.inside q (Finset.mem_of_mem_erase hq)
  · intro q hq
    rcases Finset.mem_insert.1 hq with rfl | hq
    · rintro (h | ⟨_, h⟩ | h) <;> simp only at h <;> omega
    · exact V.not_base q (Finset.mem_of_mem_erase hq)
  · intro q hq
    obtain ⟨r, hr, next⟩ := cov q hq
    exact ⟨r, hr.imp id (sub r), next⟩
  · intro q hq
    rcases Finset.mem_insert.1 hq with rfl | hq
    · exact rk
    · refine (rea (fun q => Base c 0 q ∨ q = (k, 2)) (by tauto) (Or.inr rfl) q hq).trans sub ?_
      rintro r (hr | rfl)
      · exact .base hr
      · by_cases e : ((k, 2) : Point) ∈ T
        · exact reached_by rk _ _ e (by omega)
        · exact absurd (sub _ (Finset.mem_erase.2 ⟨Ne.symm ‹_›, h⟩)) e
  · have := Finset.card_insert_le ((k, 1) : Point) (S.erase v)
    have := Finset.card_erase_add_one hv
    change (insert (k, 1) (S.erase v)).card ≤ S.card
    omega

/-- The points `(x, 1)` to `(x, y)`, moved up by `d` rows. -/
def pile (x d : ℤ) (y : ℕ) : Finset Point :=
  (Finset.range y).image fun j : ℕ => ((x, (j : ℤ) + 1 + d) : Point)

theorem mem_pile {x d : ℤ} {y : ℕ} {u v : ℤ} :
    ((u, v) : Point) ∈ pile x d y ↔ u = x ∧ 1 + d ≤ v ∧ v ≤ y + d := by
  simp only [pile, Finset.mem_image, Finset.mem_range, Prod.mk.injEq]
  constructor
  · rintro ⟨j, hj, rfl, rfl⟩; omega
  · rintro ⟨rfl, h1, h2⟩; exact ⟨(v - 1 - d).toNat, by omega, rfl, by omega⟩

theorem card_pile (x d : ℤ) (y : ℕ) : (pile x d y).card = y := by
  rw [pile, Finset.card_image_of_injective, Finset.card_range]
  intro i j h
  simp only [Prod.mk.injEq] at h
  omega

/-- Moving a pile of stones does not change the number of stones. -/
theorem card_move_pile {x x' d' : ℤ} {y : ℕ} (sub : pile x 0 y ⊆ S) :
    ((S \ pile x 0 y) ∪ pile x' d' y).card ≤ S.card := by
  have h1 := Finset.card_union_le (S \ pile x 0 y) (pile x' d' y)
  have h2 := Finset.card_sdiff_add_card_eq_card sub
  rw [card_pile] at h1 h2
  omega

/-- Lemma 4.11: if `(k-1, 1)` is a stone, stones can be moved so that `(k, 1)` is a stone. The stones in
column `k-1` above `(k-1, 1)` move too. -/
theorem move_right {k : ℤ} (V : Valid (Base c 0) (Rect 1 m n) S) (h : ((k - 1, 1) : Point) ∈ S)
    (hk : k = 2 ∨ (c ∧ k = 3)) (hkm : k ≤ m) :
    ∃ T, Valid (Base c 0) (Rect 1 m n) T ∧ ((k, 1) : Point) ∈ T ∧ T.card ≤ S.card := by
  by_cases hS : ((k, 1) : Point) ∈ S
  · exact ⟨S, V, hS, le_rfl⟩
  have k2 : 2 ≤ k := by omega
  have left : 1 ≤ k - 2 → c ∧ k - 2 = 1 := by
    intro h; rcases hk with h' | ⟨hc, h'⟩
    · omega
    · exact ⟨hc, by omega⟩
  have i1 := V.inside _ h
  simp only [Rect] at i1
  -- the height `y` of the pile
  let P : ℕ → Prop := fun y => ∀ j : ℤ, 1 ≤ j → j ≤ y → ((k - 1, j) : Point) ∈ S ∧ ((k, j) : Point) ∉ S
  have P1 : P 1 := by
    intro j h1 h2
    obtain rfl : j = 1 := by push_cast at h2; omega
    exact ⟨h, hS⟩
  have bound : ∀ y, P y → (y : ℤ) ≤ n := by
    intro y hy
    by_cases h0 : y = 0
    · omega
    · have := V.inside _ (hy y (by omega) le_rfl).1
      simp only [Rect] at this; omega
  obtain ⟨y, hy1, Py, Py'⟩ : ∃ y : ℕ, 1 ≤ y ∧ P y ∧ ¬ P (y + 1) := by
    by_contra hno
    push_neg at hno
    have all : ∀ y, 1 ≤ y → P y := by
      intro y hy
      induction y, hy using Nat.le_induction with
      | base => exact P1
      | succ y hy ih => exact hno y hy ih
    have := bound (n.toNat + 1) (all _ (by omega))
    push_cast at this; omega
  have hyn := bound y Py
  have sub : pile (k - 1) 0 y ⊆ S := by
    rintro ⟨u, v⟩ hq
    obtain ⟨rfl, h1, h2⟩ := mem_pile.1 hq
    exact (Py v (by omega) (by omega)).1
  by_cases up : ((k - 1, (y : ℤ) + 1) : Point) ∈ S ∨ (y : ℤ) = n
  · -- the pile moves one column to the right
    have up2 : ((k - 1, (y : ℤ) + 1) : Point) ∈ S → ((k, (y : ℤ) + 1) : Point) ∈ S := by
      intro hu
      by_contra hk'
      refine Py' fun j h1 h2 => ?_
      push_cast at h2
      by_cases e : j ≤ y
      · exact Py j h1 e
      · obtain rfl : j = (y : ℤ) + 1 := by omega
        exact ⟨hu, hk'⟩
    let T := (S \ pile (k - 1) 0 y) ∪ pile k 0 y
    have memT : ∀ u v, ((u, v) : Point) ∈ T ↔ (((u, v) : Point) ∈ S ∧
        ¬ (u = k - 1 ∧ 1 ≤ v ∧ v ≤ y)) ∨ (u = k ∧ 1 ≤ v ∧ v ≤ y) := by
      intro u v
      simp only [T, Finset.mem_union, Finset.mem_sdiff, mem_pile, add_zero]
    have rk : ∀ j : ℕ, j + 1 ≤ y → Reached (Base c 0) T (k, (j : ℤ) + 1) := by
      intro j hj
      induction j with
      | zero => exact reached_near_base ((memT _ _).2 (Or.inr (by omega))) (by omega) (by omega)
      | succ j ih =>
        exact reached_by (ih (by omega)) _ _ ((memT _ _).2 (Or.inr (by omega))) (by omega)
    have rk' : ∀ v : ℤ, 1 ≤ v → v ≤ y → Reached (Base c 0) T (k, v) := by
      intro v h1 h2
      have := rk (v - 1).toNat (by omega)
      rwa [show (((v - 1).toNat : ℕ) : ℤ) + 1 = v by omega] at this
    refine ⟨T, V.exchange ?_ ?_ (reached_exchange_rect V.inside V.reached ?_ ?_),
      (memT _ _).2 (Or.inr (by omega)), card_move_pile sub⟩
    · intro u v hT hS
      have h := (memT u v).1 hT
      have h : u = k ∧ 1 ≤ v ∧ v ≤ y := by tauto
      simp only [Rect, Base]
      refine ⟨by omega, ?_⟩
      rintro (h' | ⟨_, h'⟩ | h') <;> omega
    · intro x z hxS hxT u v hq far near
      have h := fun h' => hxT ((memT x z).2 h')
      have h : x = k - 1 ∧ 1 ≤ z ∧ z ≤ y := by by_contra e; exact h (Or.inl ⟨hxS, e⟩)
      simp only [Rect] at hq
      by_cases e1 : u = k - 2
      · have := left (by omega)
        exact absurd (Or.inr (Or.inl ⟨this.1, by omega⟩)) far
      by_cases e2 : v ≤ y
      · exact covered_by ((memT k v).2 (Or.inr (by omega))) u v (by omega)
      · obtain ⟨rfl, rfl⟩ : u = k - 1 ∧ v = y + 1 := by omega
        have : ((k - 1, (y : ℤ) + 1) : Point) ∈ S := up.resolve_right (by omega)
        exact covered_by ((memT _ _).2 (Or.inl ⟨this, by omega⟩)) _ _ (by omega)
    · intro u v hS hT hq far x z hxS hxT near
      have h := fun h' => hxT ((memT x z).2 h')
      have h : x = k - 1 ∧ 1 ≤ z ∧ z ≤ y := by by_contra e; exact h (Or.inl ⟨hxS, e⟩)
      simp only [Rect] at hq
      by_cases e1 : u = k - 2
      · have := left (by omega)
        exact absurd (Or.inr (Or.inl ⟨this.1, by omega⟩)) far
      by_cases e2 : v ≤ y
      · have h3 := (memT u v).1 hT
        have h4 : u = k := by omega
        subst h4
        exact rk' v hq.2.2.1 e2
      · obtain ⟨rfl, rfl⟩ : u = k - 1 ∧ v = y + 1 := by omega
        have r := reached_by (rk' y (by omega) le_rfl) k (y + 1)
          ((memT _ _).2 (Or.inl ⟨up2 hS, by omega⟩)) (by omega)
        exact reached_by r _ _ hT (by omega)
    · intro u v hT hS
      have h := (memT u v).1 hT
      obtain ⟨rfl, h1, h2⟩ : u = k ∧ 1 ≤ v ∧ v ≤ y := by tauto
      exact rk' v h1 h2
  · -- the pile moves one column to the right and one row up, and `move_below` gives the stone on `(k, 1)`
    push_neg at up
    obtain ⟨up, hyn'⟩ := up
    let U := S \ pile (k - 1) 0 y
    have memU : ∀ u v, ((u, v) : Point) ∈ U ↔ (((u, v) : Point) ∈ S ∧
        ¬ (u = k - 1 ∧ 1 ≤ v ∧ v ≤ y)) := by
      intro u v
      simp only [U, Finset.mem_sdiff, mem_pile, add_zero]
    have rU : ∀ q ∈ U, Reached (Base c 0) U q := by
      refine reached_exchange_rect V.inside V.reached ?_ ?_
      · intro u v hS hT hq far x z hxS hxT near
        have h : x = k - 1 ∧ 1 ≤ z ∧ z ≤ y := by
          by_contra e; exact hxT ((memU x z).2 ⟨hxS, e⟩)
        have h' := ((memU u v).1 hT).2
        simp only [Rect] at hq
        by_cases e1 : u = k - 2
        · have := left (by omega)
          exact absurd (Or.inr (Or.inl ⟨this.1, by omega⟩)) far
        by_cases e2 : u = k
        · subst e2
          exact absurd ((memU _ _).1 hT).1 (Py v (by omega) (by omega)).2
        · obtain ⟨rfl, rfl⟩ : u = k - 1 ∧ v = y + 1 := by omega
          exact absurd hS up
      · intro u v hT hS
        exact absurd ((memU u v).1 hT).1 hS
    let T := U ∪ pile k 1 y
    have memT : ∀ u v, ((u, v) : Point) ∈ T ↔ ((u, v) : Point) ∈ U ∨
        (u = k ∧ 2 ≤ v ∧ v ≤ y + 1) := by
      intro u v
      simp only [T, Finset.mem_union, mem_pile]; norm_num
    have subT : ∀ q ∈ U, q ∈ T := fun q => Finset.mem_union_left _
    have rUT : ∀ q ∈ U, Reached (Base c 0) T q :=
      fun q hq => (rU q hq).trans subT fun _ => .base
    -- the highest new stone is connected
    have top : Reached (Base c 0) T (k, (y : ℤ) + 1) := by
      have mt : ((k, (y : ℤ) + 1) : Point) ∈ T := (memT _ _).2 (Or.inr (by omega))
      obtain ⟨⟨x, z⟩, hr, next⟩ := V.covered (k, (y : ℤ) + 1) (by simp only [Rect]; omega)
      have hxS : ((x, z) : Point) ∈ S := by
        refine hr.resolve_left ?_
        simp only [NextTo, Prod.mk.injEq] at next
        rintro (h | ⟨_, h⟩ | h) <;> simp only at h <;> omega
      have hxU : ((x, z) : Point) ∈ U := by
        refine (memU _ _).2 ⟨hxS, ?_⟩
        simp only [NextTo, Prod.mk.injEq] at next
        intro h'
        omega
      rcases next with e | next
      · exact e ▸ rUT _ hxU
      · exact (rUT _ hxU).step next mt
    have rk : ∀ j : ℕ, j + 1 ≤ y → Reached (Base c 0) T (k, (y : ℤ) + 1 - j) := by
      intro j hj
      induction j with
      | zero => simpa using top
      | succ j ih =>
        exact reached_by (ih (by omega)) _ _ ((memT _ _).2 (Or.inr (by omega))) (by omega)
    have rk' : ∀ v : ℤ, 2 ≤ v → v ≤ y + 1 → Reached (Base c 0) T (k, v) := by
      intro v h1 h2
      have := rk (y + 1 - v).toNat (by omega)
      rwa [show (y : ℤ) + 1 - (((y + 1 - v).toNat : ℕ) : ℤ) = v by omega] at this
    have VT : Valid (Base c 0) (Rect 1 m n) T := by
      refine V.exchange ?_ ?_ ?_
      · intro u v hT hS
        have h := (memT u v).1 hT
        have h : u = k ∧ 2 ≤ v ∧ v ≤ y + 1 := h.resolve_left fun h' => hS ((memU u v).1 h').1
        simp only [Rect, Base]
        refine ⟨by omega, ?_⟩
        rintro (h' | ⟨_, h'⟩ | h') <;> omega
      · intro x z hxS hxT u v hq far near
        have h : x = k - 1 ∧ 1 ≤ z ∧ z ≤ y := by
          by_contra e; exact hxT (subT _ ((memU x z).2 ⟨hxS, e⟩))
        simp only [Rect] at hq
        have v1 : v ≠ 1 := fun e => far (Or.inl e)
        by_cases e1 : u = k - 2
        · have := left (by omega)
          exact absurd (Or.inr (Or.inl ⟨this.1, by omega⟩)) far
        exact covered_by ((memT k v).2 (Or.inr (by omega))) u v (by omega)
      · rintro ⟨u, v⟩ hq
        rcases (memT u v).1 hq with h | ⟨rfl, h1, h2⟩
        · exact rUT _ h
        · exact rk' v h1 h2
    obtain ⟨W, VW, hW, card⟩ := move_below VT ((memT k 2).2 (Or.inr (by omega))) (by omega)
    exact ⟨W, VW, hW, card.trans (card_move_pile sub)⟩

end GridDomination
