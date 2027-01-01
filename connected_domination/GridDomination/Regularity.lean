import GridDomination.Tally

/-!
# Lemmas 4.3 to 4.8 of the paper

They count the regular stones and the points that these stones cover, at the moment that the routine is
finished.
-/

namespace GridDomination

variable {m n p' q' p q : ℤ} {R : Finset Point}

/-- The number of rows and columns that were started after row 2. -/
def started (p' q' : ℤ) : ℤ := if p' = 0 then 0 else 1 + (p' - 2) / 3 + (q' - 2) / 3

/-- What is true in every step of the routine: `p'` and `q'` are as in lemma 4.5, the regular stones have
the shape of a row or a column that is being filled, and the numbers are as in `Tally`. -/
structure RoutineFacts (m n p' q' p q : ℤ) (R : Finset Point) : Prop where
  residues : (p' = 0 ∧ q' = 2 ∧ q = 2) ∨ (2 ≤ p' ∧ 2 ≤ q' ∧ p' % 3 = 2 ∧ q' % 3 = 2)
  row_or_column :
    (q' = q ∧ p' < p ∧ p' ≤ m - 2 ∧ RowShape m n p' p q R ∧
      Tally m n R (if p = m then 0 else 1) (if p = p' + 1 ∧ 1 ≤ p' then {(p, q)} else ∅)
        (started p' q')) ∨
    (p' = p ∧ q' < q ∧ 1 ≤ p' ∧ q' ≤ n - 2 ∧ RowShape n m q' q p (R.image Prod.swap) ∧
      Tally n m (R.image Prod.swap) (if q = n then 0 else 1)
        (if q = q' + 1 ∧ 1 ≤ q' then {(q, p)} else ∅) (started p' q'))

/-- When a row is full, the shape for the row 3 higher. -/
theorem RowShape.next_row (H : RowShape m n p' m q R) (hp : 1 ≤ p') (hq : q ≤ n - 4) :
    RowShape m n p' p' (q + 3) R := by
  have s := H.sizes
  refine ⟨by omega, H.inside, ?_, fun h y h1 h2 => H.column h y (by omega) h2,
    fun h y h1 => H.left h y (by omega), ?_⟩
  · intro x y h1 h2; rw [H.right x y h1 (by omega)]; omega
  · intro x y; rw [H.covered]; omega

/-- When a row is full, the shape for the next column. -/
theorem RowShape.next_column (H : RowShape m n p' m q R) (h1 : 1 ≤ p') (h2 : p' ≤ m - 4) :
    RowShape n m q q (p' + 3) (R.image Prod.swap) := by
  have s := H.sizes
  refine ⟨by omega, ?_, ?_, ?_, ?_, ?_⟩
  · intro x y h; have := H.inside _ _ (mem_image_swap.1 h); omega
  · intro x y h1 h2; rw [mem_image_swap, H.right y x (by omega) (by omega)]; omega
  · intro _ y h1 h2 h3; rw [mem_image_swap, H.right y q (by omega) (by omega)]; omega
  · intro _ y h1; rw [mem_image_swap, H.right y (q - 1) (by omega) (by omega)]; omega
  · intro x y; rw [coveredPoints_swap, mem_image_swap, H.covered]; omega

/-- After row 2, the shape for column 2. -/
theorem RowShape.first_column (H : RowShape m n 0 m 2 R) (hm : 4 ≤ m) :
    RowShape n m 2 2 2 (R.image Prod.swap) := by
  have s := H.sizes
  have left : ∀ x y, x ≤ 0 → ((x, y) : Point) ∉ R := fun x y h h' => by have := H.inside _ _ h'; omega
  refine ⟨by omega, ?_, ?_, ?_, ?_, ?_⟩
  · intro x y h; have := H.inside _ _ (mem_image_swap.1 h); omega
  · intro x y h1 h2; rw [mem_image_swap]
    by_cases h : 0 < y
    · rw [H.right y x h (by omega)]; omega
    · exact iff_of_false (left _ _ (by omega)) (by omega)
  · intro _ y h1 h2 h3; rw [mem_image_swap, H.right y 2 (by omega) (by omega)]; omega
  · intro _ y h1; rw [mem_image_swap]
    by_cases h : 0 < y
    · rw [H.right y _ h (by omega)]; omega
    · exact left _ _ (by omega)
  · intro x y; rw [coveredPoints_swap, mem_image_swap, H.covered]; omega

theorem image_insert_swap (x y : ℤ) :
    (insert ((x, y) : Point) R).image Prod.swap = insert (y, x) (R.image Prod.swap) := by
  rw [Finset.image_insert]; rfl

/-- At the start only `(1, 2)` is regular. -/
theorem routineFacts_start (hm : 4 ≤ m) (hn : 4 ≤ n) : RoutineFacts m n 0 2 1 2 {(1, 2)} := by
  have cov : ∀ x y, ((x, y) : Point) ∈ coveredPoints m n {(1, 2)} ↔
      (x = 1 ∧ (y = 1 ∨ y = 2 ∨ y = 3)) ∨ (x = 2 ∧ y = 2) := by
    intro x y
    simp only [mem_coveredPoints, mem_gridPoints, Finset.mem_singleton, exists_eq_left, NextTo,
      Prod.mk.injEq]
    omega
  have noCon : ∀ v, ¬ IsConnector m n {(1, 2)} v := by
    rintro ⟨x, y⟩ h
    simp only [IsConnector, Finset.mem_singleton, Prod.mk.injEq] at h; omega
  have noPre : ∀ v, ¬ IsPreConnector {(1, 2)} v := by
    rintro ⟨x, y⟩ h
    simp only [IsPreConnector, Finset.mem_singleton, Prod.mk.injEq] at h; omega
  have cons : connectors m n {(1, 2)} = ∅ :=
    Finset.eq_empty_of_forall_notMem fun v h => noCon v (mem_connectors.1 h)
  have dom : dominators m n {(1, 2)} = {(1, 2)} := by
    ext v; simp [mem_dominators, noCon v, noPre v]
  refine ⟨by omega, Or.inl ⟨rfl, by omega, by omega, ⟨by omega, ?_, ?_, by omega, by omega, ?_⟩, ?_⟩⟩
  · intro x y h; simp only [Finset.mem_singleton, Prod.mk.injEq] at h; omega
  · intro x y h1 h2; simp only [Finset.mem_singleton, Prod.mk.injEq]; omega
  · intro x y; rw [cov]; omega
  · rw [if_neg (by omega), if_neg (by omega)]
    refine ⟨?_, ?_, ?_, ?_⟩
    · exact Finset.eq_empty_of_forall_notMem fun v h => noPre v (mem_preConnectors.1 h)
    · rw [cons]; intro u h; exact absurd h (Finset.notMem_empty _)
    · have : coveredPoints m n {(1, 2)} = {(1, 1), (1, 2), (1, 3), (2, 2)} := by
        ext ⟨x, y⟩
        rw [cov]; simp only [Finset.mem_insert, Finset.mem_singleton, Prod.mk.injEq]; omega
      rw [this, dom]; rfl
    · rw [cons]; rfl

/-- One more stone in a row, in all situations. -/
theorem Tally.longer_row_of_any_length (H : RowShape m n p' p q R) (hp : p ≤ m - 1) (h : p' < p) {s : ℤ}
    (T : Tally m n R (if p = m then 0 else 1) (if p = p' + 1 ∧ 1 ≤ p' then {(p, q)} else ∅) s) :
    Tally m n (insert (p + 1, q) R) (if p + 1 = m then 0 else 1)
      (if p + 1 = p' + 1 ∧ 1 ≤ p' then {(p + 1, q)} else ∅) s := by
  rw [if_neg (show ¬ (p + 1 = p' + 1 ∧ 1 ≤ p') by omega)]
  rw [if_neg (show ¬ p = m by omega)] at T
  exact T.longer_row H (by omega) (by omega)

/-- When a row or a column is full, both the next row and the next column can be started. -/
theorem RoutineFacts.full (F : RoutineFacts m n p' q' p q R)
    (h : (q' = q ∧ p = m) ∨ (p' = p ∧ q = n)) (hp : p' ≠ 0) :
    Tally m n R 0 ∅ (started p' q') ∧ (∀ x y, ((x, y) : Point) ∈ coveredPoints m n R ↔
      (1 ≤ x ∧ x ≤ m ∧ 1 ≤ y ∧ y ≤ n) ∧ (x ≤ p' + 1 ∨ y ≤ q' + 1)) ∧
      (q' ≤ n - 4 → RowShape m n p' p' (q' + 3) R) ∧
      (p' ≤ m - 4 → RowShape n m q' q' (p' + 3) (R.image Prod.swap)) := by
  have res := F.residues
  rcases F.row_or_column with ⟨rfl, h1, h2, H, T⟩ | ⟨rfl, h1, h2, h3, H, T⟩
  · obtain rfl : p = m := by omega
    rw [if_pos rfl, if_neg (by omega)] at T
    exact ⟨T, fun x y => by rw [H.covered]; omega, H.next_row (by omega), H.next_column (by omega)⟩
  · obtain rfl : q = n := by omega
    rw [if_pos rfl, if_neg (by omega)] at T
    have T' := T.swap
    have H' := H.next_column (by omega)
    rw [image_swap_swap] at T' H'
    refine ⟨T', fun x y => ?_, H', H.next_row (by omega)⟩
    have := H.covered y x
    rw [coveredPoints_swap, mem_image_swap] at this
    rw [this]; omega

/-- These facts stay true in every step of the routine. -/
theorem Routine.facts (hm : 4 ≤ m) (hn : 4 ≤ n) (r : Routine m n p' q' p q R) :
    RoutineFacts m n p' q' p q R := by
  induction r with
  | start => exact routineFacts_start hm hn
  | longer_row _ h1 h2 F =>
    rcases F.row_or_column with ⟨-, h3, h4, H, T⟩ | ⟨h3, -⟩
    · exact ⟨F.residues, Or.inl ⟨rfl, by omega, h4, H.longer (by omega), T.longer_row_of_any_length H h2 h3⟩⟩
    · exact absurd h3 h1
  | longer_column _ h1 h2 F =>
    rcases F.row_or_column with ⟨h3, -⟩ | ⟨-, h3, h4, h5, H, T⟩
    · exact absurd h3 h1
    · have res := F.residues
      refine ⟨by omega, Or.inr ⟨rfl, by omega, h4, h5, ?_, ?_⟩⟩
      · rw [image_insert_swap]; exact H.longer (by omega)
      · rw [image_insert_swap]; exact T.longer_row_of_any_length H h2 h3
  | first_column _ F =>
    rcases F.row_or_column with ⟨-, h3, h4, H, T⟩ | ⟨h3, -⟩
    · rw [if_pos rfl, if_neg (by omega)] at T
      refine ⟨by omega, Or.inr ⟨rfl, by omega, by omega, by omega, ?_, ?_⟩⟩
      · rw [image_insert_swap]; exact (H.first_column hm).longer (by omega)
      · rw [image_insert_swap, if_neg (by omega), if_pos (by omega)]
        exact T.swap.start_row (H.first_column hm) (by omega) (by omega)
    · omega
  | next_row _ h1 h2 h3 h4 F =>
    have res := F.residues
    obtain ⟨T, -, H, -⟩ := F.full h1 h2
    have H := H h4
    refine ⟨by omega, Or.inl ⟨rfl, by omega, h3, H.longer (by omega), ?_⟩⟩
    rw [if_neg (by omega), if_pos (by omega)]
    convert T.start_row H (by omega) (by omega) using 1
    unfold started; rw [if_neg h2, if_neg h2]; omega
  | next_column _ h1 h2 h3 h4 F =>
    have res := F.residues
    obtain ⟨T, -, -, H⟩ := F.full h1 h2
    have H := H h3
    refine ⟨by omega, Or.inr ⟨rfl, by omega, by omega, h4, ?_, ?_⟩⟩
    · rw [image_insert_swap]; exact H.longer (by omega)
    · rw [image_insert_swap, if_neg (by omega), if_pos (by omega)]
      convert T.swap.start_row H (by omega) (by omega) using 1
      unfold started; rw [if_neg h2, if_neg (by omega)]; omega

/-! ### The lemmas of the paper -/

section lemmas

variable (hm : 4 ≤ m) (hn : 4 ≤ n) (r : Routine m n p' q' p q R) (f : Finished m n p' q' p q)

include hm hn r

/-- Lemma 4.5. In part (i) of the paper row 2 is being filled, in part (ii) column 2 was started. -/
theorem residues_of_full_lines : (p' = 0 ∧ q' = 2) ∨ (p' % 3 = 2 ∧ q' % 3 = 2) := by
  have := (r.facts hm hn).residues; omega

include f

/-- The numbers when the routine is finished, and the points that the regular stones cover then. -/
theorem finished_tally : p' ≠ 0 ∧ Tally m n R 0 ∅ (started p' q') ∧ ∀ x y,
    ((x, y) : Point) ∈ coveredPoints m n R ↔
      (1 ≤ x ∧ x ≤ m ∧ 1 ≤ y ∧ y ≤ n) ∧ (x ≤ p' + 1 ∨ y ≤ q' + 1) := by
  have F := r.facts hm hn
  have res := F.residues
  have hp : p' ≠ 0 := by have := f.2; omega
  have full := F.full f.1 hp
  exact ⟨hp, full.1, full.2.1⟩

/-- Lemma 4.3: at the end there is no pre-connector. -/
theorem no_preConnector : preConnectors R = ∅ := (finished_tally hm hn r f).2.1.pre_eq

/-- Lemma 4.6: every point that a connector covers is covered by a dominator too. -/
theorem connector_points_have_dominator : ∀ u ∈ connectors m n R, ∀ v ∈ gridPoints m n, (u = v ∨ NextTo u v) →
    v ∈ coveredPoints m n (dominators m n R) := (finished_tally hm hn r f).2.1.connector_covers

/-- The regular stones cover the same points as the dominators, by lemmas 4.3 and 4.6. -/
theorem coveredPoints_dominators : coveredPoints m n (dominators m n R) = coveredPoints m n R := by
  ext v
  refine ⟨coveredPoints_mono fun u h => (mem_dominators.1 h).1, fun h => ?_⟩
  obtain ⟨hv, u, hu, next⟩ := mem_coveredPoints.1 h
  by_cases c : IsConnector m n R u
  · exact connector_points_have_dominator hm hn r f u (mem_connectors.2 c) v hv next
  · refine mem_coveredPoints.2 ⟨hv, u, mem_dominators.2 ⟨hu, c, fun p => ?_⟩, next⟩
    have := mem_preConnectors.2 p
    rw [no_preConnector hm hn r f] at this
    exact absurd this (Finset.notMem_empty _)

/-- Lemma 4.4: the dominators cover 3 points each. -/
theorem card_points_of_dominators :
    (coveredPoints m n (dominators m n R)).card = 3 * (dominators m n R).card := by
  rw [coveredPoints_dominators hm hn r f]; exact (finished_tally hm hn r f).2.1.covered

/-- Lemma 4.7 for `a`: the number of points that the regular stones don't cover. -/
theorem card_uncovered_points : ((gridPoints m n \ coveredPoints m n R).card : ℤ) = (m % 3) * (n % 3) := by
  have res := (r.facts hm hn).residues
  obtain ⟨hp, -, cov⟩ := finished_tally hm hn r f
  have e : gridPoints m n \ coveredPoints m n R =
      Finset.Icc (p' + 2) m ×ˢ Finset.Icc (q' + 2) n := by
    ext ⟨x, y⟩
    rw [Finset.mem_sdiff, mem_gridPoints, cov]
    simp only [Finset.mem_product, Finset.mem_Icc]; omega
  rw [e, Finset.card_product, Int.card_Icc, Int.card_Icc]
  push_cast
  obtain ⟨-, h | h | h⟩ := f
  · rw [show (m + 1 - (p' + 2)).toNat = 0 by omega, show m % 3 = 0 by omega]; simp
  · rw [show (n + 1 - (q' + 2)).toNat = 0 by omega, show n % 3 = 0 by omega]; simp
  · rw [Int.toNat_of_nonneg (by omega), Int.toNat_of_nonneg (by omega)]
    congr 1 <;> omega

/-- Lemma 4.8: the number of connectors. -/
theorem card_connectors : (if m % 3 = 0 ∧ n % 3 = 0 then min (m / 3) (n / 3) else if m % 3 = 0 then m / 3
    else if n % 3 = 0 then n / 3 else m / 3 + n / 3 - 1) ≤ ((connectors m n R).card : ℤ) := by
  have res := (r.facts hm hn).residues
  obtain ⟨hp, T, -⟩ := finished_tally hm hn r f
  have := T.connectors
  rw [started, if_neg hp, Finset.card_empty] at this
  have f := f.2
  push_cast at this
  split_ifs <;> omega

/-- The stones are counted with the 3 equations of section 4.2 of the paper. -/
theorem card_regular : (m * n : ℤ) = 3 * (dominators m n R).card + (m % 3) * (n % 3) ∧
    R.card = (dominators m n R).card + (connectors m n R).card := by
  constructor
  · rw [← card_uncovered_points hm hn r f, ← Nat.cast_ofNat, ← Nat.cast_mul,
      ← card_points_of_dominators hm hn r f, coveredPoints_dominators hm hn r f]
    have sub : coveredPoints m n R ⊆ gridPoints m n := fun v h => (mem_coveredPoints.1 h).1
    have := Finset.card_sdiff_add_card_eq_card sub
    have g : ((gridPoints m n).card : ℤ) = m * n := by
      rw [gridPoints, Finset.card_product, Int.card_Icc, Int.card_Icc]
      push_cast
      rw [Int.toNat_of_nonneg (by omega), Int.toNat_of_nonneg (by omega),
        add_sub_cancel_right, add_sub_cancel_right]
    omega
  · have no := no_preConnector hm hn r f
    have e : dominators m n R = R \ connectors m n R := by
      ext v
      rw [mem_dominators, Finset.mem_sdiff, mem_connectors, ← mem_preConnectors, no]
      simp
    have sub : connectors m n R ⊆ R := fun v h => (mem_connectors.1 h).1
    rw [e, Finset.card_sdiff_add_card_eq_card sub]

end lemmas

end GridDomination
