import GridDomination.RowStep

/-!
# Counting the connectors, the dominators and the points they cover

What one more stone does to the numbers in lemmas 4.3, 4.4, 4.6 and 4.8 of the paper.
-/

namespace GridDomination

variable {m n p' p q : ℤ} {R : Finset Point}

theorem mem_connectors {v : Point} : v ∈ connectors m n R ↔ IsConnector m n R v := by
  simp only [connectors, Finset.mem_filter, and_iff_right_iff_imp]
  exact fun h => h.1

theorem mem_preConnectors {v : Point} : v ∈ preConnectors R ↔ IsPreConnector R v := by
  simp only [preConnectors, Finset.mem_filter, and_iff_right_iff_imp]
  exact fun h => h.1

theorem mem_dominators {v : Point} :
    v ∈ dominators m n R ↔ v ∈ R ∧ ¬ IsConnector m n R v ∧ ¬ IsPreConnector R v := by
  simp only [dominators, Finset.mem_filter]

/-- The numbers of the paper, while the routine is running: `pre` is the set of pre-connectors, `free` is
the number of covered points that the next stone finds besides 3 for every dominator, and `started` is the
number of rows and columns that were started after row 2. -/
structure Tally (m n : ℤ) (R : Finset Point) (free : ℕ) (pre : Finset Point) (started : ℤ) : Prop where
  pre_eq : preConnectors R = pre
  connector_covers : ∀ u ∈ connectors m n R, ∀ r ∈ gridPoints m n, (u = r ∨ NextTo u r) →
    r ∈ coveredPoints m n (dominators m n R)
  covered : (coveredPoints m n R).card = 3 * (dominators m n R).card + free
  connectors : ((connectors m n R).card + pre.card : ℤ) = started

/-! ### Rows and columns exchanged -/

theorem isConnector_swap (x y : ℤ) :
    IsConnector n m (R.image Prod.swap) (y, x) ↔ IsConnector m n R (x, y) := by
  have mem : ∀ x y : ℤ, ((y, x) : Point) ∈ R.image Prod.swap ↔ ((x, y) : Point) ∈ R := by simp
  simp only [IsConnector, mem]; tauto

theorem isPreConnector_swap (x y : ℤ) :
    IsPreConnector (R.image Prod.swap) (y, x) ↔ IsPreConnector R (x, y) := by
  have mem : ∀ x y : ℤ, ((y, x) : Point) ∈ R.image Prod.swap ↔ ((x, y) : Point) ∈ R := by simp
  simp only [IsPreConnector, mem]; tauto

theorem mem_image_swap {V : Finset Point} {x y : ℤ} :
    ((x, y) : Point) ∈ V.image Prod.swap ↔ ((y, x) : Point) ∈ V := by simp

theorem connectors_swap : connectors n m (R.image Prod.swap) = (connectors m n R).image Prod.swap := by
  ext ⟨x, y⟩
  rw [mem_image_swap, mem_connectors, mem_connectors, isConnector_swap]

theorem preConnectors_swap : preConnectors (R.image Prod.swap) = (preConnectors R).image Prod.swap := by
  ext ⟨x, y⟩
  rw [mem_image_swap, mem_preConnectors, mem_preConnectors, isPreConnector_swap]

theorem dominators_swap : dominators n m (R.image Prod.swap) = (dominators m n R).image Prod.swap := by
  ext ⟨x, y⟩
  rw [mem_image_swap, mem_dominators, mem_dominators, isPreConnector_swap, isConnector_swap,
    mem_image_swap]

theorem coveredPoints_swap {V : Finset Point} :
    coveredPoints n m (V.image Prod.swap) = (coveredPoints m n V).image Prod.swap := by
  ext ⟨x, y⟩
  rw [mem_image_swap, mem_coveredPoints, mem_coveredPoints, mem_gridPoints, mem_gridPoints]
  refine and_congr (by omega) ⟨?_, ?_⟩
  · rintro ⟨⟨u, v⟩, h, next⟩
    refine ⟨(v, u), mem_image_swap.1 h, ?_⟩
    simp only [NextTo, Prod.mk.injEq] at next ⊢; omega
  · rintro ⟨⟨u, v⟩, h, next⟩
    refine ⟨(v, u), mem_image_swap.2 h, ?_⟩
    simp only [NextTo, Prod.mk.injEq] at next ⊢; omega

theorem card_image_swap (V : Finset Point) : (V.image Prod.swap).card = V.card :=
  Finset.card_image_of_injective _ Prod.swap_injective

theorem image_swap_swap (V : Finset Point) : (V.image Prod.swap).image Prod.swap = V := by
  ext ⟨x, y⟩; rw [mem_image_swap, mem_image_swap]

theorem Tally.swap {free : ℕ} {pre : Finset Point} {started : ℤ} (T : Tally m n R free pre started) :
    Tally n m (R.image Prod.swap) free (pre.image Prod.swap) started := by
  refine ⟨by rw [preConnectors_swap, T.pre_eq], ?_, ?_, ?_⟩
  · rintro ⟨x, y⟩ hu ⟨z, w⟩ hr next
    rw [connectors_swap, mem_image_swap] at hu
    rw [dominators_swap, coveredPoints_swap, mem_image_swap]
    refine T.connector_covers _ hu _ ?_ ?_
    · rw [mem_gridPoints] at hr ⊢; omega
    · simp only [NextTo, Prod.mk.injEq] at next ⊢; omega
  · rw [dominators_swap, coveredPoints_swap, card_image_swap, card_image_swap, T.covered]
  · rw [connectors_swap, card_image_swap, card_image_swap, T.connectors]

/-! ### One more stone -/

theorem coveredPoints_mono {V W : Finset Point} (h : ∀ v ∈ V, v ∈ W) {r : Point}
    (hr : r ∈ coveredPoints m n V) : r ∈ coveredPoints m n W := by
  rw [mem_coveredPoints] at hr ⊢
  obtain ⟨h1, q, hq, next⟩ := hr
  exact ⟨h1, q, h q hq, next⟩

section steps

variable {started : ℤ}

/-- The points that the new stone covers and the other stones don't. -/
theorem RowShape.coveredPoints_insert (H : RowShape m n p' p q R) (hp : p < m) (x y : ℤ) :
    ((x, y) : Point) ∈ coveredPoints m n (insert (p + 1, q) R) ↔ ((x, y) : Point) ∈ coveredPoints m n R ∨
      (x = p + 2 ∧ y = q ∧ p + 2 ≤ m) ∨ (x = p + 1 ∧ (y = q - 1 ∨ y = q + 1) ∧ ¬ (p = p' ∧ 1 ≤ p')) := by
  have s := H.sizes
  rw [(H.longer hp).covered, H.covered]
  omega

/-- The first stone of a row: it is a pre-connector, and it covers 1 new point. -/
theorem Tally.start_row (H : RowShape m n p' p' q R) (hp' : 1 ≤ p') (hp : p' + 2 ≤ m)
    (T : Tally m n R 0 ∅ started) :
    Tally m n (insert (p' + 1, q) R) 1 {(p' + 1, q)} (started + 1) := by
  have con : ∀ v, IsConnector m n (insert (p' + 1, q) R) v ↔ IsConnector m n R v := by
    intro v; rw [H.isConnector_insert (by omega)]
    exact ⟨fun h => h.resolve_right (by omega), Or.inl⟩
  have noPre : ∀ v, ¬ IsPreConnector R v := by
    intro v hv
    have := mem_preConnectors.2 hv
    rw [T.pre_eq] at this; exact absurd this (Finset.notMem_empty _)
  have pre : ∀ v, IsPreConnector (insert (p' + 1, q) R) v ↔ v = (p' + 1, q) := by
    intro v; rw [H.isPreConnector_insert]
    simp [noPre v, hp']
  have dom : dominators m n (insert (p' + 1, q) R) = dominators m n R := by
    ext v
    rw [mem_dominators, mem_dominators, con, pre, Finset.mem_insert]
    refine ⟨fun h => ⟨h.1.resolve_left h.2.2, h.2.1, noPre v⟩, fun h => ⟨Or.inr h.1, h.2.1, ?_⟩⟩
    rintro rfl
    exact H.notMem_new h.1
  have cons : GridDomination.connectors m n (insert (p' + 1, q) R) = GridDomination.connectors m n R := by
    ext v; rw [mem_connectors, mem_connectors, con]
  refine ⟨?_, ?_, ?_, ?_⟩
  · ext v; rw [mem_preConnectors, pre, Finset.mem_singleton]
  · rw [cons, dom]; exact T.connector_covers
  · have e : coveredPoints m n (insert (p' + 1, q) R) = insert (p' + 2, q) (coveredPoints m n R) := by
      ext ⟨x, y⟩
      rw [H.coveredPoints_insert (by omega), Finset.mem_insert, Prod.mk.injEq]
      tauto
    have new : ((p' + 2, q) : Point) ∉ coveredPoints m n R := by
      have := H.sizes
      rw [H.covered]; omega
    rw [e, Finset.card_insert_of_notMem new, dom, T.covered]
  · rw [cons, Finset.card_singleton]
    have := T.connectors
    rw [Finset.card_empty] at this
    push_cast at this ⊢; omega

/-- The next stone in a row is a dominator. It covers 3 new points, or 2 if the row is full then. -/
theorem RowShape.card_coveredPoints_insert (H : RowShape m n p' p q R) (hp : p < m)
    (h : ¬ (p = p' ∧ 1 ≤ p')) : (coveredPoints m n (insert (p + 1, q) R)).card =
      (coveredPoints m n R).card + if p + 1 = m then 2 else 3 := by
  have s := H.sizes
  have n1 : ((p + 1, q - 1) : Point) ∉ coveredPoints m n R := by rw [H.covered]; omega
  have n2 : ((p + 1, q + 1) : Point) ∉ insert ((p + 1, q - 1) : Point) (coveredPoints m n R) := by
    rw [Finset.mem_insert, H.covered, Prod.mk.injEq]; omega
  split_ifs with e
  · have : coveredPoints m n (insert (p + 1, q) R) =
        insert (p + 1, q + 1) (insert (p + 1, q - 1) (coveredPoints m n R)) := by
      ext ⟨x, y⟩
      rw [H.coveredPoints_insert hp, Finset.mem_insert, Finset.mem_insert, Prod.mk.injEq, Prod.mk.injEq]
      by_cases hc : ((x, y) : Point) ∈ coveredPoints m n R
      · simp only [hc, true_or, or_true]
      · simp only [hc, false_or, or_false]; omega
    rw [this, Finset.card_insert_of_notMem n2, Finset.card_insert_of_notMem n1]
  · have n3 : ((p + 2, q) : Point) ∉
        insert ((p + 1, q + 1) : Point) (insert ((p + 1, q - 1) : Point) (coveredPoints m n R)) := by
      rw [Finset.mem_insert, Finset.mem_insert, H.covered, Prod.mk.injEq, Prod.mk.injEq]; omega
    have : coveredPoints m n (insert (p + 1, q) R) =
        insert (p + 2, q) (insert (p + 1, q + 1) (insert (p + 1, q - 1) (coveredPoints m n R))) := by
      ext ⟨x, y⟩
      rw [H.coveredPoints_insert hp, Finset.mem_insert, Finset.mem_insert, Finset.mem_insert,
        Prod.mk.injEq, Prod.mk.injEq, Prod.mk.injEq]
      by_cases hc : ((x, y) : Point) ∈ coveredPoints m n R
      · simp only [hc, true_or, or_true]
      · simp only [hc, false_or, or_false]; omega
    rw [this, Finset.card_insert_of_notMem n3, Finset.card_insert_of_notMem n2,
      Finset.card_insert_of_notMem n1]

/-- The next stone in a row. If it is the second one, the first one becomes a connector. -/
theorem Tally.longer_row (H : RowShape m n p' p q R) (hp : p < m) (h : p' ≠ p)
    (T : Tally m n R 1 (if p = p' + 1 ∧ 1 ≤ p' then {(p, q)} else ∅) started) :
    Tally m n (insert (p + 1, q) R) (if p + 1 = m then 0 else 1) ∅ started := by
  have s := H.sizes
  have preR : ∀ v, IsPreConnector R v ↔ v = (p, q) ∧ p = p' + 1 ∧ 1 ≤ p' := by
    intro v
    rw [← mem_preConnectors, T.pre_eq]
    split_ifs with e
    · simp [e]
    · simp only [Finset.notMem_empty, false_iff]; tauto
  have pre : ∀ v, ¬ IsPreConnector (insert (p + 1, q) R) v := by
    intro v; rw [H.isPreConnector_insert, preR]
    rintro (⟨h1, h2⟩ | h1)
    · exact h2 h1.1
    · exact h h1.2.1.symm
  have con := H.isConnector_insert hp
  have new := H.notMem_new
  have dom : dominators m n (insert (p + 1, q) R) = insert (p + 1, q) (dominators m n R) := by
    ext v
    rw [mem_dominators, Finset.mem_insert, Finset.mem_insert, mem_dominators, con, preR]
    have := pre v
    constructor
    · rintro ⟨h1 | h1, h2, h3⟩
      · exact Or.inl h1
      · exact Or.inr ⟨h1, by tauto, by tauto⟩
    · rintro (h1 | ⟨h1, h2, h3⟩)
      · refine ⟨Or.inl h1, ?_, this⟩
        rintro (h2 | h2)
        · exact new (h1 ▸ h2.1)
        · rw [h1, Prod.mk.injEq] at h2; omega
      · exact ⟨Or.inr h1, by tauto, this⟩
  have newDom : ((p + 1, q) : Point) ∉ dominators m n R := fun h => new (mem_dominators.1 h).1
  refine ⟨?_, ?_, ?_, ?_⟩
  · ext v; simp [mem_preConnectors, pre v]
  · intro u hu r hr next
    rw [dom]
    rw [mem_connectors, con] at hu
    rcases hu with hu | ⟨rfl, e, e'⟩
    · exact coveredPoints_mono (fun v hv => Finset.mem_insert_of_mem hv)
        (T.connector_covers u (mem_connectors.2 hu) r hr next)
    · -- the first stone of the row: the next one and 3 stones in column `p'` cover the same points
      obtain ⟨x, y⟩ := r
      have left := H.left e'
      have stone : ∀ y, q - 1 ≤ y → y ≤ q + 1 → ((p', y) : Point) ∈ dominators m n R := by
        intro y h1 h2
        refine mem_dominators.2 ⟨H.column e' y (by omega) (by omega) (by omega), ?_, ?_⟩
        · rintro ⟨-, -, c | c⟩
          · exact left y (by omega) c.2.1
          · exact left (y - 1) (by omega) c.2.2.1
        · rintro ⟨-, c | c⟩
          · exact left y (by omega) c.1
          · exact left (y - 1) (by omega) c.2.1
      simp only [NextTo, Prod.mk.injEq] at next
      rw [mem_coveredPoints]
      refine ⟨hr, ?_⟩
      by_cases c : y = q ∧ p ≤ x
      · exact ⟨(p + 1, q), Finset.mem_insert_self _ _, by
          simp only [NextTo, Prod.mk.injEq]; omega⟩
      · exact ⟨(p', y), Finset.mem_insert_of_mem (stone y (by omega) (by omega)), by
          simp only [NextTo, Prod.mk.injEq, and_true, true_and]; omega⟩
  · rw [H.card_coveredPoints_insert hp (by omega), dom, Finset.card_insert_of_notMem newDom, T.covered]
    split_ifs <;> omega
  · have count := T.connectors
    rw [Finset.card_empty]
    split_ifs at count with e
    · have : GridDomination.connectors m n (insert (p + 1, q) R) =
          insert (p, q) (GridDomination.connectors m n R) := by
        ext v; rw [Finset.mem_insert, mem_connectors, mem_connectors, con]; tauto
      rw [this, Finset.card_insert_of_notMem, ← count, Finset.card_singleton]
      · push_cast; omega
      · rw [mem_connectors]
        rintro ⟨-, -, c | c⟩
        · have := (H.right (p + 1) q (by omega) (by omega)).1 c.1; omega
        · have := (H.right p (q + 1) (by omega) (by omega)).1 c.1; omega
    · have : GridDomination.connectors m n (insert (p + 1, q) R) = GridDomination.connectors m n R := by
        ext v; rw [mem_connectors, mem_connectors, con]; tauto
      rw [this, ← count, Finset.card_empty]

end steps

end GridDomination
