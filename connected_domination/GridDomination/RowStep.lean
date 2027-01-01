import GridDomination.Routine

/-!
# One more stone in a row
-/

namespace GridDomination

variable {m n p' p q : ℤ} {R : Finset Point}

/-- What the regular stones `R` look like near row `q`, when it is filled from column `p' + 1` to column
`p`. Column `p'` is full, or `p' = 0`. If `p = p'`, the row has no stone yet. -/
structure RowShape (m n p' p q : ℤ) (R : Finset Point) : Prop where
  sizes : 0 ≤ p' ∧ p' ≤ p ∧ 1 ≤ p ∧ p ≤ m ∧ 2 ≤ q ∧ q ≤ n - 1
  inside : ∀ x y, ((x, y) : Point) ∈ R → 1 ≤ x ∧ x ≤ m ∧ 1 ≤ y ∧ y ≤ n
  right : ∀ x y, p' < x → q - 3 < y → (((x, y) : Point) ∈ R ↔ y = q ∧ x ≤ p)
  column : 1 ≤ p' → ∀ y, q - 3 < y → 1 ≤ y → y ≤ n → ((p', y) : Point) ∈ R
  left : 1 ≤ p' → ∀ y, q - 3 < y → ((p' - 1, y) : Point) ∉ R
  covered : ∀ x y, ((x, y) : Point) ∈ coveredPoints m n R ↔ (1 ≤ x ∧ x ≤ m ∧ 1 ≤ y ∧ y ≤ n) ∧
    ((1 ≤ p' ∧ x ≤ p' + 1) ∨ y ≤ q - 2 ∨ (q - 1 ≤ y ∧ y ≤ q + 1 ∧ x ≤ p) ∨ (y = q ∧ x = p + 1))

/-- A new stone adds the points that it covers itself. -/
theorem mem_coveredPoints_insert {v : Point} {x y : ℤ} :
    ((x, y) : Point) ∈ coveredPoints m n (insert v R) ↔ ((x, y) : Point) ∈ coveredPoints m n R ∨
      (1 ≤ x ∧ x ≤ m ∧ 1 ≤ y ∧ y ≤ n) ∧ (v = (x, y) ∨ NextTo v (x, y)) := by
  simp only [mem_coveredPoints, mem_gridPoints, Finset.mem_insert, exists_eq_or_imp]
  rw [← and_or_left, or_comm]

/-- The shape after one more stone. -/
theorem RowShape.longer (H : RowShape m n p' p q R) (hp : p < m) :
    RowShape m n p' (p + 1) q (insert (p + 1, q) R) := by
  obtain ⟨s1, s2, s3, s4, s5, s6⟩ := H.sizes
  refine ⟨by omega, ?_, ?_, ?_, ?_, ?_⟩
  · intro x y h
    rcases Finset.mem_insert.1 h with h | h
    · rw [Prod.mk.injEq] at h; omega
    · exact H.inside x y h
  · intro x y hx hy
    rw [Finset.mem_insert, H.right x y hx hy, Prod.mk.injEq]; omega
  · exact fun h y h1 h2 h3 => Finset.mem_insert_of_mem (H.column h y h1 h2 h3)
  · intro h y h1 h2
    rcases Finset.mem_insert.1 h2 with h2 | h2
    · rw [Prod.mk.injEq] at h2; omega
    · exact H.left h y h1 h2
  · intro x y
    rw [mem_coveredPoints_insert, H.covered x y]
    simp only [NextTo, Prod.mk.injEq]
    by_cases hi : 1 ≤ x ∧ x ≤ m ∧ 1 ≤ y ∧ y ≤ n
    · simp only [hi, true_and, and_self]
      omega
    · simp only [hi, false_and, or_self]

/-- The stones from column `p - 1` on. -/
theorem RowShape.mem_iff (H : RowShape m n p' p q R) (x y : ℤ) (hx : p - 1 ≤ x) (hy : q - 3 < y) :
    ((x, y) : Point) ∈ R ↔ (1 ≤ p' ∧ x = p' ∧ 1 ≤ y ∧ y ≤ n) ∨ (p' < x ∧ x ≤ p ∧ y = q) := by
  have := H.sizes
  by_cases h1 : p' < x
  · rw [H.right x y h1 hy]; omega
  by_cases h2 : 1 ≤ p'
  · by_cases h3 : x = p'
    · subst h3
      by_cases h4 : 1 ≤ y ∧ y ≤ n
      · exact iff_of_true (H.column h2 y hy h4.1 h4.2) (by omega)
      · exact iff_of_false (fun h => h4 (H.inside _ _ h).2.2) (by omega)
    · obtain rfl : x = p' - 1 := by omega
      exact iff_of_false (H.left h2 y hy) (by omega)
  · exact iff_of_false (fun h => by have := (H.inside _ _ h).1; omega) (by omega)

/-- Finds out if a proposition about coordinates is true or false. -/
macro "settle" h:ident ":" P:term : tactic => `(tactic| first
  | have $h := eq_true (show $P by omega)
  | have $h := eq_false (show ¬ $P by omega))

/-- Finds out if a point is a stone, where `h` is the fact of `RowShape.mem_iff` about it. -/
macro "settle_stone" h:ident : tactic => `(tactic| first
  | replace $h := eq_true (($h).2 (by omega))
  | replace $h := eq_false fun e => absurd (($h).1 e) (by omega))

/-- For a point `(x, y)` near the new stone `(p + 1, q)`: finds out which of the points around it are
stones and which of them is the new stone, and uses this in the goal. -/
macro "check_stones" H:ident x:ident y:ident p:ident q:ident : tactic => `(tactic| (
  have f1 := RowShape.mem_iff $H $x $y (by omega) (by omega)
  settle_stone f1
  have f2 := RowShape.mem_iff $H ($x + 1) $y (by omega) (by omega)
  settle_stone f2
  have f3 := RowShape.mem_iff $H ($x - 1) $y (by omega) (by omega)
  settle_stone f3
  have f4 := RowShape.mem_iff $H ($x - 1) ($y - 1) (by omega) (by omega)
  settle_stone f4
  have f5 := RowShape.mem_iff $H ($x - 1) ($y + 1) (by omega) (by omega)
  settle_stone f5
  have f6 := RowShape.mem_iff $H $x ($y - 1) (by omega) (by omega)
  settle_stone f6
  have f7 := RowShape.mem_iff $H $x ($y + 1) (by omega) (by omega)
  settle_stone f7
  have f8 := RowShape.mem_iff $H ($x + 1) ($y - 1) (by omega) (by omega)
  settle_stone f8
  settle g1 : ($x = $p + 1 ∧ $y = $q)
  settle g2 : ($x + 1 = $p + 1 ∧ $y = $q)
  settle g3 : ($x - 1 = $p + 1 ∧ $y = $q)
  settle g4 : ($x - 1 = $p + 1 ∧ $y - 1 = $q)
  settle g5 : ($x - 1 = $p + 1 ∧ $y + 1 = $q)
  settle g6 : ($x = $p + 1 ∧ $y - 1 = $q)
  settle g7 : ($x = $p + 1 ∧ $y + 1 = $q)
  settle g8 : ($x + 1 = $p + 1 ∧ $y - 1 = $q)
  settle g9 : ($x = $p ∧ $y = $q)
  simp only [f1, f2, f3, f4, f5, f6, f7, f8, g1, g2, g3, g4, g5, g6, g7, g8, g9, true_and, and_true,
    false_and, and_false, or_false, false_or, true_or, or_true, not_true_eq_false, not_false_eq_true,
    false_iff, true_iff]
  try omega))

section steps

variable (H : RowShape m n p' p q R)

include H

/-- The place of the next stone is still empty. -/
theorem RowShape.notMem_new : ((p + 1, q) : Point) ∉ R := by
  have := H.sizes
  rw [H.right _ _ (by omega) (by omega)]; omega

set_option maxHeartbeats 1000000 in
/-- The connectors after a stone is added: only `(p, q)` can become one. -/
theorem RowShape.isConnector_insert (hp : p < m) (v : Point) :
    IsConnector m n (insert (p + 1, q) R) v ↔
      IsConnector m n R v ∨ (v = (p, q) ∧ p = p' + 1 ∧ 1 ≤ p') := by
  have s := H.sizes
  obtain ⟨x, y⟩ := v
  simp only [IsConnector, Finset.mem_insert, Prod.mk.injEq]
  by_cases near : p ≤ x ∧ x ≤ p + 2 ∧ q - 1 ≤ y ∧ y ≤ q + 1
  · obtain h | h | h | h : (p = p' ∧ 1 ≤ p') ∨ (p = p' + 1 ∧ 1 ≤ p') ∨ (p' = 0 ∧ p = 1) ∨ p' + 2 ≤ p := by
      omega
    all_goals obtain h | h | h : x = p ∨ x = p + 1 ∨ x = p + 2 := by omega
    all_goals obtain h' | h' | h' | h' | h' : (y = q - 1 ∧ 3 ≤ q) ∨ (y = q - 1 ∧ q = 2) ∨
      y = q ∨ (y = q + 1 ∧ q + 2 ≤ n) ∨ (y = q + 1 ∧ n = q + 1) := by omega
    all_goals check_stones H x y p q
  · have e1 : ¬ (x = p + 1 ∧ y = q) := by omega
    have e2 : ¬ (x + 1 = p + 1 ∧ y = q) := by omega
    have e3 : ¬ (x - 1 = p + 1 ∧ y = q) := by omega
    have e4 : ¬ (x - 1 = p + 1 ∧ y - 1 = q) := by omega
    have e5 : ¬ (x - 1 = p + 1 ∧ y + 1 = q) := by omega
    have e6 : ¬ (x = p + 1 ∧ y - 1 = q) := by omega
    have e7 : ¬ (x = p + 1 ∧ y + 1 = q) := by omega
    have e8 : ¬ (x + 1 = p + 1 ∧ y - 1 = q) := by omega
    have e9 : ¬ (x = p ∧ y = q) := by omega
    simp only [e1, e2, e3, e4, e5, e6, e7, e8, e9, false_or, false_and, or_false]

set_option maxHeartbeats 1000000 in
/-- The pre-connectors after a stone is added: only the first stone of a row can be one. -/
theorem RowShape.isPreConnector_insert (v : Point) : IsPreConnector (insert (p + 1, q) R) v ↔
    (IsPreConnector R v ∧ v ≠ (p, q)) ∨ (v = (p + 1, q) ∧ p = p' ∧ 1 ≤ p') := by
  have s := H.sizes
  obtain ⟨x, y⟩ := v
  simp only [IsPreConnector, Finset.mem_insert, Prod.mk.injEq, ne_eq]
  by_cases near : p ≤ x ∧ x ≤ p + 2 ∧ q - 1 ≤ y ∧ y ≤ q + 1
  · obtain h | h | h | h : (p = p' ∧ 1 ≤ p') ∨ (p = p' + 1 ∧ 1 ≤ p') ∨ (p' = 0 ∧ p = 1) ∨ p' + 2 ≤ p := by
      omega
    all_goals obtain h | h | h : x = p ∨ x = p + 1 ∨ x = p + 2 := by omega
    all_goals obtain h' | h' | h' | h' | h' : (y = q - 1 ∧ 3 ≤ q) ∨ (y = q - 1 ∧ q = 2) ∨
      y = q ∨ (y = q + 1 ∧ q + 2 ≤ n) ∨ (y = q + 1 ∧ n = q + 1) := by omega
    all_goals check_stones H x y p q
  · have e1 : ¬ (x = p + 1 ∧ y = q) := by omega
    have e2 : ¬ (x + 1 = p + 1 ∧ y = q) := by omega
    have e3 : ¬ (x - 1 = p + 1 ∧ y = q) := by omega
    have e4 : ¬ (x - 1 = p + 1 ∧ y - 1 = q) := by omega
    have e5 : ¬ (x - 1 = p + 1 ∧ y + 1 = q) := by omega
    have e6 : ¬ (x = p + 1 ∧ y - 1 = q) := by omega
    have e7 : ¬ (x = p + 1 ∧ y + 1 = q) := by omega
    have e8 : ¬ (x + 1 = p + 1 ∧ y - 1 = q) := by omega
    have e9 : ¬ (x = p ∧ y = q) := by omega
    simp only [e1, e2, e3, e4, e5, e6, e7, e8, e9, false_or, false_and, or_false, not_false_eq_true,
      and_true]

end steps

end GridDomination
