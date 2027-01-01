import GridDomination.Stones
import Mathlib.Data.Finset.Prod
import Mathlib.Order.Interval.Finset.Basic

/-!
# The regularization routine of the paper

Section 4.3 of the paper. The routine makes a smallest connected dominating set regular, one stone after
the other. This file is only about the regular stones `R`. All coordinates are those of the whole grid of
`m` columns and `n` rows.
-/

namespace GridDomination

/-- The regular stones `R` when the set is `(p', q')-(p, q)`-regular.

If `q' = q`, row `q` is being filled, to the right of the full column `p'`, and it is filled up to column
`p`. If `p' = p`, column `p` is being filled, above the full row `q'`, and it is filled up to row `q`. -/
inductive Routine (m n : ℤ) : (p' q' p q : ℤ) → Finset Point → Prop
  | start : Routine m n 0 2 1 2 {(1, 2)}
  /-- Case 1: row `q` gets one stone longer. -/
  | longer_row {p' p q R} : Routine m n p' q p q R → p' ≠ p → p ≤ m - 1 →
      Routine m n p' q (p + 1) q (insert (p + 1, q) R)
  /-- Case 2: column `p` gets one stone longer. -/
  | longer_column {q' p q R} : Routine m n p q' p q R → q' ≠ q → q ≤ n - 1 →
      Routine m n p q' p (q + 1) (insert (p, q + 1) R)
  /-- Case 3.1: after row 2, column 2 is started. -/
  | first_column {R} : Routine m n 0 2 m 2 R → Routine m n 2 2 2 3 (insert (2, 3) R)
  /-- Case 3.2: the next row is started. -/
  | next_row {p' q' p q R} : Routine m n p' q' p q R → (q' = q ∧ p = m) ∨ (p' = p ∧ q = n) → p' ≠ 0 →
      p' ≤ m - 2 → q' ≤ n - 4 → Routine m n p' (q' + 3) (p' + 1) (q' + 3) (insert (p' + 1, q' + 3) R)
  /-- Case 3.3: the next column is started. -/
  | next_column {p' q' p q R} : Routine m n p' q' p q R → (q' = q ∧ p = m) ∨ (p' = p ∧ q = n) → p' ≠ 0 →
      p' ≤ m - 4 → q' ≤ n - 2 → Routine m n (p' + 3) q' (p' + 3) (q' + 1) (insert (p' + 3, q' + 1) R)

/-- Case 3.4: the routine is finished. -/
def Finished (m n p' q' p q : ℤ) : Prop :=
  ((q' = q ∧ p = m) ∨ (p' = p ∧ q = n)) ∧
    (p' = m - 1 ∨ q' = n - 1 ∨ (m - 3 ≤ p' ∧ p' ≤ m - 2 ∧ n - 3 ≤ q' ∧ q' ≤ n - 2))

/-! ### Connectors and dominators, section 4.2 of the paper -/

/-- A connector. The first line is (c-i), the second line is (c-ii). -/
def IsConnector (m n : ℤ) (R : Finset Point) : Point → Prop := fun (x, y) =>
  (x, y) ∈ R ∧ (2 ≤ x ∧ x ≤ m - 1 ∧ 2 ≤ y ∧ y ≤ n - 1) ∧
    (((x + 1, y) ∈ R ∧ (x - 1, y) ∈ R ∧ (x - 1, y - 1) ∈ R ∧ (x - 1, y + 1) ∈ R ∧ (x, y - 1) ∉ R) ∨
     ((x, y + 1) ∈ R ∧ (x, y - 1) ∈ R ∧ (x - 1, y - 1) ∈ R ∧ (x + 1, y - 1) ∈ R ∧ (x - 1, y) ∉ R))

/-- A pre-connector: the next stone of the row or column will make it a connector. The first line is
(p-i), the second line is (p-ii). -/
def IsPreConnector (R : Finset Point) : Point → Prop := fun (x, y) =>
  (x, y) ∈ R ∧
    (((x - 1, y) ∈ R ∧ (x - 1, y - 1) ∈ R ∧ (x - 1, y + 1) ∈ R ∧ (x + 1, y) ∉ R) ∨
     ((x, y - 1) ∈ R ∧ (x - 1, y - 1) ∈ R ∧ (x + 1, y - 1) ∈ R ∧ (x, y + 1) ∉ R))

open Classical in
noncomputable def connectors (m n : ℤ) (R : Finset Point) : Finset Point := R.filter (IsConnector m n R)

open Classical in
noncomputable def preConnectors (R : Finset Point) : Finset Point := R.filter (IsPreConnector R)

open Classical in
/-- The regular stones that are neither a connector nor a pre-connector. -/
noncomputable def dominators (m n : ℤ) (R : Finset Point) : Finset Point :=
  R.filter fun v => ¬ IsConnector m n R v ∧ ¬ IsPreConnector R v

/-- All points of the grid. -/
def gridPoints (m n : ℤ) : Finset Point := Finset.Icc 1 m ×ˢ Finset.Icc 1 n

open Classical in
/-- The points of the grid that are covered by the stones `V`. The paper calls them dominated. -/
noncomputable def coveredPoints (m n : ℤ) (V : Finset Point) : Finset Point :=
  (gridPoints m n).filter fun p => ∃ q ∈ V, q = p ∨ NextTo q p

theorem mem_gridPoints {m n x y : ℤ} :
    ((x, y) : Point) ∈ gridPoints m n ↔ 1 ≤ x ∧ x ≤ m ∧ 1 ≤ y ∧ y ≤ n := by
  simp only [gridPoints, Finset.mem_product, Finset.mem_Icc]; tauto

theorem mem_coveredPoints {m n : ℤ} {V : Finset Point} {p : Point} :
    p ∈ coveredPoints m n V ↔ p ∈ gridPoints m n ∧ ∃ q ∈ V, q = p ∨ NextTo q p := by
  simp [coveredPoints]

end GridDomination
