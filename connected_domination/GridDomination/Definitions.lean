import Mathlib.Combinatorics.SimpleGraph.Connectivity.Connected
import Mathlib.Combinatorics.SimpleGraph.Hasse
import Mathlib.Combinatorics.SimpleGraph.Prod
import Mathlib.Tactic.Ring

/-!
# Connected dominating sets of a grid graph, and the formula

Everything that is needed to read the theorem in `GridDomination/Theorem.lean`.
-/

namespace GridDomination

open SimpleGraph

/-- The `m × n` grid graph. Two vertices are adjacent if they are next to each other in the same row or
in the same column. -/
abbrev grid (m n : ℕ) : SimpleGraph (Fin m × Fin n) := pathGraph m □ pathGraph n

/-- A connected dominating set: every vertex outside the set is adjacent to a vertex in the set, and the
vertices of the set, with the edges between them, form a connected graph. -/
def IsConnectedDominatingSet {V : Type*} (G : SimpleGraph V) (D : Finset V) : Prop :=
  (∀ v, v ∉ D → ∃ w ∈ D, G.Adj v w) ∧ (G.induce (D : Set V)).Connected

/-- `a'` in Theorem 1.1 of the paper. -/
def a' (m n : ℕ) : ℕ := (m % 3) * (n % 3)

/-- `r'` in Theorem 1.1 of the paper. -/
def r' (m n : ℕ) : ℕ :=
  if (m % 3) * (n % 3) = 4 then 3
  else if (m % 3) * (n % 3) = 2 then 2
  else if (m % 3) * (n % 3) = 1 then 1
  else 0

/-- `c'` in Theorem 1.1 of the paper. -/
def c' (m n : ℕ) : ℕ :=
  if m % 3 = 0 ∧ n % 3 = 0 then min (m / 3) (n / 3)
  else if m % 3 = 0 then m / 3
  else if n % 3 = 0 then n / 3
  else m / 3 + n / 3 - 1

/-- The connected domination number of the `m × n` grid graph, as Theorem 1.1 of the paper gives it. The
number that is divided by 3 is a multiple of 3, see `three_dvd`. -/
def connectedDominationNumber (m n : ℕ) : ℕ := (m * n - a' m n) / 3 + r' m n + c' m n

/-- The division by 3 in the formula leaves no remainder. -/
theorem three_dvd (m n : ℕ) : 3 ∣ m * n - a' m n := by
  have h := Nat.mod_add_div m 3
  have h' := Nat.mod_add_div n 3
  generalize m / 3 = i at h
  generalize n / 3 = j at h'
  unfold a'
  generalize m % 3 = r at *
  generalize n % 3 = s at *
  subst h h'
  refine ⟨r * j + i * s + 3 * (i * j), ?_⟩
  have : (r + 3 * i) * (s + 3 * j) = r * s + 3 * (r * j + i * s + 3 * (i * j)) := by ring
  omega

end GridDomination
