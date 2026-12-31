import Mathlib.Order.Interval.Finset.Nat
import Mathlib.Data.Finset.Prod
import Mathlib.Logic.Relation

/-!
# Groups, liberties and the formula

Everything that is needed to read the theorem in `Liberties/Theorem.lean`.
-/

namespace Liberties

/-- A point of the board: its row and its column. Both are numbered from 1. -/
abbrev Point := ℕ × ℕ

/-- All points of a board of `h` rows and `n` columns. -/
def board (h n : ℕ) : Finset Point := Finset.Icc 1 h ×ˢ Finset.Icc 1 n

/-- Two points are next to each other: in the same row and in columns that differ by 1, or in the
same column and in rows that differ by 1. -/
def NextTo (p q : Point) : Prop :=
  (p.1 = q.1 ∧ (p.2 + 1 = q.2 ∨ q.2 + 1 = p.2)) ∨ (p.2 = q.2 ∧ (p.1 + 1 = q.1 ∨ q.1 + 1 = p.1))

instance : DecidableRel NextTo := fun p q => by unfold NextTo; infer_instance

/-- One step from a point to a stone next to it. -/
def Step (stones : Finset Point) (p q : Point) : Prop := q ∈ stones ∧ NextTo p q

/-- A group: 1 or more stones on the board, where steps from stone to stone lead from every stone
to every other one. -/
structure IsGroup (h n : ℕ) (stones : Finset Point) : Prop where
  nonempty : stones.Nonempty
  on_board : stones ⊆ board h n
  connected : ∀ p ∈ stones, ∀ q ∈ stones, Relation.ReflTransGen (Step stones) p q

/-- The liberties: the empty points of the board that are next to at least one stone. -/
def liberties (h n : ℕ) (stones : Finset Point) : Finset Point :=
  (board h n).filter fun p => p ∉ stones ∧ ∃ q ∈ stones, NextTo p q

/-- The highest number of liberties that one group can have if the shorter side `short` of the board is
1, 2 or 3. The longer side is `long`. -/
def smallBoardFormula (short long : ℕ) : ℕ :=
  if short = 1 then min (long - 1) 2
  else if short = 2 then if long = 3 then 4 else long
  else 2 * long

/-- The highest number of liberties that one group can have. The numbers that are divided by 3 are
multiples of 3. -/
def formula (h n : ℕ) : ℕ :=
  if min h n ≤ 3 then smallBoardFormula (min h n) (max h n)
  else if h % 3 = 0 ∧ n % 3 = 0 then min h n * (2 * max h n - 1) / 3
  else if h % 3 = 0 then h * (2 * n - 1) / 3
  else if n % 3 = 0 then n * (2 * h - 1) / 3
  else if h % 3 = 1 ∧ n % 3 = 1 then (2 * h * n - h - n + 3) / 3
  else (2 * h * n - h - n + 2) / 3

end Liberties
