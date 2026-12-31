import Liberties.Theorem
import Mathlib.Combinatorics.SimpleGraph.Hasse
import Mathlib.Combinatorics.SimpleGraph.Prod
import Mathlib.Combinatorics.SimpleGraph.Connectivity.Connected

/-!
# The connected domination number of the grid

In graph theory a group that covers the board is a connected dominating set of the grid graph. The
size of the smallest connected dominating set is the connected domination number of the graph.

The first part has the definitions that are needed to read the 2 theorems at the end of this file:

* `highest_liberties_iff_smallest_dominating`: on every board the highest number of liberties and the
  connected domination number add up to the number of points, so each of them gives the other;
* `connected_domination_number`: the formula for the connected domination number.

Everything else in these theorems comes from `Liberties/Definitions.lean` and from Mathlib:
`SimpleGraph.pathGraph`, the box product `□`, `SimpleGraph.induce` and `SimpleGraph.Connected`.
-/

namespace Liberties

open Finset SimpleGraph

/-- The grid graph with `h` rows of `n` vertices. Two vertices are adjacent if they are next to each
other in the same row or in the same column. -/
abbrev grid (h n : ℕ) : SimpleGraph (Fin h × Fin n) := pathGraph h □ pathGraph n

/-- A set of vertices is dominating if every other vertex is adjacent to a vertex of the set. -/
def IsDominating {V : Type*} (G : SimpleGraph V) (D : Finset V) : Prop :=
  ∀ v, v ∉ D → ∃ w ∈ D, G.Adj v w

/-- A connected dominating set: a dominating set whose vertices, with the edges between them, form a
connected graph. Connected graphs have at least 1 vertex. -/
def IsConnectedDominating {V : Type*} (G : SimpleGraph V) (D : Finset V) : Prop :=
  IsDominating G D ∧ (G.induce (D : Set V)).Connected

/-- The size of the smallest connected dominating set of the grid if its shorter side `short` is 1, 2
or 3. The longer side is `long`. -/
def smallDominationFormula (short long : ℕ) : ℕ :=
  if short = 1 then max (long - 2) 1
  else if short = 2 then if long = 3 then 2 else long
  else long

/-- The size of the smallest connected dominating set of the grid. The numbers that are divided by 3
are multiples of 3. -/
def dominationFormula (h n : ℕ) : ℕ :=
  if min h n ≤ 3 then smallDominationFormula (min h n) (max h n)
  else if h % 3 = 0 ∧ n % 3 = 0 then min h n * (max h n + 1) / 3
  else if h % 3 = 0 then h * (n + 1) / 3
  else if n % 3 = 0 then n * (h + 1) / 3
  else if h % 3 = 1 ∧ n % 3 = 1 then ((h + 1) * (n + 1) - 4) / 3
  else ((h + 1) * (n + 1) - 3) / 3

/-! ### Vertices are points of the board -/

variable {h n : ℕ}

/-- The point of the board for a vertex of the grid. Vertices are numbered from 0. -/
def point : Fin h × Fin n ↪ Point where
  toFun v := (v.1 + 1, v.2 + 1)
  inj' v w e := by
    simp only [Prod.mk.injEq, Nat.add_right_cancel_iff] at e
    exact Prod.ext (Fin.ext e.1) (Fin.ext e.2)

lemma point_mem_board (v : Fin h × Fin n) : point v ∈ board h n :=
  mem_board.2 ⟨⟨Nat.le_add_left _ _, v.1.isLt⟩, Nat.le_add_left _ _, v.2.isLt⟩

lemma exists_vertex {p : Point} (hp : p ∈ board h n) : ∃ v : Fin h × Fin n, point v = p := by
  have := mem_board.1 hp
  exact ⟨(⟨p.1 - 1, by omega⟩, ⟨p.2 - 1, by omega⟩), Prod.ext (Nat.sub_add_cancel this.1.1)
    (Nat.sub_add_cancel this.2.1)⟩

lemma adj_iff {v w : Fin h × Fin n} : (grid h n).Adj v w ↔ NextTo (point v) (point w) := by
  simp only [boxProd_adj, pathGraph_adj, NextTo, point, Function.Embedding.coeFn_mk, Fin.ext_iff]
  omega

/-- A connected dominating set of the grid is a group that covers the board. -/
theorem group_of_dominating {D : Finset (Fin h × Fin n)}
    (dominating : IsConnectedDominating (grid h n) D) :
    IsGroup h n (D.map point) ∧ Covers h n (D.map point) := by
  obtain ⟨dominating, connected⟩ := dominating
  refine ⟨⟨?_, ?_, ?_⟩, ?_⟩
  · obtain ⟨v, hv⟩ := connected.nonempty
    exact ⟨point v, mem_map_of_mem _ hv⟩
  · intro p hp
    obtain ⟨v, -, rfl⟩ := mem_map.1 hp
    exact point_mem_board v
  · intro p hp q hq
    obtain ⟨v, hv, rfl⟩ := mem_map.1 hp
    obtain ⟨w, hw, rfl⟩ := mem_map.1 hq
    have way := connected.preconnected ⟨v, hv⟩ ⟨w, hw⟩
    rw [reachable_iff_reflTransGen] at way
    refine Relation.ReflTransGen.lift (fun u => point u.1) (fun a b adj => ?_) way
    exact ⟨mem_map_of_mem _ b.2, adj_iff.1 adj⟩
  · intro p hp empty
    obtain ⟨v, rfl⟩ := exists_vertex hp
    obtain ⟨w, hw, adj⟩ := dominating v fun hv => empty (mem_map_of_mem _ hv)
    exact ⟨point w, mem_map_of_mem _ hw, adj_iff.1 adj⟩

/-- A group that covers the board is a connected dominating set of the grid. -/
theorem dominating_of_group {stones : Finset Point} (G : IsGroup h n stones)
    (C : Covers h n stones) :
    ∃ D : Finset (Fin h × Fin n), IsConnectedDominating (grid h n) D ∧ #D = #stones := by
  let D : Finset (Fin h × Fin n) := univ.filter fun v => point v ∈ stones
  have mem {v : Fin h × Fin n} : v ∈ D ↔ point v ∈ stones := by simp [D]
  have vertex {p : Point} (hp : p ∈ stones) : ∃ v ∈ D, point v = p := by
    obtain ⟨v, rfl⟩ := exists_vertex (G.on_board hp)
    exact ⟨v, mem.2 hp, rfl⟩
  refine ⟨D, ⟨?_, ?_⟩, ?_⟩
  · intro v hv
    obtain ⟨q, hq, next⟩ := C _ (point_mem_board v) fun H => hv (mem.2 H)
    obtain ⟨w, hw, rfl⟩ := vertex hq
    exact ⟨w, hw, adj_iff.2 next⟩
  · obtain ⟨s, hs⟩ := G.nonempty
    obtain ⟨v, hv, rfl⟩ := vertex hs
    refine connected_iff_exists_forall_reachable _ |>.2 ⟨⟨v, hv⟩, fun ⟨w, hw⟩ => ?_⟩
    -- Every way from stone to stone is a way in the graph
    have follow (q : Point) (way : Relation.ReflTransGen (Step stones) (point v) q) :
        ∀ w (hw : w ∈ D), point w = q →
          ((grid h n).induce (D : Set (Fin h × Fin n))).Reachable ⟨v, hv⟩ ⟨w, hw⟩ := by
      induction way with
      | refl =>
        intro w hw e
        obtain rfl := point.injective e
        exact .rfl
      | @tail a b way step ih =>
        rintro w hw rfl
        have ha : a ∈ stones := by
          rcases way.cases_tail with rfl | ⟨_, _, last⟩
          · exact hs
          · exact last.1
        obtain ⟨u, hu, rfl⟩ := vertex ha
        have adj : ((grid h n).induce (D : Set (Fin h × Fin n))).Adj ⟨u, hu⟩ ⟨w, hw⟩ :=
          adj_iff.2 step.2
        exact (ih u hu rfl).trans adj.reachable
    exact follow _ (G.connected _ hs _ (mem.1 hw)) w hw rfl
  · have : D.map point = stones := by
      ext p
      rw [mem_map]
      constructor
      · rintro ⟨v, hv, rfl⟩
        exact mem.1 hv
      · intro hp
        exact vertex hp
    rw [← this, card_map]

/-! ### The formula -/

lemma dominationFormula_swap (h n : ℕ) : dominationFormula h n = dominationFormula n h := by
  have : (h + 1) * (n + 1) = (n + 1) * (h + 1) := by ring
  unfold dominationFormula
  rw [min_comm, max_comm, this]
  split_ifs <;> first | rfl | omega

/-- For a shorter side of 1, 2 or 3 the 2 formulas add up to the number of points. -/
lemma small_formula_add (hh : 1 ≤ h) (le : h ≤ n) (small : h ≤ 3) :
    formula h n + dominationFormula h n = h * n := by
  unfold formula dominationFormula smallBoardFormula smallDominationFormula
  rw [min_eq_left le, max_eq_right le, if_pos small, if_pos small]
  rcases (by omega : h = 1 ∨ h = 2 ∨ h = 3) with rfl | rfl | rfl <;> split_ifs <;> omega

/-- For sides of at least 4 the 2 formulas add up to the number of points. -/
lemma large_formula_add (hh : 4 ≤ h) (hn : 4 ≤ n) :
    formula h n + dominationFormula h n = h * n := by
  revert hh hn
  refine sides h n (fun h n => 4 ≤ h → 4 ≤ n → formula h n + dominationFormula h n = h * n)
    ?_ ?_ ?_ ?_ ?_
  · intro swapped hh hn
    rw [formula_swap, dominationFormula_swap, Nat.mul_comm]
    exact swapped hn hh
  · intro h n h3 n3 hh hn
    obtain ⟨w, hw⟩ : ∃ w, n = 3 * w + 2 := ⟨n / 3, by omega⟩
    have value := formula_two_more hh hn h3 hw
    have e : (h + 1) * (n + 1) = 3 * (h * w) + 3 * h + 3 * w + 3 := by subst hw; ring
    have total : h * n = 3 * (h * w) + 2 * h := by subst hw; ring
    unfold dominationFormula
    rw [if_neg (by omega), if_neg (by omega), if_neg h3, if_neg (by omega), if_neg (by omega), e]
    omega
  · intro h n h3 n3 hh hn
    obtain ⟨w, hw⟩ : ∃ w, n = 3 * w := ⟨n / 3, by omega⟩
    have value := formula_multiple hh hn hw (.inl h3)
    have e : n * (h + 1) = 3 * (h * w) + 3 * w := by subst hw; ring
    have total : h * n = 3 * (h * w) := by subst hw; ring
    unfold dominationFormula
    rw [if_neg (by omega), if_neg (by omega), if_neg h3, if_pos n3, e]
    omega
  · intro h n h3 n3 hh hn
    obtain ⟨v, hv⟩ : ∃ v, h = 3 * v + 1 := ⟨h / 3, by omega⟩
    obtain ⟨w, hw⟩ : ∃ w, n = 3 * w + 1 := ⟨n / 3, by omega⟩
    have value := formula_both_one_more hh hn hv hw
    have e : (h + 1) * (n + 1) = 9 * (v * w) + 6 * v + 6 * w + 4 := by subst hv hw; ring
    have total : h * n = 9 * (v * w) + 3 * v + 3 * w + 1 := by subst hv hw; ring
    unfold dominationFormula
    rw [if_neg (by omega), if_neg (by omega), if_neg (by omega), if_neg (by omega), if_pos (by omega), e]
    omega
  · intro h n h3 n3 le hh hn
    obtain ⟨v, hv⟩ : ∃ v, h = 3 * v := ⟨h / 3, by omega⟩
    have value := formula_multiple hn hh hv (.inr le)
    rw [formula_swap] at value
    have e : h * (n + 1) = 3 * (n * v) + 3 * v := by subst hv; ring
    have total : h * n = 3 * (n * v) := by subst hv; ring
    unfold dominationFormula
    rw [if_neg (by omega), if_pos (by omega), min_eq_left le, max_eq_right le, e]
    omega

/-- The formula for the liberties and the one for the smallest connected dominating set add up to the
number of points. -/
theorem formula_add_dominationFormula (hh : 1 ≤ h) (hn : 1 ≤ n) :
    formula h n + dominationFormula h n = h * n := by
  by_cases large : 4 ≤ h ∧ 4 ≤ n
  · exact large_formula_add large.1 large.2
  rcases le_total h n with short | short
  · exact small_formula_add hh short (by omega)
  · rw [formula_swap, dominationFormula_swap, Nat.mul_comm]
    exact small_formula_add hn short (by omega)

/-! ### The theorems -/

/-- **Theorem.** Take 2 numbers `L` and `k` that add up to the number of points of a board. Then these
2 statements are equivalent:

* `L` is the highest number of liberties that one group can have on the board. The group does not have
  to cover the board.
* `k` is the size of the smallest connected dominating set of the grid graph.

This is true for all `h` and `n`. The proof does not use the formula. -/
theorem highest_liberties_iff_smallest_dominating (h n L k : ℕ) (sum : L + k = h * n) :
    IsGreatest {L | ∃ stones, IsGroup h n stones ∧ #(liberties h n stones) = L} L ↔
      IsLeast {k | ∃ D, IsConnectedDominating (grid h n) D ∧ #D = k} k := by
  constructor
  · rintro ⟨⟨stones, G, rfl⟩, highest⟩
    have lowest (D : Finset (Fin h × Fin n)) (dominating : IsConnectedDominating (grid h n) D) :
        k ≤ #D := by
      obtain ⟨H, C⟩ := group_of_dominating dominating
      have := card_liberties H C
      have := highest ⟨_, H, rfl⟩
      rw [card_map] at *
      omega
    constructor
    · obtain ⟨covering, H, C, more⟩ := exists_covering_group G
      obtain ⟨D, dominating, size⟩ := dominating_of_group H C
      have := card_liberties H C
      have := lowest D dominating
      exact ⟨D, dominating, by omega⟩
    · rintro _ ⟨D, dominating, rfl⟩
      exact lowest D dominating
  · rintro ⟨⟨D, dominating, rfl⟩, lowest⟩
    constructor
    · obtain ⟨G, C⟩ := group_of_dominating dominating
      have := card_liberties G C
      rw [card_map] at this
      exact ⟨_, G, by omega⟩
    · rintro _ ⟨stones, G, rfl⟩
      obtain ⟨covering, H, C, more⟩ := exists_covering_group G
      obtain ⟨E, E_dominating, size⟩ := dominating_of_group H C
      have := lowest ⟨E, E_dominating, rfl⟩
      have := card_liberties H C
      omega

/-- **Theorem.** For all `h, n ≥ 1`, `dominationFormula h n` is the size of the smallest connected
dominating set of the grid graph with `h` rows of `n` vertices: its connected domination number. -/
theorem connected_domination_number (h n : ℕ) (hh : 1 ≤ h) (hn : 1 ≤ n) :
    IsLeast {k | ∃ D, IsConnectedDominating (grid h n) D ∧ #D = k} (dominationFormula h n) :=
  (highest_liberties_iff_smallest_dominating h n _ _ (formula_add_dominationFormula hh hn)).1
    (highest_number_of_liberties h n hh hn)

end Liberties
