import GridDomination.Definitions
import GridDomination.WholeGrid

/-!
# Theorem 1.1 of the paper
-/

namespace GridDomination

open SimpleGraph

variable {m n : ℕ}

/-- The point of a vertex of the grid graph. Vertices are numbered from 0, points from 1. -/
def point : Fin m × Fin n ↪ Point where
  toFun v := ((v.1 : ℕ) + 1, (v.2 : ℕ) + 1)
  inj' := by
    rintro ⟨a, b⟩ ⟨c, d⟩ h
    simp only [Prod.mk.injEq] at h
    exact Prod.ext (Fin.ext (by simp only; omega)) (Fin.ext (by simp only; omega))

theorem point_inside (v : Fin m × Fin n) : Rect 1 m n (point v) := by
  have h1 := v.1.isLt
  have h2 := v.2.isLt
  simp only [Rect, point, Function.Embedding.coeFn_mk]
  omega

theorem exists_vertex {p : Point} (h : Rect 1 m n p) : ∃ v : Fin m × Fin n, point v = p := by
  obtain ⟨x, y⟩ := p
  simp only [Rect] at h
  refine ⟨(⟨(x - 1).toNat, by omega⟩, ⟨(y - 1).toNat, by omega⟩), ?_⟩
  simp only [point, Function.Embedding.coeFn_mk, Prod.mk.injEq]
  omega

/-- Two vertices are adjacent if and only if their points are next to each other. -/
theorem adj_iff (v w : Fin m × Fin n) : (grid m n).Adj v w ↔ NextTo (point v) (point w) := by
  simp only [grid, boxProd_adj, pathGraph_adj, NextTo, point, Function.Embedding.coeFn_mk, Fin.ext_iff]
  omega

/-- A connected dominating set of the grid graph is the same as one of points. -/
theorem connectedCover_iff (D : Finset (Fin m × Fin n)) (hm : 1 ≤ m) (hn : 1 ≤ n) :
    IsConnectedDominatingSet (grid m n) D ↔ ConnectedCover m n (D.map point) := by
  have mem : ∀ v, point v ∈ D.map point ↔ v ∈ D := fun v => Finset.mem_map' _
  constructor
  · rintro ⟨dom, con⟩
    refine ⟨?_, ?_, ?_⟩
    · intro q hq
      obtain ⟨v, _, rfl⟩ := Finset.mem_map.1 hq
      exact point_inside v
    · intro p hp
      obtain ⟨v, rfl⟩ := exists_vertex hp
      by_cases hv : v ∈ D
      · exact ⟨_, (mem v).2 hv, Or.inl rfl⟩
      · obtain ⟨w, hw, adj⟩ := dom v hv
        exact ⟨_, (mem w).2 hw, Or.inr ((adj_iff v w).1 adj).symm⟩
    · intro p hp q hq
      obtain ⟨v, hv, rfl⟩ := Finset.mem_map.1 hp
      obtain ⟨w, hw, rfl⟩ := Finset.mem_map.1 hq
      obtain ⟨walk⟩ := con.preconnected ⟨v, hv⟩ ⟨w, hw⟩
      have key : ∀ (a b : (D : Set (Fin m × Fin n)))
          (_ : ((grid m n).induce (D : Set (Fin m × Fin n))).Walk a b),
          ∀ B : Point → Prop, Reached B (D.map point) (point a.1) →
            Reached B (D.map point) (point b.1) := by
        intro a b walk
        induction walk with
        | nil => exact fun _ h => h
        | @cons a c _ adj _ ih =>
          intro B h
          exact ih B (h.step ((adj_iff _ _).1 adj) ((mem _).2 c.2))
      exact key _ _ walk _ (.base rfl)
  · intro C
    refine ⟨?_, ?_⟩
    · intro v hv
      obtain ⟨q, hq, next⟩ := C.covered (point v) (point_inside v)
      obtain ⟨w, hw, rfl⟩ := Finset.mem_map.1 hq
      refine ⟨w, hw, (adj_iff v w).2 ?_⟩
      rcases next with e | next
      · exact absurd (point.injective e ▸ hw) hv
      · exact next.symm
    · have key : ∀ (v : Fin m × Fin n) (hv : v ∈ D) (q : Point),
          Reached (· = point v) (D.map point) q → ∀ (w : Fin m × Fin n) (hw : w ∈ D), point w = q →
          ((grid m n).induce (D : Set (Fin m × Fin n))).Reachable ⟨v, hv⟩ ⟨w, hw⟩ := by
        intro v hv q hq
        induction hq with
        | base e =>
          rintro w hw rfl
          obtain rfl := point.injective e
          exact .refl _
        | @step r q hr next _ ih =>
          rintro w hw rfl
          have hrD : r ∈ D.map point := by
            cases hr with
            | base e => exact e ▸ (mem v).2 hv
            | step _ _ h => exact h
          obtain ⟨u, hu, rfl⟩ := Finset.mem_map.1 hrD
          refine (ih u hu rfl).trans (SimpleGraph.Adj.reachable ?_)
          exact (adj_iff u w).2 next
      obtain ⟨q, hq, _⟩ := C.covered (1, 1) (by simp only [Rect]; omega)
      obtain ⟨v, hv, _⟩ := Finset.mem_map.1 hq
      haveI : Nonempty (D : Set (Fin m × Fin n)) := ⟨⟨v, hv⟩⟩
      refine SimpleGraph.Connected.mk ?_
      rintro ⟨a, ha⟩ ⟨b, hb⟩
      exact key a ha _ (C.connected _ ((mem a).2 ha) _ ((mem b).2 hb)) b hb rfl

/-- The sets of `exists_connectedCover` have as many stones as the formula of the paper says. -/
theorem formula_eq (hm : 4 ≤ m) (hn : 4 ≤ n) :
    (connectedDominationNumber m n : ℤ) =
      (m : ℤ) + n - 2 + cornerBound ((m : ℤ) - 2) ((n : ℤ) - 2) := by
  have h3 := three_dvd m n
  have le : a' m n ≤ m * n := Nat.mul_le_mul (Nat.mod_le _ _) (Nat.mod_le _ _)
  unfold connectedDominationNumber cornerBound
  have e1 : ((m : ℤ) - 2 - 1) * ((n : ℤ) - 2 - 1) = ((m * n : ℕ) : ℤ) - 3 * m - 3 * n + 9 := by
    push_cast; ring
  have e2 : ((m : ℤ) - 2 - 1) * ((n : ℤ) - 2) = ((m * n : ℕ) : ℤ) - 2 * m - 3 * n + 6 := by
    push_cast; ring
  have e3 : ((n : ℤ) - 2 - 1) * ((m : ℤ) - 2) = ((m * n : ℕ) : ℤ) - 3 * m - 2 * n + 6 := by
    push_cast; ring
  have e4 : ((m : ℤ) - 2) * ((n : ℤ) - 2) = ((m * n : ℕ) : ℤ) - 2 * m - 2 * n + 4 := by
    push_cast; ring
  rw [e1, e2, e3, e4]
  unfold a' at *
  unfold r' c'
  generalize m * n = z at *
  have residues : ∀ k : ℕ, (k % 3 = 0 ∧ ((k : ℤ) - 2) % 3 = 1) ∨
      (k % 3 = 1 ∧ ((k : ℤ) - 2) % 3 = 2) ∨ (k % 3 = 2 ∧ ((k : ℤ) - 2) % 3 = 0) := by omega
  rcases residues m with ⟨h, i⟩ | ⟨h, i⟩ | ⟨h, i⟩ <;>
    rcases residues n with ⟨h', i'⟩ | ⟨h', i'⟩ | ⟨h', i'⟩ <;>
    simp [h, h', i, i'] at h3 le ⊢ <;> omega

/-- **Theorem 1.1 of Goto and Kobayashi, "Connected domination in grid graphs"** (arXiv 2109.14108).
For `m, n ≥ 4` the smallest connected dominating sets of the `m × n` grid graph have
`(m * n - a') / 3 + r' + c'` vertices. -/
theorem connected_domination_number (m n : ℕ) (hm : 4 ≤ m) (hn : 4 ≤ n) :
    IsLeast {k | ∃ D : Finset (Fin m × Fin n), IsConnectedDominatingSet (grid m n) D ∧ D.card = k}
      (connectedDominationNumber m n) := by
  have formula := formula_eq hm hn
  have lower : ∀ D : Finset (Fin m × Fin n), IsConnectedDominatingSet (grid m n) D →
      connectedDominationNumber m n ≤ D.card := by
    intro D h
    have := ((connectedCover_iff D (by omega) (by omega)).1 h).lower_bound hm hn
    rwa [Finset.card_map] at this
  constructor
  · obtain ⟨E, C, card, _⟩ := exists_connectedCover (m := m) (n := n) (by omega) (by omega)
    obtain ⟨D, rfl⟩ : ∃ D : Finset (Fin m × Fin n), D.map point = E := by
      refine ⟨Finset.univ.filter fun v => point v ∈ E, ?_⟩
      ext q
      simp only [Finset.mem_map, Finset.mem_filter, Finset.mem_univ, true_and]
      constructor
      · rintro ⟨v, hv, rfl⟩; exact hv
      · intro hq
        obtain ⟨v, rfl⟩ := exists_vertex (C.inside q hq)
        exact ⟨v, hq, rfl⟩
    have h := (connectedCover_iff D (by omega) (by omega)).2 C
    have := lower D h
    rw [Finset.card_map] at card
    exact ⟨D, h, by omega⟩
  · rintro k ⟨D, h, rfl⟩
    exact lower D h

end GridDomination
