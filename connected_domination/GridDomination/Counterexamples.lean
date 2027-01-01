import GridDomination.Theorem
import Mathlib.Data.Int.Range

/-!
# The counterexamples of `REPAIRS.md`

`board_4_5` is a counterexample to lemma 4.12 (i) itself. The boards of 7 × 7, 5 × 5 and 5 × 4 are
counterexamples to a step or a reason in a proof, and the lemmas there are not affected. The comment at
each theorem says what exactly it is a counterexample to.

The vertices of the grid are called points, the vertices in the set are called stones, and a set of stones
on a grid of a fixed size is called a board (all after the game of Go). A point is `(x, y)`, with
`x` from 1 to `m` and `y` from 1 to `n`.
`connectedCover_iff` in `GridDomination/Theorem.lean` says that `ConnectedCover m n` is the same as a
connected dominating set of the grid graph.
-/

namespace GridDomination

variable {m n p q : ℤ} {D : Finset Point}

/-! ### The definitions of the paper -/

/-- An MCDS: a connected dominating set of the `m × n` grid with the smallest number of stones. -/
def IsMCDS (m n : ℤ) (D : Finset Point) : Prop :=
  ConnectedCover m n D ∧ ∀ E, ConnectedCover m n E → D.card ≤ E.card

/-- The conditions (Q1) to (Q9) of section 4.1, for a set that is `(p', q)-(p, q)`-regular. (Q2) has
`p' + 1 ≤ p - 1` where the paper has `≥`. -/
structure RowRegular (m n p' p q : ℤ) (D : Finset Point) : Prop where
  Q1 : ∀ x, p' + 1 ≤ x → x ≤ p → ((x, q) : Point) ∈ D
  Q2 : 2 ≤ q → p' + 1 ≤ p - 1 → ∀ x, p' + 1 ≤ x → x ≤ p - 1 → ((x, q - 1) : Point) ∉ D
  Q3 : 2 ≤ q → p = m → ((m, q - 1) : Point) ∉ D
  Q4 : 3 ≤ q → ∀ x, p' + 1 ≤ x → x ≤ p → ((x, q - 2) : Point) ∉ D
  Q5 : 4 ≤ q → ∀ x, p' + 1 ≤ x → x ≤ m → ((x, q - 3) : Point) ∈ D
  Q6 : 4 ≤ q → 2 ≤ p' → ∀ y, q - 3 ≤ y → y ≤ n → ((p', y) : Point) ∈ D
  Q7 : (2 ≤ q → 2 ≤ p' → ∀ y, q - 1 ≤ y → y ≤ n → ((p' - 1, y) : Point) ∉ D) ∧
    (3 ≤ q → 2 ≤ p' → ∀ y, q - 2 ≤ y → y ≤ n → ((p' - 1, y) : Point) ∉ D)
  Q8 : 5 ≤ q → ∀ x, p' + 1 ≤ x → x ≤ m → ((x, q - 4) : Point) ∉ D
  Q9 : q = n - 1 → ∀ x, p' + 1 ≤ x → x ≤ p - 1 → ((x, n) : Point) ∉ D

/-- The conditions (P1) to (P9) of section 4.1, for a set that is `(p, q')-(p, q)`-regular. (P2), (P5)
and (P8) are corrected as `REPAIRS.md` says. -/
structure ColumnRegular (m n q' p q : ℤ) (D : Finset Point) : Prop where
  P1 : ∀ y, q' + 1 ≤ y → y ≤ q → ((p, y) : Point) ∈ D
  P2 : 2 ≤ p → q' + 1 ≤ q - 1 → ∀ y, q' + 1 ≤ y → y ≤ q - 1 → ((p - 1, y) : Point) ∉ D
  P3 : 2 ≤ p → q = n → ((p - 1, n) : Point) ∉ D
  P4 : 3 ≤ p → ∀ y, q' + 1 ≤ y → y ≤ q → ((p - 2, y) : Point) ∉ D
  P5 : 4 ≤ p → ∀ y, q' + 1 ≤ y → y ≤ n → ((p - 3, y) : Point) ∈ D
  P6 : (4 ≤ p → ∀ x, p - 3 ≤ x → x ≤ m → ((x, q') : Point) ∈ D) ∧
    (p = 2 → ∀ x, 1 ≤ x → x ≤ m → ((x, q') : Point) ∈ D)
  P7 : (2 ≤ p → 2 ≤ q' → ∀ x, p - 1 ≤ x → x ≤ m → ((x, q' - 1) : Point) ∉ D) ∧
    (3 ≤ p → 2 ≤ q' → ∀ x, p - 2 ≤ x → x ≤ m → ((x, q' - 1) : Point) ∉ D)
  P8 : 5 ≤ p → ∀ y, q' + 1 ≤ y → y ≤ n → ((p - 4, y) : Point) ∉ D
  P9 : p = m - 1 → ∀ y, q' + 1 ≤ y → y ≤ q - 1 → ((m, y) : Point) ∉ D

/-! ### Tools for boards of a fixed size -/

instance (p q : Point) : Decidable (NextTo p q) := by unfold NextTo; infer_instance

/-- The stones of `D` that are in `T` or next to a stone in `T`. -/
def grow (D T : Finset Point) : Finset Point := D.filter fun q => q ∈ T ∨ ∃ r ∈ T, NextTo r q

theorem reached_grow {c : Point} (k : ℕ) :
    ∀ q ∈ (grow D)^[k] {c}, Reached (· = c) D q := by
  induction k with
  | zero => intro q hq; exact .base (Finset.mem_singleton.1 hq)
  | succ k ih =>
    intro q hq
    rw [Function.iterate_succ_apply'] at hq
    obtain ⟨hD, h | ⟨r, hr, next⟩⟩ := Finset.mem_filter.1 hq
    · exact ih q h
    · exact (ih r hr).step next hD

/-- All points of the grid are covered. -/
def CoversAll (m n : ℤ) (D : Finset Point) : Prop :=
  ∀ p ∈ gridPoints m n, ∃ q ∈ D, q = p ∨ NextTo q p

instance : Decidable (CoversAll m n D) := by unfold CoversAll; infer_instance

theorem coversAll_iff : CoversAll m n D ↔ ∀ p, Rect 1 m n p → ∃ q ∈ D, q = p ∨ NextTo q p :=
  ⟨fun h p hp => h p (mem_gridPoints.2 hp), fun h p hp => h p (mem_gridPoints.1 hp)⟩

/-- A board is checked by following the paths from the stone `c`. -/
theorem connectedCover_of_grow (c : Point) (k : ℕ) (inside : D ⊆ gridPoints m n)
    (covers : CoversAll m n D) (hc : c ∈ D) (all : D ⊆ (grow D)^[k] {c}) : ConnectedCover m n D :=
  ⟨fun _ h => mem_gridPoints.1 (inside h), coversAll_iff.1 covers,
    connected_of_reached hc fun q hq => reached_grow k q (all hq)⟩

/-- A path that starts in `T` does not leave `T`, if no stone outside `T` is next to one in `T`. -/
theorem stays_in {T : Point → Prop} {c : Point} (hc : T c)
    (closed : ∀ r, T r → ∀ q ∈ D, NextTo r q → T q) : ∀ q, Reached (· = c) D q → T q := by
  intro q hq
  induction hq with
  | base e => exact e ▸ hc
  | step _ next hq ih => exact closed _ ih _ hq next

/-- A set is not connected if some of its stones, but not all, have no neighbours among the others. -/
theorem not_connectedCover (T : Finset Point) {c d : Point} (hc : c ∈ T) (cD : c ∈ D) (dD : d ∈ D)
    (hd : d ∉ T) (closed : ∀ r ∈ T, ∀ q ∈ D, NextTo r q → q ∈ T) : ¬ ConnectedCover m n D :=
  fun C => hd (stays_in (T := (· ∈ T)) hc closed d (C.connected c cD d dD))

/-- With as many stones as the formula says, a connected dominating set is an MCDS. -/
theorem isMCDS_of_card {m n : ℕ} (hm : 4 ≤ m) (hn : 4 ≤ n) (C : ConnectedCover m n D)
    (card : D.card = connectedDominationNumber m n) : IsMCDS m n D :=
  ⟨C, fun _ C' => card ▸ C'.lower_bound hm hn⟩

/-- Checks the conditions of `RowRegular` or `ColumnRegular` on a board of a fixed size, point by point. -/
macro "check_regular" : tactic => `(tactic| (constructor <;> decide +kernel))

/-! ### A step in the proof of lemma 4.12, case (c), figure 11 (19-1) -/

/-- The step of figure 11 (19-1): `(p+2, q-1)` and `(p+2, q-2)` are removed, and `(p+1, q)` and
`(p+3, q-2)` are added. -/
def step19_1 (p q : ℤ) (D : Finset Point) : Finset Point :=
  (D \ {(p + 2, q - 1), (p + 2, q - 2)}) ∪ {(p + 1, q), (p + 3, q - 2)}

/--
```
.#.....
.#.####
.###...
.#...#.
.#...#.
#######
.......
```
-/
def board_7_7 : Finset Point :=
  {(1, 2), (2, 2), (3, 2), (4, 2), (5, 2), (6, 2), (7, 2), (2, 3), (6, 3), (2, 4), (6, 4),
   (2, 5), (3, 5), (4, 5), (2, 6), (4, 6), (5, 6), (6, 6), (7, 6), (2, 7)}

/-- `board_7_7` is an MCDS, and it is `(2, 5)-(4, 5)`-regular. It is in the situation of figure 11 (19-1)
with `p = 4` and `q = 5`: `(p+1, q)`, `(p+2, q)`, `(p+1, q-2)` and `(p, q-1)` are empty, `(p+2, q-1)` and
`(p+2, q-2)` are stones, and `p + 3 ≤ m`. After the step no stone covers `(p+2, q-1)`, so the result is
not a dominating set.

This is a counterexample to the step, not to the lemma. -/
theorem counterexample_step19_1 :
    IsMCDS 7 7 board_7_7 ∧ RowRegular 7 7 2 4 5 board_7_7 ∧
    ((5, 5) ∉ board_7_7 ∧ (6, 5) ∉ board_7_7 ∧ (5, 3) ∉ board_7_7 ∧ (4, 4) ∉ board_7_7 ∧
      (6, 4) ∈ board_7_7 ∧ (6, 3) ∈ board_7_7) ∧
    ¬ ∃ q ∈ step19_1 4 5 board_7_7, q = (6, 4) ∨ NextTo q (6, 4) :=
  ⟨isMCDS_of_card (m := 7) (n := 7) (by omega) (by omega)
    (connectedCover_of_grow (2, 2) 12 (by decide +kernel) (by decide +kernel) (by decide +kernel)
      (by decide +kernel)) (by decide +kernel),
    by check_regular, by decide +kernel, by decide +kernel⟩

/-! ### Lemma 4.12 for `p' = 0` and `q = 5`, and the proof of lemma 4.13 -/

/--
```
###.
..#.
..#.
####
....
```
-/
def board_4_5 : Finset Point :=
  {(1, 2), (2, 2), (3, 2), (4, 2), (3, 3), (3, 4), (1, 5), (2, 5), (3, 5)}

theorem isMCDS_board_4_5 : IsMCDS 4 5 board_4_5 :=
  isMCDS_of_card (m := 4) (n := 5) (by omega) (by omega)
    (connectedCover_of_grow (1, 2) 8 (by decide +kernel) (by decide +kernel) (by decide +kernel)
      (by decide +kernel)) (by decide +kernel)

/-- A connected dominating set of the `4 × 5` grid that is `(0, 5)-(3, 5)`-regular has at least 10 stones:
the 4 in row 2, the 3 in row 5, and 3 more to connect these rows. -/
theorem ten_le_card (C : ConnectedCover 4 5 D) (r : RowRegular 4 5 0 3 5 D) : 10 ≤ D.card := by
  have row2 : ∀ x : ℤ, 1 ≤ x → x ≤ 4 → ((x, 2) : Point) ∈ D := fun x h1 h2 =>
    r.Q5 (by omega) x (by omega) h2
  have row3 : ∀ x : ℤ, 1 ≤ x → x ≤ 3 → ((x, 3) : Point) ∉ D := fun x h1 h2 =>
    r.Q4 (by omega) x (by omega) h2
  have row4 : ∀ x : ℤ, 1 ≤ x → x ≤ 2 → ((x, 4) : Point) ∉ D := fun x h1 h2 =>
    r.Q2 (by omega) (by omega) x (by omega) (by omega)
  have row5 : ∀ x : ℤ, 1 ≤ x → x ≤ 3 → ((x, 5) : Point) ∈ D := fun x h1 h2 =>
    r.Q1 x (by omega) h2
  have path := C.connected _ (row5 1 (by omega) (by omega)) _ (row2 1 (by omega) (by omega))
  -- the path from row 5 to row 2 goes through `(4, 3)` and `(4, 4)`
  have down : ((4, 4) : Point) ∈ D ∧ ((4, 3) : Point) ∈ D := by
    by_contra no
    have := stays_in (T := fun q => q ∈ D ∧ 4 ≤ q.2) ⟨row5 1 (by omega) (by omega), by simp⟩
      (fun ⟨x, y⟩ hr ⟨u, v⟩ hq next => by
        refine ⟨hq, ?_⟩
        by_contra low
        obtain ⟨hrD, hy⟩ := hr
        have iq := C.inside _ hq
        simp only [NextTo, Rect] at next iq low hy
        obtain ⟨rfl, rfl, rfl⟩ : x = u ∧ y = 4 ∧ v = 3 := by omega
        by_cases e : x ≤ 3
        · exact row3 x iq.1 e hq
        · obtain rfl : x = 4 := by omega
          exact no ⟨hrD, hq⟩) _ path
    simp at this
  -- and it leaves row 5 through `(3, 4)` or `(4, 5)`
  have leave : ((3, 4) : Point) ∈ D ∨ ((4, 5) : Point) ∈ D := by
    by_contra no
    push_neg at no
    have := stays_in (T := fun q => q.2 = 5 ∧ q.1 ≤ 3) ⟨rfl, by simp⟩
      (fun ⟨x, y⟩ hr ⟨u, v⟩ hq next => by
        by_contra out
        have iq := C.inside _ hq
        simp only [NextTo, Rect] at next iq out hr
        have : (u = 4 ∧ v = 5) ∨ (u = 3 ∧ v = 4) ∨ (v = 4 ∧ 1 ≤ u ∧ u ≤ 2) := by omega
        rcases this with ⟨rfl, rfl⟩ | ⟨rfl, rfl⟩ | ⟨rfl, h1, h2⟩
        · exact no.2 hq
        · exact no.1 hq
        · exact row4 u h1 h2 hq) _ path
    simp at this
  obtain ⟨z, hz, zD⟩ : ∃ z : Point, (z = (3, 4) ∨ z = (4, 5)) ∧ z ∈ D := by
    rcases leave with h | h
    · exact ⟨_, Or.inl rfl, h⟩
    · exact ⟨_, Or.inr rfl, h⟩
  have sub : ({z, (4, 4), (4, 3), (1, 2), (2, 2), (3, 2), (4, 2), (1, 5), (2, 5), (3, 5)} :
      Finset Point) ⊆ D := by
    intro q hq
    simp only [Finset.mem_insert, Finset.mem_singleton] at hq
    rcases hq with rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl
    · exact zD
    · exact down.1
    · exact down.2
    · exact row2 1 (by omega) (by omega)
    · exact row2 2 (by omega) (by omega)
    · exact row2 3 (by omega) (by omega)
    · exact row2 4 (by omega) (by omega)
    · exact row5 1 (by omega) (by omega)
    · exact row5 2 (by omega) (by omega)
    · exact row5 3 (by omega) (by omega)
  refine le_trans (le_of_eq ?_) (Finset.card_le_card sub)
  rcases hz with rfl | rfl <;> decide +kernel

/-- `board_4_5` is an MCDS, and it is `(0, 5)-(2, 5)`-regular. Lemma 4.12 (i) with `p' = 0`, `p = 2` and
`q = 5` says that there is also an MCDS that is `(0, 5)-(3, 5)`-regular. There is none.

This is a counterexample to lemma 4.12 (i) itself. `longer_row` in
`GridDomination/LongerRow.lean` has the cases that the routine uses. -/
theorem counterexample_row_5 :
    IsMCDS 4 5 board_4_5 ∧ RowRegular 4 5 0 2 5 board_4_5 ∧
    ¬ ∃ D, IsMCDS 4 5 D ∧ RowRegular 4 5 0 3 5 D := by
  refine ⟨isMCDS_board_4_5, by check_regular, ?_⟩
  rintro ⟨D, h, r⟩
  have h1 := ten_le_card h.1 r
  have h2 := h.2 _ isMCDS_board_4_5.1
  have h3 : board_4_5.card = 9 := by decide +kernel
  omega

/-- Without `(3, 3)` the stones of `board_4_5` still cover everything, but they are not connected.

This is a counterexample to a reason in the proof of lemma 4.12: that a stone of an MCDS can't exist if
everything is covered without it. -/
theorem counterexample_stone_for_connection :
    (3, 3) ∈ board_4_5 ∧ CoversAll 4 5 (board_4_5.erase (3, 3)) ∧
    ¬ ConnectedCover 4 5 (board_4_5.erase (3, 3)) :=
  ⟨by decide +kernel, by decide +kernel,
    not_connectedCover {(1, 2), (2, 2), (3, 2), (4, 2)} (c := (1, 2)) (d := (1, 5)) (by decide +kernel)
      (by decide +kernel) (by decide +kernel) (by decide +kernel) (by decide +kernel)⟩

/-- The situation of figure 12 (7) in the proof of lemma 4.13 exists: `board_4_5` is a
`(0, 2)-(4, 2)`-regular MCDS, and `(1, 3)`, `(2, 3)` and `(2, 4)` are empty.

This is a counterexample to a step in the proof, which says that these 3 points can't all be empty. Lemma
4.13 itself is true, see `lemma_4_13`. -/
theorem counterexample_figure_12_7 :
    IsMCDS 4 5 board_4_5 ∧ RowRegular 4 5 0 4 2 board_4_5 ∧
    (1, 3) ∉ board_4_5 ∧ (2, 3) ∉ board_4_5 ∧ (2, 4) ∉ board_4_5 :=
  ⟨isMCDS_board_4_5, by check_regular, by decide +kernel, by decide +kernel, by decide +kernel⟩

/-- **Lemma 4.13 is true**: every `(0, 2)-(m, 2)`-regular MCDS `D` can be `(2, 2)-(2, 3)`-regularized into
an MCDS `E`. The regular points, which are rows 1 and 2, stay the same.

The proof does not change `D` step by step. It uses theorem 1.1: the sets of section 3 of the paper
are MCDSs of this form. -/
theorem lemma_4_13 {m n : ℕ} (hm : 4 ≤ m) (hn : 4 ≤ n) (h : IsMCDS m n D) (r : RowRegular m n 0 m 2 D) :
    ∃ E, IsMCDS m n E ∧ ColumnRegular m n 2 2 3 E ∧ E.card = D.card ∧
      ∀ q : Point, q.2 ≤ 2 → (q ∈ E ↔ q ∈ D) := by
  obtain ⟨E, C, card, row2, row1, h23⟩ := exists_connectedCover (m := m) (n := n) (by omega) (by omega)
  have formula := formula_eq hm hn
  have lower := C.lower_bound hm hn
  have hE : IsMCDS m n E := isMCDS_of_card hm hn C (by omega)
  refine ⟨E, hE, ?_, le_antisymm (hE.2 _ h.1) (h.2 _ hE.1), ?_⟩
  · constructor
    · intro y h1 h2
      obtain rfl : y = 3 := by omega
      exact h23
    · intros; omega
    · intros; omega
    · intros; omega
    · intros; omega
    · exact ⟨by intros; omega, fun _ => row2⟩
    · exact ⟨fun _ _ x _ _ => row1 x, by intros; omega⟩
    · intros; omega
    · intros; omega
  · rintro ⟨x, y⟩ hy
    simp only at hy
    have low : ∀ {F : Finset Point}, ConnectedCover m n F →
        (∀ x : ℤ, 1 ≤ x → x ≤ m → ((x, 2) : Point) ∈ F) →
        (∀ x : ℤ, 1 ≤ x → x ≤ m → ((x, 1) : Point) ∉ F) →
        (((x, y) : Point) ∈ F ↔ 1 ≤ x ∧ x ≤ m ∧ y = 2) := by
      intro F CF two one
      constructor
      · intro hq
        have iq := CF.inside _ hq
        simp only [Rect] at iq
        by_cases e : y = 1
        · subst e; exact absurd hq (one x iq.1 iq.2.1)
        · omega
      · rintro ⟨h1, h2, rfl⟩
        exact two x h1 h2
    rw [low C row2 (fun x _ _ => row1 x), low h.1 (fun x h1 h2 => r.Q1 x (by omega) h2)]
    intro x h1 h2
    by_cases e : x = m
    · subst e; exact r.Q3 (by omega) rfl
    · exact r.Q2 (by omega) (by omega) x (by omega) (by omega)

/-! ### A reason in the proof of lemma 4.7, case (c) -/

/-- The points of the grid that no stone of `D` covers. -/
def uncovered (m n : ℤ) (D : Finset Point) : Finset Point :=
  (gridPoints m n).filter fun p => ¬ ∃ q ∈ D, q = p ∨ NextTo q p

/-- The regular stones at the end of the routine in the `5 × 5` grid: row 2 and column 2. -/
def regular_5_5 : Finset Point :=
  {(1, 2), (2, 2), (3, 2), (4, 2), (5, 2), (2, 3), (2, 4), (2, 5)}

/-- Case (c-1), `p' = m - 3` and `q' = n - 3`. The regular stones leave 4 points uncovered. The 2 stones
`(4, 4)` and `(4, 5)` cover them, but then the set is not connected. With the 3 stones `(4, 3)`, `(4, 4)`
and `(4, 5)` it is an MCDS, so 3 is the smallest number if the set must be connected.

This is a counterexample to the reason in the proof, that 3 stones are needed to cover the 4 points. The
numbers in the lemma are right, see `card_others`
in `GridDomination/LowerBound.lean`. -/
theorem counterexample_last_4_points :
    uncovered 5 5 regular_5_5 = {(4, 4), (5, 4), (4, 5), (5, 5)} ∧
    CoversAll 5 5 (regular_5_5 ∪ {(4, 4), (4, 5)}) ∧
    ¬ ConnectedCover 5 5 (regular_5_5 ∪ {(4, 4), (4, 5)}) ∧
    IsMCDS 5 5 (regular_5_5 ∪ {(4, 3), (4, 4), (4, 5)}) ∧
    ColumnRegular 5 5 2 2 5 (regular_5_5 ∪ {(4, 3), (4, 4), (4, 5)}) :=
  ⟨by decide +kernel, by decide +kernel,
    not_connectedCover {(4, 4), (4, 5)} (c := (4, 4)) (d := (1, 2)) (by decide +kernel)
      (by decide +kernel) (by decide +kernel) (by decide +kernel) (by decide +kernel),
    isMCDS_of_card (m := 5) (n := 5) (by omega) (by omega)
      (connectedCover_of_grow (2, 2) 8 (by decide +kernel) (by decide +kernel) (by decide +kernel)
        (by decide +kernel)) (by decide +kernel),
    by check_regular⟩

/-- The regular stones at the end of the routine in the `5 × 4` grid: row 2 and column 2. -/
def regular_5_4 : Finset Point :=
  {(1, 2), (2, 2), (3, 2), (4, 2), (5, 2), (2, 3), (2, 4)}

/-- Case (c-2), `p' = m - 3` and `q' = n - 2`. The regular stones leave 2 points uncovered. The stone
`(4, 4)` covers them, but then the set is not connected. With the 2 stones `(4, 3)` and `(4, 4)` it is
an MCDS. Case (c-3) is the mirror image.

This is a counterexample to the reason in the proof, that 2 stones are needed to cover the 2 points. -/
theorem counterexample_last_2_points :
    uncovered 5 4 regular_5_4 = {(4, 4), (5, 4)} ∧
    CoversAll 5 4 (regular_5_4 ∪ {(4, 4)}) ∧
    ¬ ConnectedCover 5 4 (regular_5_4 ∪ {(4, 4)}) ∧
    IsMCDS 5 4 (regular_5_4 ∪ {(4, 3), (4, 4)}) ∧
    ColumnRegular 5 4 2 2 4 (regular_5_4 ∪ {(4, 3), (4, 4)}) :=
  ⟨by decide +kernel, by decide +kernel,
    not_connectedCover {(4, 4)} (c := (4, 4)) (d := (1, 2)) (by decide +kernel)
      (by decide +kernel) (by decide +kernel) (by decide +kernel) (by decide +kernel),
    isMCDS_of_card (m := 5) (n := 4) (by omega) (by omega)
      (connectedCover_of_grow (2, 2) 8 (by decide +kernel) (by decide +kernel) (by decide +kernel)
        (by decide +kernel)) (by decide +kernel),
    by check_regular⟩

end GridDomination
