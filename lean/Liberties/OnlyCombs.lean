import Liberties.BestCombs
import Liberties.Bridges

/-!
# No other best group covers the board

Lemma 13 and 14 of COUNT_PROOF.md and how the parts are put together. The stones are one group that covers a
board of `3 * w` columns, and all bridges are as in `Liberties/Bridges.lean`.
-/

namespace Liberties

open Finset

variable {h n w : ℕ} {stones : Finset Point}

/-- Lemma 13: a tooth in column `c` between 2 bridges, in rows `p` and `q`. -/
lemma IsGroup.tooth_between (G : IsGroup h n stones) (hh : 4 ≤ h) {c p q : ℕ} (hc : 1 ≤ c)
    (at_left : ∀ i, (i, c - 1) ∈ stones ↔ i = p) (at_right : ∀ i, (i, c + 1) ∈ stones ↔ i = q)
    (far_p : ∀ i, 1 ≤ i → i ≤ h → i + 2 ≤ p ∨ p + 2 ≤ i → (i, c) ∈ stones)
    (far_q : ∀ i, 1 ≤ i → i ≤ h → i + 2 ≤ q ∨ q + 2 ≤ i → (i, c) ∈ stones) :
    h ≤ inColumn stones c + 1 ∧ (inColumn stones c + 1 = h →
      p = q ∧ (p = 2 ∨ p + 1 = h) ∧ ∀ i, (i, c) ∈ stones ↔ (1 ≤ i ∧ i ≤ h) ∧ ¬ EdgeNextToBar h p i) := by
  have on {i j : ℕ} (H : (i, j) ∈ stones) := mem_board.1 (G.on_board H)
  have hp := (on ((at_left p).2 rfl)).1
  have hq := (on ((at_right q).2 rfl)).1
  -- Where the group comes into the tooth and where it leaves it there is a stone
  have at_p : (p, c) ∈ stones := by
    obtain ⟨i, j, i', j', stone, stone', inside, outside, next⟩ :=
      G.exists_border (fun s => s.2 < c) ((at_left p).2 rfl) (by simp; omega) ((at_right q).2 rfl) (by simp)
    simp only [NextTo] at inside outside next
    obtain ⟨rfl, rfl, rfl⟩ : i' = i ∧ j = c - 1 ∧ j' = c := by omega
    exact (at_left i').1 stone ▸ stone'
  have at_q : (q, c) ∈ stones := by
    obtain ⟨i, j, i', j', stone, stone', inside, outside, next⟩ :=
      G.exists_border (fun s => s.2 ≤ c) ((at_left p).2 rfl) (by simp) ((at_right q).2 rfl) (by simp)
    simp only [NextTo] at inside outside next
    obtain ⟨rfl, rfl, rfl⟩ : i' = i ∧ j = c ∧ j' = c + 1 := by omega
    exact (at_right i').1 stone' ▸ stone
  -- An empty point is at the edge, and `p` and `q` are both the row next to it
  have gap (r : ℕ) (hr : 1 ≤ r ∧ r ≤ h) (empty : (r, c) ∉ stones) : p = q ∧ EdgeNextToBar h p r := by
    have near_p : ¬ (r + 2 ≤ p ∨ p + 2 ≤ r) := fun far => empty (far_p r hr.1 hr.2 far)
    have near_q : ¬ (r + 2 ≤ q ∨ q + 2 ≤ r) := fun far => empty (far_q r hr.1 hr.2 far)
    have ne_p : r ≠ p := by rintro rfl; exact empty at_p
    have ne_q : r ≠ q := by rintro rfl; exact empty at_q
    have same : p = q := by
      by_contra ne
      -- Then `r` is between `p` and `q`, and the group can't pass it
      obtain ⟨i, j, i', j', stone, stone', inside, outside, next⟩ :=
        G.exists_border (fun s => s.2 < c ∨ s.2 = c ∧ (s.1 < r ↔ p < r)) ((at_left p).2 rfl)
          (by simp; omega) ((at_right q).2 rfl) (by simp)
      have from_left : j + 1 = c → i = p := by
        rintro rfl
        exact (at_left i).1 (by simpa using stone)
      have to_right : j' = c + 1 → i' = q := by
        rintro rfl
        exact (at_right i').1 stone'
      have not_r : j = c → i ≠ r := by rintro rfl rfl; exact empty stone
      have not_r' : j' = c → i' ≠ r := by rintro rfl rfl; exact empty stone'
      simp only [NextTo] at inside outside next
      omega
    subst same
    refine ⟨rfl, ?_⟩
    by_contra inner
    unfold EdgeNextToBar at inner
    -- The stones at the other side of `r` are not connected to the rest
    obtain ⟨d, hd, far⟩ : ∃ d, (1 ≤ d ∧ d ≤ h) ∧ (p < r ∧ d = r + 1 ∨ r < p ∧ d + 1 = r) := by
      by_cases p < r
      · exact ⟨r + 1, by omega⟩
      · exact ⟨r - 1, by omega⟩
    obtain ⟨i, j, i', j', stone, stone', inside, outside, next⟩ :=
      G.exists_border (fun s => s.2 = c ∧ (p < r ∧ r < s.1 ∨ r < p ∧ s.1 < r))
        (far_p d hd.1 hd.2 (by omega)) (by simp; omega) at_p (by simp; omega)
    have to_left : j' + 1 = c → i' = p := by
      rintro rfl
      exact (at_left i').1 (by simpa using stone')
    have to_right : j' = c + 1 → i' = p := by
      rintro rfl
      exact (at_right i').1 stone'
    have not_r : j' = c → i' ≠ r := by rintro rfl rfl; exact empty stone'
    simp only [NextTo] at inside outside next
    omega
  by_cases full : ∀ i, 1 ≤ i → i ≤ h → (i, c) ∈ stones
  · have := card_le_inColumn (rows := Icc 1 h) fun i hi =>
      full i (mem_Icc.1 hi).1 (mem_Icc.1 hi).2
    rw [Nat.card_Icc] at this
    exact ⟨by omega, by omega⟩
  push_neg at full
  obtain ⟨r, h1, hr, empty⟩ := full
  obtain ⟨same, edge⟩ := gap r ⟨h1, hr⟩ empty
  have only (i : ℕ) : (i, c) ∈ stones ↔ (1 ≤ i ∧ i ≤ h) ∧ ¬ EdgeNextToBar h p i := by
    unfold EdgeNextToBar at *
    constructor
    · refine fun stone => ⟨(on stone).1, fun H => ?_⟩
      obtain rfl : i = r := by omega
      exact empty stone
    · rintro ⟨hi, H⟩
      by_contra out
      exact H (gap i hi out).2
  have := card_le_inColumn (j := c) (stones := stones) (rows := (Icc 1 h).erase r) fun i hi => by
    have := mem_Icc.1 (mem_erase.1 hi).2
    have := (mem_erase.1 hi).1
    refine (only i).2 ⟨by omega, ?_⟩
    unfold EdgeNextToBar at *
    omega
  rw [card_erase_of_mem (mem_Icc.2 ⟨h1, hr⟩), Nat.card_Icc] at this
  refine ⟨by omega, fun _ => ⟨same, ?_, only⟩⟩
  unfold EdgeNextToBar at edge
  omega

/-- The way around an empty point that is not at the edge needs 3 stones. The empty point is in column
`inner` and row `r`, between 2 stones in rows `d` and `p`. Only row `p` has a stone at the other
side of column `inner`. -/
lemma IsGroup.way_around (G : IsGroup h n stones) {outer inner bridge p r d : ℕ}
    (columns : outer = 1 ∧ inner = 2 ∧ bridge = 3 ∧ 3 ≤ n ∨
      outer = n ∧ inner + 1 = n ∧ bridge + 2 = n ∧ 1 ≤ bridge)
    (only_p : ∀ i, (i, bridge) ∈ stones → i = p) (at_p : (p, inner) ∈ stones)
    (beyond : r = p + 1 ∧ d = p + 2 ∨ p = r + 1 ∧ p = d + 2) (empty : (r, inner) ∉ stones)
    (at_d : (d, inner) ∈ stones) :
    (d, outer) ∈ stones ∧ (r, outer) ∈ stones ∧ (p, outer) ∈ stones := by
  -- Where a step leaves an area in these 2 columns, it does not go to column `bridge`
  have leave (area : ℕ → Prop) (inside : area d) (outside : ¬ area p) : ∃ i j i' j',
      (i, j) ∈ stones ∧ (i', j') ∈ stones ∧ area i ∧ ¬ area i' ∧ j' = j ∧
        (i + 1 = i' ∨ i' + 1 = i) ∧ (j = outer ∨ j = inner) := by
    obtain ⟨i, j, i', j', stone, stone', H, H', next⟩ :=
      G.exists_border (fun s => (s.2 = outer ∨ s.2 = inner) ∧ area s.1) at_d ⟨.inr rfl, inside⟩ at_p
        (fun H => outside H.2)
    have on := (mem_board.1 (G.on_board stone')).2
    simp only [NextTo] at H H' next on
    rcases next with ⟨rfl, next⟩ | ⟨rfl, next⟩
    rotate_left
    · exact ⟨i, j, i', j, stone, stone', H.2, fun K => H' ⟨H.1, K⟩, rfl, next, H.1⟩
    · have : ¬ (j' = outer ∨ j' = inner) := fun K => H' ⟨K, H.2⟩
      have : j' = bridge := by omega
      exact absurd (only_p i (this ▸ stone') ▸ H.2) outside
  obtain ⟨i, j, i', j', stone, stone', H, H', same, next, column⟩ :=
    leave (fun i => p < r ∧ r < i ∨ r < p ∧ i < r) (by omega) (by omega)
  obtain ⟨ei, ei'⟩ : i = d ∧ i' = r := by omega
  rw [ei] at stone
  rw [same, ei'] at stone'
  have ej : j = outer := column.resolve_right fun e => empty (e ▸ stone')
  rw [ej] at stone stone'
  refine ⟨stone, stone', ?_⟩
  obtain ⟨a, b, a', b', stone2, stone2', H, H', same, next, column⟩ :=
    leave (fun i => p < r ∧ p < i ∨ r < p ∧ i < p) (by omega) (by omega)
  obtain ⟨ea, ea'⟩ : a = r ∧ a' = p := by omega
  rw [ea] at stone2
  rw [same, ea'] at stone2'
  have eb : b = outer := column.resolve_right fun e => empty (e ▸ stone2)
  rwa [eb] at stone2'

/-- Lemma 14: the 2 columns at the left or the right edge of the board. Column `outer` is at the edge,
column `inner` is next to it, and after that comes column `bridge`, which has one stone, in row `p`. -/
lemma IsGroup.edge_columns (G : IsGroup h n stones) (C : Covers h n stones) (hh : 4 ≤ h)
    {outer inner bridge p : ℕ}
    (columns : outer = 1 ∧ inner = 2 ∧ bridge = 3 ∧ 3 ≤ n ∨
      outer = n ∧ inner + 1 = n ∧ bridge + 2 = n ∧ 1 ≤ bridge)
    (only_p : ∀ i, (i, bridge) ∈ stones ↔ i = p)
    (far : ∀ i, 1 ≤ i → i ≤ h → i + 2 ≤ p ∨ p + 2 ≤ i → (i, inner) ∈ stones) :
    h ≤ inColumn stones outer + inColumn stones inner ∧
      (inColumn stones outer + inColumn stones inner = h →
        (∀ i, (i, outer) ∉ stones) ∧ (∀ i, (i, inner) ∈ stones ↔ 1 ≤ i ∧ i ≤ h) ∨
        (p = 2 ∨ p + 1 = h) ∧ (∀ i, (i, outer) ∈ stones ↔ i = p) ∧
          ∀ i, (i, inner) ∈ stones ↔ (1 ≤ i ∧ i ≤ h) ∧ ¬ EdgeNextToBar h p i) := by
  have on {i j : ℕ} (H : (i, j) ∈ stones) := mem_board.1 (G.on_board H)
  have hp := (on ((only_p p).2 rfl)).1
  have bridge_p {i : ℕ} (H : (i, bridge) ∈ stones) : i = p := (only_p i).1 H
  -- There is a far stone in column `inner`, and it is connected to the one in column `bridge`
  have at_p : (p, inner) ∈ stones := by
    obtain ⟨r, hr, hr'⟩ : ∃ r, (1 ≤ r ∧ r ≤ h) ∧ (r + 2 ≤ p ∨ p + 2 ≤ r) := by
      by_cases p ≤ 2
      · exact ⟨h, by omega⟩
      · exact ⟨1, by omega⟩
    obtain ⟨i, j, i', j', stone, stone', inside, outside, next⟩ :=
      G.exists_border (fun s => s.2 = outer ∨ s.2 = inner) (far r hr.1 hr.2 hr') (by simp)
        ((only_p p).2 rfl) (by simp; omega)
    have := on stone'
    simp only [NextTo] at inside outside next
    obtain ⟨rfl, rfl, rfl⟩ : i' = i ∧ j = inner ∧ j' = bridge := by omega
    exact bridge_p stone' ▸ stone
  have near {r : ℕ} (hr : 1 ≤ r ∧ r ≤ h) (empty : (r, inner) ∉ stones) : r = p + 1 ∨ p = r + 1 := by
    have : r ≠ p := by rintro rfl; exact empty at_p
    have : ¬ (r + 2 ≤ p ∨ p + 2 ≤ r) := fun H => empty (far r hr.1 hr.2 H)
    omega
  have around {r d : ℕ} (hd : 1 ≤ d ∧ d ≤ h)
      (beyond : r = p + 1 ∧ d = p + 2 ∨ p = r + 1 ∧ p = d + 2) (empty : (r, inner) ∉ stones) :=
    G.way_around columns (fun i => (only_p i).1) at_p beyond empty (far d hd.1 hd.2 (by omega))
  by_cases full : ∀ i, 1 ≤ i → i ≤ h → (i, inner) ∈ stones
  · have := card_le_inColumn (rows := Icc 1 h) fun i hi =>
      full i (mem_Icc.1 hi).1 (mem_Icc.1 hi).2
    rw [Nat.card_Icc] at this
    refine ⟨by omega, fun e => .inl ⟨fun i stone => ?_, fun i => ⟨fun H => (on H).1, fun H =>
      full i H.1 H.2⟩⟩⟩
    have := card_le_inColumn (j := outer) (stones := stones) (rows := {i}) fun k hk => by
      obtain rfl := mem_singleton.1 hk
      exact stone
    rw [card_singleton] at this
    omega
  push_neg at full
  by_cases inside : ∃ r d, ((1 ≤ r ∧ r ≤ h) ∧ 1 ≤ d ∧ d ≤ h) ∧
      (r = p + 1 ∧ d = p + 2 ∨ p = r + 1 ∧ p = d + 2) ∧ (r, inner) ∉ stones
  · -- 3 stones more and at most 2 less
    obtain ⟨r, d, ⟨hr, hd⟩, beyond, empty⟩ := inside
    obtain ⟨at_d, at_r, outer_p⟩ := around hd beyond empty
    have three := card_le_inColumn (j := outer) (stones := stones) (rows := {d, r, p})
      fun i hi => by
        simp only [mem_insert, mem_singleton] at hi
        rcases hi with rfl | rfl | rfl
        · exact at_d
        · exact at_r
        · exact outer_p
    rw [card_eq_three.2 ⟨d, r, p, by omega, by omega, by omega, rfl⟩] at three
    have rest := card_le_inColumn (j := inner) (stones := stones)
      (rows := Icc 1 h \ {p - 1, p + 1}) fun i hi => by
        simp only [mem_sdiff, mem_Icc, mem_insert, mem_singleton] at hi
        by_contra out
        have := near hi.1 out
        omega
    have := le_card_sdiff ({p - 1, p + 1} : Finset ℕ) (Icc 1 h)
    have := card_le_two (a := p - 1) (b := p + 1)
    rw [Nat.card_Icc] at *
    exact ⟨by omega, by omega⟩
  -- The only empty point is at the edge
  obtain ⟨r, h1, hr, empty⟩ := full
  have at_edge {i : ℕ} (hi : 1 ≤ i ∧ i ≤ h) (out : (i, inner) ∉ stones) : EdgeNextToBar h p i := by
    by_contra not_edge
    unfold EdgeNextToBar at not_edge
    have := near hi out
    refine inside ?_
    by_cases bottom : i = p + 1
    · exact ⟨i, i + 1, by omega, by omega, out⟩
    · exact ⟨i, i - 1, by omega, by omega, out⟩
  have edge := at_edge ⟨h1, hr⟩ empty
  have only (i : ℕ) : (i, inner) ∈ stones ↔ (1 ≤ i ∧ i ≤ h) ∧ ¬ EdgeNextToBar h p i := by
    constructor
    · refine fun stone => ⟨(on stone).1, fun H => ?_⟩
      obtain rfl : i = r := by unfold EdgeNextToBar at *; omega
      exact empty stone
    · rintro ⟨hi, H⟩
      by_contra out
      exact H (at_edge hi out)
  unfold EdgeNextToBar at edge
  -- The corner point of the board needs a stone in column `outer` and row `p`
  have outer_p : (p, outer) ∈ stones := by
    by_cases corner : (r, outer) ∈ stones
    · obtain ⟨i, j, i', j', stone, stone', inside, outside, next⟩ :=
        G.exists_border (fun s => s = (r, outer)) corner rfl at_p (by simp; omega)
      have := on stone'
      have not_r : j' = inner → i' ≠ r := by rintro rfl rfl; exact empty stone'
      simp only [NextTo, Prod.mk.injEq] at inside outside next
      obtain ⟨rfl, rfl⟩ : j' = outer ∧ i' = p := by omega
      exact stone'
    · obtain ⟨⟨i, j⟩, stone, next⟩ := C (r, outer) (mem_board.2 (by simp; omega)) corner
      have := on stone
      have not_r : j = inner → i ≠ r := by rintro rfl rfl; exact empty stone
      simp only [NextTo] at next
      obtain ⟨rfl, rfl⟩ : j = outer ∧ i = p := by omega
      exact stone
  have rest := card_le_inColumn (j := inner) (stones := stones) (rows := (Icc 1 h).erase r)
    fun i hi => by
      have := mem_Icc.1 (mem_erase.1 hi).2
      have := (mem_erase.1 hi).1
      refine (only i).2 ⟨by omega, ?_⟩
      unfold EdgeNextToBar
      omega
  rw [card_erase_of_mem (mem_Icc.2 ⟨h1, hr⟩), Nat.card_Icc] at rest
  have one := card_le_inColumn (j := outer) (stones := stones) (rows := {p}) fun k hk => by
    obtain rfl := mem_singleton.1 hk
    exact outer_p
  rw [card_singleton] at one
  refine ⟨by omega, fun e => .inr ⟨by omega, fun i => ⟨fun stone => ?_, fun e => e ▸ outer_p⟩, only⟩⟩
  by_contra ne
  have := card_le_inColumn (j := outer) (stones := stones) (rows := {i, p}) fun k hk => by
    rcases mem_insert.1 hk with rfl | hk
    · exact stone
    · obtain rfl := mem_singleton.1 hk
      exact outer_p
  rw [card_pair ne] at this
  omega

/-- If the group has the lowest number of stones, and exactly 2 corners are touched in each of the columns
3, 6, ... of the corners, it is one of the combs. -/
theorem IsGroup.eq_bestComb (G : IsGroup h (3 * w) stones) (C : Covers h (3 * w) stones) (hw : 2 ≤ w)
    (hh : 4 ≤ h) (lowest : #stones = (h + 1) * w) (two_touched : TwoTouched h w stones) :
    ∃ p left right, IsChoice h w 2 p left right ∧ stones = bestComb h w p left right := by
  have on {i j : ℕ} (H : (i, j) ∈ stones) := mem_board.1 (G.on_board H)
  have bridges (k : ℕ) : ∃ g, 0 < k → k < w → IsBridge h stones k g := by
    by_cases H : 0 < k ∧ k < w
    · obtain ⟨g, hg⟩ := G.exists_bridge C hh two_touched H.1 H.2
      exact ⟨g, fun _ _ => hg⟩
    · exact ⟨0, fun h1 h2 => absurd ⟨h1, h2⟩ H⟩
  choose g bridge using bridges
  have one {j r : ℕ} (hr : 1 ≤ r ∧ r ≤ h) (only : ∀ i, (i, j) ∈ stones ↔ i = r) :
      inColumn stones j = 1 := by
    refine (inColumn_le_one fun i => (only i).1).antisymm ?_
    have := card_le_inColumn (j := j) (stones := stones) (rows := {r}) fun k hk => by
      obtain rfl := mem_singleton.1 hk
      exact (only k).2 rfl
    rwa [card_singleton] at this
  have bridge_left (k : ℕ) (pos : 0 < k) (lt : k < w) : inColumn stones (3 * k) = 1 :=
    one (bridge k pos lt).on_board (bridge k pos lt).at_left
  have bridge_right (k : ℕ) (pos : 0 < k) (lt : k < w) : inColumn stones (3 * k + 1) = 1 :=
    one (bridge k pos lt).on_board (bridge k pos lt).at_right
  have first := bridge 1 (by omega) (by omega)
  have last := bridge (w - 1) (by omega) (by omega)
  have left := G.edge_columns C hh (outer := 1) (inner := 2) (bridge := 3) (.inl ⟨rfl, rfl, rfl, by omega⟩)
    first.at_left (fun i h1 hi far => first.far_left i 2 (by omega) h1 hi far)
  have right := G.edge_columns C hh (outer := 3 * w) (inner := 3 * (w - 1) + 2)
    (bridge := 3 * (w - 1) + 1) (.inr ⟨rfl, by omega, by omega, by omega⟩) last.at_right last.far_right
  have middle (k : ℕ) (pos : 0 < k) (lt : k + 1 < w) :=
    G.tooth_between hh (c := 3 * k + 2) (p := g k) (q := g (k + 1)) (by omega)
      (bridge k pos (by omega)).at_right (bridge (k + 1) (by omega) lt).at_left
      (bridge k pos (by omega)).far_right
      (fun i h1 hi far => (bridge (k + 1) (by omega) lt).far_left i _ (by omega) h1 hi far)
  -- Each 3 columns have at least `h + 1` stones, so they have exactly that many
  have at_least (k : ℕ) (hk : k ∈ range w) : h + 1 ≤ inThreeColumns stones k := by
    have hk := mem_range.1 hk
    unfold inThreeColumns
    by_cases k0 : k = 0
    · subst k0
      have := bridge_left 1 (by omega) (by omega)
      have := left.1
      simp only [Nat.mul_zero, Nat.zero_add, Nat.mul_one] at *
      omega
    by_cases kw : k = w - 1
    · subst kw
      have := bridge_right (w - 1) (by omega) (by omega)
      have := right.1
      rw [show 3 * (w - 1) + 3 = 3 * w by omega]
      omega
    · have := bridge_right k (by omega) hk
      have := bridge_left (k + 1) (by omega) (by omega)
      have := (middle k (by omega) (by omega)).1
      rw [show 3 * k + 3 = 3 * (k + 1) by omega]
      omega
  have exactly (k : ℕ) (hk : k < w) : inThreeColumns stones k = h + 1 := by
    have total : ∑ k ∈ range w, (h + 1) = ∑ k ∈ range w, inThreeColumns stones k := by
      rw [← card_eq_sum_inThreeColumns G, lowest, sum_const_nat (fun _ _ => rfl), card_range,
        Nat.mul_comm]
    exact ((sum_eq_sum_iff_of_le at_least).1 total k (mem_range.2 hk)).symm
  have left := left.2 (by
    have := exactly 0 (by omega)
    have := bridge_left 1 (by omega) (by omega)
    unfold inThreeColumns at *
    simp only [Nat.mul_zero, Nat.zero_add, Nat.mul_one] at *
    omega)
  have right := right.2 (by
    have := exactly (w - 1) (by omega)
    have := bridge_right (w - 1) (by omega) (by omega)
    unfold inThreeColumns at *
    rw [show 3 * (w - 1) + 3 = 3 * w by omega] at *
    omega)
  have middle (k : ℕ) (pos : 0 < k) (lt : k + 1 < w) := (middle k pos lt).2 (by
    have := exactly k (by omega)
    have := bridge_right k (by omega) (by omega)
    have := bridge_left (k + 1) (by omega) (by omega)
    unfold inThreeColumns at *
    rw [show 3 * k + 3 = 3 * (k + 1) by omega] at *
    omega)
  -- All bridge stones are in the same row
  have same (k : ℕ) (pos : 0 < k) (lt : k < w) : g k = g 1 := by
    induction k with
    | zero => omega
    | succ k ih =>
      by_cases k0 : k = 0
      · rw [k0]
      · rw [← (middle k (by omega) lt).1, ih (by omega) (by omega)]
  obtain ⟨p, hp⟩ : ∃ p, p = g 1 := ⟨_, rfl⟩
  rw [same (w - 1) (by omega) (by omega), ← hp] at right
  rw [← hp] at left first
  have at_left (k : ℕ) (pos : 0 < k) (lt : k < w) (i : ℕ) : (i, 3 * k) ∈ stones ↔ i = p := by
    rw [hp, ← same k pos lt]; exact (bridge k pos lt).at_left i
  have at_right (k : ℕ) (pos : 0 < k) (lt : k < w) (i : ℕ) : (i, 3 * k + 1) ∈ stones ↔ i = p := by
    rw [hp, ← same k pos lt]; exact (bridge k pos lt).at_right i
  have teeth (k : ℕ) (pos : 0 < k) (lt : k + 1 < w) (i : ℕ) :
      (i, 3 * k + 2) ∈ stones ↔ (1 ≤ i ∧ i ≤ h) ∧ ¬ EdgeNextToBar h p i := by
    rw [hp, ← same k pos (by omega)]; exact (middle k pos lt).2.2 i
  have wide (lt : 2 < w) : p = 2 ∨ p + 1 = h := by
    rw [hp]; exact (middle 1 (by omega) lt).2.1
  clear middle same bridge bridge_left bridge_right at_least exactly last one
  have hp := first.on_board
  clear first
  have choice {column_outer column_inner : ℕ}
      (H : (∀ i, (i, column_outer) ∉ stones) ∧ (∀ i, (i, column_inner) ∈ stones ↔ 1 ≤ i ∧ i ≤ h) ∨
        (p = 2 ∨ p + 1 = h) ∧ (∀ i, (i, column_outer) ∈ stones ↔ i = p) ∧
          ∀ i, (i, column_inner) ∈ stones ↔ (1 ≤ i ∧ i ≤ h) ∧ ¬ EdgeNextToBar h p i) :
      ∃ extra < 2, (¬ (p = 2 ∨ p + 1 = h) → extra = 0) ∧
        (∀ i, (i, column_outer) ∈ stones ↔ i = p ∧ extra = 1) ∧
          ∀ i, (i, column_inner) ∈ stones ↔ (1 ≤ i ∧ i ≤ h) ∧ (EdgeNextToBar h p i → extra = 0) := by
    rcases H with ⟨outer, inner⟩ | ⟨edge, outer, inner⟩
    · exact ⟨0, by omega, by simp, by simpa using outer, by simpa using inner⟩
    · exact ⟨1, by omega, by tauto, by simpa using outer, by simpa using inner⟩
  obtain ⟨l, l_lt, l_edge, column_1, column_2⟩ := choice left
  obtain ⟨r, r_lt, r_edge, column_last, column_before⟩ := choice right
  have I : IsChoice h w 2 p l r := ⟨hp, wide, l_lt, r_lt, fun H => ⟨l_edge H, r_edge H⟩⟩
  refine ⟨p, l, r, I, ?_⟩
  ext ⟨i, j⟩
  rw [I.mem hw hh]
  by_cases out : 1 ≤ j ∧ j ≤ 3 * w
  swap
  · refine iff_of_false (fun H => out (on H).2) ?_
    unfold InBestComb; omega
  obtain ⟨k, hk, e⟩ : ∃ k, k < w ∧ (j = 3 * k + 1 ∨ j = 3 * k + 2 ∨ j = 3 * k + 3) :=
    ⟨(j - 1) / 3, by omega, by omega⟩
  have at_right := at_right k
  have at_left := at_left (k + 1)
  have teeth := teeth k
  unfold InBestComb EdgeNextToBar at *
  rcases e with rfl | rfl | rfl
  · by_cases k0 : k = 0
    · subst k0; rw [show 3 * 0 + 1 = 1 from rfl, column_1]; omega
    · rw [at_right (by omega) hk]; omega
  · by_cases k0 : k = 0
    · subst k0; rw [show 3 * 0 + 2 = 2 from rfl, column_2]; omega
    by_cases kw : k = w - 1
    · subst kw; rw [column_before]; omega
    · rw [teeth (by omega) (by omega)]; omega
  · by_cases kw : k = w - 1
    · rw [show 3 * k + 3 = 3 * w by omega, column_last]; omega
    · rw [show 3 * k + 3 = 3 * (k + 1) by omega, at_left (by omega) (by omega)]; omega

end Liberties
