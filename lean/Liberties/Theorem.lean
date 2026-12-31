import Liberties.LowestStones
import Liberties.SmallBoards

/-!
# The highest number of liberties of one group

The theorem of PROOF.md. The definitions that it uses are in `Liberties/Definitions.lean`.
-/

namespace Liberties

open Finset

variable {h n : ℕ} {stones : Finset Point}

/-! ### The formula without a division -/

lemma formula_swap (h n : ℕ) : formula h n = formula n h := by
  have : 2 * h * n = 2 * n * h := by ring
  unfold formula
  rw [min_comm, max_comm, this]
  split_ifs <;> first | rfl | omega

lemma formula_two_more {w : ℕ} (h4 : 4 ≤ h) (n4 : 4 ≤ n) (hh : h % 3 ≠ 0) (hn : n = 3 * w + 2) :
    formula h n + w = 2 * (h * w) + h := by
  have e : 2 * h * n = 6 * (h * w) + 4 * h := by subst hn; ring
  have one_le : 1 ≤ h := by omega
  have := Nat.le_mul_of_pos_left w one_le
  unfold formula
  rw [if_neg (by omega), if_neg (by omega), if_neg hh, if_neg (by omega), if_neg (by omega), e]
  omega

lemma formula_multiple {w : ℕ} (h4 : 4 ≤ h) (n4 : 4 ≤ n) (hn : n = 3 * w) (H : h % 3 ≠ 0 ∨ n ≤ h) :
    formula h n + w = 2 * (h * w) := by
  have e : n * (2 * h - 1) = 3 * (2 * (h * w) - w) := by
    obtain ⟨k, rfl⟩ := Nat.exists_eq_add_of_le (show 1 ≤ h by omega)
    rw [show 2 * (1 + k) - 1 = 2 * k + 1 by omega,
      show 2 * ((1 + k) * w) - w = 2 * (k * w) + w by rw [Nat.add_mul]; omega, hn]
    ring
  have one_le : 1 ≤ h := by omega
  have := Nat.le_mul_of_pos_left w one_le
  have value : formula h n = n * (2 * h - 1) / 3 := by
    unfold formula
    by_cases hh : h % 3 = 0
    · have le : n ≤ h := by tauto
      rw [if_neg (by omega), if_pos (by omega), min_eq_right le, max_eq_left le]
    · rw [if_neg (by omega), if_neg (by omega), if_neg hh, if_pos (by omega)]
  rw [value, e]
  omega

lemma formula_both_one_more {v w : ℕ} (h4 : 4 ≤ h) (n4 : 4 ≤ n) (hh : h = 3 * v + 1) (hn : n = 3 * w + 1) :
    formula h n = 6 * (v * w) + v + w + 1 := by
  have e : 2 * h * n = 18 * (v * w) + 6 * v + 6 * w + 2 := by subst hh hn; ring
  unfold formula
  rw [if_neg (by omega), if_neg (by omega), if_neg (by omega), if_neg (by omega), if_pos (by omega), e]
  omega

/-- After swapping the sides if needed, every board has one of these sides. -/
lemma sides (h n : ℕ) (P : ℕ → ℕ → Prop) (swap : P n h → P h n)
    (two_more : ∀ h n, h % 3 ≠ 0 → n % 3 = 2 → P h n)
    (one_multiple : ∀ h n, h % 3 ≠ 0 → n % 3 = 0 → P h n)
    (both_one_more : ∀ h n, h % 3 = 1 → n % 3 = 1 → P h n)
    (both_multiple : ∀ h n, h % 3 = 0 → n % 3 = 0 → h ≤ n → P h n) : P h n := by
  have hh : h % 3 = 0 ∨ h % 3 = 1 ∨ h % 3 = 2 := by omega
  have hn : n % 3 = 0 ∨ n % 3 = 1 ∨ n % 3 = 2 := by omega
  rcases hn with n0 | n1 | n2
  · by_cases h0 : h % 3 = 0
    · rcases le_total h n with le | le
      · exact both_multiple h n h0 n0 le
      · exact swap (both_multiple n h n0 h0 le)
    · exact one_multiple h n h0 n0
  · rcases hh with h0 | h1 | h2
    · exact swap (one_multiple n h (by omega) h0)
    · exact both_one_more h n h1 n1
    · exact swap (two_more n h (by omega) h2)
  · by_cases h0 : h % 3 = 0
    · exact swap (one_multiple n h (by omega) h0)
    · exact two_more h n h0 n2

/-- On a board with both sides at least 4, a group that covers the board has at most as many liberties as
the formula. -/
lemma large_le_formula (hh : 4 ≤ h) (hn : 4 ≤ n) : ∀ stones, IsGroup h n stones →
    Covers h n stones → #(liberties h n stones) ≤ formula h n := by
  revert hh hn
  refine sides h n (fun h n => 4 ≤ h → 4 ≤ n → ∀ stones, IsGroup h n stones → Covers h n stones →
    #(liberties h n stones) ≤ formula h n) ?_ ?_ ?_ ?_ ?_
  · intro swapped hh hn stones G C
    rw [formula_swap, ← card_liberties_mirror]
    exact swapped hn hh _ G.mirror C.mirror
  · intro h n h3 n3 hh hn stones G C
    obtain ⟨w, hw⟩ : ∃ w, n = 3 * w + 2 := ⟨n / 3, by omega⟩
    have lowest := G.stones_two_more C h3 hw
    have value := formula_two_more hh hn h3 hw
    have total := card_liberties G C
    subst hw
    nlinarith
  · intro h n h3 n3 hh hn stones G C
    obtain ⟨w, hw⟩ : ∃ w, n = 3 * w := ⟨n / 3, by omega⟩
    have lowest := G.stones_one_multiple C h3 hw (by omega)
    have value := formula_multiple hh hn hw (.inl h3)
    have total := card_liberties G C
    subst hw
    nlinarith
  · intro h n h3 n3 hh hn stones G C
    obtain ⟨v, hv⟩ : ∃ v, h = 3 * v + 1 := ⟨h / 3, by omega⟩
    obtain ⟨w, hw⟩ : ∃ w, n = 3 * w + 1 := ⟨n / 3, by omega⟩
    have lowest := G.stones_both_one_more C hv hw
    have value := formula_both_one_more hh hn hv hw
    have total := card_liberties G C
    subst hv hw
    nlinarith
  · intro h n h3 n3 le hh hn stones G C
    obtain ⟨v, hv⟩ : ∃ v, h = 3 * v := ⟨h / 3, by omega⟩
    obtain ⟨w, hw⟩ : ∃ w, n = 3 * w := ⟨n / 3, by omega⟩
    have lowest := G.stones_both_multiple C hv hw (by omega) (by omega)
    have value := formula_multiple hn hh hv (.inr le)
    rw [formula_swap] at value
    have total := card_liberties G C
    subst hv hw
    nlinarith

/-- On a board with both sides at least 4, some group has at least as many liberties as the formula. -/
lemma large_exists (hh : 4 ≤ h) (hn : 4 ≤ n) :
    ∃ stones, IsGroup h n stones ∧ formula h n ≤ #(liberties h n stones) := by
  revert hh hn
  refine sides h n (fun h n => 4 ≤ h → 4 ≤ n →
    ∃ stones, IsGroup h n stones ∧ formula h n ≤ #(liberties h n stones)) ?_ ?_ ?_ ?_ ?_
  · intro swapped hh hn
    obtain ⟨stones, G, le⟩ := swapped hn hh
    exact ⟨mirror stones, G.mirror, by rwa [formula_swap, card_liberties_mirror]⟩
  · intro h n h3 n3 hh hn
    obtain ⟨w, rfl⟩ : ∃ w, n = 3 * w + 2 := ⟨n / 3, by omega⟩
    obtain ⟨stones, G, le⟩ := comb_two_more hh (w := w) (by omega)
    have := formula_two_more hh hn h3 rfl (w := w)
    exact ⟨stones, G, by omega⟩
  · intro h n h3 n3 hh hn
    obtain ⟨w, rfl⟩ : ∃ w, n = 3 * w := ⟨n / 3, by omega⟩
    obtain ⟨stones, G, le⟩ := comb_multiple hh (w := w) (by omega)
    have := formula_multiple hh hn rfl (.inl h3) (w := w)
    exact ⟨stones, G, by omega⟩
  · intro h n h3 n3 hh hn
    obtain ⟨v, rfl⟩ : ∃ v, h = 3 * v + 1 := ⟨h / 3, by omega⟩
    obtain ⟨w, rfl⟩ : ∃ w, n = 3 * w + 1 := ⟨n / 3, by omega⟩
    obtain ⟨stones, G, le⟩ := comb_both_one_more (v := v) (w := w) (by omega) (by omega)
    have := formula_both_one_more (v := v) (w := w) hh hn rfl rfl
    exact ⟨stones, G, by omega⟩
  · intro h n h3 n3 le hh hn
    -- The bar of the comb is along the shorter side, so this comb is seen in the mirror
    obtain ⟨v, rfl⟩ : ∃ v, h = 3 * v := ⟨h / 3, by omega⟩
    obtain ⟨stones, G, many⟩ := comb_multiple hn (w := v) (by omega)
    have := formula_multiple hn hh rfl (.inr le) (w := v)
    refine ⟨mirror stones, G.mirror, ?_⟩
    rw [formula_swap, card_liberties_mirror]
    omega

/-- No group has more liberties than the formula. -/
theorem liberties_le_formula (hh : 1 ≤ h) (hn : 1 ≤ n) (G : IsGroup h n stones) :
    #(liberties h n stones) ≤ formula h n := by
  obtain ⟨covering, H, C, le⟩ := exists_covering_group G
  refine le.trans ?_
  by_cases large : 4 ≤ h ∧ 4 ≤ n
  · exact large_le_formula large.1 large.2 covering H C
  rcases le_total h n with short | short
  · exact small_le_formula hh short (by omega) H C
  · rw [formula_swap, ← card_liberties_mirror]
    exact small_le_formula hn short (by omega) H.mirror C.mirror

/-- Some group has at least as many liberties as the formula. -/
theorem exists_formula_le (hh : 1 ≤ h) (hn : 1 ≤ n) :
    ∃ stones, IsGroup h n stones ∧ formula h n ≤ #(liberties h n stones) := by
  by_cases large : 4 ≤ h ∧ 4 ≤ n
  · exact large_exists large.1 large.2
  rcases le_total h n with short | short
  · exact small_exists hh short (by omega)
  · obtain ⟨stones, G, le⟩ := small_exists hn short (by omega)
    exact ⟨mirror stones, G.mirror, by rwa [formula_swap, card_liberties_mirror]⟩

/-- **Theorem.** On every board, `formula h n` is the highest number of liberties that one group can
have: some group has that many, and no group has more. -/
theorem highest_number_of_liberties (h n : ℕ) (hh : 1 ≤ h) (hn : 1 ≤ n) :
    IsGreatest {L | ∃ stones, IsGroup h n stones ∧ #(liberties h n stones) = L} (formula h n) := by
  constructor
  · obtain ⟨stones, G, le⟩ := exists_formula_le hh hn
    exact ⟨stones, G, (liberties_le_formula hh hn G).antisymm le⟩
  · rintro _ ⟨stones, G, rfl⟩
    exact liberties_le_formula hh hn G

end Liberties
