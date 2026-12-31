import Liberties.Stones

/-!
# Looking at the board in a mirror

PROOF.md gives the board a quarter turn to swap its sides. Here a mirror along the diagonal does
that, which only swaps the row and the column of every point.
-/

namespace Liberties

open Finset

variable {h n : ℕ} {stones : Finset Point}

/-- The stones as seen in a mirror along the diagonal. -/
def mirror (stones : Finset Point) : Finset Point := stones.image Prod.swap

@[simp] lemma mem_mirror {i j : ℕ} : (i, j) ∈ mirror stones ↔ (j, i) ∈ stones := by
  simp [mirror]

@[simp] lemma mirror_mirror : mirror (mirror stones) = stones := by
  ext ⟨i, j⟩; simp

lemma card_mirror : #(mirror stones) = #stones :=
  card_image_of_injective _ Prod.swap_injective

lemma NextTo.swap {p q : Point} (H : NextTo p q) : NextTo p.swap q.swap := by
  unfold NextTo at *; simp only [Prod.fst_swap, Prod.snd_swap]; omega

lemma swap_mem_mirror {p : Point} (hp : p ∈ stones) : p.swap ∈ mirror stones :=
  mem_image_of_mem _ hp

lemma IsGroup.mirror (G : IsGroup h n stones) : IsGroup n h (mirror stones) where
  nonempty := G.nonempty.image _
  on_board := by
    intro ⟨i, j⟩ hp
    have := mem_board.1 (G.on_board (mem_mirror.1 hp))
    exact mem_board.2 ⟨this.2, this.1⟩
  connected := by
    intro ⟨i, j⟩ hp ⟨i', j'⟩ hq
    have way := G.connected _ (mem_mirror.1 hp) _ (mem_mirror.1 hq)
    exact way.lift Prod.swap fun _ _ step => ⟨swap_mem_mirror step.1, step.2.swap⟩

lemma Covers.mirror (C : Covers h n stones) : Covers n h (mirror stones) := by
  intro ⟨i, j⟩ hp empty
  have hp := mem_board.1 hp
  obtain ⟨q, hq, next⟩ := C (j, i) (mem_board.2 ⟨hp.2, hp.1⟩) (by simpa using empty)
  exact ⟨q.swap, swap_mem_mirror hq, next.swap⟩

lemma card_liberties_mirror : #(liberties n h (mirror stones)) = #(liberties h n stones) := by
  have : liberties n h (Liberties.mirror stones) = Liberties.mirror (liberties h n stones) := by
    ext ⟨i, j⟩
    rw [mem_mirror]
    simp only [liberties, mem_filter, mem_board, mem_mirror]
    constructor
    · rintro ⟨on, empty, q, hq, next⟩
      exact ⟨⟨on.2, on.1⟩, empty, q.swap, mem_mirror.1 hq, next.swap⟩
    · rintro ⟨on, empty, q, hq, next⟩
      exact ⟨⟨on.2, on.1⟩, empty, q.swap, swap_mem_mirror hq, next.swap⟩
  rw [this, card_mirror]

lemma untouched_mirror (i j : ℕ) : untouched (mirror stones) i j = untouched stones j i := by
  unfold untouched
  congr 1
  simp only [Touched, around, mem_insert, mem_singleton, exists_eq_or_imp, exists_eq_left,
    mem_mirror, eq_iff_iff]
  tauto

end Liberties
