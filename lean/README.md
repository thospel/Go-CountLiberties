# The highest number of liberties of one group, in Lean 4

This project proves the theorem of [PROOF.md](../prove_liberties/PROOF.md) in Lean 4 with Mathlib, for every board:

```lean
theorem highest_number_of_liberties (h n : ℕ) (hh : 1 ≤ h) (hn : 1 ≤ n) :
    IsGreatest {L | ∃ stones, IsGroup h n stones ∧ #(liberties h n stones) = L} (formula h n)
```

In words: some group on the board of `h` rows and `n` columns has `formula h n` liberties, and no group has more.

To trust the theorem, read [Definitions.lean](Liberties/Definitions.lean) and the last theorem in [Theorem.lean](Liberties/Theorem.lean). Lean checks everything else.

## In graph theory

[GraphTheory.lean](Liberties/GraphTheory.lean) proves the same result for the grid graph, with the graphs of Mathlib. The first theorem says that on every board the highest number of liberties and the size of the smallest connected dominating set add up to `h * n`. So each of the 2 results implies the other.

```lean
theorem highest_liberties_iff_smallest_dominating (h n L k : ℕ) (sum : L + k = h * n) :
    IsGreatest {L | ∃ stones, IsGroup h n stones ∧ #(liberties h n stones) = L} L ↔
      IsLeast {k | ∃ D, IsConnectedDominating (grid h n) D ∧ #D = k} k
```

Its proof uses lemma 1 of PROOF.md but not the formula. The second theorem follows from it and from `highest_number_of_liberties`:

```lean
theorem connected_domination_number (h n : ℕ) (hh : 1 ≤ h) (hn : 1 ≤ n) :
    IsLeast {k | ∃ D, IsConnectedDominating (grid h n) D ∧ #D = k} (dominationFormula h n)
```

To trust these 2 theorems, also read the definitions at the start of GraphTheory.lean: `grid`, `IsDominating`, `IsConnectedDominating`, `smallDominationFormula` and `dominationFormula`.

## Build

Install [elan](https://github.com/leanprover/elan), then run in this directory:

    lake exe cache get
    lake build

The first command downloads a compiled Mathlib, which needs about 7.5 GB of disk space. The build ends with the axioms that the theorems use: `propext`, `Classical.choice` and `Quot.sound`. These are the standard axioms of Lean. A proof with a gap (`sorry`) or one that trusts compiled code (`native_decide`) would show other axioms too.

## From PROOF.md to Lean

| PROOF.md | Lean |
|---|---|
| group, liberty, formula | [Definitions.lean](Liberties/Definitions.lean): `IsGroup`, `liberties`, `formula`, and `smallBoardFormula` for a side of 1, 2 or 3 |
| touched corner, block | [Stones.lean](Liberties/Stones.lean): `Touched`, `IsBlock` |
| lemma 1 | [Stones.lean](Liberties/Stones.lean): `exists_covering_group` |
| lemma 2 | [Stones.lean](Liberties/Stones.lean): `play_next` for one new stone, `IsGroup.lemma_2` for all of them |
| lemma 3 | [Stones.lean](Liberties/Stones.lean): `cornerRules` |
| lemma 4 | [Corners.lean](Liberties/Corners.lean): `touched_below`, `touched_above` |
| lemma 5 | [Corners.lean](Liberties/Corners.lean): `square_2x2`, `rectangle_2x3`, `rectangle_3x2`, `square_3x3` |
| starts with `t` triples | [Corners.lean](Liberties/Corners.lean): `StartsWithTriples`, `triples_le` |
| lemma 6 | [Corners.lean](Liberties/Corners.lean): `three_rows` |
| regular column | [Corners.lean](Liberties/Corners.lean): `Regular` |
| lemma 7 | [Corners.lean](Liberties/Corners.lean): `strip` |
| lemma 8 | [Corners.lean](Liberties/Corners.lean): `two_rows` |
| no side a multiple of 3, `n` 2 more than a multiple of 3 | [LowestStones.lean](Liberties/LowestStones.lean): `stones_two_more` |
| lemma 9 | [LowestStones.lean](Liberties/LowestStones.lean): `touched_pair_in_row`, `touched_pair_in_column`, `count_of_touched_pair` |
| `n` a multiple of 3, no regular column | [LowestStones.lean](Liberties/LowestStones.lean): `all_but_one_column`, `stones_multiple` |
| `n` a multiple of 3, some regular column | [LowestStones.lean](Liberties/LowestStones.lean): `all_but_one_row`, `stones_multiple` |
| both sides 1 more than a multiple of 3 | [LowestStones.lean](Liberties/LowestStones.lean): `both_one_more`, `stones_both_one_more` |
| the combs | [Combs.lean](Liberties/Combs.lean): `comb_multiple`, `comb_two_more`, `comb_both_one_more` |
| lemma 10 | [SmallBoards.lean](Liberties/SmallBoards.lean): `IsGroup.inColumn_inside`, `Covers.first`, `Covers.last` |
| boards with a side of 1, 2 or 3 | [SmallBoards.lean](Liberties/SmallBoards.lean): `small_le_formula`, `small_exists` |
| the theorem | [Theorem.lean](Liberties/Theorem.lean): `highest_number_of_liberties` |
| the theorem in graph theory | [GraphTheory.lean](Liberties/GraphTheory.lean): `highest_liberties_iff_smallest_dominating`, `connected_domination_number` |

There are 2 differences in form:

- Where PROOF.md gives the board a quarter turn, Lean looks at it in a mirror along the diagonal ([Mirror.lean](Liberties/Mirror.lean)). That also swaps the sides.
- The picture of the block in the proof of lemma 6 is part of `cornerRules`, because it is the only place in lemma 4 to 8 that needs the stones and not just the corners.
