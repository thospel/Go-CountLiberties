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

## The best groups on boards with a side that is a multiple of 3

[NumberOfBestGroups.lean](Liberties/NumberOfBestGroups.lean) proves the theorem of [COUNT_PROOF.md](../prove_liberties/COUNT_PROOF.md): how many groups have the highest number of liberties if at least one side of the board is a multiple of 3.

```lean
theorem number_of_best_groups (h n : ℕ) (hh : 4 ≤ h) (hn : 4 ≤ n) (multiple : h % 3 = 0 ∨ n % 3 = 0) :
    {stones | IsGroup h n stones ∧ #(liberties h n stones) = formula h n}.ncard =
      numberOfBestGroups h n
```

The second theorem is about the groups that also cover the board, in the words of graph theory:

```lean
theorem number_of_smallest_dominating_sets (h n : ℕ) (hh : 4 ≤ h) (hn : 4 ≤ n)
    (multiple : h % 3 = 0 ∨ n % 3 = 0) :
    {D | IsConnectedDominating (grid h n) D ∧ #D = dominationFormula h n}.ncard =
      numberOfSmallestDominatingSets h n
```

For a square board with a side of 9, 12, 15, ... the 2 numbers are 36 and 16. To trust these theorems, also read the definitions of `numberOfBestGroups` and `numberOfSmallestDominatingSets` at the start of that file. `Set.ncard` of Mathlib is the number of elements of a set.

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

## From COUNT_PROOF.md to Lean

| COUNT_PROOF.md | Lean |
|---|---|
| the combs with their extra stones | [BestCombs.lean](Liberties/BestCombs.lean): `bestComb`, and `IsChoice` for the row of the bar and both ends of it |
| the combs are groups, cover the board and have enough liberties | [BestCombs.lean](Liberties/BestCombs.lean): `IsChoice.isGroup`, `IsChoice.covers`, `IsChoice.le_liberties` |
| lemma 11 | [Bridges.lean](Liberties/Bridges.lean): `TwoTouched`, `IsGroup.twoTouched` |
| lemma 12 | [Bridges.lean](Liberties/Bridges.lean): `IsBridge`, `IsGroup.exists_bridge` |
| lemma 13 | [OnlyCombs.lean](Liberties/OnlyCombs.lean): `IsGroup.tooth_between` |
| lemma 14 | [OnlyCombs.lean](Liberties/OnlyCombs.lean): `IsGroup.way_around`, `IsGroup.edge_columns` |
| put the parts together | [OnlyCombs.lean](Liberties/OnlyCombs.lean): `IsGroup.eq_bestComb` |
| only extra stones can be taken away | [BestGroups.lean](Liberties/BestGroups.lean): `IsChoice.take_away` |
| no other best group at all | [BestGroups.lean](Liberties/BestGroups.lean): `IsBest.eq_bestComb` |
| count the groups | [NumberOfBestGroups.lean](Liberties/NumberOfBestGroups.lean): `card_choices`, `bestComb_injOn`, `bestComb_ne_mirror`, `ncard_combs` |
| the theorem | [NumberOfBestGroups.lean](Liberties/NumberOfBestGroups.lean): `number_of_best_groups`, `number_of_smallest_dominating_sets` |

## Differences in form

There are 3 differences in form between the texts and Lean:

- Where the texts give the board a quarter turn, Lean looks at it in a mirror along the diagonal ([Mirror.lean](Liberties/Mirror.lean)). That also swaps the sides.
- The picture of the block in the proof of lemma 6 of PROOF.md is part of `cornerRules`, because it is the only place in lemma 4 to 8 that needs the stones and not just the corners.
- To find the lowest number of stones if `n` is a multiple of 3, PROOF.md counts column 3 or row 3 of the corners separately. COUNT_PROOF.md needs the same for columns and rows 6, 9, ... too. So Lean proves it at once for column or row `3 * m`.
