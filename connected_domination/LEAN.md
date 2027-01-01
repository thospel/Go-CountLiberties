# The Lean proof

The directory [GridDomination](GridDomination) has a proof of theorem 1.1 in [Lean 4](https://lean-lang.org) with its library Mathlib. Lean is a program that checks every step of a proof. The proof follows the paper, with the repairs of [REPAIRS.md](REPAIRS.md).

## What is proven

```lean
theorem connected_domination_number (m n : ℕ) (hm : 4 ≤ m) (hn : 4 ≤ n) :
    IsLeast {k | ∃ D : Finset (Fin m × Fin n), IsConnectedDominatingSet (grid m n) D ∧ D.card = k}
      (connectedDominationNumber m n)
```

In words: for all `m, n >= 4`, the formula gives the smallest number `k` for which the `m x n` grid graph has a connected dominating set with `k` vertices.

To trust this it is enough to read the definitions in [Definitions.lean](GridDomination/Definitions.lean), which is a short file, and this statement at the end of [Theorem.lean](GridDomination/Theorem.lean). Lean checks everything else. The formula is written as in the paper, `(mn - a') / 3 + r' + c'`, and `three_dvd` proves that the division has no remainder.

## How to check it

Install [elan](https://github.com/leanprover/elan), then run in this directory:

    lake exe cache get
    lake build

The first command downloads a compiled Mathlib, which needs about 7.5 GB of disk space. The build ends with the axioms that the theorem and the examples use: `propext`, `Classical.choice` and `Quot.sound`. These are the standard axioms of Lean. A proof with a gap (`sorry`) would show `sorryAx` too.

## How Lean describes the proof

Vertices are called points here, and the vertices in the set are called stones, as in REPAIRS.md. A point is *covered* if it is dominated.

Lines that are filled never change again. Lean calls them the *base*. Only the other stones are in the set that lemma A changes, and every stone must be connected to the base. Each filled row or column becomes row 0 or column 0 of the grid that is left. So lemma A of REPAIRS.md has to be proven only for row 3 above a full row 0. In this way one lemma is enough for all rows, and by symmetry for all columns.

This also works for row 2, the first row that is filled, although there is no full row below it. All rows go up by 1, so row 2 becomes row 3, and row 1 becomes row 2. Row 0 is then an extra full row below the grid. It covers nothing in the grid, because row 1 lies between them and is not a part of the grid. In `longer_row` the number `l` is the lowest row of the grid: 2 for row 2 and for column 2, and 1 in all others.

The count has the coordinates of the whole grid. `Routine` in [Routine.lean](GridDomination/Routine.lean) has the cases 1 to 3.3 of the routine of the paper, and `Finished` is case 3.4.

The repairs are in these theorems:

| REPAIRS.md | Lean |
| --- | --- |
| Lemma A | `longer_row` in [LongerRow.lean](GridDomination/LongerRow.lean), with a theorem for each case, such as `longer_row_case_4c`. It doesn't say that the vertices below the filled row become empty. Lean doesn't need that, because `above_full_row` in [FullRow.lean](GridDomination/FullRow.lean) takes away everything below a full row. |
| The step on a path | `exists_stone_on_path` in [PathStone.lean](GridDomination/PathStone.lean) |
| Lemma B | `ConnectedCover.lower_bound` in [WholeGrid.lean](GridDomination/WholeGrid.lean) |
| Lemma B, the 2 cases: `(2,3)` can become a stone, or `(1,5)` is a stone | `first_stone_or` in [LowerBound.lean](GridDomination/LowerBound.lean) |
| Lemma B, the CDS of a smaller grid | `smaller_strip` in LowerBound.lean |
| Lemma B, 6 rows | `four_rows` in [HeightSix.lean](GridDomination/HeightSix.lean), which are the 4 rows above row 2 |
| The irregular stones in lemma 4.7 | `card_others` in LowerBound.lean, which uses `card_smallest_corner` in [Corner.lean](GridDomination/Corner.lean). It says only that there are *at least* so many stones, which is enough. The proof is another one: a row or a column of the corner can be filled, with lemmas 4.14 and 4.15, and that takes at least so many stones. |
| The definition of a pre-connector | `IsPreConnector` in [Routine.lean](GridDomination/Routine.lean) |

## What is proven of each lemma

The irregular stones in lemma 4.7, and the lemmas 4.12 and 4.13, are not in this table. They are in the tables of the repairs above and of [the examples](#the-examples) below.

| Paper | Lean | What is proven |
| --- | --- | --- |
| Theorem 1.1 | `connected_domination_number` in [Theorem.lean](GridDomination/Theorem.lean) | completely |
| Lemma 3.1, sets of the right size | `exists_corner` in [UpperBound.lean](GridDomination/UpperBound.lean), `exists_connectedCover` in [WholeGrid.lean](GridDomination/WholeGrid.lean) | completely, made by induction |
| Lemma 4.1 | `ConnectedCover.swap` and the start of `ConnectedCover.lower_bound` in WholeGrid.lean | completely |
| Lemma 4.2 | `formula_le_card` in [LowerBound.lean](GridDomination/LowerBound.lean), `ConnectedCover.lower_bound` in WholeGrid.lean | completely, see lemma B |
| Lemma 4.3 | `no_preConnector` in [Regularity.lean](GridDomination/Regularity.lean) | completely |
| Lemma 4.4 | `card_points_of_dominators` in Regularity.lean | completely |
| Lemma 4.5 | `residues_of_full_lines` in Regularity.lean | completely |
| Lemma 4.6 | `connector_points_have_dominator` in Regularity.lean | completely |
| Lemma 4.7, `a` | `card_uncovered_points` in Regularity.lean | completely |
| Lemma 4.8 | `card_connectors` in Regularity.lean | completely |
| Lemma 4.9 | `exists_mobile` in [FirstStone.lean](GridDomination/FirstStone.lean) | only if the row or column below is full; `exists_stone_on_path` in [PathStone.lean](GridDomination/PathStone.lean) does this work for a row that is partly filled |
| Lemma 4.10 (i), (ii) | `move_below` in FirstStone.lean | only above a full row, and by symmetry to the right of a full column |
| Lemma 4.10 (iii), (iv) | `longer_row_case_3` in [LongerRow.lean](GridDomination/LongerRow.lean) | as a part of lemma A, for columns by symmetry |
| Lemma 4.11 | `move_right` in FirstStone.lean | completely |
| Lemma 4.14 | `next_row_or_column` in Corner.lean | completely |
| Lemma 4.15 (i) | `next_row_or_column` in Corner.lean | completely, it is lemma 4.14 |
| Lemma 4.15 (ii) | `next_column_of_2` (`q = n-2`) and `next_column_of_3` (`q = n-3`) in Corner.lean | completely |
| Lemma 4.15 (iii) | the same theorems in `Routine.finish` in LowerBound.lean | completely, by symmetry |

"Completely" means everything that the routine needs. The lemmas of the paper are about *smallest* connected dominating sets. The Lean versions of 4.9 to 4.15 are about all connected dominating sets, and say that the number of stones does not increase.

## The examples

[Examples.lean](GridDomination/Examples.lean) has the examples of REPAIRS.md. `RowRegular` and `ColumnRegular` are the conditions (Q1) to (Q9) and (P1) to (P9) of the paper, and `IsMCDS` is a connected dominating set of minimum size.

| Paper | Lean | What is proven |
| --- | --- | --- |
| Lemma 4.12, case (c), figure 11 (19-1) | `example_step19_1` | The 7 x 7 set is an MCDS with all conditions of the figure. After the step nothing dominates `(6,4)`. This is about the step, not about the lemma. |
| Lemma 4.12 (i) for `p' = 0`, `q = 5` | `example_row_5` | The 4 x 5 set is a `(0,5)-(2,5)`-regular MCDS, and there is no `(0,5)-(3,5)`-regular MCDS. So the lemma needs an exception here. `ten_le_card` is the argument with at least 10 stones. |
| The reason in the proof of lemma 4.12 | `example_stone_for_connection` | Without `(3,3)` the 4 x 5 set still dominates everything, but it is not connected. |
| Lemma 4.13, figure 12 (7) | `example_figure_12_7` | The same set is `(0,2)-(4,2)`-regular, and `(1,3)`, `(2,3)` and `(2,4)` are empty. So this situation exists. |
| Lemma 4.13 itself | `lemma_4_13` | **The lemma is true**, for all `m, n >= 4`. The proof in Lean uses theorem 1.1: there is an MCDS with row 2 and `(2,3)`, because the sets for the upper bound have them. |
| Lemma 4.7, case (c-1) | `example_last_4_points` | In the 5 x 5 grid 2 stones dominate the last 4 vertices, but then the set is not connected. With 3 stones it is an MCDS, so the number 3 is right. |
| Lemma 4.7, case (c-2) | `example_last_2_points` | The same in the 5 x 4 grid, with 1 stone and 2 stones. |
