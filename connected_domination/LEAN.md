# The Lean proof

The directory [GridDomination](GridDomination) contains a proof of theorem 1.1 of Goto and Kobayashi, [Connected domination in grid graphs](https://arxiv.org/abs/2109.14108). It is written in [Lean 4](https://lean-lang.org), a program that checks every step of a proof, and uses Lean's library Mathlib. The proof follows the paper, with the repairs of [REPAIRS.md](REPAIRS.md). Numbered lemmas, figures and cases are those of the paper.

## What is proven

```lean
theorem connected_domination_number (m n : ℕ) (hm : 4 ≤ m) (hn : 4 ≤ n) :
    IsLeast {k | ∃ D : Finset (Fin m × Fin n), IsConnectedDominatingSet (grid m n) D ∧ D.card = k}
      (connectedDominationNumber m n)
```

In words: for all `m, n >= 4`, the formula gives the smallest number `k` for which the `m x n` grid graph has a connected dominating set with `k` vertices.

To trust this result, it is enough to read the definitions in the short file [Definitions.lean](GridDomination/Definitions.lean) and this statement at the end of [Theorem.lean](GridDomination/Theorem.lean), because Lean checks everything else. The formula is written as in the paper, `(mn - a') / 3 + r' + c'`, and `three_dvd` proves that the division has no remainder.

## How to check it

Install [elan](https://github.com/leanprover/elan), which takes care of the right version of Lean and its build program `lake`. Then run these commands in this directory:

    lake exe cache get
    lake build

The first command downloads a compiled Mathlib, which needs about 7.5 GB of disk space. At the end of the build Lean lists the axioms that the theorem and the counterexamples use: `propext`, `Classical.choice` and `Quot.sound`. These are the three standard axioms of Lean, which nearly all of Mathlib uses too. If a proof had a gap (`sorry`), the list would also contain `sorryAx`.

## How Lean describes the proof

In the Lean files the vertices are called *points*, the vertices in the set are called *stones*, and a set of stones on a grid of a fixed size is called a *board* (all after the game of Go). A point is *covered* if it is dominated. The point `(x, y)` lies in column `x`, which runs from 1 to `m`, and in row `y`, which runs from 1 to `n`, where row 1 is the lowest row. This is the numbering of the whole grid, but most of the Lean proof uses another numbering, which is explained below. A connected dominating set is abbreviated to CDS, and a CDS of minimum size to MCDS.

The words *routine*, *regular*, *irregular*, *connector*, *pre-connector* and *dominator* come from the paper. The routine makes an MCDS regular: one stone at a time, it fills row 2, column 2, and then other rows and columns at a distance of 3. *Lemma A* of REPAIRS.md makes the filled part of a row one stone longer without increasing the number of stones, and *lemma B* is the lower bound.

Rows and columns that are full never change again. Lean therefore takes them off the grid, together with everything below them or to the left of them, and renumbers the rest so that the last full row becomes row 0 and the last full column becomes column 0. Since the routine fills every third row, the next row to fill is then always row 3.

For example, suppose that row 2, column 2 and row 5 are full, and that row 8 is being filled. Here "full" means that the line is filled as far as the routine fills it: column 2 starts at row 2, and row 5 starts at column 2. Then row 5 becomes row 0, row 6 becomes row 1, and row 8 becomes row 3. In the same way column 2 becomes column 0, and column 3 becomes column 1. In this picture `#` is a stone, `.` is empty, and `*` can be either:

```
whole grid        what is left, with the new numbers

9  .#*****        4  #*****
8  .###***        3  ###***
7  .#*****        2  #*****
6  .#*****        1  #*****
5  .######        0  ######
4  .#.....
3  .#.....           012345
2  #######
1  .......

   1234567
```

The points of the grid that is left still have `x` and `y` from 1. Row 0 and column 0 are the full row and the full column next to it.

In this new numbering the *base* is a set of points: row 0, column 0 if there is a full column, and the filled part of row 3. (In REPAIRS.md the base also contains the regular stones further away, but here these are no longer in the grid.) The stones of the base are not counted. Lemma A changes only the other stones, and each of these must be connected to the base.

As a result, lemma A has to be proven only for row 3 above a full row 0. This one lemma is then enough for all rows and, by symmetry, for all columns.

The same idea works for row 2, which is the first row that is filled, although there is no full row below it. In this case every row number goes up by 1, so that the row to fill is row 3 again and the lowest row of the grid is row 2. The numbers 1 and 0 are then not used, but Lean needs a full row 0 and therefore adds one. This changes nothing in the grid: since no point has row number 1, row 0 is not adjacent to the grid and covers nothing in it. In `longer_row` the number `l` is the lowest row of the grid after renumbering, which is 2 for filling row 2 and column 2, and 1 in all other cases.

The part of the proof that counts the regular stones uses the coordinates of the whole grid, without renumbering. There `Routine` in [Routine.lean](GridDomination/Routine.lean) describes cases 1 to 3.3 of the routine of the paper, and `Finished` is case 3.4.

The following theorems contain the repairs:

| REPAIRS.md | Lean |
| --- | --- |
| Lemma A | `longer_row` in [LongerRow.lean](GridDomination/LongerRow.lean), with a theorem for each case, such as `longer_row_case_4c`. It doesn't say that the vertices below the filled row become empty, and Lean doesn't need that, because `above_full_row` in [FullRow.lean](GridDomination/FullRow.lean) takes away everything below a full row. |
| The [step on a path](REPAIRS.md#3-one-vertex-more-in-a-row) in the proof of lemma A, which gains a stone | `exists_stone_on_path` in [PathStone.lean](GridDomination/PathStone.lean) |
| Lemma B | `ConnectedCover.lower_bound` in [WholeGrid.lean](GridDomination/WholeGrid.lean) |
| Lemma B, the 2 cases: `(2,3)` can become a stone, or `(1,5)` is a stone | `first_stone_or` in [LowerBound.lean](GridDomination/LowerBound.lean) |
| Lemma B, the CDS of a smaller grid | `smaller_strip` in LowerBound.lean |
| Lemma B, the grids with 6 rows (`n = 6`) | `four_rows` in [HeightSix.lean](GridDomination/HeightSix.lean), named after the 4 rows above row 2 |
| The irregular stones in lemma 4.7 | `card_others` in LowerBound.lean, which uses `card_smallest_corner` in [Corner.lean](GridDomination/Corner.lean). It says only that there are *at least* as many irregular stones as lemma 4.7 says, which is enough. The proof differs from the one in REPAIRS.md: with lemmas 4.14 and 4.15 a row or a column of the corner that the routine has left can be filled, and that takes at least this number of stones. |
| The definition of a pre-connector | `IsPreConnector` in [Routine.lean](GridDomination/Routine.lean) |

## What is proven of each lemma

The next table lists the other lemmas. The irregular stones in lemma 4.7 and the lemmas 4.12 and 4.13 are missing from it, because they are in the table of the repairs above and in the table of [the counterexamples](#the-counterexamples) below.

| Paper | Lean | What is proven |
| --- | --- | --- |
| Theorem 1.1 | `connected_domination_number` in [Theorem.lean](GridDomination/Theorem.lean) | completely |
| Lemma 3.1, sets of the right size | `exists_corner` in [UpperBound.lean](GridDomination/UpperBound.lean), `exists_connectedCover` in [WholeGrid.lean](GridDomination/WholeGrid.lean) | completely, with sets that are built by induction |
| Lemma 4.1 | `ConnectedCover.swap` and the start of `ConnectedCover.lower_bound` in WholeGrid.lean | completely |
| Lemma 4.2 | `formula_le_card` in [LowerBound.lean](GridDomination/LowerBound.lean), `ConnectedCover.lower_bound` in WholeGrid.lean | completely, see lemma B |
| Lemma 4.3 | `no_preConnector` in [Regularity.lean](GridDomination/Regularity.lean) | completely |
| Lemma 4.4 | `card_points_of_dominators` in Regularity.lean | completely |
| Lemma 4.5 | `residues_of_full_lines` in Regularity.lean | completely |
| Lemma 4.6 | `connector_points_have_dominator` in Regularity.lean | completely |
| Lemma 4.7, `a` | `card_uncovered_points` in Regularity.lean | completely |
| Lemma 4.8 | `card_connectors` in Regularity.lean | completely |
| Lemma 4.9 | `exists_mobile` in [FirstStone.lean](GridDomination/FirstStone.lean) | only if the row or column below is full; `exists_stone_on_path` in [PathStone.lean](GridDomination/PathStone.lean) takes its place for a row that is partly filled |
| Lemma 4.10 (i), (ii) | `move_below` in FirstStone.lean | only above a full row, and by symmetry to the right of a full column |
| Lemma 4.10 (iii), (iv) | `longer_row_case_3` in [LongerRow.lean](GridDomination/LongerRow.lean) | as a part of lemma A, for columns by symmetry |
| Lemma 4.11 | `move_right` in FirstStone.lean | completely |
| Lemma 4.14 | `next_row_or_column` in Corner.lean | completely |
| Lemma 4.15 (i) | `next_row_or_column` in Corner.lean | completely, since it is the same as lemma 4.14 |
| Lemma 4.15 (ii) | `next_column_of_2` (`q = n-2`) and `next_column_of_3` (`q = n-3`) in Corner.lean | completely |
| Lemma 4.15 (iii) | `next_column_of_2` and `next_column_of_3`, used with rows and columns exchanged by `Routine.finish` in LowerBound.lean | completely, by symmetry |

Here "completely" means that Lean proves everything that the routine needs. While the lemmas of the paper are about *smallest* connected dominating sets, the Lean versions of 4.9 to 4.15 are about all connected dominating sets, and say that the number of stones does not increase.

## The counterexamples

The file [Counterexamples.lean](GridDomination/Counterexamples.lean) contains the counterexamples of REPAIRS.md. Only the one on the 4 x 5 grid is a counterexample to a lemma itself, while the others are counterexamples to a step or a reason in a proof.

A set is `(p',q)-(p,q)`-regular if the conditions (Q1) to (Q9) of the paper hold. They say that row `q` is filled from column `p'+1` to column `p`, and which vertices around that part must be stones or must be empty. If `p' = 0`, the row is filled from column 1, so in a `(0,5)-(2,5)`-regular set row 5 is filled in columns 1 and 2. In Lean `RowRegular` has the conditions (Q1) to (Q9), `ColumnRegular` has the corresponding conditions (P1) to (P9) for columns, and `IsMCDS` says that a set is an MCDS.

| Counterexample to | Lean | What is proven |
| --- | --- | --- |
| A step in the proof of lemma 4.12, case (c), figure 11 (19-1) | `counterexample_step19_1` | The set in the 7 x 7 grid is an MCDS with all conditions of the figure. After the exchange of the figure nothing dominates `(6,4)`. |
| **Lemma 4.12 (i) itself**, for `p' = 0`, `q = 5` | `counterexample_row_5` | The set in the 4 x 5 grid is a `(0,5)-(2,5)`-regular MCDS, and there is no `(0,5)-(3,5)`-regular MCDS. So the lemma needs an exception here. The theorem `ten_le_card` proves that at least 10 stones would be needed. |
| A reason in the proof of lemma 4.12: `(p+1, q-2)` is empty, because everything is dominated without it | `counterexample_stone_for_connection` | Without `(3,3)` the 4 x 5 set still dominates everything, but it is not connected. |
| A step in the proof of lemma 4.13, figure 12 (7): the 3 vertices can't all be empty | `counterexample_figure_12_7` | In the same 4 x 5 set row 2 is full, as the lemma requires (it is `(0,2)-(4,2)`-regular). But `(1,3)`, `(2,3)` and `(2,4)` are all empty. |
| The reason in the proof of lemma 4.7, case (c-1): 3 vertices are needed to dominate the last 4, which the regular stones don't dominate | `counterexample_last_4_points` | In the 5 x 5 grid 2 stones dominate the last 4 vertices, but then the set is not connected. With 3 stones it can be an MCDS, so the number 3 is right. |
| The reason in case (c-2): 2 vertices are needed to dominate the last 2, which the regular stones don't dominate | `counterexample_last_2_points` | In the 5 x 4 grid 1 stone dominates the last 2 vertices, but then the set is not connected. With 2 stones it can be an MCDS, so the number 2 is right. |

The same file contains `lemma_4_13`, which shows that **lemma 4.13 itself is true** for all `m, n >= 4`. The proof in Lean uses theorem 1.1: the sets for the upper bound contain row 2 and `(2,3)`, and by the theorem they are MCDSs. This is not circular, because the proof of theorem 1.1 in Lean does not use lemma 4.13, but lemma B instead.
