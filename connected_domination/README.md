# Connected domination in grid graphs, in Lean 4

This project proves Theorem 1.1 of this paper in Lean 4 with Mathlib:

> Masahisa Goto and Koji M. Kobayashi, *Connected domination in grid graphs*, [arXiv 2109.14108](https://arxiv.org/abs/2109.14108)

A connected dominating set of a graph is a set of vertices that is connected, and every other vertex is adjacent to one of them. The theorem gives the size of the smallest ones in the `m x n` grid graph, for all `m, n >= 4`:

```lean
theorem connected_domination_number (m n : ℕ) (hm : 4 ≤ m) (hn : 4 ≤ n) :
    IsLeast {k | ∃ D : Finset (Fin m × Fin n), IsConnectedDominatingSet (grid m n) D ∧ D.card = k}
      (connectedDominationNumber m n)
```

To trust the theorem, read [Definitions.lean](GridDomination/Definitions.lean) and this statement at the end of [Theorem.lean](GridDomination/Theorem.lean). Lean checks everything else. The definitions use the formula exactly as the paper writes it, `(mn - a') / 3 + r' + c'`, and `three_dvd` proves that the division has no remainder.

The argument is the one of the paper, with 3 steps of its proof repaired. It has nothing to do with [PROOF.md](../prove_liberties/PROOF.md) and its Lean version in [lean](../lean/README.md), which prove an equivalent theorem about liberties in another way. The 2 Lean projects don't use each other.

## Build

Install [elan](https://github.com/leanprover/elan), then run in this directory:

    lake exe cache get
    lake build

The first command downloads a compiled Mathlib, which needs about 7.5 GB of disk space. The build ends with the axioms that the theorem uses: `propext`, `Classical.choice` and `Quot.sound`. These are the standard axioms of Lean. A proof with a gap (`sorry`) would show `sorryAx` too.

## The proof

The vertices in the set are called stones. Point `(x, y)` is in column `x` and row `y`, and in the pictures row 1 is at the bottom.

`F(m, n)` is the number in the theorem.

The lower bound takes any connected dominating set and moves its stones, without adding any, until they have a regular pattern of full rows and columns. The paper does this with a routine. Stones that the routine has put in their final place are *regular*.

1. Row 2 gets filled from left to right. Lemma A makes the filled part one stone longer, again and again.
2. Column 2 gets its first stone in row 3, and lemma A fills the column.
3. Above row 2 and to the right of column 2 is a corner. There a row 3 higher or a column 3 further can be started and filled. This leaves a smaller corner, and it goes on until the corner has at most 2 rows and 2 columns that are not covered, or none.
4. At the end the stones are counted. Most regular stones are *dominators*, which cover 3 points each. The others are *connectors*: each one connects a new row or column to the earlier ones, and covers no point that the dominators don't cover. Together with the stones that are not regular this gives `F(m, n)`.

Step 2 is not always possible. Lemma B below says what happens then.

For the upper bound the same rows and columns are added one after the other. They give a set with exactly this number of stones.

### The 2 main lemmas

**Lemma A** replaces lemma 4.12. Row 3 is filled from column 1 to column `p`, above a full row 0. If column `p+1` exists, the stones can be changed so that `(p+1, 3)` is a stone too and the row stays filled. The set still covers everything and is connected, and it has at most as many stones as before.

**Lemma B** is the lower bound: every connected dominating set of the `m x n` grid has at least `F(m, n)` stones, for `m, n >= 4`. It replaces the use of lemma 4.13. After row 2 is filled, there are 2 possibilities:

* Column 2 can get its first stone. Then the routine can go on to its end, and the count gives `F(m, n)`.
* `(1, 5)` is a stone. Then row 5 is taken off the grid, together with everything below it. At least `m + 1` stones disappear, and what is left is the same situation in the `m x (n-3)` grid. `F(m, n) <= F(m, n-3) + m + 1`, so the bound for `n-3` rows gives the bound for `n` rows. 5 and 6 rows are separate cases.

### How Lean describes it

Lines that are filled never change again. Lean calls them the *base*. Only the other stones are in the set that lemma A changes, and every stone must be connected to the base. Each filled row or column becomes row 0 or column 0 of the grid that is left. So lemma A has to be proven only for row 3 above a full row 0. In this way one lemma covers all rows, and by symmetry all columns.

The count has the coordinates of the whole grid. `Routine` in [Routine.lean](GridDomination/Routine.lean) has the cases 1 to 3.3 of the routine of the paper, and `Finished` is case 3.4.

### What is proven of each lemma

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
| Lemma 4.7, `r` | `card_others` in LowerBound.lean | only that there are *at least* so many stones, which is enough; the proof is repaired |
| Lemma 4.8 | `card_connectors` in Regularity.lean | completely |
| Lemma 4.9 | `exists_mobile` in [FirstStone.lean](GridDomination/FirstStone.lean) | only if the row or column below is full; `exists_stone_on_path` in [PathStone.lean](GridDomination/PathStone.lean) does this work for a row that is partly filled |
| Lemma 4.10 (i), (ii) | `move_below` in FirstStone.lean | only above a full row, and by symmetry to the right of a full column |
| Lemma 4.10 (iii), (iv) | `longer_row_case_3` in [LongerRow.lean](GridDomination/LongerRow.lean) | as a part of lemma A, for columns by symmetry |
| Lemma 4.11 | `move_right` in FirstStone.lean | completely |
| Lemma 4.12 | `longer_row` in LongerRow.lean | false as stated, replaced by lemma A |
| Lemma 4.13 | `first_stone_or` and `smaller_strip` in LowerBound.lean, `four_rows` in [HeightSix.lean](GridDomination/HeightSix.lean) | the proof in the paper is wrong, replaced by a part of lemma B |
| Lemma 4.14 | `next_row_or_column` in [Corner.lean](GridDomination/Corner.lean) | completely |
| Lemma 4.15 (i) | `next_row_or_column` in Corner.lean | completely, it is lemma 4.14 |
| Lemma 4.15 (ii) | `next_column_of_2` (`q = n-2`) and `next_column_of_3` (`q = n-3`) in Corner.lean | completely |
| Lemma 4.15 (iii) | the same theorems in `Routine.finish` in LowerBound.lean | completely, by symmetry |

"Completely" means everything that the routine needs. The lemmas of the paper are about *smallest* connected dominating sets. The Lean versions of 4.9 to 4.15 are about all connected dominating sets, and say that the number of stones does not increase.

## The errors in the paper

### Lemma 4.12, case (c), figure 11 (19-1)

The row `q` is filled up to column `p`. The step removes `(p+2, q-1)` and `(p+2, q-2)` and adds `(p+1, q)` and `(p+3, q-2)`. After that `(p+2, q-1)` is covered only if `(p+3, q-1)` is a stone. In this smallest connected dominating set of the 7 x 7 grid, with `p = 4` and `q = 5`, it is not:

    before      after
    .#.....     .#.....
    .#.####     .#.####     - removed: (6,4) and (6,3)
    .###...     .###+..     + added:   (5,5) and (7,3)
    .#...-.     .#...?.     ? not covered: (6,4)
    .#...-.     .#....+
    #######     #######
    .......     .......

Lemma A moves other stones here. Its proof has 4 cases. This is the last one, 4c: `(p+2, q)` and `(p+3, q-1)` are empty, and only the stone `(p+2, q-1)` covers `(p+3, q-1)`. `longer_row_case_4c_above` does it for this set:

    before      after
    .#.....     .#..+..
    .#.-#-#     .#..#.#
    .###...     .###+++
    .#...-.     .#.....
    .#...-.     .#.....
    #######     #######
    .......     .......

### Lemma 4.12 for row 5 when there is no full column yet, and lemma 4.13, figure 12 (7)

The proof of lemma 4.13 says that `(1,3)`, `(2,3)` and `(2,4)` cannot all be empty. Otherwise `(1,5)` is a stone, and lemma 4.12 could fill the whole row 5. In this smallest connected dominating set of the 4 x 5 grid the 3 points are empty, and lemma 4.12 cannot fill row 5:

    before      after
    ###.        ooo.        - removed: (3,3)
    ..#.        ..o.        o not connected to row 2
    ..-.        ....
    ####        ####
    ....        ....

Row 5 is filled up to column 2, and `(3,5)` is a stone already. To count row 5 as filled up to column 3, condition (Q4) of the paper also wants `(3,3)` to be empty. The paper says that it is empty because the set is a smallest one: everything around `(3,3)` is covered without it. But `(3,3)` is needed to connect row 5 to row 2. There is no way around it: no connected dominating set of this grid with 9 stones, the smallest number, has row 5 filled up to column 3 with the conditions of the paper. So lemma 4.12 is false for `p' = 0`, `p = 2`, `q = 5`.

Lemma B doesn't need this connection. Row 5 will be taken off the grid together with everything below it, so row 5 may count as connected from the start. This saves a stone that was needed only to connect it. `smaller_strip` is this step, in the grid above row 2, where row 5 is row 3. Only for 6 rows it gives 1 stone less than what is needed. `four_rows` proves that case in another way: every stone covers at most 3 new points, and counting them is enough.

### Lemma 4.7, the stones that are not regular

At the end a few points in the last corner are not covered by regular stones. The paper says that 3 stones are needed to cover them if there are 4, and 2 stones if there are 2. That is not so: 2 stones can cover 4 points, and 1 stone can cover 2 points, as here in the 5 x 5 and the 5 x 4 grid:

    .#.+.
    .#.+.       .#.+.
    .#...       .#...
    #####       #####
    .....       .....

But then the set is not connected. The numbers of the paper are right if the connection to the regular stones is counted too. `card_smallest_corner` proves this: in the last corner a row or a column can be filled, with lemmas 4.14 and 4.15, and that takes at least so many stones.

### Small slips

* The definition of a pre-connector is not complete. (p-i) ends with "and `(x+1, y)`", which must be "and `(x+1, y)` is not in `R(D)`". (p-ii) says first that `(x, y+1)` is in `R(D)` and ends with "and `(x, y+1)`". It must be "not in `R(D)`", and the first mention is wrong. `IsPreConnector` is the corrected definition.
* The proof of lemma 4.6, case 2, names the stones of case 1. They must have rows and columns exchanged.
* The proof of lemma 4.8 subtracts 1 too many in the equations for `p' = m-2` and `q' = n-2`. The results are right.
* Lemma 4.15 (i) has `q <= m-4`, which must be `q <= n-4`.
