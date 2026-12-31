# The highest number of liberties of one group, for every board with both sides at least 4

**This proof has been checked independently and no mistakes were found, but the present form of lemma 4 and part 5 still has to be checked, and no other person has reviewed it yet.** It can be read on its own. The tables are also in `proof_table_a.txt` and `proof_table_b.txt`. `make check_single_proof` runs all programs that are mentioned here, in a few seconds.

**Theorem.** Take a board of `h` rows and `n` columns, both at least 4. The highest number of liberties that one group can have is

| board | F(h,n) |
|---|---|
| both sides a multiple of 3, `h <= n` | `h(2n-1)/3` |
| only `n` is a multiple of 3 | `n(2h-1)/3` (the same with `h` and `n` swapped) |
| no side a multiple of 3, both 1 more than one | `(2hn - h - n + 3)/3` |
| no side a multiple of 3, otherwise | `(2hn - h - n + 2)/3` |

A *group* is a set of 1 or more stones that is connected through horizontal and vertical neighbours. A *liberty* is an empty point next to at least one stone. Rows and columns are numbered from 1. Row 1 is the top.

Turning a board a quarter or looking at it in a mirror changes nothing about groups and liberties. A quarter turn swaps `h` and `n`. So we may always choose which side is `h` and which is `n`.

Part 1 to 5 show that no group has more. Part 6 gives a group that has this many.

## 1. Counting

For any set of stones let

- `L` be the number of empty points next to a stone;
- `V` the number of stones;
- `E` the number of connections: pairs of stones next to each other;
- `Q` the number of solid squares: 2x2 points with 4 stones.

Now define

    K = 2hn - 3L + 3(V - E + Q)

**Lemma 1.** For one group `V - E + Q <= 1`. So `3L <= 2hn + 3 - K`.

*Proof.* The right side of a solid square is a connection between 2 stones below each other. Different squares have different right sides. Remove these `Q` connections.

The stones are still connected. To see that, take 2 stones below each other in column `c`. They are still connected, perhaps by a longer way. This follows by going through the columns from left to right:

- If their connection was not removed there is nothing to show. In column 1 none is removed.
- If it was removed, the 2 points at their left in column `c-1` are also stones. We already know that those 2 are still connected. The 2 connections from column `c-1` to column `c` go from left to right, and those are never removed. So there is a way: left, down through what we already know, and right.

So the group of `V` stones is still connected, with `E - Q` connections. Connecting `V` stones takes at least `V - 1` connections: start with one stone, and every next stone needs a new one. So `E - Q >= V - 1`. ∎

So a high `K` means few liberties. What makes `K` useful is that it is a sum of small costs that only depend on points next to each other.

**Fronts.** Take the first `c` columns and forget everything to the right of them. The *front* `f_c` is column `c` as it looks then. Each point of it is

- `X`: a stone;
- `-`: an empty point next to a stone (at its left, above or below);
- `o`: any other empty point.

`f_0` is an imaginary column at the left of the board, with only `-`.

**Costs.** Every point gets a cost:

| point | cost |
|---|---|
| `o` | 2 |
| `-` | -1 |
| `X` | 5, and then: -3 if the point at its left is a stone, -3 if the point above it is one, +3 if these 2 and the point at the left of the one above are all stones, and -3 if the point at its left is `o` |

Let `K_c` be the sum of the costs in the first `c` columns.

**Lemma 2.** `K_n = K`.

*Proof.* `K` counts 2 for every point, -3 for every liberty, +3 for every stone, -3 for every connection and +3 for every solid square.

- *Empty points.* A `-` is a liberty, and costs `2 - 3 = -1`. An `o` costs 2. The only neighbour that its front doesn't know is the one at its right. If that is a stone the `o` is a liberty after all, and that stone pays the -3. If not, it is no liberty. So every liberty is counted once: by itself if it is a `-`, and by the stone at its right if it is an `o`.
- *Stones.* A stone costs `2 + 3 = 5`. Every connection is paid by the stone at its right or lower end, and every solid square by its lower right stone. ∎

## 2. The tables

Both tables are used in the same way. They give a number for 3 points of a front below each other. For row `r` these are the points in rows `r-2`, `r-1` and `r`. For the first 2 rows imagine a `-` in row 0 and an `X` in row -1.

**Table A.** The number also depends on `c` and `r` modulo 3.

| points in rows r-2, r-1, r | c = 0: r = 0, 1, 2 | c = 1: r = 0, 1, 2 | c = 2: r = 0, 1, 2 |
|---|---|---|---|
| `---` | 0, 0, 0 | 0, 1, 2 | 0, 2, 1 |
| `--o` | 2, 3, 3 | 0, 1, 2 | 1, 2, 1 |
| `--X` | 0, 3, 3 | 0, 4, 2 | 0, 2, 1 |
| `-o-` | 0, 1, 0 | 1, 1, 2 | 2, 4, 1 |
| `-oo` | 2, 4, 3 | 0, 1, 2 | 1, 4, 4 |
| `-X-` | 0, 3, 0 | 0, 1, -1 | 0, 2, 1 |
| `-XX` | 0, 3, 3 | 1, 4, 2 | 2, 2, 1 |
| `o--` | 0, 0, 0 | 0, 0, 2 | 0, 0, 0 |
| `o-o` | 2, 3, 3 | 0, 0, 2 | 1, 0, 1 |
| `o-X` | 0, 3, 3 | 0, 3, 2 | 0, 0, 1 |
| `oo-` | 0, 1, 0 | 1, 4, 2 | 2, 4, 1 |
| `ooo` | 2, 4, 3 | 0, 4, 2 | 1, 4, 4 |
| `X--` | 0, 0, 0 | 0, 1, 2 | 0, 2, 1 |
| `X-o` | 2, 3, 3 | 3, 1, 2 | 1, 2, 4 |
| `X-X` | 0, 3, 3 | 3, 4, 2 | 0, 2, 4 |
| `XX-` | 0, 0, 0 | 0, 0, -1 | 0, 0, 1 |
| `XXX` | 0, 3, 3 | 1, 3, 2 | 2, 0, 1 |

`A_c(f)` is the sum of these numbers for all rows of a front `f`. For `f_0` they are all 0, so `A_0(f_0) = 0`.

**Table B.** The number depends on nothing else.

| | | | | | |
|---|---|---|---|---|---|
| `---` | 0 | `-XX` | 1 | `X--` | 0 |
| `--o` | 2 | `o--` | 0 | `X-o` | 1 |
| `--X` | 2 | `o-o` | 0 | `X-X` | 2 |
| `-o-` | 1 | `o-X` | 1 | `XX-` | 0 |
| `-oo` | 2 | `oo-` | 1 | `XXX` | 1 |
| `-X-` | 0 | `ooo` | 2 |  |  |

`B(f)` is 1 plus the sum of these numbers for all rows. No number is negative, so `B(f) >= 1`.

## 3. No side is a multiple of 3

**Lemma 3.** If `h >= 4` is not a multiple of 3, then for any set of stones

1. `K_c - c >= A_c(f_c)` for every `c`;
2. if `n` is not a multiple of 3 either, `A_n(f_n) >= h + 1`. If `h` and `n` are both 1 more than a multiple of 3 it is only `>= h`.

*Proof.* 1 is true for `c = 0`, since both sides are 0. So it is enough that one more column always gives

    A_{c+1}(f_{c+1}) <= A_c(f_c) + (cost of column c+1) - 1

Both sides are sums over the rows. This and 2 are checked by a computer for all heights at once, see part 5. ∎

So `K >= n + h + 1`, or `n + h` if both are 1 more than a multiple of 3. With lemma 1 this is `3L <= 2hn - h - n + 2`, or `+ 3`. **That is the formula.**

## 4. One or two sides are a multiple of 3

If `h` is a multiple of 3, call a column *straight* if it has stones in exactly the rows 2, 5, 8, ..., `h-1`. For other heights no column is called straight.

**Lemma 4.** Let `h >= 4` and `n >= 4`. If a group has no straight column, then `3L <= (2h-1)n + 2`.

*Proof.* We show that `K_n - n >= B(f_n)`. That is at least 1, so `K >= n + 1`, and lemma 1 gives `3L <= 2hn + 3 - (n+1)`.

*One more column.* If fronts `f_c` and `f_{c+1}` are both not straight, also if they have no stones, then

    B(f_{c+1}) <= B(f_c) + (cost of column c+1) - 1

So if `K_c - c >= B(f_c)` for some `c`, the same is true for all later columns, up to `n`. It remains to find a `c` to start with. That depends on the first column with a stone:

- *Column 1.* Then `K_1 - 1 >= B(f_1)`.
- *Column 3 or later.* Then the first 2 columns have only `o`. So `K_2 - 2 = 4h - 2`, and `B(f_2) = 1 + 1 + 2(h-1) = 2h`, which is less.
- *Column 2, and there is a stone in column 3.* Then `K_3 - 3 >= B(f_3)`.
- *Column 2, and there is no stone in column 3.* The group is connected, so all its stones are in column 2. Look at the board in a mirror. Then they are all in column `n-1`, which is at least 3. That case was already done.

The lines with `B` are checked by a computer for all heights at once, see part 5. ∎

**Only 1 side is a multiple of 3.** Turn the board so that this is `n`. Then `h` is not a multiple of 3, so there are no straight columns. Lemma 4 gives `3L <= n(2h-1) + 2`. `n(2h-1)` is a multiple of 3, so `L <= n(2h-1)/3`. **That is the formula.**

**Both sides are a multiple of 3.** Turn the board so that `h <= n`.

- *There is no straight column.* Lemma 4 gives `3L <= 2hn - n + 2 <= 2hn - h + 2`. `2hn - h` is a multiple of 3, so `L <= h(2n-1)/3`. **That is the formula.**
- *There is a straight column.* Insert a copy of it directly at its right. Then
  - it is still 1 group: every stone of the copy is next to the original stone at its left, and a stone that was next to the original at the right is now next to the copy;
  - the copy has `2h/3` liberties: its stones are in rows 2, 5, ..., `h-1`, so every other point of it is directly above or below one;
  - all other points are a liberty exactly if they were one before. The other points of the original column are next to a stone above or below them. The column at its left still has the original at its right, and the column at the right now has the copy at its left, with the same stones.

  So this is a group with `L + 2h/3` liberties on a board with `n+1` columns. Only 1 side of that board is a multiple of 3, and for those boards the formula is already proven. So `L + 2h/3 <= h(2(n+1)-1)/3`. That gives `L <= h(2n-1)/3`. **That is the formula.** ∎

## 5. The check for all heights

What must be checked is always: a sum over the rows of a column is at least some number, for every height and every pair of an old front `F` and a new front `G` next to it.

**Going down one row.** What row `r` adds to the sum depends on `r` modulo 3 and on the points of F and G in rows `r-2`, `r-1` and `r`. So before row `r` is added, all that matters is

- the number of the last row, `r-1`. Rows 0 to 3 are different, and rows 4, 5 and 6 stand for all later rows with the same remainder modulo 3;
- the points of F and G in the last 2 rows, `r-2` and `r-1`;
- for table B: if the stones of F, and those of G, are so far exactly those of a straight column. At the start also if G has no stones so far.

Call this a *situation*. The first situation is the one before row 1, with the imagined points in row -1 and 0. Each row leads from one situation to another.

**Which points are possible.**

- In one front an `o` is never directly above or below an `X`.
- An `o` of G has no `X` at its left in F. The other way around is possible: an `o` of F can have an `X` at its right in G. That is the stone that pays the -3.
- A `-` of G has an `X` at its left, above it or below it. If it has none at its left or above it, the next row must have one below it.
- A `-` of F can have its stone at its left, which is not known here. So it is always allowed. That may give more cases than there are, which does no harm. Only if F is column 2 with the first stones, a `-` must have a stone above or below it.

**Which row can be the last one.** Row `h`, so any row from 4. For table A only if it is not a multiple of 3. For table B only if F and G are not straight, and that only matters if the row is a multiple of 3. For the start in column 1, and for the start in column 2, G must also have a stone. A `-` of G in the last row can't have a stone below it, so it must have one at its left or above it.

**The check.** `check_proof.py` calculates for each situation the lowest sum of all series of rows that lead to it. It goes on until nothing gets lower. Then there is a number `P(s)` for every situation `s`, with

- `P(first situation) <= 0`;
- `P(t) <= P(s) +` what the row adds, for every step from `s` to `t`;
- `P(s)` is at least the number that is needed, for every `s` that can be after the last row.

These 3 lines are the proof. The first 2 say that after every row the sum is at least `P(s)`, by going down the rows one by one, on a board of any height. The last one says that this is enough. It doesn't matter how the `P(s)` were found. No check has more than 317 situations, and all of them together have 1437. It takes 0.1 seconds, with only whole numbers.

It also doesn't matter how the numbers in the tables were found. (With linear programming: all these lines are linear inequalities for the numbers in the tables and the `P(s)`.)

## 6. A group that reaches the formula

Turn the board so that for its width `n`

- if both sides are a multiple of 3, `n` is the smaller one;
- if only 1 side is a multiple of 3, it is `n`;
- if no side is one, and at least 1 side is 2 more than a multiple of 3, `n` is such a side;
- otherwise both sides are 1 more than a multiple of 3.

The group is a comb: a bar in row 2, and teeth that go down from it to the last row.

| `n` | bar in row 2 | teeth in columns | extra |
|---|---|---|---|
| `3a` | 2 to `n-1` | 2, 5, ..., `n-1` | |
| `3a+2` | 2 to `n-1` | 2, 5, ..., `3a-1` and `n-1` | |
| `3a+1`, with `h = 3b+1` | 2 to `n` | 2, 5, ..., `3a-1` | in rows 5, 8, ..., `h-2` also stones in columns `n-1` and `n` |

    7x6        7x8          7x7
    ......     ........     .......
    .XXXX.     .XXXXXX.     .XXXXXX
    .X..X.     .X..X.X.     .X..X..
    .X..X.     .X..X.X.     .X..X..
    .X..X.     .X..X.X.     .X..XXX
    .X..X.     .X..X.X.     .X..X..
    .X..X.     .X..X.X.     .X..X..

Each is 1 group. The stones of the bar are next to each other. A tooth is a series of stones below each other that starts in the bar. The extra stones in columns `n-1` and `n` are next to the last tooth, which is in column `3a-1 = n-2`.

**In every one exactly 2 empty points have no stone next to them.** These are the 2 top corners, or for the last comb the top left and the bottom right corner. All others have one: in row 1 there is the bar below them, and lower down no point is more than 1 column away from a tooth. In the last comb that is not true for column `n`, but there one of every 3 rows has a stone, and the last one is in row `h-2`. So `L = hn - V - 2`:

| comb | V | L |
|---|---|---|
| `n = 3a` | `(3a-2) + a(h-2)` | `2ah - a = n(2h-1)/3` |
| `n = 3a+2` | `3a + (a+1)(h-2)` | `(2a+1)h - a = (2hn - h - n + 2)/3` |
| `n = 3a+1`, `h = 3b+1` | `3ab + 2a + 2(b-1)` | `6ab + a + b + 1 = (2hn - h - n + 3)/3` |

These are the numbers of the formula. (If both sides are a multiple of 3, `n` is the smaller one here. In the table at the start that one is called `h`.) ∎

The [patterns in the main README](../README.md) for these sizes are the same combs, some of them turned a quarter or upside down.

## 7. What was checked with a computer

- `check_proof.py`: everything in part 5. As a test every number in the tables was made 1 higher and 1 lower, one at a time. It reports 332 of these 340 changes as wrong. The other 8 give a table that can also be used, and `check_proof_small_boards` finds no mistakes with these either.
- `check_proof_small_boards`: every way to put stones on boards of 4x4, 4x5, 5x4, 4x6, 6x4, 5x5, 6x3, 7x3 and 8x3 (rows x columns), counted directly from the stones. It checks lemma 1 to 4 and both tables after every column, and finds no mistakes.
- `check_proof_combs.py`: the combs of part 6 for all sizes from 4x4 to 40x40. Each is 1 group, has exactly 2 empty points without a stone next to them, and has the number of liberties of the formula.
