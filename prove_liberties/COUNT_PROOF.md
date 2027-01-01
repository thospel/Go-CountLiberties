# The best groups on boards with a side that is a multiple of 3

On most boards very many groups have the highest number of liberties. On 10x10 there are 334,464 of them. But on 9x9 there are only 36, and it is 36 again on 12x12, on 15x15 and on every larger square board with a side that is a multiple of 3. This text shows all the best groups on boards with such a side, and proves that there are no others.

**Theorem.** Take a board with both sides at least 4, and at least one side a multiple of 3. Groups that only differ by turning or mirroring the board count as different groups.

| board | groups with the highest number of liberties | of these cover the board |
|---|---|---|
| square, side at least 9 | 36 | 16 |
| 6x6 | 44 | 24 |
| one side is 6, the other side is `m`, not 6 | `m + 16` | `m + 6` |
| all others | 18 | 8 |

[PROOF.md](PROOF.md) proves how many liberties these groups have. We use its words, like *cover*, *corner* and *touched*, and some of its results. In graph theory the last column counts the smallest connected dominating sets of the grid graph. For square boards that is [A381730](https://oeis.org/A381730) in the OEIS.

Turn the board so that its width `n` is a multiple of 3. If both sides are one, let `n` be the smaller side. So `n = 3w` with `w` at least 2, and the height `h` is at least 4. By part 5 of PROOF.md a group that covers this board has at least `(h+1)w` stones. So the highest number of liberties is `hn - (h+1)w`.

## 1. The best groups

Start with the comb of part 6 of PROOF.md. It has a bar in row 2, and teeth in columns 2, 5, ..., `n-1` that go down from the bar to the last row. It has the highest number of liberties, but does not cover the board: the 2 points marked with `!` have no stone next to them.

    ! . . . . . . . !
    . X X X X X X X .
    . X . . X . . X .
    . X . . X . . X .
    . X . . X . . X .
    . X . . X . . X .

One *extra stone* at the left end of the bar takes care of the left one. There are 2 places for it: on top of the first tooth or at the end of the bar.

    . . . . .        . X . . .        . . . . .
    . X X X X        . X X X X        X X X X X
    . X . . X        . X . . X        . X . . X
    . X . . X        . X . . X        . X . . X

    no extra stone   on the tooth     on the bar

The extra stone takes the place of a liberty, but the corner point of the board becomes one. So the number of liberties stays the same, and there are 3 choices that are equally good. At the right end there are also 3 choices. That gives `3 x 3 = 9` best groups. In `2 x 2 = 4` of them both ends have an extra stone, and these cover the board.

With the board upside down the bar is in row `h-1`, and the teeth go up. That gives as many groups again. Together that is **18** best groups, and **8** of them cover the board.

On 2 sorts of boards there are more.

**Width 6.** Here are only 2 teeth, in columns 2 and 5. If both have their extra stone on the tooth, they are 2 full columns, and the bar only has to connect them. It can do that in any row:

    . X . . X .      . X . . X .      . X X X X .
    . X X X X .      . X . . X .      . X . . X .
    . X . . X .      . X X X X .      . X . . X .
    . X . . X .      . X . . X .      . X . . X .
    . X . . X .      . X . . X .      . X . . X .

All of these cover the board with the same number of stones. We already have the ones with the bar in row 2 and in row `h-1`, so there are `h-2` new ones. That makes `18 + (h-2) = h+16` best groups, and `8 + (h-2) = h+6` of them cover the board. If the board is not a square, `h` is the `m` of the table.

**Squares.** On a square board we can also turn all these groups a quarter, so that the teeth lie down. That doubles the numbers: `2 x 18 = 36` and `2 x 8 = 16`, and for 6x6 they are `2 x 22 = 44` and `2 x 12 = 24`. No group is counted twice: if the teeth stand, column 3 only has the one stone of the bar. If they lie down, it has a stone of each tooth.

These are the numbers of the theorem. What is left is to show that there are no other best groups.

## 2. No other best group covers the board

In this part the stones are one group that covers the board with the lowest number of stones, `(h+1)w`. We show that it is one of the groups of part 1.

### Bridges

Part 5 of PROOF.md takes column 3 of the corners apart and splits the others in `w` strips of 3 columns. This is one of the combs on a 6x9 board:

    o + +   o   o o o   o o o
    o + +   +   + + +   + + +
    o + +   +   + + +   + + +
    o + +   o   + + o   + + o
    o + +   o   + + o   + + o
    o + +   o   + + o   + + o
    o + +   o   + + o   + + o

It finds that `U - B`, the number of untouched corners minus the number of blocks, is at most `(h+1)w + h-1`:

- at most `h+1` for each of the `w` strips;
- at most `h-1` for column 3, because a column of corners inside the board has at least 2 touched corners (lemma 9).

Lemma 2 says that `U - B` is at least `(h+1)(n+1) - 2 - 2S`. For our `S = (h+1)w` stones that is `(h+1)w + h-1` too. So there is no room at all: every part has exactly the highest number. In column 3 exactly 2 corners are touched.

There is nothing special about column 3. We can take any of the columns 3, 6, ..., `n-3` apart and find the same for that one.

There is one exception: if `h` is a multiple of 3 too and some column of corners is regular. Then PROOF.md counts row 3 separately, and finds that `U` is at most `3vw + v + 3w - 1`, where `h = 3v`. The limit above is `3vw + w + 3v - 1`. These are only equal if `v = w`, so if the board is a square. Then exactly 2 corners of row 3 are touched. Again there is nothing special about row 3: the same is true for rows 6, 9, ..., `h-3`. In this case we give the board a quarter turn, so that these rows become columns.

**Lemma 11.** In each of the columns 3, 6, ..., `n-3` of corners exactly 2 corners are touched, and these are next to each other. On a square board this can need a quarter turn first.

*Proof.* We have just seen that exactly 2 are touched. By lemma 3 touched corners come in series of at least 2. ∎

If the board needs that quarter turn, it stays turned for the rest of this part. So from here on lemma 11 is true for the board as it lies.

For the stones this means that the group can cross such a line of corners in only one place:

**Lemma 12.** Let `c` be one of the columns 3, 6, ..., `n-3`. Columns `c` and `c+1` of the points have exactly 2 stones, next to each other in the same row. We call them a *bridge*. The columns at both sides, `c-1` and `c+2`, have a stone in every row that is at least 2 away from the row of the bridge.

      c
    X . . X
    X . . X
    ? . . ?
    ? X X ?     the row of the bridge
    ? . . ?
    X . . X

*Proof.* Column `c` of the corners is the line between columns `c` and `c+1` of the points. Each point of these 2 columns has 2 corners on that line, one above the other. Only in one row both are touched. So in all other rows the 2 points are empty.

Take a row that is at least 2 away from that one. The point in column `c` is empty, and so are the points above it, below it and at its right. It must have a stone next to it, so there is one at its left, in column `c-1`. In the same way there is a stone in column `c+2`.

The board has at least 4 rows, so there is such a row. So the group has stones at both sides, and it must cross columns `c` and `c+1`. It can only do that with a stone in both columns in the one row that is left. ∎

There are `w-1` bridges. The columns 2, 5, ..., `n-1` that they connect are the *teeth*. We don't know yet that the bridges are all in the same row, or that the teeth are full of stones.

### The teeth

**Lemma 13.** A tooth between 2 bridges has at least `h-1` stones. If it has exactly `h-1`, both bridges are in row 2 and the tooth has no stone in row 1, or both are in row `h-1` and the tooth has no stone in row `h`.

*Proof.* The group has to come from the bridge at the left to the one at the right, and it can only do that through the tooth. So the tooth has stones in the rows of both bridges and in all rows between them.

Suppose the tooth has an empty point. By lemma 12 it is in a row next to the row of each bridge. It is not between the bridges, so both bridges are in the same row, and the empty point is directly above or below that row.

    . . .        . X .
    X X X        . . .     <- empty point
    . X .        X X X
    . X .        . X .

    possible     the upper stone is cut off

Beyond the empty point there can't be a row any more. Otherwise the tooth has a stone there, by lemma 12. The columns next to the tooth are empty except for the bridges, so the stones beyond the empty point would not be connected to the rest. So the empty point is in row 1 and the bridges are in row 2, or the empty point is in row `h` and the bridges are in row `h-1`. Since `h` is at least 4 only one of these is possible, so there is only 1 empty point. ∎

**Lemma 14.** Columns 1 and 2 have at least `h` stones together. If they have exactly `h`, they look like the left end of one of the combs in part 1:

- all stones are in column 2;
- or the bridge is in row 2, column 2 is full except for row 1, and column 1 only has a stone in row 2;
- or the same upside down, with the bridge in row `h-1`.

The last 2 columns are the same in the mirror.

    . X . .        . . . .        X X . .
    . X X X        X X X X        X . . .     <- empty point
    . X . .        . X . .        X X X X
    . X . .        . X . .        . X . .

    h stones       h stones       more than h

*Proof.* The only way from these 2 columns to the rest of the group is the bridge. So column 2 has a stone in the row of the bridge. By lemma 12 only the 2 points directly above and below that one can be empty.

*Column 2 is full.* That is already `h` stones, so column 1 is empty if there are exactly `h`.

*Column 2 has an empty point that is not at the edge of the board.* By lemma 12 there is a stone beyond it. The way from there to the bridge has to go around the empty point, through column 1. That takes at least 3 stones in column 1, while at most 2 are missing in column 2. So there are more than `h` stones.

*The only empty point of column 2 is at the edge of the board*, say in row 1. Then the bridge is in row 2. The corner point of the board, at the left of the empty point, must have a stone or have one next to it. If it has a stone itself, that stone must be connected to the group. Either way there is a stone below it, in row 2. So there are at least `(h-1) + 1 = h` stones, and if there are exactly `h` that is the only one in column 1. Row `h` goes in the same way. Since `h` is at least 4, the empty point can't be at both edges at once. ∎

### Put the parts together

Split the columns of points in `w` times 3 columns, with a tooth in the middle of each:

    | 1  2  3 | 4  5  6 | 7  8  9 |
    | .  .  . | .  .  . | .  .  . |
    | X  X  X | X  X  X | X  X  X |
    | .  X  . | .  X  . | .  X  . |
    | .  X  . | .  X  . | .  X  . |
    | .  X  . | .  X  . | .  X  . |
    | .  X  . | .  X  . | .  X  . |

- The first 3 columns have at least `h` stones in columns 1 and 2, and 1 stone of a bridge in column 3. The last 3 columns are the same in the mirror.
- All others have at least `h-1` stones in the tooth, and a stone of a bridge at both sides.

So each has at least `h+1` stones. Together there are exactly `(h+1)w`, so each has exactly `h+1`, and lemmas 13 and 14 say how they look.

*`n` is at least 9.* Every tooth between 2 bridges has its bridges both in row 2 or both in row `h-1`. So all bridges are in the same one of these rows, and together with the stones between them they are the bar of the comb. Both ends are as in lemma 14: an extra stone on the tooth or on the bar. So the group is one of part 1.

*`n` is 6.* There is only 1 bridge. In row 2 or `h-1` both ends are as in lemma 14, which are again the groups of part 1. In any other row both teeth are full and there are no other stones. Those are the combs for width 6. ∎

## 3. No other best group at all

Now take a best group that does not cover the board. The proof of lemma 1 plays stones on liberties, one by one, until the group covers the board. The number of liberties never drops. It was already the highest one, so it stays the same all the time. In the end the group is one that we know from part 2.

Now go back, and take these stones away again. So we start with one of the combs that cover the board, and each time we take away a stone, such that the rest is still one group with the same number of liberties. Which stones can that be?

*Not a stone with 2 or more stones next to it.* A comb has no loops, so without that stone it falls apart.

*Not the end of a tooth*, unless it is an extra stone. This is an end like `E`:

    . X . . X .
    ! E ! . X .

The 2 points marked with `!` only have `E` next to them: the bar is not in this row or the next one, and the only stones outside the bar and the teeth are extra stones, which are next to the bar. So these 2 liberties are lost, and only the point of `E` itself becomes one.

*So it is an extra stone.* All stones of a comb that are not an extra stone or the end of a tooth have at least 2 stones next to them. This stays true after an extra stone is gone: it was next to the stone where the bar meets the first or the last tooth, and that one still has a stone of the bar and one of the tooth next to it.

So the group is a comb with one or both extra stones missing. All of these are in part 1. ∎

## Checks with a computer

The proof does not depend on a program. Lean 4 has checked every step of it, see [lean](../lean/README.md#the-best-groups-on-boards-with-a-side-that-is-a-multiple-of-3).

`prove_liberties --count`, with and without `--cover`, counts the groups without using this theorem. It agrees for heights 6 and 9 with widths 4 to 16, for height 12 with widths 4 to 15, and for heights 7 and 10 with widths 6, 9, 12 and 15.
