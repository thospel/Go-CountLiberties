# The highest number of liberties of one group, for every board

**Theorem.** Take a board of `h` rows and `n` columns, both at least 4. The highest number of liberties that one group can have is

| board | highest number of liberties |
|---|---|
| both sides a multiple of 3, `h <= n` | `h(2n-1)/3` |
| only `n` is a multiple of 3 | `n(2h-1)/3` (the same with `h` and `n` swapped) |
| both sides 1 more than a multiple of 3 | `(2hn - h - n + 3)/3` |
| all other boards: no side a multiple of 3, and at least one side 2 more than a multiple of 3 | `(2hn - h - n + 2)/3` |

Boards with a side of 1, 2 or 3 follow other formulas. [Part 7](#7-boards-with-a-side-of-1-2-or-3) has a short proof for them.

A *group* is a set of 1 or more stones that is connected through horizontal and vertical neighbours. A *liberty* is an empty point next to at least one stone. No other stones are on the board.

A quarter turn of the board changes nothing about groups and liberties, but it swaps `h` and `n`. So we may always choose which side is `h`.

## The theorem in graph theory

Go players can skip this section. The proof does not use it.

The board is the `h x n` *grid graph*: the points are the vertices, and 2 vertices are adjacent if they are horizontal or vertical neighbours. The rest of the text uses the words of Go:

| Go | graph theory |
|---|---|
| point | vertex |
| corner of a point | not a vertex: the proof draws every vertex as a unit square, and counts the corners of these squares. Together they form a grid of `h+1` rows of `n+1` corners |
| next to each other, neighbours | adjacent |
| stones | a set of vertices: those that have a stone on them |
| empty point | a vertex outside that set |
| play a stone | add a vertex to the set |
| group | a non-empty set of vertices that induces a connected subgraph |
| liberty of a group | a vertex outside the set that is adjacent to a vertex in the set |
| group that covers the board | a connected dominating set: every vertex outside the set is adjacent to one in the set |
| edge of the board | the border of the grid, not an edge of the graph |

The size of the smallest connected dominating set is the *connected domination number* of the graph. For every `h` and `n`

    highest number of liberties = hn - connected domination number

*Proof.* If a group of `S` stones covers the board, all other points are liberties, so it has `hn - S` of them. The fewer stones, the more liberties, so of these groups the smallest connected dominating sets have the most liberties. Other groups do not cover the board, but they don't have more liberties: lemma 1 below turns each of them into a group that covers the board and has at least as many. ∎

For example, on a 4x4 board the highest number of liberties is 9. The left group has 9 liberties but does not cover the board. With 2 more stones it does, and it still has 9. Its 7 stones are a smallest connected dominating set, with a `#` for each of its vertices in the graph at the right:

    . . . .        . X . .        o---#---o---o
    . X X X        . X X X        |   |   |   |
    . X . .        . X . .        o---#---#---#
    . X . .        . X X .        |   |   |   |
                                  o---#---o---o
                                  |   |   |   |
                                  o---#---#---o

    5 stones       7 stones       7 vertices
    9 liberties    9 liberties

So the theorem above is equivalent to this one:

**Theorem.** For `h` and `n` at least 4 the connected domination number of the `h x n` grid graph is

| grid | connected domination number |
|---|---|
| both sides a multiple of 3, `h <= n` | `h(n+1)/3` |
| only `n` is a multiple of 3 | `n(h+1)/3` (the same with `h` and `n` swapped) |
| both sides 1 more than a multiple of 3 | `((h+1)(n+1) - 4)/3` |
| all other grids: no side a multiple of 3, and at least one side 2 more than a multiple of 3 | `((h+1)(n+1) - 3)/3` |

Part 7 has the same table for grids with a side of 1, 2 or 3.

## The idea of the proof

Parts 1 to 5 show that no group has more liberties than the theorem says. Part 6 shows groups that have this many. The idea is short:

- Few stones means many liberties, so we look for the lowest number of stones that can reach the whole board.
- Look at the corners of the points. The first stone touches 4 corners. Each next stone shares 2 corners with a stone that it is connected to, so it touches at most 2 new ones. So `S` stones touch at most `2S + 2` corners.

      + +        + + +        + + +
       X          X X          X X
      + +        + + +        + + +
                                 X
                                + +
     1 stone    2 stones     3 stones
     4 corners  6 corners    8 corners

- At most about 1 of every 3 corners can stay untouched if every empty point must have a stone next to it. There are `(h+1)(n+1)` corners, so about `2/3 (h+1)(n+1)` of them must be touched. That takes about `(h+1)(n+1)/3` stones.

The rest of the proof makes "about" exact.

## 1. Count stones instead of liberties

A group *covers* the board if every empty point is a liberty.

**Lemma 1.** If a group has `L` liberties, there is a group with at least `L` liberties that covers the board.

Here 2 more stones make all empty points liberties. The number of liberties stays 11:

    . . . . .        . X . X .
    . X X X .        . X X X .
    . X . X .   ->   . X . X .
    . X . X .        . X . X .

    11 liberties     11 liberties
    2 other points   0 other points

*Proof.* Suppose some empty point is not a liberty. Walk from the group to that point. The walk leaves the group through a liberty, so somewhere on it a liberty is followed by an empty point that is not one. Play a stone on that liberty. The stones are still one group. That liberty is gone, but the next point of the walk has become one, so the number of liberties did not drop. Repeat this until every empty point is a liberty. That happens, because the number of empty points drops every time. ∎

A group of `S` stones that covers the board has `hn - S` liberties. So the theorem says that such a group needs at least this many stones:

| board | lowest number of stones |
|---|---|
| no side a multiple of 3, `n` is 2 more than a multiple of 3 | `(h+1)(n+1)/3 - 1` |
| `n` is a multiple of 3, and if `h` is one too, `n <= h` | `(h+1)n/3` |
| both sides 1 more than a multiple of 3 | `((h+1)(n+1) - 4)/3` |

Subtracting these from `hn` gives the formulas of the theorem. After a quarter turn if needed, every board is in one of the rows of this table. If both sides are a multiple of 3, that turn makes `n` the smaller side here, while in the theorem it is `h`.

**In parts 2 to 5 the stones are always one group that covers the board.**

## 2. Corners

Every point of the board is a small square with 4 corners. Together the points have `h+1` rows of `n+1` corners. A corner is *touched* if at least one of the points around it has a stone. This is a group of 14 stones on a 4x8 board, with `+` for the touched corners and `o` for the untouched ones:

    o + + o o o + + o
     . X . . . . X .
    o + + + + + + + o
     . X X X X X X .
    o + + + + + + + o
     . X . . X . X .
    o + + o + + + + o
     . X . . X . X .
    o + + o + + + + o

A *block* is a 2x2 square of stones in which each of the 4 stones is next to an empty point. Let

- `S` be the number of stones,
- `U` the number of untouched corners,
- `B` the number of blocks.

**Lemma 2.** At most `2S + 2 - B` corners are touched. So

    2S >= (h+1)(n+1) - 2 - (U - B)

*Proof.* Build the group one stone at a time, where each next stone is next to an earlier one. This can be done because the stones are one group. The first stone touches 4 corners. Each next stone shares 2 corners with its earlier neighbour, so it touches at most 2 new ones. If the new stone completes a block it touches fewer. In these pictures `N` is the new stone, and `*` is a corner that can be new:

    + + *          + + +          + + +
     X N            X X            X X
    + + *          + + +          + + +
                    X N            N X
                   + + *          + + +
                                   X X
                                  + + +

    no block       1 block        2 blocks

- If the new stone completes 1 block, the other 3 stones of the block already touched 3 of its corners. So at most 1 is new.
- If the new stone completes 2 blocks, none of its corners is new. The empty point next to it is in neither block, so both blocks lie on the opposite side of the new stone, one above the other or next to each other. Together their other stones touch all 4 of its corners.
- It can't complete more than 2. A stone lies in 4 squares of 2x2 points. If it is in a block it is next to an empty point, and 2 of those 4 squares contain that empty point. So a stone is in at most 2 blocks.

So each stone after the first touches at most 2 new corners, minus the number of blocks that it completes. Every block is completed by one of these stones. Together the `S` stones touch at most `4 + 2(S-1) - B = 2S + 2 - B` corners. ∎

What is left is to show that `U - B` is not too high. In the example `U` is 15, exactly a third of the 45 corners, and `B` is 0. So lemma 2 gives `2S >= 28`, and the group has the lowest number of stones.

## 3. Where untouched corners can be

**Lemma 3.**

1. Two untouched corners are never diagonal neighbours.
2. In every row and every column of corners, touched corners come in series of at least 2 next to each other. This is also true for a series at the edge of the board.

*Proof.* 1: Two diagonal neighbours are opposite corners of one point. That point is empty, so it must have a stone next to it. That stone shares a side with the point, and every side of the point has one of the 2 untouched corners at its end. So the stone would touch an untouched corner.

        .
      o---+
    . | . | .        a stone on any of the 4 points around it
      +---o          would touch one of the 2 untouched corners
        .

2: A stone that touches a corner also touches the next corner at its left or right, and the next one above or below. ∎

    never:   o            o + o        | + o        (| is the edge)
               o

    fine:    o o          o + + o      | + + o

By rule 2 `o + o` can never be found in a row or column. And if a row starts with `o`, the edge can't come after just one more `+`.

**Lemma 4.** If at least 2 of 3 corners next to each other in a row are untouched, then the 3 corners directly above them are all touched, and so are the 3 directly below them. The same is true for columns.

*Proof.* Since `o + o` is impossible, 2 of the untouched corners are next to each other. Each of the 3 corners directly above is then a diagonal neighbour of one of these 2. ∎

    + + +        + + +
    o o +        o o o
    + + +        + + +

**Lemma 5.** The number of untouched corners is

- at most 3 in a square of 3x3 corners;
- at most 2 in a square of 2x2 corners;
- at most 2 in a rectangle of 2x3 corners, unless its 3 untouched corners are one full row of 3. The same is true for 3x2 corners and one full column of 3.

These have the highest number:

    3x3:   o o o    o + +    o + +        2x3:   o o o    o + +    o o +
           + + +    o + +    o + +               + + +    o + +    + + +
           + + +    o + +    + + o

*Proof.* *2x2:* 3 untouched corners would include 2 diagonal neighbours.

*2x3:* If both rows have at most 1 untouched corner there are at most 2. Otherwise one row has at least 2 and the other one has none by lemma 4. So there are only 2, or one row is full.

*3x3:* If every row has at most 1 there are at most 3. Otherwise some row has at least 2, and the rows next to it have none. If that is the middle row there are at most 3. If it is the top row, the middle row is fully touched. A corner in the bottom row that is below an untouched one of the top row must then be touched too, otherwise that column has `o + o`. So each of the 3 columns has at most 1 untouched corner. The bottom row goes in the same way. ∎

So squares of 3x3 corners give the "1 of every 3". The work that is left is for the corners that don't fit in such squares.

## 4. Three rows or columns next to each other

The 3x3 squares don't fit when a row has 2 corners more than a multiple of 3. A 3x2 rectangle takes care of those 2, but it can have 3 untouched corners instead of the 2 that belong to "1 of every 3". This part shows that such a surplus is only possible if the stones have a block or if the rows begin in one special way.

Number the rows of corners from 0 to `h` and the columns of corners from 0 to `n`. So row `r` of the points is between rows `r-1` and `r` of the corners.

Call `o + +` at the start of a row a *triple*. A row of corners *starts with `t` triples* if it begins with `t` times `o + +`, where the very last `+` may also be an `o`:

    column  0 1 2 3 4 5 6 7
            o + + o + + o +     3 triples

In other words, columns 0, 3, ..., `3t-3` are untouched and columns 1, 4, ..., `3t-2` are touched. By rule 2 of lemma 3 the columns 2, 5, ..., `3t-4` are then touched too. For a column of corners the triples go down from the top.

In the rest of the proof `v` is the number of whole threes that fit in the height `h`, and `w` is the number of whole threes that fit in the width `n`. So `h` is `3v`, `3v+1` or `3v+2`, and `n` is `3w`, `3w+1` or `3w+2`.

**A row of `3w+2` corners never starts with `w+1` triples.** The last triple would be an untouched corner in column `3w` and one single touched corner between that and the edge.

**Lemma 6.** Take 3 rows of corners below each other and only their first `3t+2` columns. Unless all 3 rows start with `t+1` triples, they have at most `3t+2` untouched corners there, plus the number of blocks that have their centre in the middle one of these rows and in these columns.

The two ways to have one more than `3t+2` look like this for `t = 1`. At the left all 3 rows start with 2 triples. At the right there is a block:

    o + + o +        o + + + o
    o + + o +        o + + + o
    o + + o +        o + + + o

*Proof.* Take columns `3i` and `3i+1` apart, for some `i` from 0 to `t`. The other `3t` columns are `t` squares of 3x3, with at most `3t` untouched corners together. For `t = 2` there are 3 ways to do that:

      i = 0               i = 1               i = 2
    +---+-----+-----+   +-----+---+-----+   +-----+-----+---+
    |   |     |     |   |     |   |     |   |     |     |   |
    | 2 |  3  |  3  |   |  3  | 2 |  3  |   |  3  |  3  | 2 |
    |   |     |     |   |     |   |     |   |     |     |   |
    +---+-----+-----+   +-----+---+-----+   +-----+-----+---+

So the total is at most `3t+3`. If it is that high, then by lemma 5 for every `i` one of the columns `3i` and `3i+1` is full: all 3 of its corners are untouched. The columns next to a full column have no untouched corners by lemma 4.

Column 1 can't be the full one of columns 0 and 1, since column 0 would be a series of only one touched corner at the edge. So column 0 is full. If the full columns are 0, 3, ..., `3t`, then all 3 rows start with `t+1` triples. Otherwise there is a first `i` where column `3i+1` is full. The full column before that is `3i-3`, and the 3 columns between them are touched: two of them are next to a full column, and if a corner in the middle one were untouched its row would have `o + o`:

    o + + + o
     . X X .
    o + + + o
     . X X .
    o + + + o

The 2 points at the left of this picture touch untouched corners, so they are empty. They must have a stone next to them. Their neighbours at the left, above and below also touch untouched corners, so that stone is at their right. In the same way the 2 points at the right have a stone at their left. These 4 stones are a block with its centre in the middle row, since each of them is next to one of the empty points. So the total is at most `3t+2` plus the number of blocks. ∎

The next lemma is about a *strip*: 3 columns of corners next to each other, over the full height of the board. In almost every strip at most 1 of every 3 corners is untouched, if we don't count the extra one that a block allows. There is one exception. If `h` is a multiple of 3, call a column of corners *regular* if exactly the corners in rows 0, 3, 6, ..., `h` are untouched.

**Lemma 7.** A strip has at most `h+1` untouched corners, plus the number of blocks with their centre in its middle column, unless its middle column is regular.

*Proof.* There are 3 sorts of heights.

*`h+1` is a multiple of 3.* Then the strip is a pile of 3x3 squares, each with at most 3.

*`h+1` is 2 more than a multiple of 3*, so it is `3v+2`. After a quarter turn of the board the strip is 3 rows of `3v+2` corners. That is all of what lemma 6 looks at if `t` is `v`, and the exception in that lemma does not happen, because no row of `3v+2` corners starts with `v+1` triples.

*`h+1` is 1 more than a multiple of 3*, so it is `3v+1`. Take the 3 corners in row `3i` of the strip apart, for some `i` from 0 to `v`. The rest is `v` squares of 3x3, with at most `3v` untouched corners. So if the strip has more than `3v+1`, at least 2 of the 3 corners in row `3i` are untouched, and that is true for every `i`. These 2 are not `o + o`, so one of them is in the middle column and has the other one next to it. The corners directly above and below the middle one are diagonal neighbours of that other one, so they are touched. So in the middle column exactly rows 0, 3, ..., `3v` are untouched: it is regular. ∎

    o o +
    + + +
    + + +
    + o o       a regular column in the middle
    + + +
    + + +
    o o +

Here are the strips of a group on a 4x5 board and of one on a 4x8 board, drawn a bit apart. Each strip has the highest number, 5 untouched corners:

    o + +   + + o        o + +   o o o   + + o
    o + +   + + o        o + +   + + +   + + o
    o + +   + + o        o + +   + + +   + + o
    o + +   + + o        o + +   o + +   + + o
    o + +   + + o        o + +   o + +   + + o

**Lemma 8.** Suppose a row of corners starts with `t` triples. Take 2 rows below each other: this row and one next to it, or the 2 rows directly above it. They have at most `2t+2` untouched corners in their first `3t+2` columns.

                        +-----+-----+---+
    2 rows              |  2  |  2  | 2 |     at most 6 = 2t+2
                        |     |     |   |
                        +-----+-----+---+
    row with 2 triples   o + + o + + ? ?

*Proof.* Split these columns in `t` times 3 columns, one for each triple, and 2 more columns. The 2 more columns are a 2x2 square with at most 2 untouched corners. The 2x3 rectangle of a triple also has at most 2, unless one of its rows is `o o o`. We show that this is impossible.

Call the row with the triples `y`. The triple begins with `o +`, so row `y` itself is not `o o o` there. In a row next to `y` the middle corner of the rectangle is a diagonal neighbour of that `o`, so it is touched. That leaves the upper one of the 2 rows directly above `y`:

    o o o     2 rows above y
    + + +     touched by lemma 4
    o + ?     y

This has `o + o` in its first column, which is impossible. ∎

## 5. The lowest number of stones on every board

### No side is a multiple of 3, and `n` is 2 more than a multiple of 3

There are `n+1` columns of corners, which is a multiple of 3. Split them in strips of 3 columns and use lemma 7 for each strip. There are no regular columns, because `h` is not a multiple of 3. No block is counted twice, since each has only one centre.

Together `U - B <= (h+1)(n+1)/3`. Lemma 2 gives `2S >= 2(h+1)(n+1)/3 - 2`, so `S >= (h+1)(n+1)/3 - 1`. ∎

### `n` is a multiple of 3, and if `h` is one too, `n <= h`

Now there are `n+1` columns of corners, 1 more than a multiple of 3. So we take 1 column apart and split the others in `n/3` strips. The separate column can't be completely untouched:

**Lemma 9.** Every row and every column of corners inside the board has at least 2 touched corners. Here "inside" means: not the first or the last one.

*Proof.* Suppose a row inside the board is completely untouched. Then the points directly above and directly below it are all empty, so the group is completely above it or completely below it. The next row of corners at the other side is then completely untouched too. But 2 complete rows of untouched corners next to each other have untouched diagonal neighbours, which is impossible by lemma 3. So some corner in the row is touched, and by lemma 3 never just 1. The same is true for columns. ∎

This is only true because the stones are one group. Here a complete row of untouched corners separates the stones:

    o o o o o o o        . . . . . .
    + + + + + + +        X X X X X X
    + + + + + + +        . . . . . .
    o o o o o o o        . . . . . .
    + + + + + + +        X X X X X X
    + + + + + + +        . . . . . .
    o o o o o o o

We show that on every board of this sort

    U - B <= (h+1)n/3 + h - 1

There are `(h+1)(n+1)` corners, so lemma 2 then gives `2S >= 2(h+1)n/3`. So `S >= (h+1)n/3`.

**No column of corners is regular.** This is always so if `h` is not a multiple of 3. Take column 3 apart. Then `n/3` strips are left: 1 at its left and the others at its right. This is a group of 10 stones on a 4x6 board:

    . X . . . .        o + +   o   o o o
    . X X X X X        o + +   +   + + +
    . X . . X .        o + +   +   + + +
    . X . . X .        o + +   o   + + o
                       o + +   o   + + o

                         5     3     5

- By lemma 7 each strip has at most `h+1` untouched corners, plus the blocks with their centre in its middle column.
- Column 3 is inside the board, since `n` is at least 6. By lemma 9 it has at most `h-1` untouched corners.

Together that is the limit. In the example every part has its highest number, so the group has the lowest number of stones.

**Some column of corners is regular.** Then `h` is a multiple of 3 too, so `h = 3v` and `n = 3w`, with `w <= v`. Then take another column apart: the regular one if its number is a multiple of 3, and otherwise the column next to it that has such a number. It can only be untouched in rows 0, 3, ..., `3v`, since all other corners next to a regular column are diagonal neighbours of an untouched one:

    o   ?
    +   +
    +   +
    o   ?       a regular column and the one next to it
    +   +
    +   +
    o   ?

Again `w` strips are left. Lemma 7 doesn't help for a strip with a regular middle column, so this time we only use 3x3 squares. For these we count row 3 separately:

- Outside row 3 each strip consists of `v` squares of 3x3, so it has at most `3v` untouched corners there.
- Outside row 3 the separate column has at most `v` untouched corners.
- Row 3 is inside the board, so by lemma 9 it has at most `n-1` untouched corners.

Together

    U <= 3vw + v + 3w - 1

The limit that we want is `(3v+1)w + 3v - 1 = 3vw + w + 3v - 1`. That is at least as high, since `w <= v`. So `U` is not above the limit, and `U - B` is not either, since `B` is never negative. ∎

### Both sides are 1 more than a multiple of 3

In this case `h = 3v+1` and `n = 3w+1`. There are `3v+2` rows and `3w+2` columns of corners.

Take a row of corners that starts with the most triples. Call it row `y`, and let `t` be its number of triples (this can be 0). We know that `t` is at most `w`. Split the corners in a left part of `3t+2` columns and a right part of the other `3(w-t)` columns:

               3t+2 columns       3(w-t) columns
            +------------------+-----+-----+-----+
            | 3 rows           |     |     |     |
            +------------------+     |     |     |
            | 3 rows           |     |     |     |
            +------------------+  3  |  3  |  3  |
    row y ->| 2 rows           |     |     |     |
            +------------------+     |     |     |
            | 3 rows           |     |     |     |
            +------------------+-----+-----+-----+

This is an example with 20 stones on a 7x7 board, so `v` and `w` are both 2. No row starts with more than 1 triple. Row 3 starts with 1 triple, so `y = 3` and `t = 1`:

    . . . . . X .        o o o o o | + + o
    X X X X . X .        + + + + + | + + o       5 + 3
    . X . . . X .        + + + + + | + + o
    . X . . . X .        ----------+
    . X . X X X .        o + + o o | + + o  <- y
    . X X X . X .        o + + + + | + + o       4 + 2
    . X . . . X .        ----------+
                         o + + + + | + + o
                         o + + + + | + + o       5 + 3
                         o + + o o | + + o

The numbers at the right are the untouched corners in the left and in the right part. Each part has the highest number that the proof allows: 5 for 3 rows and 4 for 2 rows in the left part, and 8 for the strip in the right part. So this group has the lowest number of stones.

*Left part.* Split its rows in 2 rows that are chosen for lemma 8 and `v` times 3 rows. The number of rows above the 2 rows must be a multiple of 3. That can always be done: if `y` is a multiple of 3 take rows `y` and `y+1`, if it is 1 more take `y-1` and `y`, and if it is 2 more take the 2 rows directly above it, `y-2` and `y-1`.

- The 2 rows have at most `2t+2` untouched corners.
- No row starts with `t+1` triples, so by lemma 6 each of the `v` times 3 rows has at most `3t+2`, plus the blocks with their centre in its middle row.

*Right part.* Split this in `w-t` strips of 3 columns. By lemma 7 each has at most `3v+2` untouched corners, plus the blocks with their centre in its middle column.

Again no block is counted twice. So

    U - B <= (2t+2) + v(3t+2) + (w-t)(3v+2) = 3vw + 2v + 2w + 2

The number `t` has dropped out. There are `9vw + 6v + 6w + 4` corners, so lemma 2 gives `2S >= 6vw + 4v + 4w`. So `S >= 3vw + 2v + 2w = ((h+1)(n+1) - 4)/3`. ∎

So no group has more liberties than the theorem says.

## 6. A group that reaches the formula

Turn the board so that for its width `n`

- if both sides are a multiple of 3, `n` is the smaller one;
- if only 1 side is a multiple of 3, it is `n`;
- if no side is one, and at least 1 side is 2 more than a multiple of 3, `n` is such a side;
- otherwise both sides are 1 more than a multiple of 3.

The groups are the patterns that Ton Hospel, the author of this repository, found for these boards. The [main README](../README.md) shows them under *Hypothesis* and in the examples before that, some of them turned a quarter or upside down. Each is a comb: a bar in row 2, and teeth that go down from it to the last row.

| `n` | bar in row 2 | teeth in columns | extra |
|---|---|---|---|
| `3w` | 2 to `n-1` | 2, 5, ..., `n-1` | |
| `3w+2` | 2 to `n-1` | 2, 5, ..., `3w-1` and `n-1` | |
| `3w+1`, with `h = 3v+1` | 2 to `n` | 2, 5, ..., `3w-1` | in rows 5, 8, ..., `h-2` also stones in columns `n-1` and `n` |

    7x6        7x8          7x7
    ......     ........     .......
    .XXXX.     .XXXXXX.     .XXXXXX
    .X..X.     .X..X.X.     .X..X..
    .X..X.     .X..X.X.     .X..X..
    .X..X.     .X..X.X.     .X..XXX
    .X..X.     .X..X.X.     .X..X..
    .X..X.     .X..X.X.     .X..X..

Each is 1 group. The stones of the bar are next to each other. A tooth is a series of stones below each other that starts in the bar. The extra stones in columns `n-1` and `n` are next to the last tooth, which is in column `3w-1 = n-2`.

**In every one exactly 2 empty points have no stone next to them.** These are the 2 top corners, or for the last comb the top left and the bottom right corner. All others have one: in row 1 there is the bar below them, and lower down no point is more than 1 column away from a tooth. In the last comb that is not true for column `n`, but there one of every 3 rows has a stone, and the last one is in row `h-2`. So with `S` stones there are `hn - S - 2` liberties:

| comb | stones | liberties |
|---|---|---|
| `n = 3w` | `(3w-2) + w(h-2)` | `2wh - w = n(2h-1)/3` |
| `n = 3w+2` | `3w + (w+1)(h-2)` | `(2w+1)h - w = (2hn - h - n + 2)/3` |
| `n = 3w+1`, `h = 3v+1` | `3w + w(3v-1) + 2(v-1)` | `6vw + v + w + 1 = (2hn - h - n + 3)/3` |

These are the numbers of the formula. (If both sides are a multiple of 3, `n` is the smaller one here, and in the theorem that one is called `h`.) ∎

## 7. Boards with a side of 1, 2 or 3

On these boards it is enough to count the stones in each column. Turn the board so that the shorter side is `h`, so `h <= n`.

**Theorem.** If `h` is 1, 2 or 3, the highest number of liberties that one group can have is

| board | highest number of liberties | lowest number of stones that covers the board |
|---|---|---|
| `1x1` | 0 | 1 |
| `1x2` | 1 | 1 |
| `h = 1`, `n >= 3` | 2 | `n-2` |
| `2x3` | 4 | 2 |
| `h = 2`, `n` not 3 | `n` | `n` |
| `h = 3` | `2n` | `n` |

The last column is also the connected domination number of the `h x n` grid graph.

These groups have that many liberties:

    1x1    1x2    1x6       2x3    2x6       3x6
    X      X.     .XXXX.    .X.    XXXXXX    ......
                            .X.    ......    XXXXXX
                                             ......

    0      1      2         4      6         12 liberties

What is left is to show that no group has more. By lemma 1 we only need to look at groups that cover the board. Such a group has `hn - S` liberties, so we look for the lowest number of stones `S`.

**Lemma 10.** Take a group that covers a board of `h` rows and `n >= 2` columns.

1. Every column has a stone, except maybe the first and the last one.
2. If the first column has no stone, the column next to it is full of stones. The same is true for the last column.

*Proof.* 1: Suppose a column that is not the first or the last one has no stone. A group can't cross a column without stones, so all stones are at the same side of that column. Then the points directly at its other side have no stone next to them. In the left picture these points are marked with `!`.

2: A point in the first column can only have stones next to it in the first and the second column. If the first one has none, every point of it needs the stone in the second column.

    X X . ! .        . X
    X . . ! .        . X X X
    X X . ! .        . X

    1: impossible    2: column 2 is full

∎

*Proof of the theorem.*

**1 row.** By lemma 10 all points have a stone except maybe the first and the last one. So there are at most 2 liberties. A board of 1 or 2 points has at most 0 or 1, because the group has at least 1 stone.

**2 or 3 rows.** We show that there are at least `n` stones, except on the `2x3` board.

- *2 columns.* If both have a stone there are at least 2 stones. If one of them has none, the other one is full and has `h >= 2` stones.
- *3 columns.* If all 3 have a stone there are at least 3 stones. Otherwise column 2 is full and has `h` stones. That is 3 stones on the `3x3` board, but only 2 on the `2x3` board.
- *4 or more columns.* Column 2 has a stone. If column 1 has one too, these 2 columns have at least 2 stones. If not, column 2 is full, so it has at least 2 stones by itself. The same is true for the last 2 columns, and these are other columns than the first 2. Every column between these 4 has at least 1 stone. Together that is at least `n` stones.

With at least `n` stones there are at most `hn - n` liberties: `n` for 2 rows and `2n` for 3 rows. On the `2x3` board there are at least 2 stones, so at most 4 liberties. ∎

## 8. Checks with a computer

The proof does not depend on a program. The same proof is also written in Lean 4, in [lean](../lean/README.md), where a computer checks every step of it. That includes the theorem in graph theory.

`make check_single_proof` looks for mistakes in a different way, by trying examples:

- `check_proof_small_boards` checks parts 1 to 5 directly from the stones: for every way to put stones on small boards, and for many random groups on larger ones.
- For boards with a side of 1, 2 or 3 the same program checks part 7, for every way to put stones on boards of up to `1x12`, `2x8` and `3x6`.
- `check_proof_combs.py` checks the combs of part 6 for all sizes from 4x4 to 40x40.
