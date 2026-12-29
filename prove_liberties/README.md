# prove_liberties

This program proves, for one board height, that no group on any board of that height has more liberties than the [formula](../README.md#hypothesis) says. It works if the height is a multiple of 3 and covers every width from the height up.

    make
    ./prove_liberties 18
    make test

It needs g++ with OpenMP, nothing else. Perl and the rest of this repository are not used. `./prove_liberties --help` shows the options.

| height | time | memory |
|---|---|---|
| 21 | 0.1 s | 10 MB |
| 24 | 0.5 s | 26 MB |
| 27 | 5 s | 0.12 GB |
| 30 | 36 s | 0.4 GB |
| 33 | 8 minutes | 2.3 GB |

(4 cores of a 2.1 GHz Xeon.) Estimate for height 36: 2 hours and 20 GB.

What it does not do:

- It does not show boards. Use `count_liberties --solution` for that.
- Smaller widths are not covered. A board of height 27 and width 20 is a board of height 20 and width 27 turned a quarter, so it belongs to height 20.
- For other heights use `count_liberties --count_chains <height>`. There the method below would work with a higher limit, but it is slower.

That a group with as many liberties as the formula exists is shown by the patterns in the main README. So together with this proof the formula is exact.

# The proof

`h` is the height, a multiple of 3 and at least 6. `n` is the width, `n >= h`. Positions are (board column, row). Row 0 is the top row.

## 1. Waste

Take a group with `s` stones and `L` liberties on a board of `h x n` points. A stone has 4 sides. Call the number of connections between neighbouring stones minus `s-1` the number of *loops* (4 stones in a square are also a loop). A connected group has at least 0 of them. Define

    waste = 2 * loops
          + 1 for each side of a stone against the edge of the board
          + d-1 for each liberty that touches d stones
          + 2 for each empty point that touches no stone

**Lemma 1.** `waste = 2hn + 2 - 3L`.

*Proof.* The `4s` sides of the stones are against other stones (`2(s-1+loops)` sides), against the edge (`e` sides) or against liberties (`L + r` sides, where `r` is the sum of all `d-1`). So `L = 2s + 2 - 2 loops - e - r`. If `u` is the number of empty points without stones next to them then `hn = s + L + u`, so `s = hn - L - u`. Fill that in: `3L = 2hn + 2 - (2 loops + e + r + 2u)`. ∎

So more liberties means less waste. The formula gives `L = h(2n-1)/3` for `n >= h`, which is a waste of `h+2`. One liberty more is a waste of `h-1`. So **a group beats the formula exactly if its waste is at most `h-1`**. This number is the *budget* `B`. It does not depend on the width.

## 2. Which groups have to be considered

If any group on a board beats the formula, then so does a group with the maximum number of liberties. Of all groups with the maximum take those with the fewest stones, and of those one with the fewest stones in the top and bottom row together. Call such a group *lean*. It has more than one stone. Upside down or turned by 180 degrees it is still lean.

**Lemma 2.** For every stone of a lean group in the top or bottom row:

- its neighbour one row inwards is a stone;
- the points at its left and right are on the board, and are liberties that touch no other stone.

*Proof.* The comment about `PRUNE_SIDES` at the start of `CountLiberties.xs` shows two things for these groups. A stone the group can do without (the others stay connected) has at least 2 liberties that touch no other stone. And no two stones are next to each other in the top or bottom row. So a stone there only touches the stone one row inwards, and the group can do without it. It therefore has 2 liberties for itself, and only the points at its left and right can be these. ∎

## 3. Columns

The board is built point by point, board column after board column from left to right, each from top to bottom. The *front* is the last known point of every row. For each front the program remembers a *column*:

- the rows with a stone;
- the rows with an *open* point: an empty point that touches no stone so far;
- the number of chains, sets of connected stones. It does not remember which stones are connected;
- whether the newest point is *joined*: it is a stone, and the point at its left and the point below that one are stones too. Then the newest point and the front point below it are certainly in the same chain;
- the waste that is certain so far.

If several ways to put stones lead to equal columns that differ only in waste, the lowest waste is kept.

Adding a point has these effects. "Left" is the point at its left, "above" the point above it.

| new point | chains | added waste |
|---|---|---|
| empty | same | 1 if left and above are stones; 2 if left was open, since nothing can touch it anymore |
| stone | +1 if left and above are no stones; same if one of them is; if both are: same (a loop) or -1 (two chains join) | 1 for each side against the edge of the board; 1 for each of left and above that already was a liberty; 2 for a loop |

If left and above are both stones the program does not know if they are in the same chain, so it makes both columns. Only if the previous point was joined they certainly are, and then there is just the loop.

A column is impossible if a chain has no stone in the front, since then it can never be connected to anything. So there must be at least as many series of adjacent front stones as chains. (The newest point and the front point below it do not touch, so a series ends there, unless they are joined.) The only exception is one chain and no stones in the front: the group is finished.

By lemma 2 these can also be left out:

- a stone in the top or bottom row if left is not open, or if there is no left;
- an empty point below a stone in the top row, and a stone in the bottom row that has no stone above it;
- a stone in the second row if the point above it is a liberty. (Only a stone at its left can have made it one.) In the same way a stone in the row above the bottom row if the front has a stone in the bottom row.

**Lemma 3.** Take a lean group and look at its first `i` points, `X`. Let `w(X)` be the waste that belongs to them: loops within X, sides against the edge, `d-1` for each liberty with `d >= 1` stones in X, and 2 for each empty point that touches no stone of X and is not in the front. As long as the program does not drop columns because of their waste, it has a column after `i` points with the stones, open points, number of chains and joined point of X, and with at most waste `w(X)`.

*Proof.* This is true for 0 points. Adding the next point of the group is one of the possibilities in the table, none of the rules above forbids it, and it adds the same waste to X as to the column, because that only depends on the front and on whether two chains join. ∎

It is possible that the column is made by other stones than those of X, and even by stones that can't be one group. That does not matter: there are only more columns than needed. It also means that the program can find something that beats the formula while no group does. Then nothing is proven.

**Lemma 4.** `w(X)` never decreases when a point is added. (Nothing in the table is negative.)

## 4. Cutting a group in two

Cut a group after some number of complete board columns. The left part is X. The right part, turned by 180 degrees, is also the start of building a group: call it Y. Let X have `k` chains and Y `k'`.

**Lemma 5.** The waste of the group is `w(X) + w(Y) + cost`, where cost is

- 2 for every contact between a stone of X and a stone of Y above the first `k+k'-1`
- 1 for every contact between a stone and a liberty of the other part
- 2 for every open point of X or Y that has no stone of the other part next to it

If Y has no points the edge of the board takes its place. That costs 1 for every stone and 2 for every open point of the front. The cost is at least 0.

*Proof.* A group with `s` stones in X and `s'` in Y has `s-k` + loops of X connections in X, the same for Y, plus the contacts between the parts. That minus `s+s'-1` gives the loops: those of X, those of Y and the number of contacts minus `k+k'-1`. This is at least 0 since connecting `k+k'` chains takes `k+k'-1` contacts. The other terms follow by counting what each point still gets. ∎

**Lemma 6.** If the group has a waste below `2h`, then after each number of complete board columns except all of them, X has at most as many chains as its front has series of adjacent stones.

*Proof.* Otherwise some chain has no stone in the front. Nothing can be connected to it anymore, so it is the complete group and there is no stone in the last board column of X, nor to the right of it. Then the last board column of the board and the one before it have no stones. So all `h` points of the last one touch no stone, which is a waste of `2h`. ∎

## 5. Looking ahead

Take a column after some number of points, with waste `w` and `k` chains. Can it still reach the end of a certain later board column, the *target*, with a waste of at most `W`? For a group these two things are true:

- the points that are added until then waste at most `W - w`;
- the number of chains at the target is `k`, plus the stones that start a chain, minus the joins. By lemma 6 it is at most the number of series of adjacent stones in the front there.

Divide the rows into *strips* of some rows each. Every added point is in one strip, so the waste that is added is the sum over the strips. The same is true for the starts of chains and the joins. And the number of series in the front is at most the sum of the numbers of series in the strips. Define for one strip

    room = series of adjacent stones in the strip at the target - starts of chains + joins

where the starts and joins are those in that strip until the target. Then the sum of the room of all strips must be at least `k`.

For each strip the program calculates tables with the highest room for each number of added points, each pattern of stones, open points and liberties in the strip, and each highest waste `v` in this strip. That goes backwards, starting at the target. It tries everything the next point can be, with the rules of section 3 for that point. What is not known is guessed in the best way:

- The point above the first row of a strip is not known (except for the top row of the board). It costs nothing. A stone never starts a chain because of it, and always joins if there also is a stone at its left. An empty point can be open or a liberty, unless the point at its left is a stone.
- The point below the last row of a strip can be a stone. So when it is added an open point in the last row may become a liberty.
- A stone between stones at its left and above it can always join. It isn't checked if there is a chain to join with.

So the table never has less room than a real group. The column is dropped if `room(strip 1, v1) + room(strip 2, v2) + ... < k` for every choice of `v1 + v2 + ... = W - w`.

**Lemma 7.** Take a lean group with a waste below `2h`, and let X be its part up to the target. If `w(X) <= W` then looking ahead to the target with `W` never drops the columns of lemma 3 for that group.

*Proof.* The waste of such a column is at most that of the points added so far, and the same is true for `X`, where the next points add the same waste to both. So the points until the target add at most `W - w`. These points are one of the possibilities the tables were made with, so with `v1, v2, ...` the waste in each strip the sum of the room is at least `k`. ∎

**Looking ahead to the right edge.** If the target is the last board column, the waste at the edge can be included. In the tables the front at the target then costs 1 for each stone and 2 for each open point. There must be 1 chain at the end, so instead of the number of series the total is 1. Lemma 7 is also true then, with `W` compared with the waste of the complete group. Lemma 6 is not needed for that.

## 6. The search

Let the *limit* be `D = B/2` rounded down. Then `B - (D+1) <= D`. Let `m = (h-1)/2` rounded down.

**Half boards.** Let `M(c)` be the columns after `c` complete board columns with a waste of at most D. The program makes `M(m)`, starting with the empty board and looking ahead to board column `m` with waste D. So it only has the columns for which that is possible. Then it adds one board column after the other, dropping every column with more waste than D, until some `M(c)` is equal to an earlier one. The next set only depends on the previous one, so from then on everything repeats and `M(c)` is known for every `c >= m`.

**Narrow right side.** For each different `M(c)` with `c >= h-m`: start with these columns, and add `m` more board columns, looking ahead to the right edge with waste B. If any columns with 1 chain are left, boards of width `c+m` may have a group with a waste of at most B.

**Wide right side.** For each different pair of `M(c)` and `M(c')` with `c, c' >= m` and `c+c'+1 >= h`: add one board column to the columns of `M(c)`, dropping those with more waste than B minus the lowest waste in `M(c')`. Combine each result with each column of `M(c')` with a waste of at most `B-(D+1)`, with lemma 5. This gives a waste for boards of width `c+1+c'`.

**Theorem.** If none of this gives a waste of at most B, no group on a board of height `h` and any width `n >= h` beats the formula.

*Proof.* Suppose there is one. Then there is a lean group with waste at most B, which is less than `2h`. Let `a(c)` be the waste `w` of its first `c` board columns, and `b(c)` the same after turning the group by 180 degrees. By lemma 5 `a(c) + b(n-c) <= B`. By lemma 4 both never decrease. If `a(c) <= D` and `m <= c < n`, then `a(m) <= D` too, so by lemma 3 and 7 `M(c)` has a column for this group, with at most waste `a(c)`. In the same way for `b` and the turned group.

Let `c` be the last number of board columns with `a(c) <= D`, and `c'` the same for `b`.

*If c >= n-m*: then `M(n-m)` has a column for this group, and `n-m >= h-m`. By lemma 7, with the right edge as target, the search with a narrow right side keeps a column for it to the end, with a waste of at most B.

*If c' >= n-m*: the same for the turned group, which is lean and beats the formula too.

*Otherwise* `a(c+1) >= D+1`, so `b(n-c-1) <= B-(D+1) <= D`. So `c' >= n-c-1`, and with `c' < n-m` that gives `c >= m`. From `c < n-m` follows `n-c-1 >= m`. So `M(c)` has a column for the first `c` board columns, and `M(n-c-1)` has one with a waste of at most `B-(D+1)` for the last `n-c-1` board columns of the turned group. The search with a wide right side adds the board column between them, which leads to a column with a waste of at most `a(c+1)`. Combined with the other part that gives at most the waste of the group, so at most B. ∎

**Upside down.** A lean group turned upside down is also lean and has the same waste. So after each complete board column in the proof above the program has the columns for both. They are each other's upside down version. Therefore of each column and its upside down version only the one with the lowest number is stored, and the other one is dropped even if that lowest one was never made. Both are used to add the next board column, and for the right part Y of a combination.

**Every width.** The sets `M(c)` repeat from some `c` on. So there are only a few different searches, and each width is covered by some of them.

# Testing

`make test` does two things:

- `prove_liberties --equal` uses a budget of `h+2`, the waste of the formula, and looks for exactly that waste. It must find it for every width. So the limits and looking ahead do not lose the best groups.
- `test_small_boards` takes all groups on some small boards that have the property of lemma 2. It follows each of them point by point through the rules of the program, and compares with loops, edges and liberties counted directly from the stones. It cuts each group after every board column and checks lemma 5 and 6. It checks that looking ahead never drops the group if the allowed waste is exactly what the group needs, for every part of the board and with 1 to 4 strips. And it runs one height with columns of 128 bits, which are normally only used above height 27.
