# prove_liberties

This program proves, for one board height, that no group on any board of that height has more liberties than the [formula](../README.md#hypothesis) says. It works if the height is a multiple of 3 and covers every width from the height up.

    make
    ./prove_liberties 18
    make test

It needs g++ with OpenMP, nothing else. Perl and the rest of this repository are not used. `./prove_liberties --help` shows the options.

| height | time | memory |
|---|---|---|
| 21 | 0.4 s | 51 MB |
| 24 | 2.4 s | 141 MB |
| 27 | 52 s | 0.7 GB |

(4 cores of a 2.1 GHz Xeon.) Estimate for height 30: 10 minutes and 8 to 10 GB.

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

Cut a group after `i` points. The first part is X. The rest, turned by 180 degrees, is also the start of building a group: call it Y. It has `hn - i` points. Let X have `k` chains and Y `k'`.

**Lemma 5.** The waste of the group is `w(X) + w(Y) + cost`, where cost is

- 2 for every contact between a stone of X and a stone of Y above the first `k+k'-1`
- 1 for every contact between a stone and a liberty of the other part
- for every open point of X or Y: 2 if no stone of the other part touches it, otherwise the number of these stones minus 1

If a part has no points in some row, the edge of the board takes its place. That costs the same as a liberty: a stone against it costs 1, an open point is not touched by it. The cost is at least 0.

*Proof.* A group with `s` stones in X and `s'` in Y has `s-k` + loops of X connections in X, the same for Y, plus the contacts between the parts. That minus `s+s'-1` gives the loops: those of X, those of Y and the number of contacts minus `k+k'-1`. This is at least 0 since connecting `k+k'` chains takes `k+k'-1` contacts. The other terms follow by counting what each point still gets. ∎

Each front point has a horizontal contact with the other part, so there are `h` of them. If the cut is not at the end of a board column there is also one vertical contact, between the newest points of X and Y.

**Lowest cost.** The program only uses the numbers of stones, open points and chains of both fronts, and what their newest points are. The *lowest cost* is the lowest result over all ways to line up two fronts with these numbers. The vertical contact counts as 1 for a stone and a liberty, as a contact between stones for two stones, and as -2 for a stone and an open point, because the 2 that may have been counted for that open point can be wrong. So the lowest cost is never more than the real cost.

## 5. The search

Let the *limit* be `D = B/2` rounded down. Then `B - (D+1) <= D`.

**First pass.** Start with the empty board and drop every column with more waste than D. Go on until the set of columns after a board column is the same as it was some number of board columns earlier. The next set only depends on the previous one, so from then on everything repeats and the result is known for every width. Remember for each number of points the lowest waste for each combination of numbers of a front.

**Second pass.** Start with the columns of the first pass after `(h-1)/2` board columns, rounded down. After `i` points a column stays if its waste is at most D, or if for some width `n >= h`

    its waste + lowest cost + lowest waste of the first pass after hn-i points <= B

(the minimum over all combinations of numbers for the other part). Go on until the columns repeat. From width `h` on the rule is the same for every width, so then the rest is known too. After each board column from width `h` on, check for each column with one chain if the board could end there: that adds 1 waste for each stone and 2 for each open point of the front.

**Theorem.** If that never gives a waste of B or less, no group on a board of height `h` and any width `n >= h` beats the formula.

*Proof.* Suppose there is one. Then there is a lean group with waste at most B. Let `N = hn`. Let `a(i)` be the waste `w` of its first `i` points, and `b(i)` the same after turning the group by 180 degrees. By lemma 5 `a(i) + b(N-i) <= B`. By lemma 4 both never decrease.

*One of the halves wastes little.* Let `j` be the last number of points with `a(j) <= D`, and `j'` the same for `b`. If `j < N` then `a(j+1) >= D+1`, so `b(N-j-1) <= B-(D+1) <= D`, so `j' >= N-j-1`. So `j+j' >= N-1`, which is also true for `j = N`. So `j` or `j'` is at least `(N-1)/2`. The turned group is lean and beats the formula too, so we may assume that this is `j`. Since `N >= h*h` that is at least as far as the start of the second pass.

*First pass.* Up to point `j` the first pass always has the column of lemma 3 for this group, because its waste is at most `a(i) <= D`. And after `N-i` points with `i > j` it has the column for the turned group, because its waste is at most `b(N-i) <= b(N-j-1) <= D`.

*Second pass.* It starts with a column for this group. After every next point there is again a column F for it, with a waste of at most `a(i)`. If that waste is at most D the column stays. If not, `a(i) > D`, so `i > j`. Then the first pass has a column for the other part, with a waste of at most `b(N-i)`. The waste of both plus the lowest cost is at most the waste of the group (lemma 5), so at most B, and F stays.

So after `N` points there is a column with one chain. Its waste plus what the right edge adds is at most the waste of the group, so at most B. ∎

**Upside down.** Turning a column upside down after a complete board column does not change its waste or its numbers. Of the two only one is stored, and both are used to make the next board column. So nothing is lost. It can add columns that were not made before, but extra columns do no harm.

# Testing

`make test` does two things:

- `prove_liberties --equal` looks for groups with a waste of at most `h+2`, the waste of the formula. It must find exactly that, for every width. So the limits do not lose the best groups.
- `test_small_boards` takes all groups on some small boards that have the property of lemma 2. It follows each of them point by point through the rules of the program, and compares with loops, edges and liberties counted directly from the stones. It also cuts each group after every point and checks lemma 5 with the lowest cost. And it runs one height with columns of 128 bits, which are normally only used above height 27.
