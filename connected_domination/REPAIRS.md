# The repairs of the proof

This text belongs to the proof in Goto and Kobayashi, [Connected domination in grid graphs](https://arxiv.org/abs/2109.14108). Section 2 explains the 3 steps that need a repair, and sections 3 to 5 have the repairs. Together with the other lemmas of the paper this proves its theorem 1.1.

## 1. Notation

The vertex `(x, y)` is in column `x`, from 1 to `m`, and row `y`, from 1 to `n`. In the pictures row 1 is at the bottom. Regular, `p'`, `q'`, `p`, `q` and the conditions (Q1) to (Q9) are those of the paper. CDS means connected dominating set, and MCDS a CDS of minimum size.

To keep the sentences short, the vertices that are in the set `D` are called *stones*, and the vertices that are not in `D` are called *empty*. In the pictures

* `#` is a stone and `.` is empty,
* `-` is a stone that gets removed and `+` is a stone that gets added,
* `*` is a vertex that can be anything.

`F(m, n)` is the number in theorem 1.1. The formula of the paper, `(mn - a')/3 + r' + c'`, is the same as:

| `m mod 3` | `n mod 3` | `F(m, n)` |
| --- | --- | --- |
| 0 | 0 | `(mn + min(m, n)) / 3` |
| 0 | not 0 | `m(n + 1) / 3` |
| not 0 | 0 | `(m + 1)n / 3` |
| 1 | 1 | `(mn + m + n - 3) / 3` |
| 1 or 2, not both 1 | 1 or 2 | `(mn + m + n - 2) / 3` |

## 2. Three steps that need a repair

These examples are also [checked by Lean](LEAN.md#the-examples).

### Step 1: lemma 4.12, case (c)

Lemma 4.12 makes a row that is filled up to column `p` one stone longer. In figure 11 (19-1) the proof removes `(p+2, q-1)` and `(p+2, q-2)`, and adds `(p+1, q)` and `(p+3, q-2)`. After that only `(p+3, q-1)` can still dominate `(p+2, q-1)`. But `(p+3, q-1)` can be empty.

Here is an example in the 7 x 7 grid. The set has `F(7, 7) = 20` stones, so it is an MCDS. It is `(2,5)-(4,5)`-regular, so `p = 4` and `q = 5`:

```
before      after
.#.....     .#.....
.#.####     .#.####
.###...     .###+..
.#...-.     .#...?.     ? = (6,4) is not dominated
.#...-.     .#....+
#######     #######
.......     .......
```

This is case (c), because `(5,5)` and `(6,5)` are empty. It is figure 11 (19-1), because `(5,3)` and `(4,4)` are empty, and `(6,4)` and `(6,3)` are stones.

Section 3 proves the lemma with another exchange. For this set it does the following (case 4c):

```
before      after
.#.....     .#..+..
.#.-#-#     .#..#.#
.###...     .###+++
.#...-.     .#.....
.#...-.     .#.....
#######     #######
.......     .......
```

### Step 2: lemma 4.12 in the proof of lemma 4.13

Lemma 4.13 wants a stone on `(2,3)` when row 2 is full. Its proof has to exclude that `(1,3)`, `(2,3)` and `(2,4)` are all empty, figure 12 (7). In that case `(1,5)` is a stone, so the set is `(0,5)-(1,5)`-regular. The proof then applies lemma 4.12 `m-1` times to fill row 5. That makes row 4 empty, so the set is not connected, which is a contradiction.

The contradiction comes from lemma 4.12, which does not hold in this case. This set for the 4 x 5 grid has `F(4, 5) = 9` stones, so it is an MCDS:

```
###.
..#.
..#.
####
....
```

It is `(0,5)-(2,5)`-regular. Lemma 4.12 says that there is also a `(0,5)-(3,5)`-regular MCDS. **There is none.** Such a set has the 4 stones of row 2 and the stones `(1,5)`, `(2,5)` and `(3,5)`. By (Q2) and (Q4), `(1,4)`, `(2,4)`, `(1,3)`, `(2,3)` and `(3,3)` are empty. So row 5 can only be connected to row 2 through `(4,3)` and `(4,4)`, and then also `(3,4)` or `(4,5)` is needed. That makes at least 10 stones.

The difficulty is in the part of the proof of lemma 4.12 where the next vertex of the row, here `(3,5)`, is a stone already. It says that `(p+1, q-2)`, here `(3,3)`, is empty because `D` is minimum: everything that it dominates is dominated without it. (The paper writes `(p, q-2)` there, but the argument is about `(p+1, q-2)`.) That is true, but `(3,3)` is also needed to connect row 5 to row 2.

This can only happen for `p' = 0`. For `p' >= 2` column `p'` connects the rows, and for `q = 2` there is no lower row. Section 3 therefore proves lemma 4.12 for these cases, which are all that the routine of the paper needs. Section 4 proves the lower bound without this part of lemma 4.13.

**Lemma 4.13 itself is true.** This is easy to see once theorem 1.1 is proven: there is always an MCDS made of row 2, column 2, further rows or columns and, for some sizes, a few stones in the last corner. It has a stone on `(2,3)`. But this can't be used in the proof of theorem 1.1.

### Step 3: lemma 4.7, case (c)

Lemma 4.7 counts the irregular stones when the routine is finished. In case (c-1) the regular stones don't dominate 4 vertices, and the proof says: "We need three vertices to dominate" them. In the cases (c-2) and (c-3) there are 2 such vertices, and the proof says that 2 vertices are needed.

But 2 vertices can dominate the 4, and 1 vertex can dominate the 2. In these pictures row 2 and column 2 are regular, and `+` marks such vertices:

```
(c-1), 5 x 5     (c-2), 5 x 4

.#.+.
.#.+.            .#.+.
.#...            .#...
#####            #####
.....            .....
```

These sets are dominating, but not connected. So the numbers 3 and 2 in the lemma are right, but the reason has to be that `D` is connected. Section 5 gives that proof.

## 3. One vertex more in a row

This section replaces lemma 4.12. It is written for rows, and for columns it is the same with `x` and `y` exchanged. The sets don't have to be minimum, because section 4 also uses it for other sets.

**Setting.** `D` is a dominating set. Some of its stones are the *base*, which must stay:

* `(p'+1, q)`, ..., `(p, q)`, the filled part of row `q`, with `p < m`;
* if `q >= 5`: row `q-3` from column `p'+1`, or earlier, to column `m`;
* if `p' >= 2`: column `p'` from row `q-3` to row `n`;
* the regular stones further to the left and further down. They have no neighbours outside the regular vertices.

Either `p' >= 2`, or `p' = 0` and `q = 2`, or `p' = 0` and `q = 5`. In the last case nothing in the base connects row 5 to row 2. There we add an *extra edge* between `(1,2)` and `(1,5)`. It counts for connectivity, but not for domination. Now the base is always connected, and we assume that `D` is connected too.

Finally, as in (Q2) and (Q4), `(x, q-1)` is empty for `p' < x < p`, and if `q >= 5` then `(x, q-2)` is empty for `p' < x <= p`.

**Lemma A.** There is a set `D'` with at most as many stones as `D` that is dominating and connected, and contains the base and `(p+1, q)`. In `D'` also `(p, q-1)` is empty, `(p+1, q-2)` is empty if `q >= 5`, and `(m, q-1)` is empty if `p+1 = m`.

For an MCDS without the extra edge this is lemma 4.12. Only (Q9) is still missing: if `q = n-1`, then `(p'+1, n)`, ..., `(p, n)` must be empty. That is so because `D'` is minimum: row `n-1` dominates all neighbours of these vertices, and connects them.

**Proof.** Vertices outside the grid count as empty, and don't have to be dominated.

*If `(p+1, q)` is a stone*, then the vertices that must be empty are not needed. Row `q` and row `q-3` dominate everything that they dominate, and all stones next to them are in these rows or next to them. So they can be removed one by one. This means that it is enough to find a set that contains `(p+1, q)`. From now on `(p+1, q)` is empty.

**Case 1: `(p, q-1)` is a stone.** Replace it by `(p+1, q)`.

**Case 2: `(p+1, q-2)` is a stone.** Replace it by `(p+1, q)`.

The pictures of the cases 1 to 4 show columns `p-1` to `p+3` and rows `q+1` to `q-3`, for `p > p'+1` and `q >= 5`. For `p = p'+1` column `p-1` is column `p'`, or is outside the grid. For `q = 2` there are no rows below row 1.

```
case 1      case 2      cases 3 and 4

*****       *****       *****
##+**       ##+**       ##.**
.-***       ..***       ...#*
..***       ..-**       ...**
#####       #####       #####
```

In both cases row `q` and row `q-3` dominate everything that the removed stone dominated. If `(p+1, q-1)` is a stone, it is now connected through `(p+1, q)`. Other stones next to the removed stone are next to row `q-3`.

In the other cases `(p, q-1)` and `(p+1, q-2)` are empty. If `(p+1, q-1)` is a stone, `(p+2, q-1)` is its only possible neighbour, so that is a stone too. Then `(p+1, q-1)` can be removed: `(p, q)`, `(p+2, q-1)` and row `q-3` dominate everything around it. So we may assume that `(p+1, q-1)` is empty. Now only `(p+2, q-1)` can dominate it, so **`(p+2, q-1)` is a stone**, as in the third picture.

**How to gain a stone on a path.** Cases 3 and 4c use this step. Let `w` be a stone that is not in the base and not next to it. Take a shortest path of stones from the base to `w`. Let `v` be its first stone outside the base, and `t` the next one.

* *`v` is not `(p, q+1)`.* Then `v` is above row `q-3` in a column `x >= p+2`, or above row `q` in a column `x < p`, or to the right of column `p'` in a row `y > q`. The vertices at both sides of `v` are in the base, next to the base or outside the grid. So `t` is not one of them, because the path is shortest, and the path goes straight on. **Remove `v`.** The base dominates `v` and the vertices at both sides.
* *`v = (p, q+1)`.* The vertex at its left is next to the base, in it or outside the grid, so `t` is `(p, q+2)` or `(p+1, q+1)`.
  * If `t = (p, q+2)`, or the path goes from `(p+1, q+1)` to `(p+1, q+2)`, or `q+1 = n`: **remove `v`.**
  * Otherwise the path goes from `(p+1, q+1)` to `(p+2, q+1)`: **remove `v` and `(p+2, q+1)`, and add `(p+1, q+2)`.** We call this the *long step*.

```
v not above p   t above v   path turns up   long step

   *t*          *#***       **#**           **+**
   *-*          *-***       *-#**           *-#-*
   ###          ##+**       ##+**           ##+**
```

In each case there is at least 1 stone less. After the step `(p+1, q)` will be added, as the pictures show. It dominates `(p+1, q+1)` and `(p+2, q)`. So everything stays dominated, with one possible exception: after the long step `(p+3, q+1)` may have lost its stone.

The set is connected again as soon as `(p+1, q)` is connected to `w`, and after the long step also to a stone on `(p+3, q+1)`, if there is one. All other stones that were next to a removed stone are next to the base, `(p+1, q)` or `(p+1, q+2)`.

**Case 3: `(p+2, q)` is a stone.** Do the step on a path with `w = (p+2, q)`, and add `(p+1, q)`. This connects `w` to `(p, q)`. After the long step, if `p+3 <= m`, also replace `(p+2, q-1)` by `(p+3, q)`:

```
case 3, long step

**+**
*-#-*
##+#+
...-*
...**
#####
```

Then `(p+3, q)` dominates `(p+3, q+1)` and `(p+3, q-1)`, and stones there are connected through it. `(p+1, q)`, `(p+2, q)` and row `q-3` dominate the rest, and a stone on `(p+2, q-2)` is next to row `q-3`. The number of stones does not increase.

**Case 4: `(p+2, q)` is empty.** Then `(p+2, q-1)` has only 2 possible neighbours: `(p+2, q-2)` and `(p+3, q-1)`.

**Case 4a: `(p+3, q-1)` is a stone.** Replace `(p+2, q-1)` by `(p+1, q)`. If `(p+2, q-2)` is a stone, also replace it by `(p+3, q-2)`, so that `(p+3, q-1)` stays connected to row `q-3`.

**Case 4b: `(p+3, q-1)` is empty, and a stone other than `(p+2, q-1)` dominates it, or `p+2 = m`.** Then `(p+2, q-2)` is a stone. Replace `(p+2, q-1)` by `(p+1, q)`.

```
case 4a     case 4b     case 4c, w = (p+3, q+1)

*****       *****       ****w
##+.*       ##+.*       ##+++
...-#       ...-.       ...-.
...-+       ...#*       ...-.
#####       #####       #####
```

In 4a and 4b `(p+1, q)` dominates `(p+1, q-1)` and `(p+2, q)`. The vertex `(p+2, q-1)` is dominated by `(p+3, q-1)` or `(p+2, q-2)`, and row `q-2` by row `q-3`.

**Case 4c: `(p+3, q-1)` is empty, and only `(p+2, q-1)` dominates it.** This is the case of step 1 in section 2. `(p+2, q-2)` is a stone again, and `(p+3, q)`, `(p+3, q-2)` and `(p+4, q-1)` are empty. Something must dominate `(p+3, q)`, so `(p+3, q+1)` or `(p+4, q)` is a stone. Call it `w`.

No other stone is next to `(p+2, q-1)`, and only row `q-3` is next to `(p+2, q-2)`. So without these 2 stones the set is still connected. Remove both, do the step on a path to `w`, and add `(p+1, q)`, `(p+2, q)` and `(p+3, q)`. These 3 connect `(p, q)` to `w`, and to a stone on `(p+3, q+1)`. They dominate everything in row `q-1` that lost its stone, and `(p+3, q+1)`. Row `q-3` dominates row `q-2`. There are at least 3 stones less, and at most 3 more. ∎

## 4. The lower bound

This section replaces lemma 4.13 and, with it, the proof of lemma 4.2.

**Lemma B.** Every CDS of the `m x n` grid with `m, n >= 4` has at least `F(m, n)` stones.

**Proof.** By induction on `m + n`. Let `D` be an MCDS. As in lemma 4.1, we may assume that `(1,2)` is a stone. Lemma A with `p' = 0`, `q = 2` and `p = 1, ..., m-1` fills row 2. Row 1 is then empty, because `D` is minimum.

**If one of `(1,3)`, `(2,3)` and `(2,4)` is a stone**, the proof of lemma 4.13 is right, and gives an MCDS with row 2 and `(2,3)`. The rest of the paper then shows that it has `F(m, n)` stones, with lemma 4.12 from section 3 and lemma 4.7 from section 5.

**Otherwise these 3 vertices are empty.** As the paper says, `(1,5)` is then a stone: something dominates `(1,4)`, and if that is a stone on `(1,4)` itself, `(1,5)` is its only possible neighbour. So `n >= 5`.

*A CDS of a smaller grid.* The idea is to fill row 5 and then to take away everything below row 4. What is left is a grid with 3 rows less, where the filled row is row 2 again. Row 5 does not have to be connected to row 2 for that, so the stones that connect them can be used in another way.

A shortest path of stones from `(1,5)` to row 2 ends with `(x,4)`, `(x,3)`, `(x,2)` for some `x`. Remove `(x,3)`, and add the extra edge between `(1,2)` and `(1,5)`. All vertices are still dominated, because `(x,4)` is a stone and row 2 dominates row 3. The set is still connected, because `(x,4)` is connected to `(1,5)`, and other stones next to `(x,3)` are next to row 2. It has `|D| - 1` stones.

This is the setting of lemma A with `p' = 0`, `q = 5` and `p = 1`. Lemma A for `p = 1, ..., m-1` fills row 5, and makes rows 3 and 4 empty. Now only the extra edge connects row 2 to the other stones. So the stones in the rows 4 to `n` are connected without it, and they dominate these rows.

The rows 4 to `n` are an `m x (n-3)` grid. So **this grid has a CDS with at most `|D| - 1 - m` stones, and one of its rows is full.** For the example of step 2 in section 2:

```
before      (3,3) removed,     rows 4 and 5:
            row 5 filled       a CDS of the 4 x 2 grid

###.        ####               ####
..#.        ....               ....
..#.        ....
####        ####
....        ....
```

What this gives depends on `n`:

*`n >= 7`.* By induction `|D| >= F(m, n-3) + m + 1`. By the table in section 1, `F(m, n) - F(m, n-3)` is at most `m + 1`. So `|D| >= F(m, n)`.

*`n = 5`.* The full row has `m` stones, so `|D| >= 2m + 1 >= F(m, 5)`.

*`n = 6`.* The full row gives only `|D| >= 2m + 1`, but `F(m, 6) = 2m + 2`. Assume that `|D| = 2m + 1`, where `D` is the set with row 2 filled, but before `(x,3)` was removed. Then there are `m + 1` stones above row 2. They dominate the `3m` vertices of the rows 4, 5 and 6, because row 2 does not reach them. We count how many they can dominate.

A connected set of `h` stones dominates at most `3h + 2` vertices: the first stone dominates 5, and each next one at most 3 more. Here vertices outside the grid count too. Divide the stones above row 2 into connected parts. Take a part with `h` stones, of which `j` are in row 3. Every part is connected to row 2, so `j >= 1`.

Without its stones in row 3 the part falls into `i` pieces, which are in the rows 4 to 6. Each piece has a stone in row 4 above a stone in row 3. So `i <= j`, and each piece also dominates a vertex in row 3, which doesn't count. Together the pieces dominate at most `3(h - j) + 2i - i` vertices above row 3. Each of the `j - i` stones in row 3 that are not used for a piece dominates at most 1 more. In total that is at most `3h - 2j <= 3h - 2`.

If there are `k` parts, `3m <= 3(m + 1) - 2k`. So `k = 1`, and at most 1 of the counted vertices can be outside the grid. But there are at least 2. The stone on `(1,5)` has a neighbour outside the grid. The corner `(m,6)` is dominated by a stone in row 6 or in column `m`, and that stone also has a neighbour outside the grid. This is a contradiction, so `|D| >= 2m + 2 = F(m, 6)`. ∎

Section 3 of the paper gives sets with `F(m, n)` stones. Together with lemma B this proves theorem 1.1.

## 5. The irregular vertices in lemma 4.7

In case (c) the routine has left a corner: the columns `p'+1` to `m` and the rows `q'+1` to `n`, where `p'` is `m-3` or `m-2`, and `q'` is `n-3` or `n-2`. Column `p'` at its left and row `q'` below it are full. All irregular stones are in the corner.

The first column and the first row of the corner, column `p'+1` and row `q'+1`, are its *border*. The other vertices of the corner are its *inside*. In these pictures `b` is the border and `i` is the inside:

```
(c-1)     (c-2)     (c-3)     (c-4)

#bii                #bi
#bii      #bii      #bi       #bi
#bbb      #bbb      #bb       #bb
####      ####      ###       ###
```

The regular stones dominate the border, but nothing of the inside. A stone in the border dominates at most 1 vertex of the inside. A stone in the inside is not next to a regular stone. So if there is a stone in the inside, there is also one in the border that connects it.

**(c-1).** Only stones in the inside can dominate `(m, n)`. So there is at least 1 stone in the inside and 1 in the border. Assume that there are no others. Then the 2 stones are next to each other, so the one in the border dominates nothing of the inside except the other stone. That one dominates itself and 2 other vertices of the inside, but not the fourth. So 2 stones are not enough, and at least 3 are needed. `(m-1, n-2)`, `(m-1, n-1)` and `(m-1, n)` are enough.

**(c-2).** The inside is `(m-1, n)` and `(m, n)`. A stone in the border dominates only 1 of them, and a stone in the inside needs another one in the border. So at least 2 stones are needed. `(m-1, n-1)` and `(m-1, n)` are enough. **(c-3)** is the same with rows and columns exchanged.

**(c-4).** The inside is `(m, n)`. At least 1 stone is needed, and `(m, n-1)` is enough.

`D` is minimum, so it has exactly 3, 2, 2 and 1 irregular stones in these cases, as lemma 4.7 says. ∎

## 6. Small slips

These don't affect the results.

| Where | What it says | What it should say |
| --- | --- | --- |
| Section 4.1, the definition of regular | `p'` ∈ `[p-1, m]` and `q'` ∈ `[q-1, n]` | `p'` ∈ `[0, p]` and `q'` ∈ `[0, q]` |
| (Q2) | if `p'+1 >= p-1` | if `p'+1 <= p-1` |
| (P2) | if `q'+1 >= q-1` | if `q'+1 <= q-1` |
| (P5) | `(p-3, q'+1)`, ..., `(p-3, m)` | `(p-3, q'+1)`, ..., `(p-3, n)` |
| (P8) | `(p-4, p'+1)`, ..., `(p-4, n)` | `(p-4, q'+1)`, ..., `(p-4, n)` |
| Section 4.1, regular vertices for `p' = p` | `(p-1, q'+1)`, ..., `(p, q-1)` and `(p-2, q'+1)`, ..., `(p, q)` | `(p-1, q'+1)`, ..., `(p-1, q-1)` and `(p-2, q'+1)`, ..., `(p-2, q)` |
| Section 4.2, pre-connector (p-i) | ... and `(x+1, y)` | ... and `(x+1, y)` ∉ `R(D)` |
| Section 4.2, pre-connector (p-ii) | `(x, y+1)`, `(x, y-1)`, `(x-1, y-1)`, `(x+1, y-1)` ∈ `R(D)` and `(x, y+1)` | `(x, y-1)`, `(x-1, y-1)`, `(x+1, y-1)` ∈ `R(D)` and `(x, y+1)` ∉ `R(D)` |
| Proof of lemma 4.6, case 2 | the vertices of case 1: `(p+1, q)`, `(p-1, q)`, `(p-1, q-1)`, `(p-1, q+1)` | `(p, q+1)`, `(p, q-1)`, `(p-1, q-1)`, `(p+1, q-1)` |
| Proof of lemma 4.8, `p' = m-2` | `(m-2-2)/3 - 1` | `(m-2-2)/3`, which is `⌊m/3⌋ - 1` |
| Proof of lemma 4.8, `q' = n-2` | `(n-2-2)/3 - 1` | `(n-2-2)/3`, which is `⌊n/3⌋ - 1` |
| Proof of lemma 4.12, case (c), figure 11 (19-1) | If `p+3 >= m` | If `p+3 <= m` |
| Lemma 4.15 (i) | `q <= m-4` | `q <= n-4` |
| Lemma 4.15 (ii), for `q = n-3` | `(p+3, n-2)-(p+3, n-1)`-regularized | `(p+3, n-3)-(p+3, n-2)`-regularized, as in its proof |
| Lemma 4.15 (iii), for `p = m-3` | `(m-2, q+3)-(m-1, q+3)`-regularized | `(m-3, q+3)-(m-2, q+3)`-regularized |

Two proofs also skip a case:

* Lemma 4.9 wants a path that does not contain `(p, q)`, and also not `(p, q+1)` if `q' = q`, or `(p+1, q)` if `p' = p`. The proof of lemma 4.10 (i) and (ii) uses it for `q' = q`, `p = m` and for `p' = p`, `q = n` without checking this. There the conditions are not needed: the filled row or column ends at the border of the grid, so a path that leaves it at its last stone can only go straight on.
* Lemma 4.10 (iii) uses `(p-1, q)`, which does not exist for `p = 1`. Lemma A does not need it.
