# The repairs of the proof

This text is a companion to the proof in Goto and Kobayashi, [Connected domination in grid graphs](https://arxiv.org/abs/2109.14108), which we call *the paper*. Section 2 explains the three steps of that proof that need a repair, and sections 3 to 5 give the repairs. Together with the other lemmas of the paper, they prove its theorem 1.1. Numbered lemmas, figures, conditions and cases are those of the paper, except for the cases 1 to 4 in the proof of our lemma A. Sections are those of this text, unless we write "of the paper".

## 1. Notation

The vertex `(x, y)` lies in column `x`, which runs from 1 to `m`, and in row `y`, which runs from 1 to `n`. Row 1 is at the bottom of the pictures. We say that two vertices are *next to* each other if they are adjacent. A connected dominating set is abbreviated to CDS, and a CDS of minimum size to MCDS.

Throughout the text `D` is the set of vertices that we are looking at, which is usually an MCDS. To keep the sentences short, we call the vertices in `D` *stones* (after the game of Go), and we call the other vertices *empty*. The pictures use these symbols:

* `#` is a stone and `.` is an empty vertex,
* `-` is a stone that is removed and `+` is a stone that is added,
* `*` is a vertex that can be either.

Some words have the same meaning as in section 4 of the paper: *regular* and *irregular* vertices, the set `R(D)` of the regular stones, *pre-connector*, and *the routine*, which makes an MCDS regular stone by stone. We also use the paper's notation `(p',q)-(p,q)`-regular. It means that the conditions (Q1) to (Q9) hold. They say that row `q` is filled from column `p'+1` to column `p`, and which vertices around that part must be stones or must be empty. If `p' = 0`, there is no filled column on the left. For example, in a `(0,5)-(2,5)`-regular set we have `p' = 0`, `p = 2` and `q = 5`, so row 5 is filled in columns 1 and 2, and the conditions say that row 2 below it is full. Similarly, `(p,q')-(p,q)`-regular is the notation for columns, with the conditions (P1) to (P9).

We write `F(m, n)` for the number in theorem 1.1. The formula of the paper, `(mn - a')/3 + r' + c'`, can also be written as follows:

| `m mod 3` | `n mod 3` | `F(m, n)` |
| --- | --- | --- |
| 0 | 0 | `(mn + min(m, n)) / 3` |
| 0 | not 0 | `m(n + 1) / 3` |
| not 0 | 0 | `(m + 1)n / 3` |
| 1 | 1 | `(mn + m + n - 3) / 3` |
| 1 or 2, not both 1 | 1 or 2 | `(mn + m + n - 2) / 3` |

## 2. Three steps that need a repair

For each of the three steps there is a counterexample on a small grid. The one in step 2 is a counterexample to lemma 4.12 itself, while those in steps 1 and 3 are only counterexamples to a step or a reason in a proof. All of them have also been [checked by Lean](LEAN.md#the-counterexamples), a program that checks proofs.

### Step 1: lemma 4.12, case (c)

Lemma 4.12 takes a row that is filled up to column `p` and makes the filled part one stone longer. In figure 11 (19-1) the proof does this by removing `(p+2, q-1)` and `(p+2, q-2)`, and adding `(p+1, q)` and `(p+3, q-2)`. After this exchange `(p+3, q-1)` is the only vertex that can still dominate `(p+2, q-1)`, but it may be empty.

The following set in the 7 x 7 grid is a counterexample to the exchange. It is an MCDS, because it has `F(7, 7) = 20` stones, and it is `(2,5)-(4,5)`-regular, so `p = 4` and `q = 5`:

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

We are in case (c), because `(5,5)` and `(6,5)` are empty. Figure 11 (19-1) applies, because `(5,3)` and `(4,4)` are empty, while `(6,4)` and `(6,3)` are stones.

Section 3 proves the lemma with a different exchange, which changes this set as follows (case 4c):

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

Lemma 4.13 says that if there is an MCDS in which row 2 is full, there is also one that has a stone on `(2,3)` as well. Its proof has to exclude the case in which `(1,3)`, `(2,3)` and `(2,4)` are all empty, which is figure 12 (7). In that case `(1,5)` is a stone, so the set is `(0,5)-(1,5)`-regular. The proof then fills row 5 by applying lemma 4.12 `m-1` times. Row 4 is empty after that, so the set is not connected, which is a contradiction.

However, the contradiction comes from lemma 4.12, which does not hold in this case. The following set in the 4 x 5 grid is a counterexample to the lemma. It is an MCDS, because it has `F(4, 5) = 9` stones:

```
###.
..#.
..#.
####
....
```

Since this set is `(0,5)-(2,5)`-regular, lemma 4.12 says that there is also a `(0,5)-(3,5)`-regular MCDS. **But there is none.** Such a set would contain the 4 stones of row 2 and the stones `(1,5)`, `(2,5)` and `(3,5)`, while `(1,4)`, `(2,4)`, `(1,3)`, `(2,3)` and `(3,3)` would be empty by (Q2) and (Q4). Row 5 could then only be connected to row 2 through `(4,3)` and `(4,4)`, and this would also need `(3,4)` or `(4,5)`. That makes at least 10 stones.

The difficulty is in the part of the proof of lemma 4.12 where the next vertex of the row, here `(3,5)`, is already a stone. The proof says that `(p+1, q-2)`, here `(3,3)`, must be empty because `D` is minimum: everything that it dominates is also dominated without it. (The paper writes `(p, q-2)` there, but the argument is about `(p+1, q-2)`.) It is true that everything is still dominated, but `(3,3)` is also needed to connect row 5 to row 2.

This can only happen for `p' = 0`, because for `p' >= 2` the rows are connected by column `p'`. It also can't happen for `q = 2`, because then there is no lower filled row. Section 3 therefore proves lemma 4.12 for `p' >= 2` and for `q = 2`, and the routine of the paper needs no other cases. Section 4 then proves the lower bound without this part of lemma 4.13.

**Lemma 4.13 itself is true.** This is easy to see once theorem 1.1 has been proven, because there is always an MCDS that consists of row 2, column 2, further rows or columns and, for some sizes, a few stones in the corner where the last row and the last column meet. This MCDS has a stone on `(2,3)`. The argument would be circular if theorem 1.1 were proven with lemma 4.13, as in the paper. But here it is not, because section 4 proves the theorem with lemma B instead, and uses only the part of the proof of lemma 4.13 that is right.

### Step 3: lemma 4.7, case (c)

Lemma 4.7 counts the irregular stones that are left when the routine is finished. In case (c-1) there are 4 vertices that the regular stones don't dominate, and the proof says: "We need three vertices to dominate" them. In cases (c-2) and (c-3) there are 2 such vertices, and the proof says that 2 vertices are needed.

However, 2 vertices are enough to dominate the 4, and 1 vertex is enough to dominate the 2, as the following counterexamples in the 5 x 5 and the 5 x 4 grid show. The regular stones `#` are in row 2 and column 2, and the added stones `+` dominate the 4 or 2 vertices that are left:

```
(c-1), 5 x 5     (c-2), 5 x 4

.#.+.
.#.+.            .#.+.
.#...            .#...
#####            #####
.....            .....
```

These sets are dominating, but they are not connected. So the numbers 3 and 2 in the lemma are right, but the reason must be that `D` is connected. Section 5 gives a proof that uses this.

## 3. One vertex more in a row

This section replaces lemma 4.12. We write it for rows, because the proof for columns is the same with `x` and `y` exchanged. The sets don't have to be minimum, since section 4 also applies the result to other sets.

**Setting.** Let `D` be a dominating set. Some of its stones form the *base*, and these must stay:

* `(p'+1, q)`, ..., `(p, q)`, the filled part of row `q`, with `p < m`;
* if `q >= 5`, row `q-3`, which is filled from column `p'+1`, or earlier, to column `m`;
* if `p' >= 2`, column `p'`, which is filled from row `q-3` to row `n`;
* the regular stones further to the left and further down, which have no neighbours outside the regular vertices.

We assume that either `p' >= 2`, or `p' = 0` and `q = 2`, or `p' = 0` and `q = 5`. In the last case nothing in the base connects row 5 to row 2, so we add an *extra edge* between `(1,2)` and `(1,5)`, which counts for connectivity but not for domination. With this edge the base is always connected, and we assume that `D` is connected too.

Finally, we assume as in (Q2) and (Q4) that `(x, q-1)` is empty for `p' < x < p` and, if `q >= 5`, that `(x, q-2)` is empty for `p' < x <= p`.

**Lemma A.** There is a dominating and connected set `D'` that has at most as many stones as `D`, and contains the base and `(p+1, q)`. Moreover, `(p, q-1)` is empty in `D'`, `(p+1, q-2)` is empty if `q >= 5`, and `(m, q-1)` is empty if `p+1 = m`.

For an MCDS without the extra edge this is lemma 4.12, except for condition (Q9), which says that `(p'+1, n)`, ..., `(p, n)` are empty if `q = n-1`. This condition holds because `D'` is minimum: row `n-1` dominates all neighbours of these vertices, and connects them.

**Proof.** We treat vertices outside the grid as empty vertices that don't have to be dominated.

*If `(p+1, q)` is a stone*, then we don't need stones on the vertices that must be empty. Everything that such a stone dominates is also dominated by row `q` and row `q-3`, and all stones next to it are in these rows or next to them. We can therefore remove these stones one by one. So it is enough to find a set that contains `(p+1, q)`, and we are done if `D` already does. In the cases below we may assume that `(p+1, q)` is empty.

**Case 1: `(p, q-1)` is a stone.** We replace it by `(p+1, q)`.

**Case 2: `(p+1, q-2)` is a stone.** We replace it by `(p+1, q)`.

The pictures of cases 1 to 4 show columns `p-1` to `p+3` and rows `q+1` to `q-3`, for `p > p'+1` and `q >= 5`. If `p = p'+1`, then column `p-1` is column `p'` or lies outside the grid. If `q = 2`, there are no rows below row 1.

```
case 1      case 2      cases 3 and 4

*****       *****       *****
##+**       ##+**       ##.**
.-***       ..***       ...#*
..***       ..-**       ...**
#####       #####       #####
```

In both cases row `q` and row `q-3` dominate everything that the removed stone dominated. If `(p+1, q-1)` is a stone, it is now connected through `(p+1, q)`, and all other stones next to the removed stone are next to row `q-3`.

In the remaining cases `(p, q-1)` and `(p+1, q-2)` are empty. If `(p+1, q-1)` is a stone, its only possible neighbour is `(p+2, q-1)`, which must therefore be a stone too. We can then remove `(p+1, q-1)`, because `(p, q)`, `(p+2, q-1)` and row `q-3` dominate everything around it. So we may assume that `(p+1, q-1)` is empty. Now only `(p+2, q-1)` can dominate it, and therefore **`(p+2, q-1)` is a stone**, as in the third picture.

**How to gain a stone on a path.** Cases 3 and 4c use the following step. Let `w` be a stone that is neither in the base nor next to it. Take a shortest path of stones from the base to `w`, and let `v` be its first stone outside the base and `t` the stone after `v`.

* *`v` is not `(p, q+1)`.* Then `v` is above row `q-3` in a column `x >= p+2`, or above row `q` in a column `x < p`, or to the right of column `p'` in a row `y > q`. The vertices on both sides of `v` are in the base, next to the base or outside the grid. Since the path is shortest, `t` is not one of them, so the path goes straight on. **Remove `v`.** The base dominates `v` and the vertices on both sides of it.
* *`v = (p, q+1)`.* The vertex to the left of `v` is in the base, next to the base or outside the grid, so `t` is `(p, q+2)` or `(p+1, q+1)`.
  * If `t = (p, q+2)`, or the path goes from `(p+1, q+1)` to `(p+1, q+2)`, or `q+1 = n`: **remove `v`.**
  * Otherwise the path goes from `(p+1, q+1)` to `(p+2, q+1)`. In this case **remove `v` and `(p+2, q+1)`, and add `(p+1, q+2)`.** We call this the *long step*.

```
v not above p   t above v   path turns up   long step

   *t*          *#***       **#**           **+**
   *-*          *-***       *-#**           *-#-*
   ###          ##+**       ##+**           ##+**
```

In each case the number of stones decreases by at least 1. After the step we will add `(p+1, q)`, which is shown in the pictures and dominates `(p+1, q+1)` and `(p+2, q)`. So everything stays dominated, with one possible exception: after the long step, `(p+3, q+1)` may no longer be dominated.

The set becomes connected again as soon as `(p+1, q)` is connected to `w` and, after the long step, also to a stone on `(p+3, q+1)`, if there is one. This is because all other stones that were next to a removed stone are next to the base, `(p+1, q)` or `(p+1, q+2)`.

**Case 3: `(p+2, q)` is a stone.** We do the step on a path with `w = (p+2, q)`, and add `(p+1, q)`, which connects `w` to `(p, q)`. If this was the long step and `p+3 <= m`, we also replace `(p+2, q-1)` by `(p+3, q)`:

```
case 3, long step

**+**
*-#-*
##+#+
...-*
...**
#####
```

Then `(p+3, q)` dominates `(p+3, q+1)` and `(p+3, q-1)`, and any stones there are connected through it. The rest is dominated by `(p+1, q)`, `(p+2, q)` and row `q-3`, and a stone on `(p+2, q-2)` is next to row `q-3`. The number of stones does not increase.

**Case 4: `(p+2, q)` is empty.** Then `(p+2, q-1)` has only two possible neighbours, `(p+2, q-2)` and `(p+3, q-1)`.

**Case 4a: `(p+3, q-1)` is a stone.** We replace `(p+2, q-1)` by `(p+1, q)`. If `(p+2, q-2)` is a stone, we also replace it by `(p+3, q-2)`, so that `(p+3, q-1)` stays connected to row `q-3`.

**Case 4b: `(p+3, q-1)` is empty, and a stone other than `(p+2, q-1)` dominates it, or `p+2 = m`.** Then `(p+2, q-2)` is a stone, and we replace `(p+2, q-1)` by `(p+1, q)`.

```
case 4a     case 4b     case 4c, w = (p+3, q+1)

*****       *****       ****w
##+.*       ##+.*       ##+++
...-#       ...-.       ...-.
...-+       ...#*       ...-.
#####       #####       #####
```

In cases 4a and 4b `(p+1, q)` dominates `(p+1, q-1)` and `(p+2, q)`. The vertex `(p+2, q-1)` is dominated by `(p+3, q-1)` or `(p+2, q-2)`, and row `q-2` is dominated by row `q-3`.

**Case 4c: `(p+3, q-1)` is empty, and only `(p+2, q-1)` dominates it.** This is the situation of step 1 in section 2. Again `(p+2, q-2)` is a stone, while `(p+3, q)`, `(p+3, q-2)` and `(p+4, q-1)` are empty. Since something must dominate `(p+3, q)`, either `(p+3, q+1)` or `(p+4, q)` is a stone. Call it `w`.

Apart from `(p+2, q-2)`, no stone is next to `(p+2, q-1)`, and apart from `(p+2, q-1)`, only stones of row `q-3` are next to `(p+2, q-2)`. So the set is still connected without these two stones. We remove both, do the step on a path to `w`, and add `(p+1, q)`, `(p+2, q)` and `(p+3, q)`. These three stones connect `(p, q)` to `w` and to a stone on `(p+3, q+1)`, if there is one. They dominate `(p+3, q+1)` and everything in row `q-1` that the removed stones dominated, while row `q-3` dominates row `q-2`. Removing the two stones and doing the step on a path saves at least 3 stones, and we add 3. ∎

## 4. The lower bound

This section replaces lemma 4.13 and, with it, the proof of lemma 4.2.

**Lemma B.** Every CDS of the `m x n` grid with `m, n >= 4` has at least `F(m, n)` stones.

**Proof.** We use induction on `m + n`. Let `D` be an MCDS. As in lemma 4.1, we may assume that `(1,2)` is a stone. We fill row 2 by applying lemma A with `p' = 0`, `q = 2` and `p = 1, ..., m-1`. After that row 1 is empty, because `D` is minimum.

**If one of `(1,3)`, `(2,3)` and `(2,4)` is a stone**, the proof of lemma 4.13 is right, and it gives an MCDS with row 2 and `(2,3)`. The rest of the paper then shows that this MCDS has `F(m, n)` stones, if we use section 3 for lemma 4.12 and section 5 for lemma 4.7.

**Otherwise these 3 vertices are empty.** As the paper says, `(1,5)` is then a stone: something must dominate `(1,4)`, and if that is a stone on `(1,4)` itself, its only possible neighbour is `(1,5)`. It follows that `n >= 5`.

*A CDS of a smaller grid.* The idea is to fill row 5 and then to take away everything below row 4. This leaves a grid with 3 rows fewer, in which the filled row is row 2 again. For this, row 5 does not have to be connected to row 2, so we can save a stone that connects them.

A shortest path of stones from `(1,5)` to row 2 ends with `(x,4)`, `(x,3)`, `(x,2)` for some `x`. We remove `(x,3)`, and add the extra edge between `(1,2)` and `(1,5)`. All vertices are still dominated, because `(x,4)` is a stone and row 2 dominates row 3. The set is also still connected, because `(x,4)` is connected to `(1,5)`, and the other stones next to `(x,3)` are next to row 2. The new set has `|D| - 1` stones.

We are now in the setting of lemma A with `p' = 0`, `q = 5` and `p = 1`. Applying the lemma for `p = 1, ..., m-1` fills row 5 and makes rows 3 and 4 empty. After that, only the extra edge connects row 2 to the stones above it. So the stones in rows 4 to `n` are connected without this edge, and they dominate these rows.

Rows 4 to `n` form an `m x (n-3)` grid. So **this grid has a CDS with at most `|D| - 1 - m` stones, and one of its rows is full.** For the counterexample of step 2 in section 2 it looks like this:

```
before      (3,3) removed,     rows 4 and 5:
            row 5 filled       a CDS of the 4 x 2 grid

###.        ####               ####
..#.        ....               ....
..#.        ....
####        ####
....        ....
```

What we can conclude from this depends on `n`:

*`n >= 7`.* By induction `|D| >= F(m, n-3) + m + 1`, and the table in section 1 shows that `F(m, n) - F(m, n-3)` is at most `m + 1`. So `|D| >= F(m, n)`.

*`n = 5`.* The full row has `m` stones, so `|D| >= 2m + 1 >= F(m, 5)`.

*`n = 6`.* Here the full row gives only `|D| >= 2m + 1`, while `F(m, 6) = 2m + 2`. Suppose that `|D| = 2m + 1`, where `D` is the set in which row 2 is filled, but `(x,3)` has not been removed yet. Then there are `m + 1` stones above row 2. They must dominate the `3m` vertices of rows 4, 5 and 6, because row 2 does not reach them. We show that `m + 1` stones are not enough for that, by counting the vertices above row 3 that they dominate. To keep the count simple, we see the grid as a part of an infinite grid, and also count vertices outside the `m x 6` grid.

A connected set of `h` stones dominates at most `3h + 2` vertices, because the first stone dominates 5 and each further stone adds at most 3. Divide the stones above row 2 into connected parts, and consider a part with `h` stones, of which `j` are in row 3. Since every part is connected to row 2, we have `j >= 1`.

Without its stones in row 3 the part falls into `i` pieces, which lie in rows 4 to 6. Each piece has a stone in row 4 above a stone in row 3, so `i <= j`, and each piece also dominates a vertex in row 3, which we don't count. Together the `i` pieces have `h - j` stones, so they dominate at most `3(h - j) + 2i` vertices. At least `i` of these are in row 3, which leaves at most `3(h - j) + 2i - i` vertices above row 3. Each of the `j - i` stones in row 3 that are not used for a piece dominates at most 1 more. In total this gives at most `3h - 2j <= 3h - 2` vertices.

If there are `k` parts, all stones together dominate at most `3(m + 1) - 2k` vertices above row 3, and this must be at least `3m`. So `k = 1`, and at most 1 of these vertices can be outside the grid. But at least 2 of them are. First, the stone on `(1,5)` has a neighbour outside the grid. Second, the corner `(m,6)` is dominated by a stone in row 6 or in column `m`, and that stone also has a neighbour outside the grid. This is a contradiction, so `|D| >= 2m + 2 = F(m, 6)`. ∎

Section 3 of the paper gives sets with `F(m, n)` stones. Together with lemma B, this proves theorem 1.1.

## 5. The irregular vertices in lemma 4.7

In case (c) the routine has left a corner, which consists of columns `p'+1` to `m` and rows `q'+1` to `n`, where `p'` is `m-3` or `m-2`, and `q'` is `n-3` or `n-2`. Column `p'` on its left and row `q'` below it are full, and all irregular stones are in the corner.

We call the first column and the first row of the corner, which are column `p'+1` and row `q'+1`, its *border*, and the other vertices of the corner its *inside*. In these pictures `b` is the border and `i` is the inside:

```
(c-1)     (c-2)     (c-3)     (c-4)

#bii                #bi
#bii      #bii      #bi       #bi
#bbb      #bbb      #bb       #bb
####      ####      ###       ###
```

The regular stones dominate the border, but nothing of the inside. A stone in the border dominates at most 1 vertex of the inside. A stone in the inside is not next to a regular stone, so if there is a stone in the inside, there is also one in the border that connects it.

**(c-1).** Only stones in the inside can dominate `(m, n)`, so there is at least 1 stone in the inside and 1 in the border. Suppose that there are no others. Then these 2 stones are next to each other, so the one in the border dominates nothing of the inside except the other stone. That other stone dominates itself and 2 more vertices of the inside, but not the fourth. So 2 stones are not enough, and at least 3 are needed. The stones `(m-1, n-2)`, `(m-1, n-1)` and `(m-1, n)` are enough.

**(c-2).** The inside consists of `(m-1, n)` and `(m, n)`. A stone in the border dominates only 1 of them, and a stone in the inside needs another one in the border. So at least 2 stones are needed, and `(m-1, n-1)` and `(m-1, n)` are enough. Case **(c-3)** is the same with rows and columns exchanged.

**(c-4).** The inside is the single vertex `(m, n)`. At least 1 stone is needed to dominate it, and `(m, n-1)` is enough.

Since `D` is minimum, it has exactly 3, 2, 2 and 1 irregular stones in these four cases, as lemma 4.7 says. ∎

## 6. Small slips

The following slips don't affect the results.

| Where in the paper | What it says | What it should say |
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

* Lemma 4.9 asks for a path that does not contain `(p, q)`, and that also does not contain `(p, q+1)` if `q' = q`, or `(p+1, q)` if `p' = p`. The proof of lemma 4.10 (i) and (ii) uses it for `q' = q`, `p = m` and for `p' = p`, `q = n` without checking this. The conditions are not needed there, because the filled row or column ends at the border of the grid, so a path that leaves it at its last stone can only go straight on.
* Lemma 4.10 (iii) uses `(p-1, q)`, which does not exist for `p = 1`. Lemma A does not need this vertex.
