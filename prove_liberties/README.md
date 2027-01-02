# prove_liberties

This program proves, for one board height, that no group on any board of that height has more liberties than the [formula](../README.md#hypothesis) says. It covers every width from the height up. If the height is a multiple of 3 it is much faster, and it also covers the width that is 1 less (odd heights) or the widths that are 1 and 2 less (even heights). For example height 30 covers every width from 28 up. If the height is not a multiple of 3 it also covers the smaller widths that are a multiple of 3, from 6 up.

    make
    ./prove_liberties 18
    make test

With `--count` it finds the highest number of liberties without using the formula, counts the groups that have as many, and can show one of them. See [Counting the best groups](#counting-the-best-groups).

    ./prove_liberties --count 19
    ./prove_liberties --count --cover --solution --width 20 19

**[PROOF.md](PROOF.md) is a single proof of the formula for every board**, that can be read on its own. It also shows that the formula is reached. It needs no tables and no program. `make check_single_proof` looks for mistakes in it on small boards and on random groups. The proof has been checked independently and no mistakes were found. The directory [lean](../lean/README.md) has the same proof in Lean 4, where a computer checks every step.

This file also has 3 proofs for all sizes at once. Together they cover every board with both sides at least 4. They need no search, only 3 small tables that are checked in less than a second:

    make check_proofs

| board, both sides at least 4 | proof | depends on | checked by |
|---|---|---|---|
| 1 side is a multiple of 3 | [lemma 19 and the theorem after it](#all-boards-with-one-side-that-is-a-multiple-of-3) | sections 1 to 4, lemma 10 and 11 in section 8 | `check_lowest_change` |
| no side is a multiple of 3 | [section 9](#9-all-boards-with-no-side-that-is-a-multiple-of-3) | section 1 and 3, the right edge in lemma 5 | `check_lowest_waste` |
| 2 sides are multiples of 3 | [section 10](#10-all-boards-with-2-sides-that-are-multiples-of-3) | section 9 for the way of counting, and **the proof for 1 side** | `check_lowest_waste_multiples_of_3` |

So if the proof for 1 side is wrong, the one for 2 sides is not a proof either. The one for no side does not depend on the others.

Boards with a side of 1, 2 or 3 have [their own formulas](../README.md). These are proven in [part 7 of PROOF.md](PROOF.md#7-boards-with-a-side-of-1-2-or-3), and also by running `./prove_liberties --count 1 2 3`, since that proves its result for every width. The 3 proofs here do not cover them.

**These 3 proofs have been checked independently and no mistakes were found, but no other person has reviewed them yet.** For the heights where the search has been done it is an independent check of them.

It needs g++, and `make test` also needs python 3. If ccache is installed, `make` uses it to compile. `make CCACHE=` compiles without it. `./prove_liberties --help` shows the options.

Heights that are a multiple of 3:

| height | time | memory |
|---|---|---|
| 27 | 0.2 s | 9 MB |
| 30 | 0.5 s | 26 MB |
| 33 | 3 s | 80 MB |
| 36 | 8 s | 0.2 GB |
| 39 | 73 s | 0.7 GB |
| 42 | 3.5 minutes | 2.0 GB |

(4 cores of a 2.1 GHz Xeon.) Memory grows about 3.3 times for every next height in this table.

Other heights, from 7 up:

| height | time | memory |
|---|---|---|
| 16 | 0.6 s | 18 MB |
| 19 | 2.2 s | 41 MB |
| 20 | 4.7 s | 61 MB |
| 22 | 18 s | 0.12 GB |
| 23 | 53 s | 0.21 GB |
| 25 | 5.5 minutes | 0.5 GB |

Of this only a small part is for the widths that are a multiple of 3. The program does these first, from width 6 up, and shows that result separately. With `--only_multiples_of_3` it does nothing else. That is possible for much higher boards:

    ./prove_liberties --only_multiples_of_3 31

(For these boards there is also a [proof for all heights at once](#all-boards-with-one-side-that-is-a-multiple-of-3).)

| height | time | memory |
|---|---|---|
| 23 | 0.2 s | 13 MB |
| 31 | 0.6 s | 57 MB |
| 32 | 0.9 s | 93 MB |
| 40 | 8 s | 0.8 GB |

For the heights in the table above this one long lists of columns are stored in files in the current directory. `--list_directory` chooses another directory, and with `--list_directory ""` they stay in memory. The files are never visible and disappear when the program stops, also after a crash. `--less_memory` uses less memory, but it takes more time: height 22 in 26 s with 0.10 GB, height 23 in 81 s with 0.14 GB and height 25 in 8.4 minutes with 0.4 GB.

By default the program uses all processors. `--threads` leaves some for other programs. On a computer that does nothing else `OMP_WAIT_POLICY=active ./prove_liberties ...` can be a few percent faster, but it is more than 10 times slower if other programs also use the processors.

`--solution` also shows a group with as many liberties as the formula, on the square board. `--width` chooses another width, with the same lower limit as the proof. It can also be a range of widths, which you can write as `28..30`, `28:30` or `28-30`. Then the program shows a group for each of them:

    ./prove_liberties --solution 27
    ./prove_liberties --solution --width 28 30
    ./prove_liberties --solution --width 28..30 30
    ./prove_liberties --solution --only_multiples_of_3 --width 33 31

| board | proof and solution | memory |
|---|---|---|
| 27x27 | 0.5 s | 13 MB |
| 30x30 | 2.5 s | 67 MB |
| 33x33 | 6 s | 0.13 GB |
| 36x36 | 56 s | 0.5 GB |
| 39x39 | 3.6 minutes | 1.1 GB |

For heights that are not a multiple of 3 it needs less time and memory than the proof, which is done first:

| board | only the solution | memory |
|---|---|---|
| 19x19 | 1 s | 25 MB |
| 22x22 | 5 s | 60 MB |
| 23x23 | 12 s | 0.13 GB |
| 25x25 | 35 s | 0.14 GB |
| 33x31 | 0.1 s | 83 MB |

What the search does not do:

- Other smaller widths are not covered. The board can be turned a quarter: height 27 and width 20 is covered by height 20 and width 27.
- The search does not cover boards with a side of less than 6, except 4x6 and 5x6. The proofs for all sizes at once cover all boards with sides of 4 and 5.

That a group with as many liberties as the formula exists is shown by the patterns in the main README. So together with this proof the formula is exact.

## Output

For example:

    $ ./prove_liberties 9
    git revision 362d8d5409eea78566f1f22b68d2730dbb3260fb, parent efd901aa5033891bdea0c55db684cf6846387cd7
    Looks for a left and a right part of a board that together beat the formula. A column is one way such a part can end:
    Height =  9, every width from 8 up, 4 threads
     left part, width  1:                  14 columns,            82 made on the way (    0.05 s,      4 MB)
     left part, width  2:                   4 columns,           121 made on the way (    0.05 s,      4 MB)
     left part, width  3:                   5 columns,            71 made on the way (    0.05 s,      4 MB)
     left part, width  4:                   5 columns,            73 made on the way (    0.05 s,      4 MB)
     left part, width  5:                   1 columns,            18 made on the way (    0.05 s,      5 MB)
     left part, width  6:                   1 columns,            13 made on the way (    0.05 s,      5 MB)
     right part, board column  1:           3 columns,            32 made on the way (    0.06 s,      5 MB)
     right part, board column  2:           4 columns,            58 made on the way (    0.06 s,      5 MB)
     right part, board column  3:           2 columns,            32 made on the way (    0.07 s,      5 MB)
     right part, board column  4:           0 columns,             9 made on the way (    0.07 s,      5 MB)
     right part, board column  1:           3 columns,            30 made on the way (    0.07 s,      5 MB)
     right part, board column  2:           4 columns,            58 made on the way (    0.07 s,      5 MB)
     right part, board column  3:           2 columns,            32 made on the way (    0.07 s,      5 MB)
     right part, board column  4:           0 columns,             9 made on the way (    0.07 s,      5 MB)
     board column between parts:            4 columns,            80 made on the way (    0.07 s,      5 MB)
     board column between parts:            4 columns,            38 made on the way (    0.08 s,      5 MB)
    Height  9: PROVEN, no group has more liberties than the formula for any width from  8 up (    0.08 s,      5 MB)
      General rule for width >= 8: 45 [+6] (4 * 0.0s user, 0.1s real)

*Beats the formula* means: has more liberties than the formula says. The program cuts the board in a left and a right part, because a group that beats the formula can only lose few liberties compared to an ideal group. (Section 1 calls this loss *waste*.) So at least one of the parts loses very few, and there are not many ways to build such a part.

A *column* has everything of a part that matters for what can be put next to it: the stones and liberties at its end, the number of chains, and how many liberties are lost so far. [Section 3](#3-columns) has the details. The lines show how many different columns are left:

- *left part, width 2*: the parts with the first 2 board columns of a board. Some later widths are missing, because the columns are the same as for an earlier width.
- *right part, board column 2*: a left part, after adding 2 of the last board columns of the board. This is done for every different list of left parts.
- *board column between parts*: a left part with 1 more board column. After that it is put against every right part, which is a left part turned by 180 degrees.
- *made on the way*: the number of columns after each added point, all of them together. This shows how much work it was.
- The time is measured from the start of this height. The memory is the most that the program has used up to there.

For heights that are not a multiple of 3 the program first does the widths that are a multiple of 3, and then all widths from the height up. The right parts are then made before they are used:

- *right parts, all widths*: the number of columns of all right parts, for every width together.
- *joining parts, left width 3, 2 more board columns*: a left part of width 3, after adding 2 board columns. Only columns that may fit against a right part are left.

If no left and right part fit together, no group beats the formula, and the program prints `PROVEN`. The general rule then gives the numbers of the formula: the number of liberties for the first width, and how much each next width adds. These steps repeat. The [main README](../README.md#output) has an example. If parts do fit together the program prints `NOT PROVEN`, since they may be several groups that are counted as one. With `--solution` it checks that.

# Counting the best groups

The option `--count` uses a search for heights from 1 to 24. This search knows which stones are connected, so everything it finds is one connected group.

For width 1, 2, 3 and so on it gives the highest number of liberties and the number of groups that have as many. Groups that are the same after turning or mirroring the board are counted separately. It continues until it has done the square board and has found a rule for the number of liberties on every wider board. It does not assume that the formula is right. So if the numbers of liberties are those of the formula, that is a proof of the formula for this height and every width.

It can be combined with

- `--width` to choose the widths you want results for: a single one such as `20`, or a range such as `20..23` (or `20:23` or `20-23`). The program stops after the last one. The lines for narrower boards show its progress. With `--quiet` they are left out. For widths that are far away see [Wide boards](#wide-boards);
- `--solution` to also show a random one of the best groups, on the square board or for each of the widths of `--width`. Each of them has the same chance;
- `--cover` to only use groups that *cover* the board: every empty point is a liberty;
- `--recurrence` to also show how the number of best groups goes on for wider boards. See [Recurrences for the number of best groups](#recurrences-for-the-number-of-best-groups).

For example:

    $ ./prove_liberties --count 7
    git revision 46f46ef50e0dd8ca0dfe4110e5de4119a68886f9, parent efd901aa5033891bdea0c55db684cf6846387cd7
    Height =  7, 7x7 will be in [29, 33], 4 threads
     width  1:   2,                   15 groups (   0.0 s,        45 columns,     4336 KiB)
     width  2:   7,                   18 groups (   0.0 s,        21 columns,     4336 KiB)
     width  3:  14,                    1 group  (   0.0 s,         1 columns,     4336 KiB)
     width  4:  16,                  126 groups (   0.0 s,        90 columns,     4336 KiB)
     width  5:  20,                 1437 groups (   0.0 s,        52 columns,     4336 KiB)
     width  6:  26,                   23 groups (   0.0 s,        92 columns,     4336 KiB)
     width  7:  29,                 2496 groups (   0.0 s,        75 columns,     4336 KiB)
     width  8:  33,                22504 groups (   0.0 s,        56 columns,     4336 KiB)
     width  9:  39,                   18 groups (   0.0 s,        92 columns,     4336 KiB)
      General rule for width >= 4: 16 [+4 +6 +3] (4 * 0.0s user, 0.0s real)

The [main README](../README.md#output) explains these lines. The general rule is about the number of liberties. The number of groups has no such simple rule, except on boards with a side that is a multiple of 3. For other boards `--recurrence` gives a [recurrence](#recurrences-for-the-number-of-best-groups). For a side that is a multiple of 3 [COUNT_PROOF.md](COUNT_PROOF.md) proves the number for every size, and describes all these groups. That proof is also verified in [Lean 4](../lean/README.md#the-best-groups-on-boards-with-a-side-that-is-a-multiple-of-3).

These are the numbers for square boards:

| board | liberties | best groups | of these cover the board | time | memory |
|---|---|---|---|---|---|
| 4x4 | 9 | 36 | 16 | 0.0 s | 4 MB |
| 5x5 | 14 | 346 | 126 | 0.0 s | 4 MB |
| 6x6 | 22 | 44 | 24 | 0.0 s | 4 MB |
| 7x7 | 29 | 2,496 | 800 | 0.0 s | 4 MB |
| 8x8 | 38 | 55,152 | 16,288 | 0.0 s | 4 MB |
| 9x9 | 51 | 36 | 16 | 0.0 s | 5 MB |
| 10x10 | 61 | 334,464 | 87,216 | 0.0 s | 5 MB |
| 11x11 | 74 | 14,394,216 | 3,554,000 | 0.0 s | 6 MB |
| 12x12 | 92 | 36 | 16 | 0.0 s | 6 MB |
| 13x13 | 105 | 61,506,408 | 13,400,336 | 0.1 s | 9 MB |
| 14x14 | 122 | 4,201,725,752 | 882,342,944 | 0.1 s | 12 MB |
| 15x15 | 145 | 36 | 16 | 0.1 s | 22 MB |
| 16x16 | 161 | 13,002,829,400 | 2,376,303,680 | 0.4 s | 33 MB |
| 17x17 | 182 | 1,230,555,680,076 | 221,260,209,424 | 0.8 s | 71 MB |
| 18x18 | 210 | 36 | 16 | 1.1 s | 187 MB |
| 19x19 | 229 | 2,955,604,041,320 | 452,298,914,640 | 3.3 s | 333 MB |
| 20x20 | 254 | 356,053,501,796,272 | 54,765,931,337,248 | 7.5 s | 770 MB |
| 21x21 | 287 | 36 | 16 | 14.5 s | 2.5 GB |
| 22x22 | 309 | 703,057,893,847,872 | 89,908,473,234,416 | 36 s | 4.2 GB |
| 23x23 | 338 | 102,080,223,846,706,872 | 13,388,441,266,680,244 | 73 s | 10 GB |

(4 cores of a 2.1 GHz Xeon. The time and memory are for `--count`, which also does all smaller widths and at least 1 larger one.) Almost all memory is for the [limits](#the-limits). It grows about 2.4 times for every next height.

## The search

The board is built point by point as in [section 3](#3-columns), and *waste* and *front* have the meaning of section 1 and 3. A column has

- for each row of the front whether it is a stone, a liberty or an open point;
- which stones of the front are connected to each other through the known stones;
- whether the group is finished: there are stones, but none in the front;
- the waste so far;
- the number of ways to put stones that give this column.

Equal columns are merged and their numbers are added. So columns that only differ in waste are both kept, and none is dropped because another one is better. A column that has a chain without stones in the front is dropped, unless that chain is the complete group. After a complete board column, a column and its upside down version are counted together: these can be completed in equally many ways.

The rows are divided into *stretches* of at most 8 rows. Adding the points of a stretch hardly changes the front in the other rows: only an open point in the row above the stretch can become a liberty, if the point below it becomes a stone. The stretch and the row above it are the *window* of the stretch. The stones, liberties and open points of the front in the other rows are the *surroundings* of the window. For example, height 18 has 3 stretches of 6 rows. For the second one this is:

    rows  0 to  4   surroundings
    row   5         window: the row above the stretch
    rows  6 to 11   window: the stretch
    rows 12 to 17   surroundings

Two columns with different surroundings stay different until all points of the stretch are added. The program uses this to divide the work over the threads: columns with the same surroundings go to the same *portion*. One thread adds all points of the stretch to the columns of a portion, and merges equal ones. It does not have to wait for other threads, because these can't have equal columns. Then the columns are divided again for the next stretch.

At the right edge the waste is known. The groups with the lowest waste have the most liberties (lemma 1), and their number is the sum of the numbers of these columns.

## The limits

Call a group *wanted* if it has at least as many liberties as the formula. With `--cover` it must also cover the board. A column is only useful if some way to add points leads to a wanted group, on a board of some width. Every board has wanted groups. The patterns in the main README have as many liberties as the formula, and lemma 1 of [PROOF.md](PROOF.md#1-count-stones-instead-of-liberties) turns them into groups that cover the board and have at least as many. The highest waste of a wanted group follows from lemma 1 in [section 1](#1-waste). So a column can be dropped if its waste plus the lowest waste of all points that can still be added is higher than that.

**Waste of the loops.** Take a column with `k` chains, or `k = 1` if the group is finished. Look at the stones that are added after it until the group is complete. Such a stone can have a stone at its left, above it, at both sides, or at none of them. Let

- `N` be the number of added stones with none;
- `J` the number of added stones with both. Such a stone joins 2 chains or makes a loop;
- `Q` the number of these `J` stones that complete a solid square of 2 by 2 stones. This is always a loop;
- `L` the number of loops that these stones make.

At the end there is 1 chain, so `k + N - (J - L) = 1`. That is `L = J - N - (k-1)`. Since `L >= Q`, the waste of these loops is

    2L = 3L - L >= 3Q - J + N + (k-1)

So count a waste of 1 for each of the `N` stones, 2 for each of the `Q` stones, and `-1` for each other one of the `J` stones. The sum of these plus `k-1` is never more than the real waste of the loops, and it does not depend on which stones are connected.

**The calculation.** What remains is the lowest waste that can be added to a front, where the waste for loops is counted in this way. It only depends on the stones and the open points of the front, and on whether the newest point is *joined* (section 3): then a stone below it completes a solid square. The program calculates this for every front before the search starts, but it does not [store](#storing-few-limits) everything. It begins at the right edge and goes back one point at a time, and takes the best of a stone and an empty point every time. It does not look at the number of chains, so it also includes possibilities that are not one group. That only makes the limits higher, so no wanted group is dropped.

**Every width.** The program does this for all widths together: after each board column the board can end or continue. Per 3 board columns the highest waste of a wanted group always rises by the same amount. (If the height is a multiple of 3 that is not true for smaller widths that are a multiple of 3. For these the program uses a waste that is too high, which only means that fewer columns are dropped.) Relative to that waste, the limits for a board column only depend on those for the next one. So as soon as they repeat after 3 board columns, they are known for every width. It is enough to compare the limits before the first point of a board column, because all other ones follow from these. Widths 1, 2 and 3 have a different formula, so the program does a separate search for these.

**The general rule.** The columns after the next board column only depend on the present ones and on the limits. So if the columns after some width are the same as 3 board columns earlier, with a waste that is higher by exactly the amount above, everything repeats from there. The program compares the complete lists of columns.

### Storing few limits

Height 20 has about 70 million limits after every point of a board column. The program only stores those after the last point of every stretch. During the search it calculates the other ones again, for only the surroundings that occur. Usually these are few. This gives exactly the limits that the calculation above gives:

1. *One step.* Take a front where the next point is in some row, with "left" and "above" as in [section 3](#3-columns). Its limit is the highest of two numbers: the limit of the front with an empty point there minus the waste that this adds, and the same for a stone. Those two fronts only differ from the first one in the row of the new point and the row above it. The added waste depends on the row, the left point, the point above, and whether that one is joined. The new point is joined if it is a stone, and the left point and the point below the left one are stones.
2. *The surroundings don't matter inside a stretch.* All points that step 1 uses are in the window, and so is everything that changes. There is one exception: for the last point of the stretch the point below the left one is in the surroundings. So for some surroundings, the limits after that last point decide all limits in the stretch, and the steps are the same for all surroundings.
3. *The exception.* After the last point of a stretch there are two stored limits if the lowest point of the window and the one below it are stones: one for a joined point and one for a point that is not joined. At the start of the calculation the program puts a limit for every pattern of the window in two tables, of which the second one is for a stone with a stone at its left. If the point below the window is a stone, this is the stored limit for a joined point. If it is not, the new point can't be joined and it is the other stored limit.
4. *From stretch to stretch.* The limits before the first point of a stretch are those after the last point of the stretch above it. The program stores them, and continues with that stretch. So by induction, from the right edge to the left and from the last stretch to the first, all stored limits are right. The search starts from the same stored limits and uses the same function for the steps, so its limits are right too.

After the last point of the last stretch the board ends, or a next board column begins. The limit is the highest one of both. If the board ends, all open points add a waste of 2 and all stones 1, so this waste is a sum with one term for each row. If it does not end, the limit is the one before the first point of the next board column.

Those limits before the first point of a board column are stored for the front upside down, because then they can have the same order as the limits after the other stretches: the limits that are needed together are next to each other. This is allowed because upside down fronts have the same limits. Turning all added points upside down too gives the same empty points, edges and liberties. What remains is the waste for the loops, `3Q - J + N`. Every added stone counts 1 in `N`, except that a stone at its left and one above it each make this 1 less, and if both are there that is corrected by 1 in `J`. So `N - J` is the number of added stones minus the number of connections they make with each other and with the front. That number and the number `Q` of solid squares are the same upside down.

Many surroundings are calculated at the same time, with a limit for each of them in the same step. Modern processors have instructions that do this in about the time of one. The results don't depend on how many there are.

### Limits in 8 bits

Limits are stored in 8 bits, relative to the highest waste of a wanted group on a board that ends before the present board column. -128 means that no waste is low enough, and 127 that none is too high. A limit that is too high becomes 127, which drops nothing.

From width 4 up a limit is never too low, for heights from 2 to 24. Take any front after `r` points of a board column. Fill the rest of this board column with stones. In the next board column put stones in the first `r` rows, and leave the other rows empty. Then end the board. All empty points are liberties, so this is also possible with `--cover`.

- The first stone of a series wastes at most 3 and every other one at most 2, with `N`, `J` and `Q` counted as above. The bottom edge adds 1, and the right edge 1 for each stone. Together that is at most `3h + 3`.
- The highest waste of a wanted group is at most `h - 3` lower for a board that is 1 or 2 wider, and not lower at all if `h` is a multiple of 3.

So a limit is at least `-(3h+3)` if `h` is a multiple of 3, and at least `-4h` for other heights. That is never below -92. The waste of one more point is at most 4, so -128 is never reached. If the board has to end after the present board column, and some open point can then not become a liberty, the front really is impossible. Otherwise filling the rest with stones is enough.

For widths 1 to 3 the limits are not relative. The waste plus the number of chains minus 1 is at least -1, so a column with a limit below -1 is always dropped. A limit that doesn't fit in 8 bits is stored 256 higher, so it drops less. Only exactly -128 is not. Going back from there, at most 72 points change it by at most 1 upwards each, so the real limit is still below -1.

### Wide boards

When the columns repeat, the search would only find the same columns again every 3 board columns. Only the numbers of ways to get them change. From there on the program uses the fastest way to get to the last width of `--width`:

- *For at most 10 more board columns* it searches on.
- *For more board columns* it searches 3 more, and stores which columns follow from each column. For wider boards it only adds the counts.
- *For more than 500 board columns*, or with `--recurrence`, it stores the same, and then finds a [recurrence](#recurrences-for-the-number-of-best-groups) that gives the numbers.

Every width that is searched gets a line. If the search stops earlier than the last width, the other lines are only for the widths you asked for. This is the end of the output for height 7 and widths 36 and 37:

    $ ./prove_liberties --count --width 36..37 7
    ...
     width 11:  46,                                  165400 groups (   0.0 s,        56 columns,     5540 KiB)
     width 12:  52,                                      18 groups (   0.0 s,        92 columns,     5540 KiB)
      General rule for width >= 4: 16 [+4 +6 +3] (4 * 0.0s user, 0.0s real)
      The columns repeat every 3 board columns. For wider boards only the counts are added (4 * 0.0s user, 0.0s real):
     width 36: 156,                                      18 groups
     width 37: 159,                               344964276 groups

The search uses counts of 128 bits, and the program stops with an error if they become higher. Adding counts and the recurrence use numbers of any size. `--solution` needs the columns of every width, so it always searches on.

## Recurrences for the number of best groups

On most boards the number of best groups keeps growing with the width, without a simple pattern in the steps. But it always follows from the numbers for a few narrower boards. With `--recurrence` the program finds out how, and proves it for every wider board. For height 6 this comes after the normal output:

      Recurrence for the number of best groups, x stands for 1 column wider:
      Width 7, 8, 9, ...: (x-1)^2
           width      groups   times
               7          23      -1
               8          24       2
          The sum of groups * times gives the next width

So width 9 has `-1*23 + 2*24 = 25` best groups. For the width after that, remove the first row, add the new number at the bottom, and keep the column `times` where it is: `-1*24 + 2*25 = 26`.

The column `times` comes from the polynomial `(x-1)^2 = x^2 - 2x + 1`. Read `x^2` as the number for some width, `x` as the number for the width before it, and `1` as the number for the width before that. Then the polynomial is 0: `25 - 2*24 + 23 = 0`. The program shows polynomials as a product of factors with whole coefficients.

For most heights there is a separate recurrence for each remainder after division of the width by 3. Then `x` stands for 3 columns wider:

      Recurrence for the number of best groups, x stands for 3 columns wider:
      Width 9, 12, 15, ...: always 18
      Width 7, 10, 13, ...: (x-2)^3 (x-1)^4
           width      groups   times
               7        2496       8
              10       17826     -44
              13       82116     102
              16      302922    -129
              19      980316      96
              22     2911146     -42
              25     8135220      10

This is a part of the output for height 7. If two of the recurrences have the same polynomial, they are shown next to each other and share the column `times`.

### Using the polynomial

With the polynomial you can go to any width at once, without the widths in between. Divide a power of `x` by the polynomial. The remainder tells how often to use each of the numbers in the table.

**How many best groups are there at height 6, width 17?** The polynomial is `(x-1)^2` and `x` stands for 1 column. Width 17 is 10 steps after width 7, so divide `x^10` by it. The remainder is `10x - 9`. The `-9` belongs to width 7 and the `10` to width 8, 1 step later:

     width     groups    times
         7         23       -9
         8         24       10
    sum of groups * times = 33

**And at height 7, width 37?** Here `x` stands for 3 columns. Width 37 is 30 columns after width 7, which is again 10 steps. Dividing `x^10` by `(x-2)^3 (x-1)^4` leaves

    955x^6 - 6372x^5 + 18070x^4 - 27540x^3 + 23640x^2 - 10800x + 2048

The lowest power belongs to the first width:

     width     groups    times
         7       2496     2048
        10      17826   -10800
        13      82116    23640
        16     302922   -27540
        19     980316    18070
        22    2911146    -6372
        25    8135220      955
    sum of groups * times = 344964276

`--count --width 17 6` and `--count --width 37 7` give the same numbers.

**A formula for every width.** For height 6, take `k` steps after width 7. Dividing `x^k` by `(x-1)^2` leaves `k*x - (k-1)`, so the number of best groups at width `7+k` is

    k*24 - (k-1)*23 = k + 23

With `k = width - 7` this becomes

    best groups = width + 16, for width >= 7

It is not valid for width 6, which has 44 best groups instead of 22.

### Finding and proving a recurrence

1. *Repeating steps.* When the columns repeat, as in [the general rule](#the-limits), the program adds 3 more board columns. For each column before each added point it stores which 2 columns an empty point and a stone give, if these are not dropped. The same steps are right for every later board column. So from here on the numbers of ways only have to be added, and the limits are not needed. The next parts are done for each remainder of the width after division by 3.
   This is also how the program gets the numbers for [wide boards](#wide-boards) without a recurrence, after the merging of the next step.
2. *Merging.* Columns that can be completed to a best group in equally many ways, for every number of board columns that is still added, can be counted together. To find them, start where the boards end, with 2 sorts of columns: those that are the end of a best group and those that are not. Go back point by point. Two columns get the same number if the 2 columns after them have the same numbers, and if they are both or both not the end of a best group. Columns that never lead to a best group get number 0 and are left out. Repeat all steps until there are as many different numbers as the time before. Each round only splits sets of columns that had the same number, so then it would never change again.
3. *A recurrence for all merged columns.* The program adds 3 board columns many times, and every time takes the same random combination of the counts of all merged columns. The method of Berlekamp and Massey finds the shortest recurrence of these combinations. It is done modulo several primes near `2^62`, which together give the coefficients. Then the program calculates the error of this recurrence for the first counts of every merged column. If all errors are 0, this proves the recurrence for these columns on all wider boards, because adding board columns to errors of 0 gives errors of 0. The random numbers and the primes only help to find the recurrence. If they give a wrong one, it fails this check.
4. *The number of best groups* is the sum of some of these counts, so it obeys the same recurrence. Usually a shorter one is enough, which is found in the same way. Its errors are sums of numbers of best groups, so they obey the recurrence of step 3. Let that one use `L` earlier numbers. If `L` errors in a row are 0, then all later ones are 0 too. After that the program goes back to the first width from which all errors are 0, also among the widths before the columns repeat.
5. *One recurrence for all widths.* The program looks for a recurrence with 1 column as step in the numbers that the 3 recurrences give. For each remainder its errors obey the product of the 3 polynomials, so again enough errors of 0 in a row prove it. It is used if it needs fewer numbers to start than the 3 recurrences together.

The errors in step 3 are calculated modulo a power of 2 that is higher than their possible size, and everything else with numbers of any size. So nothing is rounded.

**The factors.** Up to height 20 the only factors are `x-1` and `x-2`, except for heights 8, 11, 14, 17 and 20. Write these heights as `3m+2`. Their other factors all come from the numbers `c = 2 cos(j*pi/(m+1))`, where `j` is a whole number from 1 to `m`. Each `c` gives

    x^2 - (2+6c)x + (1-c)^3

The product over all `j` that have the same greatest common divisor with `2(m+1)` has whole coefficients. For example height 11 has `m = 3`. There `j = 1` and `j = 3` give `c = sqrt(2)` and `c = -sqrt(2)`, and the product is `x^4-4x^3-54x^2-148x-1`. A factor `x` is left out. That these are the factors was found by looking at the results, and is not proven for every height. The program only uses them as candidates and divides by each of them exactly. If something else were left, it would be shown as one factor. So the product that is shown is always right.

**Time and memory.** The option adds little at small heights. Height 17 takes 4 s instead of 1 s. Height 19 takes 9 s and 510 MB instead of 4 s and 330 MB, and height 20 takes 41 s and 1.0 GB instead of 10 s and 770 MB. The table with `groups` and `times` gets long: at height 20 it has 91 rows.

## Checks

`test_group_search` compares the numbers with trying every group, on all boards up to 8x8 with at most 25 points. For height 1 it compares them with a formula. For heights 2 to 6 it compares all limits with those of a simple calculation that stores everything, for stretches of every length. On larger boards it checks that the numbers stay the same if the board is turned, and also if the limits are higher, so that fewer columns are dropped. For heights 1 to 13 it checks that the general rule gives as many liberties as the formula, up to width 60. For heights 1 to 11 it compares the recurrences, and adding counts, with the search on boards up to 60 to 98 wide, and checks that none could start earlier. On some small boards it checks that choosing a random group many times finds every best group about equally often.

# The proof

Sections 1 to 7 are about heights that are a multiple of 3. Section 8 is about other heights. It uses the definitions and most of the lemmas of sections 1 to 5. Section 9 is a proof without a search for all boards with no side that is a multiple of 3. It can be read after section 3. Section 10 is one for 2 sides that are multiples of 3.

`h` is the height. Up to section 7 it is a multiple of 3 and at least 6. Let `m = (h-1)/2` rounded down. `n` is the width, `n >= 2m`. That is `n >= h-1` if `h` is odd and `n >= h-2` if `h` is even. Positions are (board column, row). Row 0 is the top row.

## 1. Waste

Take a group with `s` stones and `L` liberties on a board of `h x n` points. A stone has 4 sides. Call the number of connections between neighbouring stones minus `s-1` the number of *loops* (4 stones in a square are also a loop). A connected group has at least 0 of them. Define

    waste = 2 * loops
          + 1 for each side of a stone against the edge of the board
          + d-1 for each liberty that touches d stones
          + 2 for each empty point that touches no stone

**Lemma 1.** `waste = 2hn + 2 - 3L`.

*Proof.* The `4s` sides of the stones are against other stones (`2(s-1+loops)` sides), against the edge (`e` sides) or against liberties (`L + r` sides, where `r` is the sum of all `d-1`). So `L = 2s + 2 - 2 loops - e - r`. If `u` is the number of empty points without stones next to them then `hn = s + L + u`, so `s = hn - L - u`. Fill that in: `3L = 2hn + 2 - (2 loops + e + r + 2u)`. ∎

So more liberties means less waste. The formula gives `L = h(2n-1)/3`, which is a waste of `h+2`. (For `n >= h` because `h` is a multiple of 3. For `n = h-1` and `n = h-2` the width is the smaller side. It is not a multiple of 3 and at least 4, and then the formula has the same value because the larger side `h` is a multiple of 3.) One liberty more is a waste of `h-1`. So **a group beats the formula exactly if its waste is at most `h-1`**. This number is the *budget* `B`. It does not depend on the width.

## 2. Which groups have to be considered

If any group on a board beats the formula, then so does a group with the maximum number of liberties. Of all groups with the maximum take those with the fewest stones, and of those one with the fewest stones in the top and bottom row together. Call such a group *lean*. It has more than one stone. Upside down or turned by 180 degrees it is still lean.

**Lemma 2.** For every stone of a lean group in the top or bottom row:

- its neighbour one row inwards is a stone;
- the points at its left and right are on the board, and are liberties that touch no other stone.

*Proof.* A liberty is *private* to a stone if no other stone touches it. In the drawings `X` is a stone, `L` a liberty, `.` an empty point, `?` can be anything and the line is the edge of the board. They show the top row. The bottom row is the mirror image. Stones only move one row inwards. That is never the other edge row, because the board is at least 3 rows high. So if a move leaves fewer stones in the top row, there are also fewer in the top and bottom row together.

*A stone the group can do without (the others stay connected) has at least 2 private liberties.* Without this stone its point becomes a liberty, and only its private liberties are lost. So if it has none there would be more liberties, and if it has 1 there would be as many with one stone less.

*No two stones are next to each other in the top row.* Suppose there are, and take a series of at least 2 adjacent stones there that is as long as possible.

- If no stone of the series has a stone below it, the series is the complete group. One row lower it would have as many liberties below and beside it, and also those in the top row. So the group does not have the maximum.
- If some stone of the series has a stone below it, but the stone at one end does not, let that be the right end. This last stone only touches the stone at its left, so the group can do without it. It therefore has 2 private liberties: the points at its right and below it. The point `?` is empty, since a stone there would touch the liberty below the last stone.

      -----
      XXXXL
      XLLL?

  If `?` is a liberty, move the last stone there. If it is not, move all stones of the series at the right of the last one that has a stone below it one row down:

      -----          -----              -----          -----
      XXXXL  becomes XXXLL              XXXXL  becomes XLLL.
      XLLLL          XLLLX              XLLL.          XXXXL

  Both ways the group stays connected and has the same number of stones, but fewer in the top row. It also has at least as many liberties. The points that the stones leave become liberties, in place of the points they move to. In the second case the point at the right of the series can stop being a liberty, but the point `?` becomes one.
- If both ends have a stone below them and the second stone of the series has one too, the first 2 stones and the 2 stones below them form a square. Then the group can do without the left end, because the other 3 stones of the square stay connected. But the left end has at most 1 private liberty, the point at its left.
- If both ends have a stone below them and the second stone has none, move all stones between the left end and the next stone of the series that has a stone below it one row down. The group stays connected and has at least as many liberties and the same number of stones, but fewer in the top row:

      -----          -----
      XXXXX  becomes XLLLX
      XLLLX          XXXXX

So a stone in the top row only touches the stone one row inwards, and the group can do without it. It therefore has 2 private liberties, and only the points at its left and right can be these. ∎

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

Divide the rows into *strips* of some rows each. Every added point is in one strip, so the waste that is added is the sum over the strips. The same is true for the starts of chains and the joins. And the number of series in the front is the sum over the strips if each series is counted in the strip that has its first row. Define for one strip

    room = series of adjacent stones that start in the strip at the target - starts of chains + joins

where the starts and joins are those in that strip until the target. Then the sum of the room of all strips must be at least `k`.

**The tables.** For each strip the program calculates tables with the highest room for each number of added points, each front of the strip, and each highest waste `v` in this strip. It does that when it starts, for the height it is asked for: there are no tables in the source. The calculation goes backwards, starting at the target. It tries everything the next point can be, with the rules of section 3 for that point.

What is above the strip matters for the first row of the strip. Therefore every strip except the top one *overlaps* the strip above it by one row: the last row of that strip is an extra first row in this one. The points of the extra row follow the rules too, but their waste, starts and joins are not counted, and neither is a series that starts there. They are already counted in the strip above.

What is not known is guessed in the best way:

- The point above the extra row is not known. So everything that is possible with some point above it is tried in the extra row.
- The point below the last row of a strip can be a stone. So when it is added an open point in the last row may become a liberty.
- A stone between stones at its left and above it can join. It isn't checked if there is a chain to join with. But if the newest point is joined (section 3) the next stone completes a solid square of 2 by 2 stones. That is always a loop, with a waste of 2, and never a join. So in the middle of a board column the tables separate fronts where the newest point is joined from those where it is not.

That last exception is important. A join that is not in a solid square needs an empty point that touches both stones, which is a waste of at least 1. Without the exception the tables could fill a strip with stones and join any number of chains without waste.

So the table never has less room than a real group. The column is dropped if `room(strip 1, v1) + room(strip 2, v2) + ... < k` for every choice of `v1 + v2 + ... = W - w`.

**Lemma 7.** Take a lean group with a waste below `2h`, and let X be its part up to the target. If `w(X) <= W` then looking ahead to the target with `W` never drops the columns of lemma 3 for that group.

*Proof.* The waste of such a column is at most that of the points added so far, and the same is true for `X`, where the next points add the same waste to both. So the points until the target add at most `W - w`.

In each strip with its extra row these points are one of the possibilities the table was made with. For the rows that are not extra all that decides the waste, the starts and the joins is known: the points at the left and above, and for a join whether the newest point is joined. The column remembers that at the start, and after that it follows from the points in the strip: a new stone is joined if the points at its left and at the left below it are stones. In a group a stone after a joined point is never a join, because the stones at its left and above it are both connected to the stone between them. So leaving out that join leaves out nothing real. The next point after the last row of a strip is in the first own row of the strip below, and there the extra row tells if the newest point is joined.

Every row is counted in exactly one strip. So with `v1, v2, ...` the waste in each strip, the sum of the room is at least `k`. ∎

**Patterns.** An open point touches no stone, so it is never directly above or below a stone in the same board column. The tables only have the patterns without that. For `r` rows these are `P(r) = 2 P(r-1) + P(r-2)` patterns, with `P(0) = 1` and `P(1) = 3`, instead of `3^r`: 8119 instead of 59049 for 10 rows. In the middle of a board column this is true for the rows that are done and for the other rows, but not between them. So there the front of a strip is a pair of two such patterns.

**Number of strips.** The program always uses 4 strips, with as equal numbers of rows as possible. Fewer strips drop more columns, but have much larger tables. At heights 24 to 36 three, five or six strips all take longer.

**Looking ahead to the right edge.** If the target is the last board column, the waste at the edge can be included. In the tables the front at the target then costs 1 for each stone and 2 for each open point. There must be 1 chain at the end, so instead of the number of series the total is 1. Lemma 7 is also true then, with `W` compared with the waste of the complete group. Lemma 6 is not needed for that.

## 6. The search

Let the *limit* be `D = B/2` rounded down. Then `B - (D+1) <= D`.

**Half boards.** Let `M(c)` be the columns after `c` complete board columns with a waste of at most D. The program makes `M(m)`, starting with the empty board and looking ahead to board column `m` with waste D. So it only has the columns for which that is possible. Then it adds one board column after the other, dropping every column with more waste than D, until some `M(c)` is equal to an earlier one. The next set only depends on the previous one, so from then on everything repeats and `M(c)` is known for every `c >= m`.

**Narrow right side.** For each different `M(c)` with `c >= m`: start with these columns, and add `m` more board columns, looking ahead to the right edge with waste B. If any columns with 1 chain are left, boards of width `c+m` may have a group with a waste of at most B.

**Wide right side.** For each different pair of `M(c)` and `M(c')` with `c, c' >= m`: add one board column to the columns of `M(c)`, dropping those with more waste than B minus the lowest waste in `M(c')`. Combine each result with each column of `M(c')` with a waste of at most `B-(D+1)`, with lemma 5. This gives a waste for boards of width `c+1+c'`.

**Theorem.** If none of this gives a waste of at most B, no group on a board of height `h` and any width `n >= 2m` beats the formula.

*Proof.* Suppose there is one. Then there is a lean group with waste at most B, which is less than `2h`. Let `a(c)` be the waste `w` of its first `c` board columns, and `b(c)` the same after turning the group by 180 degrees. By lemma 5 `a(c) + b(n-c) <= B`. By lemma 4 both never decrease. If `a(c) <= D` and `m <= c < n`, then `a(m) <= D` too, so by lemma 3 and 7 `M(c)` has a column for this group, with at most waste `a(c)`. In the same way for `b` and the turned group.

Let `c` be the last number of board columns with `a(c) <= D`, and `c'` the same for `b`.

*If c >= n-m*: then `M(n-m)` has a column for this group, and `n-m >= m`, so the program has it. By lemma 7, with the right edge as target, the search with a narrow right side keeps a column for it to the end, with a waste of at most B.

*If c' >= n-m*: the same for the turned group, which is lean and beats the formula too.

*Otherwise* `a(c+1) >= D+1`, so `b(n-c-1) <= B-(D+1) <= D`. So `c' >= n-c-1`, and with `c' < n-m` that gives `c >= m`. From `c < n-m` follows `n-c-1 >= m`. So `M(c)` has a column for the first `c` board columns, and `M(n-c-1)` has one with a waste of at most `B-(D+1)` for the last `n-c-1` board columns of the turned group. The search with a wide right side adds the board column between them, which leads to a column with a waste of at most `a(c+1)`. Combined with the other part that gives at most the waste of the group, so at most B. ∎

**Upside down.** A lean group turned upside down is also lean and has the same waste. So after each complete board column in the proof above the program has the columns for both. They are each other's upside down version. Therefore of each column and its upside down version only the one with the lowest number is stored, and the other one is dropped even if that lowest one was never made. Both are used to add the next board column, and for the right part Y of a combination.

**Every width.** The sets `M(c)` repeat from some `c` on. So there are only a few different searches, and each width is covered by some of them.

## 7. Going back

The search only has columns, not boards. And something it finds may be several groups that are counted as one (see lemma 3). `--solution` finds real groups in these steps:

1. It does the proof.
2. If nothing beats the formula, it searches again with a budget of `h+2`, the waste of the formula. This time it keeps all sets of columns. It goes back through these to find one group with at most that waste, which then has exactly as many liberties as the formula.
3. If something does beat the formula it goes back in the same way with the budget `h-1`. It tries everything, for one width after the other, until it finds a width with a real group. It shows the best one of that width: the formula is wrong. If there is no such group on any of these widths, no group beats the formula up to the widest of them. Nothing is proven for wider boards then.

**One step.** Take the stones of some adjacent board columns as known. At the right of them is the edge of the board, or a turned right part Y of which only the column is known. The next board column at the left is found by trying every column X in the set for the board columns that are left. Lemma 5 gives the waste of the complete group, if it is one group: `w(X)`, the waste of the known stones and `w(Y)`, and the costs where they meet. The loops in this follow from the number of stones and connections. If the sum is within the budget, the stones in the front of X are a possible next board column. Then the step is repeated with one more known board column.

After the left edge is reached the board is turned by 180 degrees. The complete left part is then known, with its real chains, and Y is replaced by real board columns in the same way.

Heights that are not a multiple of 3 use the same steps, but they start from other sets of columns. See [Showing a group](#showing-a-group).

A step does not use which column led to which other one. It is also not necessary that `w(X)` is the waste of the real part: that can be higher than the stored waste, because only the lowest one of equal columns is stored.

**Less to try.** Since the stones are known it is also known which ones are connected. This excludes much:

- Contacts directly below each other are always between the same two chains. So connecting `k` chains to `k'` others needs at least `k+k'-1` separate series of contacts.
- A chain that can't be reached anymore from the left or from Y must be the only one.
- Two known parts can be completed in the same ways if they have the same front with the same connections, and what matters for Y is the same too. If one can't be completed, neither can the other one with at least as much waste.

**Lemma 8.** Take a lean group with a waste within the budget, on a board of width `n >= 2m`. Going back from everything that section 6 combines for that width finds the group, or the same group turned by 180 degrees or upside down.

*Proof.* By the theorem the group or its turned version has columns in the sets of a narrow or a wide right side. In both cases this is not only true for the last set, but for every set before it: the waste of the first `c` board columns never decreases (lemma 4), and looking ahead does not drop them (lemma 7). Suppose that the known board columns are those of the group. The set for the board columns at the left of them has a column with the stones, open points and number of chains of the real left part, and with at most its waste. So the sum for that column is at most the waste of the group, which is within the budget. None of the exclusions above is true for a real group. So the next board column of the group is one of those that are tried. The same is true after turning the board. Of a column and its upside down version both are tried, except for the first Y. That gives the group or its upside down version. ∎

What is shown is not based on this proof. Before a board is shown the program checks from only the stones that they are one group, counts its liberties, and compares these with the waste.

## 8. Other heights

From here on `h` is at least 7 and not a multiple of 3, and `n >= h`. ([Widths that are a multiple of 3](#widths-that-are-a-multiple-of-3) is about smaller widths too.) Lemmas 1 to 5 do not use that `h` is a multiple of 3, so they are true here too. But the waste of the formula now grows with the width: the best groups waste about 1 per board column. Therefore the lowest half of a group has no fixed limit, and everything below is about the **relative waste**: the waste minus the number of complete board columns.

**The budget.** With lemma 1 a group beats the formula exactly if its waste is at most `n + B(n)`, with

| width | B(n) |
|---|---|
| `n` is a multiple of 3 | -1 |
| `h` and `n` are both 1 more than a multiple of 3 | h - 4 |
| otherwise | h - 3 |

Let `B = h-3`, the highest of these.

**The group H.** Suppose that a group beats the formula on some board of height `h` and width `n >= h`. Take the lowest such `n`, and on that board a lean group H. H turned by 180 degrees or upside down is also such a group. Let

- `a(c)` be the relative waste `w(X) - c` of the first `c` board columns X of H;
- `k(c)` the number of chains in these, `r(c)` the number of series of adjacent stones in their front;
- `p(c) = 2a(c) + 2k(c) - r(c)`, the **sum**;
- `a'(c)`, `k'(c)`, `r'(c)` and `p'(c)` the same for H turned by 180 degrees.

**Lemma 9.** H has a stone in every board column `c` with `2 <= c < n`, and `k(c) <= r(c)` for every `c` with `1 <= c < n`.

*Proof.* Suppose there is no stone in board column `c`. Then H is completely at one side of it. Turn H if necessary, so that it is at the left. Then the last board column of the board has no stone and touches none. If `n > h`, H has the same number of liberties without that board column. On width `n-1` the formula is not higher, so H beats it there too and `n` was not the lowest. If `n = h`, the `h` points in it waste `2h`, more than `n + B`. So there is a stone.

If some chain of the first `c` board columns has no stone in the front it is the complete group, and then there is no stone in the front at all. For `c >= 2` that is not possible, and for `c = 1` the front has all stones. So every chain has a stone in the front, and 2 chains are never in the same series. ∎

### How much the sum can go down

In the middle of a board some board columns waste less than 1, so the relative waste can go down. To set a limit for half a board it must be known how much the sum can go down.

**Lemma 10.** `p(j) >= p(i) - 3` for all `1 <= i < j < n` if there is a stone in board column `i`.

*Proof.* Look at one board column, between an old front F and a new front G. Count for its points

- 2 times the waste, by the table in section 3;
- +2 for every stone that starts a chain;
- for a stone with stones at its left and above: +4 if that completes a solid square of 2 by 2 stones, since that is always a loop. Otherwise -2, as if it always joins 2 chains;

and then subtract 2 for the complete board column, subtract the number of series of G and add the number of series of F. Let `v` be the result. It depends on the stones alone, not on which are connected, and it is never more than the real change of the sum, since a loop is +4 and a join is -2.

Suppose there is a number `V(F)` for every front F with a stone, so that

    -3 <= V(F) <= 0
    V(F) <= v + V(G)    for every board column between fronts F and G with a stone

By lemma 9 all fronts from `i` to `j` have a stone. Adding the second line for the board columns after `i` gives `V(front i) <= p(j) - p(i) + V(front j)`. So `p(j) - p(i) >= V(front i) - V(front j) >= -3`.

It remains to show that there are such numbers for every height. They are given by the table in `lowest_change.txt`. That reads a front row by row from the top. It has 332 nodes, and the next point of the front (liberty, open or stone) leads from one node to the next one. The node after the last row has `V(F)`. So the same table is for every height.

`check_lowest_change` checks both lines for all heights together. The first one is a look at the table. For the second one it goes through the rows of a board column. What matters for the rows below is only: the nodes for the old and the new front, the last point of both and if the newest point is joined, if the fronts have a stone yet, the number of rows modulo 3, and which of the rows with their own rules (the top row, the second one, the last 2 rows) this is. These are about 92,000 situations. For each of them it calculates the lowest `v` of all series of rows that lead to it, with the shortest path method: go on until nothing gets lower. In the last row it compares `V(F)` with that lowest `v` plus `V(G)`. A board can have any number of rows between the second one and the last 2, so this covers every height from 4 that is not a multiple of 3. It takes 0.1 seconds. ∎

It does not matter how the table was found. (The lowest possible change after each front was calculated for the heights up to 17, and fronts were read row by row. Two series of upper rows for which the results are equal for everything that can follow, up to 6 rows, lead to the same node.) The 3 can't be lower: at every height from 4 to 17 that was tried the sum of some fronts really goes down by 3 in this count.

For multiples of 3 this is not possible, there the sum goes down by 2 for every board column.

### Limits

Let `X = B+2`. The first `c` board columns of H are **within the limit** if

    p(c) <= X

First a lemma about the cut in the middle. A **stretch** is a series of adjacent rows in which both parts have a stone at the cut.

**Lemma 11.** Cut a group in 2 parts with `k` and `k'` chains, and `r` and `r'` series of stones in the fronts. Then there are at least `k+k'-1` stretches, and with the cost of lemma 5

    k + k' - cost <= r + 1    and    k + k' - cost <= r' + 1

*Proof.* The contacts in one stretch are all between the same 2 chains, and it takes contacts between `k+k'-1` pairs to connect all chains. That is the first part.

Suppose 2 stretches after each other are in the same series of the first part. Then in the row below the first one of these the first part has a stone and the other part has none. The point of the other part there is directly below one of its stones, so it is a liberty. A stone next to a liberty costs 1. So every stretch except the first one of each series costs at least 1. So there are at most `r + cost` stretches. The same is true for the other part. ∎

**Lemma 12.** Let `t` be the lowest number of board columns `c < n` for which H is not within the limit, or `n` if there is none. Let `t'` be the same for the turned H. Then `t + t' > n`.

*Proof.* First cut H after any number `j` of board columns, `1 <= j < n`. By lemma 5 `a(j) + a'(n-j) + cost <= B`. Adding the 2 parts of lemma 11 gives `2k(j) + 2k'(n-j) - 2 cost <= r(j) + r'(n-j) + 2`. So

    p(j) + p'(n-j) <= 2B + 2

Now suppose `t + t' <= n`. Take `j = n-t'`, so `t <= j < n`. The turned part is not within the limit, so `p'(t') >= X+1`. If `t = j` also `p(j) >= X+1`. Otherwise `p(t) >= X+1`. Then there is a stone in board column `t`, since for `t = 1` without a stone `p(1) = -2`, and for `t > 1` there is one by lemma 9. So by lemma 10 `p(j) >= X-2`. In both cases `p(j) + p'(t') >= 2X-1 = 2B+3`. ∎

So `t` or `t'` is more than `n/2`. Turn H if necessary, so that `t >= t'`. Then `t > n/2`. Let `d = n-t`, so `d < t'` and `d < t`. This gives

1. for every `c < t` the first `c` board columns are within the limit;
2. for every `c <= d` the first `c` board columns of the turned H are within the limit;
3. if `d > 0`: `p(t) >= X+1`.

Within the limit also means that `2a + 2 - r <= X`. If there is at least 1 chain that follows from `p(c) <= X`. By lemma 9 there can only be no chain if `c = 1` and the first board column has no stones. Then `2a + 2 - r` is 0, and `X` is at least 1.

### Covered columns

Some columns are not needed, because another column can do everything they can. This is about columns with the same number of points.

For a column with waste `w`, `k` chains and `i` points define its number of liberties `L` by `3L = 2i + 2k - w - (stones in the front) - 2 (open points)`, minus 1 if the newest point is a stone that is not in the bottom row. For a real part that is the number of liberties so far: each side of a stone is against a stone, against the edge, against a liberty or still free, and the rest is as in lemma 1.

Let X be the first points of a lean group. Column F is **good for** X if

- F has a stone in the front wherever X has one;
- F has at least as many liberties as X, plus 1 for every open point of X that is not open in F;
- if chains of X with stones in the same series of F are taken together, F has at most as many chains as are left. (If X has no stones, F has none. If X is finished F has 1 chain.);
- in the top and bottom row F and X have the same: a stone, an open point or a liberty. If the next point is in the bottom row, F and X also both have a stone above it, or both not.

**Lemma 13.** If F is good for X and the group adds a point, then F can add the same point, and one of the resulting columns is good for the new X.

*Proof.* Let `l` be the point at the left and `u` the point above.

*The edge rules of section 3* depend on the points in the top and bottom row, and on whether there is a stone above the point in the bottom row. These are the same for F and X, and X follows the rules.

*An empty point.* If it touches a stone of X it also touches one of F, and both get a liberty. If it is open for X but not for F, then F gets the liberty that is needed. The number of chains does not change. The series of F can only be split, so not more chains are taken together. Each set of chains that are taken together has a stone in the front and so its own series of F, therefore F still has at least as many series as chains.

*A stone.* If `l` or `u` is open in X, X gets a liberty. If it is open in F too, F gets it as well. Otherwise it was one of the open points that F has a spare liberty for. The new stone is in the series of `l` if F has a stone there, and in that of `u` if F has one there. Let these series belong to `s` different sets of chains of X. The number of sets changes by `1-s`, and `s` is at most the number of stones F has at `l` and `u`. If F has no stone there it gets a chain more, and there is one set more. If it has one, its number of chains stays the same, and the number of sets does not get lower. If it has two and `s <= 1`, F can choose to close a loop. (If the newest point is joined, `l` and `u` are in the same series, so then `s <= 1`.) If it has two and `s = 2` there is one set less, and F joins two chains, or has only 1 chain and closes a loop.

*The points in the edge rows* stay the same: a new point in the top row depends on the point at its left, and changes only by the point below it. A new point in the bottom row depends on the points at its left and above it. ∎

**Lemma 14.** If F is good for X the waste of F is at most that of X, and each extra stone in the front of F lowers it by at least 1 more. If X is a number of complete board columns that is within the limit, F is within the limit too.

*Proof.* F has at most as many chains as X. Let there be `p` open points of X that are not open in F. Then F has at least `p` more liberties, which is `3p` in `3L`, and at most `p` fewer open points, which is `2p`. So the waste of F is lower by at least the number of extra stones. For the limit: every extra stone can lower the number of series by at most 1, so it raises `-r` by at most 1, and it lowers `2a` by at least 2. ∎

Column F **covers** column G if

- F has the stones of G, and perhaps more;
- F has at least as many liberties as G, plus 1 for every open point of G that is not open in F;
- F has 1 chain, or the number of chains of F is at most that of G minus the number of times that series of G grow together in F;
- both are the same in the edge rows, as in the last condition for "good for".

**Lemma 15.** If G is good for X and F covers G, then F is good for X.

*Proof.* An open point of X that is not open in F is not open in G, or it is an open point of G that is not open in F. So F has enough liberties. Taking chains together along the series of F instead of those of G lowers the number of sets by at most the number of times that series of G grow together, and there is always at least 1 set. The other conditions are clear. ∎

So covered columns can be dropped. The program compares columns with the same stones and with 1 stone more. Of two columns that cover each other it keeps both, so going from a dropped column to one that covers it never comes back to the same one, and in the end there is one that is not dropped. (Columns that cover each other have the same stones, open points and numbers of liberties and chains. They only differ in the joined point, or one is the upside down version of the other.) A lean group turned upside down is also lean. So after a complete board column F may also be the upside down version of a column. This drops columns only if there is one that is good for H or one that is good for H upside down, and of each column and its upside down version both are used later. From now on "a column that is good for H" also means that for H upside down.

It doesn't matter when covered columns are dropped. The program does it after the last row of each of the 3 strips of rows that are used for looking ahead, and after a complete board column for the complete list. In between it also compares columns that are in the same portion, see [Dividing the work over the threads](#dividing-the-work-over-the-threads).

**Lemma 16.** Let F be good for the first points of H. If H after a later board column `c` is within the limit, looking ahead to the end of that board column does not drop F.

*Proof.* By lemma 13 F can add the same points as H, and the result is good for the first `c` board columns of H. By lemma 14 it is within the limit. So this is one of the possibilities that the tables allow, in the same way as in lemma 7. ∎

### Looking ahead with the sum

The tables of section 5 look at the waste and use only that the number of chains must fit in the end. For a limit on the sum there is a simpler table. For every added point 2 times the waste plus 2 times the change of the number of chains depends only on the points themselves, if a stone between two others counts -2, or +4 if it completes a solid square, as for `v` above. The number of series in the front at the target is subtracted. So for each front of a strip of rows one number is enough: the lowest result until the target. The strips overlap as in section 5, and what is not known is guessed in the same way, so the sum over the strips is never more than for a real group. The column can be dropped if this is above `X`, together with 2 times the relative waste and 2 times the number of chains that the column already has.

There is a second table without the chains, so for `2a - r`. With that the column can be dropped if `2a + 2 - r` is always above `X`. The tables of section 5 themselves are not used for these heights. The program divides the rows into 3 strips.

### Joining two parts

Let F be good for the first `c` board columns of H, and G good for the other board columns of H, turned by 180 degrees. Put these against each other.

**Lemma 17.** Lemma 11 is also true for the chains, stretches, series and cost of F and G. The waste of F, that of G and the cost together are at most the waste of H.

*Proof.* Take chains of the left part of H together if they have stones in the same series of F, and in the same way for G. That gives at least `k` and `k'` sets. H is connected, so there are contacts between at least `k+k'-1` pairs of these sets. F and G have stones wherever H has them, so these are also contacts between F and G, and all those in one stretch are between the same pair. So there are at least `k+k'-1` stretches. The rest of lemma 11 follows from that.

Let `L*` be the liberties of F and G together, plus the open points of each that are next to a stone of the other. This is at least the number of liberties of H: an open point of the left part of H that is next to a stone at the right is also open in F, and next to a stone of G, or F has another liberty for it. The same is true for the other part. By counting as in lemma 5 the waste of F, that of G and the cost together are `2hn + 2 - 3L*`. ∎

If G has no points the edge of the board takes its place, as in lemma 5.

If F is the real left part of H after `t` board columns, and G is good for the `d` board columns at the right, then this lemma gives `p(t) + p(G) <= 2B(n) + 2` in the same way as in the proof of lemma 12, where `p(G)` is the sum of G. With point 3 that is

    p(G) <= 2B(n) + 1 - X

and `B(n) <= B`.

### The search

Every list below repeats from some width on, and is only made until then. Looking ahead to what is within the limit uses the tables of the sum.

**Left parts.** `M(0)` is the empty board. `M(c+1)` is made from `M(c)` by adding a board column. Columns are dropped if they can't be within the limit after this board column, or can't after the next one, and if they are covered.

**Right parts.** `R(d)` is made from `M(d-2)` by adding 2 board columns. Columns are dropped if they can't be within the limit after the first one of these, if their sum can't be at most `2B+1-X` after the second one, or if they are covered. For `R(1)` there is only the second one, starting from the empty board. `R(0)` is the edge of the board.

**Joining.** For each `t > n/2`: start with `M(t-2)` and add 2 board columns. In the first one columns are dropped if they can't be within the limit after it, in the second one if they can't be put against any column of the lists `R(d)` that belong to `t` (see below), and in both if they are covered. Then put each column that is left against each column of `R(d)`. The number of stretches must be at least `k+k'-1`, and the total relative waste with the cost at most `B(t+d)`.

**Theorem.** If there is no such combination, no group on a board of height `h` and any width `n >= h` beats the formula.

*Proof.* Suppose there is one, and take H, `t` and `d` as above. By lemma 13, 15 and 16:

- `M(t-2)` has a column that is good for H, because H is within the limit after `1` to `t-1` board columns. (`t >= 4` because `n >= 7`.)
- `R(d)` has a column G that is good for the turned H, because that is within the limit after 1 to `d` board columns. The last condition for `R(d)` was shown above.
- After the 2 board columns that are added for joining there is a column F that is good for H: after the first one of these H is within the limit, and by lemma 17 F and G together fit within the budget. The same is true for the columns before F in the last board column, so looking ahead to the right parts does not drop them.

By lemma 17 F and G are a combination with enough stretches and with at most the waste of H, so within the budget. ∎

**Every width.** The next list only depends on the previous one, so if `M(c)` is equal to an earlier list everything repeats from there. The program checks that the period is a multiple of 3, so that the budget repeats too. `R(d)` is made from `M(d-2)`, so it repeats in the same way. The program goes through all pairs of `t` and `d` with `d < t` and `t+d >= h`, until far enough that only pairs of lists follow that it already had.

**One start for many right parts.** Many `t` start from the same list `M(t-2)`. The 2 board columns are added once for each different list. All right lists that belong to it are put together, and `B - B(n)` is added to the waste of their columns. Then the budget is `B` for all of them. Of each right list only the columns with a sum of at most `2B(n) + 1 - X` are used. This leaves out most of them if `n` is a multiple of 3. The program checks that a pair of lists always has the same budget.

### Looking ahead to the right parts

After adding the board columns for joining, a column must fit against some right part G. The program looks at this while it adds the last board column. The right parts are divided into **groups**: those with the same waste, and with the same number of stones, divided by 2 and rounded down, in the strips of rows except the last one. For a group its lowest number of chains is used.

In lemma 5 the cost has a term for each row, except for the contacts: 2 for each one above the first `k+k'-1`. For looking ahead only this is used: there must be at least `k+k'-1` contacts, and the other terms count. Define for a strip of rows and a group

    room = contacts in the strip - starts of chains + joins

where the starts and the joins are those until the last board column is added. Then the sum of the room of all strips must be at least the number of chains that the column has now, plus the lowest `k'` of the group, minus 1.

For each strip, each front of the strip, each group and each possible room there is a table with the lowest waste in the strip that gives at least that room. This includes the stones next to a liberty and the open points without a stone at the other side, with the best front that any right part of the group has in this strip. The tables are calculated from the end backwards, with the same overlapping rows and the same guesses as in section 5. So for a real group they never have more waste or less room than there really is. The column is dropped if for no group the room can be divided over the strips with a total waste within the budget.

In the tables the room is counted relative to the number of series in the front, and to a part of the needed contacts that is given to each strip. This only moves numbers from one side to the other. The tables for the rows of a board column are only in memory when that board column is being added. Even then only those after every third row of a strip stay in memory. The ones in between are calculated again for the 3 rows where points are being added.

### Matching

At the end many left parts are put against many right parts. Both are ordered in a tree by their rows from the top: stone, open point or liberty. A node of the tree has all columns with the same upper rows. A node of the left parts is compared with a node of the right parts, and if the pair is still possible both are divided by the next row. A pair is not possible if

- the lowest waste of both plus the cost of the rows so far is more than the budget. This cost is 1 for a stone next to a liberty, 2 for an open point without a stone at the other side, and 2 for a contact directly below another contact;
- the stretches so far, plus the most that fit in the remaining rows, are less than the lowest `k` plus the lowest `k'` minus 1.

This drops nothing that is needed: the cost of lemma 5 is the cost of all rows, plus 2 for each stretch above the first `k+k'-1`. By lemma 17 there are at least that many stretches. So no part of the cost is negative.

### Widths that are a multiple of 3

If the width is a multiple of 3 the budget is `n - 1`, so `B(n) = -1`. That is much lower than for other widths. So the program does a separate search for the widths `n >= 6` that are a multiple of 3, with `B = -1` everywhere. The limits are then `X = B+2 = 1` for left parts and `2B+1-X = -2` for right parts, and nearly all columns are dropped. The heights are the same, so `h` is at least 7 and not a multiple of 3. The width can be smaller than the height: the formula gives `L = n(2h-1)/3` for these widths, whichever side is longer.

Suppose that a group beats the formula on such a board. Let H be a lean group on that same board. (So `n` does not have to be the lowest width with such a group.) `a`, `k`, `r` and `p` are defined as before. The only proof that uses other widths, or `n >= h`, is that of lemma 9. This takes its place:

**Lemma 18.** H has a stone in every board column `c` with `2 <= c < n`, and `k(c) <= r(c)` for every `c` with `1 <= c < n`.

*Proof.* Suppose there is no stone in board column `c`. H is connected, so it is completely at one side of it. Turn H if necessary, so that it is at the left. Let `f` be the first board column with a stone and `l` the last one, so `l <= n-2`. All board columns from `f` to `l` have a stone.

First a lower limit for `p(f)`. Let board column `f` have `s` stones in `r` series. There are at least `r-1` points between the series, so `h-s >= r-1`. There are `r` chains in the first `f` board columns.

- If `f = 1` each stone is against the edge, so `a(1) >= s-1` and `p(1) >= 2(s-1) + 2r - r >= 1`.
- If `f >= 2` the points in board column `f-1` that are not next to a stone waste 2 each, and so do all points in the ones before it. So `a(f) >= 2(h-s) + 2h(f-2) - f`. That is lowest for `f = 2`, so `p(f) >= 4(h-s) - 4 + 2r - r >= 5r - 8 >= -3`.

The proof of lemma 10 for the board columns `f` to `l` only uses that these have a stone, so `p(l) >= p(f) - 3 >= -6`. After board column `l` nothing is connected anymore, so `k(l) = 1`. With `r(l) >= 1` this gives `2a(l) = p(l) - 2 + r(l) >= -7`. Everything after board column `l` wastes at least 0, except that all points of board columns `l+2` to `n` touch no stone and waste 2 each. So the relative waste of the complete group is at least

    a(l) + 2h(n-l-1) - (n-l) >= -3.5 + 2h - 2 > -1

because `n-l >= 2`, and every board column more adds `2h-1`. But the relative waste of H is at most -1. So there is a stone.

If some chain of the first `c` board columns has no stone in the front it is the complete group, and then there is no stone in the front at all. For `c >= 2` that is not possible, and for `c = 1` the front has all stones. So every chain has a stone in the front, and 2 chains are never in the same series. ∎

Lemma 10 to 17 and their proofs are then true with `B = -1`, because they use `n` only by `B(n)` and lemma 9. In the search `t > n/2 >= 3`, so also `t >= 4`. That gives the same theorem: if there is no combination within the budget for any `t > n/2` and `d = n-t` with `n >= 6` a multiple of 3, no group on these boards beats the formula.

At all heights that were tried the list of left parts is empty after 5 board columns. A list that is made from an empty list is also empty, so then everything repeats and no more joining is needed.

### All boards with one side that is a multiple of 3

For the same widths there is also a proof for all heights at once. It needs no search, only the table of lemma 10. So the search above is an independent check of it.

**Lemma 19.** Take a lean group on a board of any height `h >= 4` that is not a multiple of 3. If there is a stone in board column `j`, with `1 <= j < n`, then `p(j) >= 1`.

*Proof.* Let `f` be the first board column with a stone. The group is connected, so there is a stone in every board column from `f` to `j`. Let F be the front of board column `f`. The proof of lemma 10 gives `p(j) >= p(f) + V(F) - V(front j)`, and `V` is at most 0. So `p(j) >= p(f) + V(F)`.

It remains to show that `p(f) + V(F) >= 1`. If `f = 1` everything at the left of F is the edge of the board. If `f = 2` it is a board column with only open points. If `f > 2` there are more board columns without a stone. Each of these wastes `2h`, which only makes `p(f)` higher than for `f = 2`. `check_lowest_change` calculates the lowest `p(f) + V(F)` for `f = 1` and `f = 2` of all fronts F with a stone, for all heights together, in the same way as for lemma 10. It is 1 in both cases. ∎

**Theorem.** If `h >= 4` is not a multiple of 3 and `n >= 6` is, no group on a board of height `h` and width `n` has more than `n(2h-1)/3` liberties, the number of the formula. The same is true for the turned board.

*Proof.* Take a lean group on this board, with relative waste `A`. Let `f` be the first board column with a stone and `l` the last one.

*If f < l*: cut the group after board column `f`. There is a stone in board column `f`, and also in board column `f+1`, because the group is connected. So lemma 19 is true for the first `f` board columns of the group and for the first `n-f` board columns of the turned group: `p(f) >= 1` and `p'(n-f) >= 1`. As in the proof of lemma 12, lemma 5 and 11 give `p(f) + p'(n-f) <= 2A + 2`. So `A >= 0`, and the waste is at least `n`. By lemma 1 the waste is `2hn + 2 - 3L`. That is 2 more than a multiple of 3, just like `n + 2`. So it is at least `n + 2`, which gives `3L <= 2hn - n`.

*If f = l*: the group is one series of `s` stones. It has at most `2s` liberties at the left and right, and 2, 1 or 0 above and below it, for `s <= h-2`, `s = h-1` and `s = h`. So it has at most `2h` liberties, and `n(2h-1)/3 >= 2(2h-1) > 2h`. ∎

This only works because the formula wastes so little on these boards. If neither side is a multiple of 3 the waste of the formula is about `n + h`. [Section 9](#9-all-boards-with-no-side-that-is-a-multiple-of-3) has a proof for those boards.

### Showing a group

`--solution` needs a real group with as many liberties as the formula. Such a group wastes 3 more than one that beats it, so it is not necessarily in the lists of the proof. Doing the complete search with a budget that is 3 higher takes much longer than the proof. But one group is enough, so this search may miss groups:

- It only does the width that is asked for, and only cuts it in the middle. So it only needs lists for up to half of the width.
- The budget is `B(n) + 3`. But the limit for both halves is only `B(n)` at first. If that finds no real group the limit is raised by 1 and the search is repeated, until the limit is `B(n) + 5`, the one of the complete search.
- Joining stops as soon as a real group is found.

For each left column that fits against some right part the program goes back as in section 7. The sets of columns are the lists for the left part, including those of the 2 board columns that are added for joining, and the lists for the right part. All columns in a list were made from columns in the list before it. So there is always a next step, also if covered columns were dropped. But it can end in several groups that are counted as one, and then the next possibility is tried.

It is not proven that this always finds a group. If it doesn't, the program says so. As for multiples of 3 the board that is shown is checked by looking only at the stones.

If the proof finds a combination that beats the formula the same search is done with the budget `B(n)`. If that finds a real group the formula is wrong. If not, nothing is proven: the search can miss groups.

### Dividing the work over the threads

The program adds the points of a board column strip by strip, with the same 3 strips of rows as for looking ahead. Adding the points of a strip only changes the front in its rows and in the row above it, where an open point can become a liberty. These rows are the *window*. The stones, liberties and open points in the other rows are the *surroundings*. Columns with different surroundings stay different until the strip is done.

So columns with the same surroundings go to the same *portion*. One thread adds the points of the strip to the columns of a portion, and merges equal ones. It doesn't have to wait for other threads, because these can't have equal columns. There are many more portions than threads, so at the end of a strip no thread waits long for the others. Then all threads together sort the columns, drop covered ones, and divide them again for the next strip.

The columns are sorted by their surroundings before they are divided, so columns in portions that follow each other are similar. After the last strip the complete result can be a very long list, but it is never in memory as a whole. The rows above this strip never change again in this board column, so columns from different portions can't become equal. As soon as some portions together have made 2 million columns, these are sorted, covered ones are dropped, and they are used. When joining that means they are matched with the right parts and forgotten. Only then the program continues with the other portions. A column that is only covered by one from another piece is not dropped, but that is seldom and never wrong.

When looking ahead to the right parts the tables for all rows of a strip would need a lot of memory. Therefore the last board column for joining is done in *blocks* of at most 3 rows. Before a block all threads together calculate the tables for its rows, and after it these are dropped. The row where 2 strips overlap needs tables for both strips, so it is a block of its own. The portions stay the same until the end of the strip. After a block each thread drops the columns that are covered by another one in the same portion. That leaves less work for the next block. After the last row of the strip the complete list is compared.

### Memory

This changes nothing in what is proven:

- A long list is divided into parts by the stones of its columns in the bottom rows. A board column is added to one part at a time. Columns from different parts stay different until these rows are reached, so nearly no work is done twice. The results are merged, and equal and covered columns are dropped once more.
- With `--less_memory` the groups of right parts are used in portions of 95. For each portion the last board column is added again to the complete list, looking ahead only to the groups in that portion, and the result is only matched with these. Every right part is in one portion, so every combination is still tried. The tables for looking ahead then stay small. The groups are also finer (the number of stones in a strip is not divided by 2), and lists are divided into smaller parts.
- Lists are stored as the differences between sorted columns, and long ones are in files.
- The columns that are being worked on, and the limits of `--count`, are in blocks of 16 GB of address space. Only the pages of a block that are written use memory. When a list is not needed anymore, the next list uses its block again. So the threads seldom have to wait for new memory from the system. Before columns are matched with the right parts the pages of all blocks that are not in use go back to the system, because matching needs a lot of other memory. If the system does not let programs reserve more memory than there is (`/proc/sys/vm/overcommit_memory` is 2), or there is a limit from `ulimit -v` or `ulimit -d`, the program uses normal memory. That takes a bit more time.

## 9. All boards with no side that is a multiple of 3

This is a proof for all these boards at once. It needs no search, and of the other sections it only uses the words and rules of section 1 and 3, lemma 1, and the costs at the right edge from lemma 5.

It covers every height `h >= 4` and width `n >= 4` that are both not a multiple of 3. Boards with a side that is a multiple of 3 are in section 8 and 10.

The waste of the formula on these boards is `n + h`, or `n + h - 1` if `h` and `n` are both 1 more than a multiple of 3. (Fill in the formula in lemma 1.)

**The simple cost.** Take any group. Look at one board column, with the old front F at its left and the new front G. For the first board column there is no F, only the edge. Count for its points

- 2 times the waste, by the table in section 3, but without the waste for loops;
- +2 for every stone that starts a chain, so with no stone at its left and above it;
- for a stone with stones at its left and above: +4 if that completes a solid square of 2 by 2 stones, otherwise -2;

and then subtract 2 for the complete board column. The last rule is as if such a stone always joins 2 chains, except if it certainly makes a loop. So the simple cost only depends on stones that are close to each other. A real loop is a waste of 2, so +4, and a real join is -2. Let `S(c)` be 2 times the waste of the first `c` board columns, plus 2 times their number of chains, minus `2c`. Then **the simple cost of a board column is never more than the change of `S`**.

**The table.** `lowest_waste.txt` has a number for each combination of

- the height modulo 3 and the number of board columns `c` modulo 3;
- the row. Rows 1 to 5 have their own numbers, and below that every row has the numbers of the row 3 higher;
- the last 3 points of the front, those in this row and the 2 rows above it. (Rows 1 and 2 have fewer.)

There are also numbers for the last 3 points of the complete front. `T(c, F)` is the sum of the numbers for all rows of front F, plus the one for the complete front.

**Lemma 20.** For every height `h >= 4` that is not a multiple of 3, all `c >= 1` and all fronts F and G:

1. `T(1, G)` is at most the simple cost of a first board column with front G;
2. `T(c+1, G) <= T(c, F) +` the simple cost of a board column between F and G.

So `S(c) >= T(c, front)` for the first `c` board columns of any group.

3. If the width `n` is not a multiple of 3 and F is the last front, with `s` stones and `u` open points, then `T(n, F) - 2 + 2s + 4u` is at least `2h`, or `2h - 2` if `h` and `n` are both 1 more than a multiple of 3.

*Proof.* `check_lowest_waste` checks 1, 2 and 3 for all heights together, with whole numbers only. For 1 and 2 it goes through the rows of a board column. The difference between the 2 sides is a sum over the rows. What a row adds depends only on

- which numbers of the table the row uses, and if it is the last row. That is possible from row 4 on, if the row has the same remainder modulo 3 as the height;
- the last 3 points of F up to this row, and the last 3 points of G up to the row above it. (A stone changes an open point above it to a liberty. So the number of the table for a point of G is only used one row later.);
- if the new point would complete a solid square.

These are 1822 situations for each remainder of the height, in 4 board columns: the first one and one for each remainder of `c`. For each situation the program calculates the lowest difference of all series of rows that lead to it, with the shortest path method: go on until nothing gets lower. If a sum could go down forever that would never stop, and the program reports an error. After the last row the lowest difference must be at least 0. The rows can be repeated any number of times, so this covers every height from 4 with that remainder. For 3 it does the same with only the front F.

The conclusion about `S` follows by adding 1 and 2 for all board columns, since the simple cost is never more than the change of `S`. ∎

**Theorem.** If `h >= 4` and `n >= 4` are both not a multiple of 3, no group on a board of height `h` and width `n` has more liberties than the formula.

*Proof.* Take a group on this board, with the last front F. By lemma 5, at the right edge every stone of F wastes 1 more and every open point 2. The group has 1 chain. So 2 times its waste is `S(n) + 2n - 2 + 2s + 4u`. By lemma 20 this is at least `2n + 2h`, or `2n + 2h - 2` if `h` and `n` are both 1 more than a multiple of 3. That is 2 times the waste of the formula. By lemma 1 a group with more liberties has less waste. ∎

It does not matter how the table was found. (1, 2 and 3 are a set of linear inequalities for the numbers in the table and for the lowest sums in each situation. These were solved with linear programming, and the solution happens to have whole numbers. With only the last 2 points of a front there is no solution.)

## 10. All boards with 2 sides that are multiples of 3

This is a proof for all these boards at once, without a search. It uses the theorem for [boards with one side that is a multiple of 3](#all-boards-with-one-side-that-is-a-multiple-of-3).

Let the height `h` and the width `n` both be a multiple of 3 and at least 6. Turn the board if necessary, so that `h <= n`. Then the formula is `F(h,n) = h(2n-1)/3`, with a waste of `h+2`. By lemma 1 the waste is always 2 more than a multiple of 3. So **a group beats the formula exactly if its waste is at most `h-1`**.

A table like in section 9 is not enough here. These are 2 groups with 24 liberties together:

    ......
    XXXXXX
    ......
    ......
    XXXXXX
    ......

With the simple cost one chain more is the same as one liberty less, so this counts as 1 group with 23 liberties. The formula gives 22. So the proof must use that the stones are connected.

Call a board column or its front **straight** if it has stones in exactly the rows 2, 5, 8, ..., `h-1`, counted from 1. All board columns above are straight.

**Lemma 21.** Take a group with a straight board column. Insert a copy of that board column directly at its right. The result is one group on a board of width `n+1`, with exactly `2h/3` more liberties.

*Proof.* Every stone of the copy touches the original stone at its left. What touched the original stone at its right now touches the copy. So everything is still connected. The other `2h/3` points of a straight board column are all directly above or below one of its stones. So they are liberties, in the original and in the copy. The points of the board columns at both sides still have the same stones next to them, so nothing changes for these. ∎

**Lemma 22.** `lowest_waste_multiples_of_3.txt` gives a number `T(F)` for all fronts F that have a stone and are not straight, for every height `h >= 6` that is a multiple of 3. `S` and the simple cost are those of section 9. For all such fronts F and G:

1. if board column 1 has front G, `T(G)` is at most the simple cost of that board column;
2. if board column 1 has no stones and board column 2 has front G, `T'(G)` is at most the simple cost of these 2 board columns together. `T'` is a second set of numbers, only for this front;
3. `T(G)` is at most `T(F) +` the simple cost of a board column between F and G, and at most `T'(F) +` that cost;
4. if F is the last front, with `s` stones and `u` open points, `T(F) - 2 + 2s + 4u >= 0`;
5. if F is the front of the board column before the last one, and the last one has no stones, `T(F) - 4 + 8u + 4(h-s-u) >= 0`.

*Proof.* `T` is a sum over the rows as in section 9, with other numbers. They do not depend on the width. They depend on the row (1 to 5, and below that the same as 3 rows higher), the last 3 points, and what the stones of the front are until that row: as in a straight front, none, or something else. `check_lowest_waste_multiples_of_3` checks 1 to 5 for all heights together, in the same way as in lemma 20. A situation now also has what the stones of F and G are so far. After the last row that must be "something else" for both. ∎

**Theorem.** If `h >= 6` and `n >= 6` are both a multiple of 3, no group on a board of height `h` and width `n` has more liberties than the formula.

*Proof.* Let `h <= n`, and suppose that a group beats the formula.

*If it has a straight board column*: lemma 21 gives a group on a board of height `h` and width `n+1` with more than `F(h,n) + 2h/3 = h(2(n+1)-1)/3` liberties. That is the formula for that board, which has only one side that is a multiple of 3. This contradicts the theorem for those boards.

*If it has no straight board column*: let `f` be the first board column with a stone and `l` the last one.

- If `f > 2` all points of board column 1 touch no stone. That is a waste of `2h`, more than `h-1`. The same is true if `l < n-1`.
- If `f = l` the group is one series of stones with at most `2h` liberties, and `h(2n-1)/3 >= 11h/3`.
- Otherwise `f` is 1 or 2, `l` is `n-1` or `n`, and `f < l`. The group is connected, so all board columns from `f` to `l` have a stone. So lemma 22 is true for each of them, and `S(l) >= T(front l)`. The front of `l` uses `T` and not `T'`, since `l > f`. At the right edge 2 times the waste is `S(n) + 2n - 2 + 2s + 4u` if `l = n`, see section 9. If `l = n-1` the open points of front `l` waste 2 each, and so do the points of board column `n` that touch no stone, which are all except those next to a stone. So 2 times the waste is `S(n-1) + 2(n-1) - 2 + 4u + 4(h-s)`. With 4 and 5 that is at least `2n` in both cases. So the waste is at least `n >= h`, more than `h-1`. ∎

It does not matter how the table was found. (With linear programming, as in section 9.) Some numbers can be changed a little and then the proof is still right, because 4 and 5 only need to be more than -2.

# Testing

`make test` runs `check_lowest_change` (see lemma 10 and 19), `check_lowest_waste` (see lemma 20) and `check_lowest_waste_multiples_of_3` (see lemma 22), some heights normally and some with `--solution` (the program compares each board it shows with the waste that was found), and does two other things:

- `prove_liberties --equal` uses the waste of the formula as the budget (`h+2` for a multiple of 3, `n + B(n) + 3` for other heights), and looks for exactly that waste. It must find it for every width. For other heights this is done for widths with each of the 3 possible remainders after division by 3, and also in the separate search for widths that are a multiple of 3. So the limits and looking ahead do not lose the best groups.
- `test_small_boards` takes all groups on some small boards that have the property of lemma 2. It follows each of them point by point through the rules of the program, and compares with loops, edges and liberties counted directly from the stones. It cuts each group after every board column and checks lemma 5 and 6. It checks that looking ahead never drops the group if the allowed waste is exactly what the group needs, for every part of the board and with 1 to 4 strips. At heights 6 to 21 it checks that looking ahead does not change the columns after half a board (except for finished groups, see lemma 6), compared with only dropping columns with too much waste. And it runs one height with columns of 128 bits, which are normally only used above height 27. For heights 6 to 40 it checks that the general rule gives as many liberties as the formula, up to width 100.
  For going back it uses a higher budget than the program does, but still below `2h` because of lemma 6. That way there are more groups. On small boards going back must find all groups with lemma 2 and at most that waste, compared with trying every board. At heights 6, 9 and 12 groups are also found by starting between a left and a right part, without a board column between them, for each place where both waste little. Each of these must also be found by going back in the normal way.

For heights that are not a multiple of 3 `test_small_boards` also does the search at heights 5, 7 and 8 with a budget that is 3 higher. It takes all groups on some small boards that have the property of lemma 2 and are within that budget, on widths from 3 up. This includes some groups on the board of height 7 and width 8 for which lemma 12 is not true if the limit is 1 lower. Lemma 10, 11, 12 and 19 and looking ahead with the sum are checked for each of these with numbers that are counted from the stones. And for each of these the lists of left parts and of right parts, and the list after adding the 2 board columns for joining, must have a column that is good for the group. The same is done for the search for widths that are a multiple of 3, at heights 4, 5 and 7. Few groups are within that budget, so this is a small test.

Lemma 20 is also checked by `test_small_boards`, for the groups in the paragraph above and for every way to put stones on boards of 4x4, 4x5, 5x4 and 7x3, after each board column. Waste and chains are counted from the stones. It also checks directly that no group on the first 3 of these has less waste than the formula.

Lemma 22 is checked in the same way, for every way to put stones without a straight board column on boards of height 3 and width 6 and 7, and of height 6 and width 3 and 4. (The table is also right for height 3.) For every group on these boards it also checks directly that the waste is at least the width if there is no straight board column, and makes the copy of lemma 21 for every straight one.
