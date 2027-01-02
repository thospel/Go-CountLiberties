# Connected domination in grid graphs: three repairs to the proof

This directory is about the proof in

> Masahisa Goto and Koji M. Kobayashi, *Connected domination in grid graphs*, [arXiv 2109.14108](https://arxiv.org/abs/2109.14108)

The paper gives the size of a minimum connected dominating set (MCDS) of the `m x n` grid graph for all `m, n >= 4`.

**The theorem of the paper is correct, and so is the idea of its proof.** Three steps of the proof need a repair, but the numbers in the lemmas stay the same. Lemma 4.13 is also true as the paper states it, and only its proof needs another argument. The repaired proof has been checked completely by the proof assistant [Lean](https://lean-lang.org).

## The 3 steps

The letters in this table, such as `p'` and `q`, have the same meaning as in the paper.

| | Where in the paper | What happens | The repair |
| --- | --- | --- | --- |
| [1](REPAIRS.md#step-1-lemma-412-case-c) | Proof of lemma 4.12, case (c), figure 11 (19-1) | The exchange can leave `(p+2, q-1)` without a dominating vertex. An MCDS of the 7 x 7 grid is a counterexample. | [Another exchange](REPAIRS.md#3-one-vertex-more-in-a-row) |
| [2](REPAIRS.md#step-2-lemma-412-in-the-proof-of-lemma-413) | Lemma 4.12 for `p' = 0`, `q = 5`, as the proof of lemma 4.13 uses it in figure 12 (7) and (8) | Lemma 4.12 does not hold in this case, so it can't give the contradiction that the proof of lemma 4.13 needs. The smallest counterexample is an MCDS of the 4 x 5 grid. | [Induction on the size of the grid](REPAIRS.md#4-the-lower-bound) for this case |
| [3](REPAIRS.md#step-3-lemma-47-case-c) | Proof of lemma 4.7, case (c) | In this case there are 4, 2 or 1 vertices that the regular part of the MCDS doesn't dominate. The proof says that 3 more vertices are needed if there are 4, and 2 more if there are 2, but in fact 2 and 1 are enough. There are counterexamples in the 5 x 5 and the 5 x 4 grid. | The numbers 3 and 2 are right, [because the set must be connected](REPAIRS.md#5-the-irregular-vertices-in-lemma-47) |

The other lemmas are right, except for a few [small slips](REPAIRS.md#6-small-slips) that don't affect the results.

## What is here

* [REPAIRS.md](REPAIRS.md) explains the three steps, each with a counterexample that is small enough to check by hand, and gives the repaired proofs. You only need the paper to read it.
* [check_repair.py](check_repair.py) is a Python program that shows the counterexamples and carries out the repaired steps on many sets.
* [LEAN.md](LEAN.md) explains the Lean proof: what exactly is proven, how you can check it, and which theorem in Lean belongs to which lemma of the paper. The proof itself is in [GridDomination](GridDomination).

You don't need the rest of this repository, which is about the game of Go. It does contain [another proof](../prove_liberties/PROOF.md) of the same formula, which is independent of the one here. Since that proof is about Go, [one of its sections](../prove_liberties/PROOF.md#the-theorem-in-graph-theory) explains why the two problems are equivalent.

## Trying the repairs with a program

If you want to see the counterexamples and the repaired steps at work without installing Lean, you can use the small program [check_repair.py](check_repair.py). It is only a test on many grids, and the proof doesn't depend on it. It needs Python 3.12 or later, and no other packages:

    python3 check_repair.py

On Windows the command is usually `py check_repair.py`. The program first shows the counterexamples, and then carries out the repaired steps on random minimum sets, and on the same sets with 1 or 2 extra stones, for all grids with at most 90 vertices. It checks the result of every step, counts how often each case of lemma A occurs, and ends with `No step failed.` This takes less than a minute on a computer with 4 processors, and a few minutes with one. Meanwhile the program reports every 10 seconds how far it is.

For a smaller test, give the program the number of vertices and the number of sets for each pattern of filled rows and columns. For example, this takes only a few seconds:

    python3 check_repair.py 56 30

## Contact

Questions and remarks for Ton Hospel are welcome as an [issue](https://github.com/thospel/Go-CountLiberties/issues) in this repository.
