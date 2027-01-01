# Connected domination in grid graphs: three repairs to the proof

This directory is about the proof in

> Masahisa Goto and Koji M. Kobayashi, *Connected domination in grid graphs*, [arXiv 2109.14108](https://arxiv.org/abs/2109.14108)

The paper gives the size of a minimum connected dominating set (MCDS) of the `m x n` grid graph for all `m, n >= 4`.

**The theorem of the paper is correct, and so is the idea of its proof.** Three steps of the proof need a repair, and the numbers in the lemmas stay the same. Lemma 4.13 is also true as the paper states it, only its proof needs another argument. The repaired proof has been checked completely by the proof assistant [Lean](https://lean-lang.org).

## The 3 steps

| | Where in the paper | What happens | The repair |
| --- | --- | --- | --- |
| [1](REPAIRS.md#step-1-lemma-412-case-c) | Proof of lemma 4.12, case (c), figure 11 (19-1) | The exchange can leave `(p+2, q-1)` without a dominating vertex. This happens in an MCDS of the 7 x 7 grid. | [Another exchange](REPAIRS.md#3-one-vertex-more-in-a-row) |
| [2](REPAIRS.md#step-2-lemma-412-in-the-proof-of-lemma-413) | Lemma 4.12 for `p' = 0`, `q = 5`, as the proof of lemma 4.13 uses it in figure 12 (7) and (8) | Lemma 4.12 does not hold in this case, so it can't give the contradiction. The smallest example is an MCDS of the 4 x 5 grid. | [Induction on the size of the grid](REPAIRS.md#4-the-lower-bound) for this case |
| [3](REPAIRS.md#step-3-lemma-47-case-c) | Proof of lemma 4.7, case (c) | The proof says that 3 vertices are needed to dominate the last 4, and 2 vertices to dominate the last 2. But 2 and 1 are enough. | The numbers 3 and 2 are right, [because the set must be connected](REPAIRS.md#5-the-irregular-vertices-in-lemma-47) |

The other lemmas are right, except for a few [small slips](REPAIRS.md#6-small-slips) that don't affect the results.

## What is here

* [REPAIRS.md](REPAIRS.md) explains the 3 steps, each with an example that is small enough to check by hand, and has the repaired proofs. To read it you only need the paper.
* [check_repair.cpp](check_repair.cpp) is a program that shows the examples and carries out the repaired steps on many sets.
* [LEAN.md](LEAN.md) explains the Lean proof: what exactly is proven, how to check it, and which theorem in Lean belongs to which lemma of the paper. The proof itself is in [GridDomination](GridDomination).

You don't need the rest of this repository, which is about the game of Go. But it has [another proof](../prove_liberties/PROOF.md) of the same formula, which is independent of the one here.

## The program

The program needs only a C++17 compiler:

    g++ -std=c++17 -O2 -o check_repair check_repair.cpp
    ./check_repair 90 150

This takes about a minute. The program shows the examples, and then carries out the repaired steps on random minimum sets for all grids with at most 90 vertices. It checks the result of every step, and ends with `No step failed.`

## Contact

Ton Hospel. Questions and remarks are welcome as an [issue](https://github.com/thospel/Go-CountLiberties/issues) in this repository.
