#!/usr/bin/env python3
"""
Carries out the repaired proof of REPAIRS.md on many sets, and checks every step.

    python3 check_repair.py             # less than a minute with 4 processors
    python3 check_repair.py 56 30       # smaller grids and fewer sets: a few seconds
    python3 check_repair.py --help      # all options

The program first shows the counterexamples to three steps of the proof in arXiv
2109.14108, and what the repaired proof does with the same sets. After that it tests
lemma A and lemma B on random sets, in one process for each processor of the computer.
Every run tests the same sets. The program needs only Python 3.12 or later.

The words and letters are those of REPAIRS.md: the vertex (x, y) lies in column x, from
1 to m, and row y, from 1 to n, where row 1 is the lowest row. The vertices in the set D
are called stones (after the game of Go), and all other vertices are empty. A CDS is a
connected dominating set, and an MCDS is a CDS of minimum size.
"""

import argparse
import random
import sys
from collections import Counter, deque
from collections.abc import Callable, Iterable, Iterator, Set
from concurrent.futures import FIRST_EXCEPTION, ProcessPoolExecutor, wait
from dataclasses import dataclass, field, replace
from functools import cache
from itertools import combinations, count, zip_longest
from string import ascii_lowercase
from typing import Self

type Vertex = tuple[int, int]


class StepFailed(Exception):
    """A step of the proof does not do what the proof says"""


def require(condition: bool, problem: str) -> None:
    if not condition:
        raise StepFailed(problem)


# ------------------------------------------------------------------------------------
# Sets of vertices in a grid
# ------------------------------------------------------------------------------------

# Lemma B adds an edge between these two vertices. It counts for connectivity, but not
# for domination
EXTRA_EDGE: frozenset[Vertex] = frozenset({(1, 2), (1, 5)})


@cache
def neighbours(vertex: Vertex) -> frozenset[Vertex]:
    """The four vertices around `vertex`, also those outside the grid"""
    x, y = vertex
    return frozenset({(x + 1, y), (x - 1, y), (x, y + 1), (x, y - 1)})


@cache
def grid_vertices(m: int, n: int) -> tuple[Vertex, ...]:
    """All vertices of the grid, row after row"""
    return tuple((x, y) for y in range(1, n + 1) for x in range(1, m + 1))


def row(y: int, first: int, last: int) -> frozenset[Vertex]:
    """The vertices of row `y` in the columns `first` to `last`"""
    return frozenset((x, y) for x in range(first, last + 1))


def column(x: int, first: int, last: int) -> frozenset[Vertex]:
    """The vertices of column `x` in the rows `first` to `last`"""
    return frozenset((x, y) for y in range(first, last + 1))


def turned(vertices: Iterable[Vertex]) -> frozenset[Vertex]:
    """The same vertices with rows and columns exchanged"""
    return frozenset((y, x) for x, y in vertices)


def connected_part(
    stones: Set[Vertex], start: Vertex, extra_edge: bool = False
) -> set[Vertex]:
    """All stones that are connected to the stone `start`"""
    part = {start}
    to_visit = [start]
    while to_visit:
        vertex = to_visit.pop()
        reachable = neighbours(vertex)
        if extra_edge and vertex in EXTRA_EDGE:
            reachable |= EXTRA_EDGE
        found = (reachable & stones) - part
        part |= found
        to_visit.extend(found)
    return part


@dataclass(frozen=True)
class VertexSet:
    """A set of stones in the m x n grid. The proof calls such a set D"""

    m: int
    n: int
    stones: frozenset[Vertex]

    @classmethod
    def from_picture(cls, *rows: str) -> Self:
        """Reads the picture of a set: the highest row comes first, and # is a stone"""
        stones = frozenset(
            (x, y)
            for y, symbols in enumerate(reversed(rows), start=1)
            for x, symbol in enumerate(symbols, start=1)
            if symbol == "#"
        )
        return cls(len(rows[0]), len(rows), stones)

    def __len__(self) -> int:
        return len(self.stones)

    def exchange(
        self, *, remove: Set[Vertex] = frozenset(), add: Set[Vertex] = frozenset()
    ) -> Self:
        """Removes and adds stones, and checks that this is possible"""
        require(remove <= self.stones, "a vertex that loses its stone is empty")
        require(
            all(1 <= x <= self.m and 1 <= y <= self.n for x, y in add),
            "a stone is added outside the grid",
        )
        return replace(self, stones=self.stones - remove | add)

    def dominates(self, vertex: Vertex) -> bool:
        return vertex in self.stones or not self.stones.isdisjoint(neighbours(vertex))

    def is_dominating(self) -> bool:
        return all(map(self.dominates, grid_vertices(self.m, self.n)))

    def is_connected(self, extra_edge: bool = False) -> bool:
        start = next(iter(self.stones))
        return len(connected_part(self.stones, start, extra_edge)) == len(self)

    def is_cds(self, extra_edge: bool = False) -> bool:
        return self.is_dominating() and self.is_connected(extra_edge)


def shortest_path(
    stones: Set[Vertex], start: Set[Vertex], end: Set[Vertex]
) -> list[Vertex]:
    """
    A shortest path of stones from a vertex in `start` to a vertex in `end`.

    Vertices are sorted, so that every computer finds the same path.
    """
    previous: dict[Vertex, Vertex | None] = dict.fromkeys(sorted(start))
    to_visit = deque(previous)
    while to_visit:
        vertex = to_visit.popleft()
        if vertex in end:
            path = [vertex]
            while (before := previous[path[-1]]) is not None:
                path.append(before)
            return path[::-1]
        for following in sorted(neighbours(vertex) & stones):
            if following not in previous:
                previous[following] = vertex
                to_visit.append(following)
    raise StepFailed("there is no path of stones")


def minimum_size(m: int, n: int) -> int:
    """F(m, n) in REPAIRS.md: the size of an MCDS according to theorem 1.1"""
    match m % 3, n % 3:
        case 0, 0:
            return (m * n + min(m, n)) // 3
        case 0, _:
            return m * (n + 1) // 3
        case _, 0:
            return (m + 1) * n // 3
        case 1, 1:
            return (m * n + m + n - 3) // 3
        case _:
            return (m * n + m + n - 2) // 3


# ------------------------------------------------------------------------------------
# Lemma A: one vertex more in a row
# ------------------------------------------------------------------------------------


@dataclass(frozen=True)
class Setting:
    """The setting of lemma A: row q is filled up to column p"""

    D: VertexSet
    base: frozenset[Vertex]  # these stones must stay
    p: int
    q: int
    extra_edge: bool = False

    def must_become_empty(self) -> frozenset[Vertex]:
        """The vertices of which lemma A says that they are empty in the new set"""
        p, q, m = self.p, self.q, self.D.m
        below = row(q - 1, 1, m if p + 1 == m else p) | row(q - 2, 1, p + 1)
        return below - self.base


def gain_stone_on_path(setting: Setting, w: Vertex) -> tuple[VertexSet, str]:
    """
    Saves a stone on a path from the base to `w`: "How to gain a stone on a path".

    Returns the new set, in which `w` may be disconnected from the base, and the name
    that the pictures in REPAIRS.md give to this situation.
    """
    D, p, q = setting.D, setting.p, setting.q
    path = shortest_path(D.stones, setting.base, {w})
    require(len(path) >= 3, "w is in the base or next to it")
    in_base, v, t = path[:3]

    if v != (p, q + 1):
        straight_on = (2 * v[0] - in_base[0], 2 * v[1] - in_base[1])
        require(t == straight_on, "the path does not go straight on")
        return D.exchange(remove={v}), "v not above p"
    if t == (p, q + 2):
        return D.exchange(remove={v}), "t above v"
    require(t == (p + 1, q + 1), "the path continues in an unexpected direction")
    if q + 1 == D.n:
        return D.exchange(remove={v}), "row q+1 is the last row"
    if path[3] == (p + 1, q + 2):
        return D.exchange(remove={v}), "path turns up"
    return D.exchange(remove={v, (p + 2, q + 1)}, add={(p + 1, q + 2)}), "long step"


def add_next_stone(setting: Setting) -> tuple[VertexSet, str]:
    """
    Carries out the case of the proof of lemma A that applies to this set.

    Returns a set that contains (p+1, q), and the name of the case.
    """
    D, p, q = setting.D, setting.p, setting.q

    if (p + 1, q) in D.stones:
        return D, "(p+1, q) is a stone already"
    if (p, q - 1) in D.stones:
        return D.exchange(remove={(p, q - 1)}, add={(p + 1, q)}), "case 1"
    if (p + 1, q - 2) in D.stones:
        return D.exchange(remove={(p + 1, q - 2)}, add={(p + 1, q)}), "case 2"

    if (p + 1, q - 1) in D.stones:
        D = D.exchange(remove={(p + 1, q - 1)})
    require((p + 2, q - 1) in D.stones, "(p+2, q-1) is empty")

    if (p + 2, q) in D.stones:
        D, path_step = gain_stone_on_path(replace(setting, D=D), w=(p + 2, q))
        D = D.exchange(add={(p + 1, q)})
        if path_step == "long step" and p + 3 <= D.m:
            D = D.exchange(remove={(p + 2, q - 1)}, add={(p + 3, q)})
        return D, f"case 3, {path_step}"

    if (p + 3, q - 1) in D.stones:
        if (p + 2, q - 2) in D.stones:
            D = D.exchange(remove={(p + 2, q - 2)}, add={(p + 3, q - 2)})
        return D.exchange(remove={(p + 2, q - 1)}, add={(p + 1, q)}), "case 4a"

    require((p + 2, q - 2) in D.stones, "(p+2, q-1) has no neighbour")
    others = neighbours((p + 3, q - 1)) - {(p + 2, q - 1)}
    if p + 2 == D.m or others & D.stones:
        return D.exchange(remove={(p + 2, q - 1)}, add={(p + 1, q)}), "case 4b"

    w = (p + 3, q + 1) if (p + 3, q + 1) in D.stones else (p + 4, q)
    D = D.exchange(remove={(p + 2, q - 1), (p + 2, q - 2)})
    D, path_step = gain_stone_on_path(replace(setting, D=D), w)
    D = D.exchange(add={(p + 1, q), (p + 2, q), (p + 3, q)})
    return D, f"case 4c, {path_step}"


def lemma_a(setting: Setting) -> tuple[VertexSet, str]:
    """
    Carries out lemma A, and checks everything that the lemma says.

    Returns the new set and the name of the case in the proof.
    """
    longer, case = add_next_stone(setting)
    must_become_empty = setting.must_become_empty()
    result = replace(longer, stones=longer.stones - must_become_empty)
    try:
        require(result.is_dominating(), "a vertex is not dominated")
        require(result.is_connected(setting.extra_edge), "the set is not connected")
        require(len(result) <= len(setting.D), "the number of stones increases")
        require(setting.base <= result.stones, "a stone of the base is gone")
        require((setting.p + 1, setting.q) in result.stones, "(p+1, q) is empty")
    except StepFailed as failure:
        raise StepFailed(f"lemma A, {case}: {failure}") from None
    return result, case


# ------------------------------------------------------------------------------------
# Lemma B: a CDS of a grid with 3 rows fewer
# ------------------------------------------------------------------------------------


def cds_of_smaller_grid(D: VertexSet) -> tuple[VertexSet, list[str]]:
    """
    Carries out the step to the m x (n-3) grid in the proof of lemma B.

    Row 2 of D must be full, and (1, 5) must be a stone. Returns the CDS of the smaller
    grid, and the names of the cases of lemma A that fill row 5.
    """
    m, n = D.m, D.n
    row_2 = row(2, 1, m)
    *_, above, (x, y), _ = shortest_path(D.stones, {(1, 5)}, row_2)
    require(y == 3 and above == (x, 4), "the path does not go straight down to row 2")
    current = D.exchange(remove={(x, 3)})
    require(current.is_cds(extra_edge=True), "the extra edge does not replace (x, 3)")

    cases = []
    for p in range(1, m):
        base = row_2 | row(5, 1, p)
        current, case = lemma_a(Setting(current, base, p, q=5, extra_edge=True))
        cases.append(case)

    stones = frozenset((x, y - 3) for x, y in current.stones if y >= 4)
    smaller = VertexSet(m, n - 3, stones)
    require(smaller.is_cds(), "rows 4 to n do not have a CDS")
    require(len(smaller) <= len(D) - 1 - m, "the smaller grid has too many stones")
    return smaller, cases


# ------------------------------------------------------------------------------------
# Random minimum sets
# ------------------------------------------------------------------------------------


@dataclass(frozen=True)
class Pattern:
    """
    Says which vertices of a grid must be stones and which must be empty.

    All other vertices are free.
    """

    m: int
    n: int
    stones: frozenset[Vertex] = frozenset()
    empty: frozenset[Vertex] = frozenset()

    def extended(
        self, *, stones: Set[Vertex] = frozenset(), empty: Set[Vertex] = frozenset()
    ) -> Self:
        return replace(self, stones=self.stones | stones, empty=self.empty | empty)

    def turned(self) -> Self:
        """The same pattern with rows and columns exchanged"""
        return replace(
            self,
            m=self.n,
            n=self.m,
            stones=turned(self.stones),
            empty=turned(self.empty),
        )


# To find the minimum sets, the vertices are decided one by one, row after row. The
# front has one symbol for each column, which describes the last decided vertex there:
#
#   .        empty and dominated
#   ?        empty and not dominated yet, so the vertex above it must become a stone
#   a, b...  a stone. Stones with the same letter are connected by the decided stones.
type Front = str


def with_standard_letters(front: Front) -> Front:
    """
    Names the connected parts a, b, ... from left to right.

    Fronts that describe the same situation are equal after this.
    """
    letters = "".join(dict.fromkeys(symbol for symbol in front if symbol.isalpha()))
    return front.translate(str.maketrans(letters, ascii_lowercase[: len(letters)]))


@cache
def front_after_stone(front: Front, x: int) -> Front:
    """The front after a stone is placed in the column with index `x`"""
    below, left, right = front[x], front[:x], front[x + 1 :]
    if left.endswith("?"):
        left = left[:-1] + "."
    for neighbour in (left[-1:], below):
        if neighbour.isalpha():
            left, right = left.replace(neighbour, "N"), right.replace(neighbour, "N")
    return with_standard_letters(left + "N" + right)


@cache
def front_after_empty(front: Front, x: int, is_last_vertex: bool) -> Front | None:
    """
    The front after the vertex in the column with index `x` stays empty.

    Returns None if no CDS can have this front.
    """
    below, left, right = front[x], front[:x], front[x + 1 :]
    if below == "?":
        return None
    if below.isalpha() and below not in left + right:
        # Nothing can be connected to the stones of this part anymore, so they must be
        # the whole CDS
        other_parts = any(symbol.isalpha() for symbol in left + right)
        if other_parts or not is_last_vertex:
            return None
    is_dominated = below.isalpha() or left[-1:].isalpha()
    return with_standard_letters(left + ("." if is_dominated else "?") + right)


@dataclass
class WaysToFront:
    """
    All ways to reach a front with the fewest stones.

    Each way is the previous front, and whether a stone was placed after it.
    """

    stones: int
    ways: list[tuple[Front, bool]] = field(default_factory=list)


def add_way(
    fronts: dict[Front, WaysToFront], front: Front, stones: int, way: tuple[Front, bool]
) -> None:
    """Adds a way to reach `front` with `stones` stones, unless fewer are enough"""
    reached = fronts.get(front)
    if reached is None or stones < reached.stones:
        reached = fronts[front] = WaysToFront(stones)
    if stones == reached.stones:
        reached.ways.append(way)


def fronts_after_each_vertex(pattern: Pattern) -> list[dict[Front, WaysToFront]]:
    """
    All fronts that sets with at most F(m, n) stones can have.

    The list starts with the front before the first vertex is decided, and continues
    with the fronts after each vertex.
    """
    size = minimum_size(pattern.m, pattern.n)
    vertices = grid_vertices(pattern.m, pattern.n)
    result = [{"." * pattern.m: WaysToFront(stones=0)}]
    for vertex in vertices:
        x = vertex[0] - 1
        fronts: dict[Front, WaysToFront] = {}
        for front, reached in result[-1].items():
            if vertex not in pattern.stones:
                next_front = front_after_empty(front, x, vertex == vertices[-1])
                if next_front is not None:
                    add_way(fronts, next_front, reached.stones, (front, False))
            if vertex not in pattern.empty and reached.stones < size:
                next_front = front_after_stone(front, x)
                add_way(fronts, next_front, reached.stones + 1, (front, True))
        result.append(fronts)
    return result


def random_minimum_sets(
    pattern: Pattern, attempts: int, rng: random.Random
) -> list[VertexSet]:
    """
    Random CDSs with F(m, n) stones that follow the pattern.

    Equal sets are returned only once, so there can be fewer sets than attempts. The
    list is empty only if there are no such sets.
    """
    m, n = pattern.m, pattern.n
    if m > n:  # the front is a row, and short rows have fewer fronts
        sets = random_minimum_sets(pattern.turned(), attempts, rng)
        return [VertexSet(m, n, turned(D.stones)) for D in sets]

    _, *fronts_after = fronts_after_each_vertex(pattern)
    complete = [
        front
        for front, reached in fronts_after[-1].items()
        if set(front) <= {".", "a"} and reached.stones == minimum_size(m, n)
    ]
    if not complete:
        return []

    def random_set() -> VertexSet:
        """Goes back from the last vertex to the first one in a random way"""
        front = rng.choice(complete)
        stones = set()
        for vertex, fronts in zip(
            reversed(grid_vertices(m, n)), reversed(fronts_after), strict=True
        ):
            front, has_stone = rng.choice(fronts[front].ways)
            if has_stone:
                stones.add(vertex)
        return VertexSet(m, n, frozenset(stones))

    return list(dict.fromkeys(random_set() for _ in range(attempts)))


def with_extra_stones(
    D: VertexSet, pattern: Pattern, amount: int, rng: random.Random
) -> VertexSet:
    """
    Adds random stones on free vertices, because lemma A is not only about MCDSs.

    Every vertex is dominated, so the set stays connected.
    """
    free = [
        vertex
        for vertex in grid_vertices(D.m, D.n)
        if vertex not in D.stones | pattern.empty
    ]
    return D.exchange(add=set(rng.sample(free, min(amount, len(free)))))


# ------------------------------------------------------------------------------------
# Tests of the repaired proof
# ------------------------------------------------------------------------------------


class GridTest:
    """
    Tests lemma A and lemma B on random sets in one grid.

    `case_count` tells how often each case of the proofs occurred.
    """

    def __init__(self, m: int, n: int, sets_per_pattern: int) -> None:
        self.m = m
        self.n = n
        self.sets_per_pattern = sets_per_pattern
        self.rng = random.Random(f"{m} x {n}")
        self.case_count: Counter[str] = Counter()

    def run(self) -> None:
        """Fills rows and columns in every order that the routine can take"""
        row_2_full = self.fill_row(Pattern(self.m, self.n), 1, 2)
        if row_2_full is None:
            raise StepFailed("there is no CDS with F(m, n) stones")
        if self.n >= 5:
            self.test_lemma_b(row_2_full)
        column_2_full = self.fill_row(row_2_full.turned(), 3, 2)
        if column_2_full is not None:
            self.continue_routine(column_2_full.turned(), 2, 2)

    def continue_routine(self, pattern: Pattern, p: int, q: int) -> None:
        """
        Tests what can follow after row `q` and column `p` are full.

        The next line to fill is row q+3 or column p+3.
        """
        m, n = self.m, self.n
        if p <= m - 2 and q <= n - 4:
            row_full = self.fill_row(pattern, p + 1, q + 3)
            if row_full is not None:
                self.continue_routine(row_full, p, q + 3)
        if p <= m - 4 and q <= n - 2:
            column_full = self.fill_row(pattern.turned(), q + 1, p + 3)
            if column_full is not None:
                self.continue_routine(column_full.turned(), p + 3, q)

    def fill_row(self, pattern: Pattern, first: int, q: int) -> Pattern | None:
        """
        Fills row `q` from column `first` on, and tests lemma A for every column.

        Returns the pattern with the full row, or None if no MCDS that follows the
        pattern has a stone on (first, q).
        """
        for p in range(first, pattern.m + 1):
            # Conditions (Q1) to (Q4) of a row that is filled up to column p
            last_empty = p if p == pattern.m else p - 1
            below = row(q - 1, first, last_empty) | row(q - 2, first, p)
            pattern = pattern.extended(stones={(p, q)}, empty=below)
            minimum_sets = random_minimum_sets(pattern, self.sets_per_pattern, self.rng)
            if not minimum_sets:
                require(p == first, f"row {q} can't be filled up to column {p}")
                return None
            if p < pattern.m:
                self.test_lemma_a(pattern, minimum_sets, p, q)
        return pattern

    def test_lemma_a(
        self, pattern: Pattern, minimum_sets: list[VertexSet], p: int, q: int
    ) -> None:
        def carry_out(D: VertexSet) -> list[str]:
            _, case = lemma_a(Setting(D, pattern.stones, p, q))
            return [f"lemma A, {case}"]

        self.test_sets(pattern, minimum_sets, carry_out)

    def test_lemma_b(self, row_2_full: Pattern) -> None:
        pattern = row_2_full.extended(stones={(1, 5)}, empty={(1, 3), (2, 3), (2, 4)})
        minimum_sets = random_minimum_sets(pattern, self.sets_per_pattern, self.rng)

        def carry_out(D: VertexSet) -> list[str]:
            _, cases = cds_of_smaller_grid(D)
            return ["lemma B, complete step to the smaller grid"] + [
                f"lemma B, row 5, {case}" for case in cases
            ]

        self.test_sets(pattern, minimum_sets, carry_out)

    def test_sets(
        self,
        pattern: Pattern,
        minimum_sets: list[VertexSet],
        carry_out: Callable[[VertexSet], list[str]],
    ) -> None:
        """
        Carries out a lemma on every set, also with 1 and 2 extra stones.

        `carry_out` returns the names of the cases that occurred.
        """
        for minimum_set in minimum_sets:
            for amount in range(3):
                D = with_extra_stones(minimum_set, pattern, amount, self.rng)
                try:
                    self.case_count.update(carry_out(D))
                except StepFailed as failure:
                    raise StepFailed("\n".join([f"{failure}", *picture(D)])) from None


def test_grid(m: int, n: int, sets_per_pattern: int) -> Counter[str]:
    """Runs all tests in one grid, and returns how often each case occurred"""
    test = GridTest(m, n, sets_per_pattern)
    try:
        test.run()
    except StepFailed as failure:
        raise StepFailed(f"{m} x {n} grid: {failure}") from None
    return test.case_count


# ------------------------------------------------------------------------------------
# Pictures
# ------------------------------------------------------------------------------------


def picture(D: VertexSet, marks: dict[Vertex, str] | None = None) -> list[str]:
    """The rows of the grid, with the highest row first. `marks` replaces symbols"""
    symbols = dict.fromkeys(D.stones, "#") | (marks or {})
    return [
        "".join(symbols.get((x, y), ".") for x in range(1, D.m + 1))
        for y in range(D.n, 0, -1)
    ]


def print_side_by_side(left: list[str], right: list[str]) -> None:
    for left_line, right_line in zip_longest(left, right, fillvalue=""):
        print(f"    {left_line:<24}{right_line}".rstrip())


def print_exchange(before: VertexSet, after: VertexSet) -> None:
    """
    Shows which stones are removed and added, and what is wrong with the result.

    The symbols are - for a removed stone, + for an added stone, ? for a vertex that is
    not dominated, and o for a stone that is not connected to the lowest stone.
    """
    lowest_stone = min(after.stones, key=lambda vertex: (vertex[1], vertex[0]))
    disconnected = after.stones - connected_part(after.stones, lowest_stone)
    not_dominated = [
        vertex
        for vertex in grid_vertices(after.m, after.n)
        if not after.dominates(vertex)
    ]
    removed = dict.fromkeys(before.stones - after.stones, "-")
    marks = (
        dict.fromkeys(after.stones - before.stones, "+")
        | dict.fromkeys(disconnected, "o")
        | dict.fromkeys(not_dominated, "?")
    )
    print_side_by_side(
        ["before", *picture(before, removed)], ["after", *picture(after, marks)]
    )
    print(
        f"    {len(before)} stones before, {len(after)} after."
        f" All vertices dominated: {yes_or_no(after.is_dominating())}."
        f" Connected: {yes_or_no(after.is_connected())}.\n"
    )


def yes_or_no(answer: bool) -> str:
    return "yes" if answer else "no"


# ------------------------------------------------------------------------------------
# The counterexamples
# ------------------------------------------------------------------------------------


def show_counterexample_to_exchange() -> None:
    """Step 1 in REPAIRS.md: lemma 4.12, case (c)"""
    D = VertexSet.from_picture(
        ".#.....",
        ".#.####",
        ".###...",
        ".#...#.",
        ".#...#.",
        "#######",
        ".......",
    )
    p, q = 4, 5
    print("Step 1: counterexample to the exchange in the proof of lemma 4.12,")
    print("case (c), figure 11 (19-1), with p' = 2, p = 4 and q = 5\n")
    print("  The exchange in the paper:\n")
    after = D.exchange(
        remove={(p + 2, q - 1), (p + 2, q - 2)}, add={(p + 1, q), (p + 3, q - 2)}
    )
    print_exchange(D, after)

    base = row(2, 1, D.m) | column(2, 2, D.n) | row(q, 3, p)
    repaired, case = lemma_a(Setting(D, base, p, q))
    print(f"  The exchange of lemma A ({case}):\n")
    print_exchange(D, repaired)


def show_counterexample_to_lemma_4_12() -> None:
    """Step 2 in REPAIRS.md: lemma 4.12 in the proof of lemma 4.13"""
    D = VertexSet.from_picture(
        "###.",
        "..#.",
        "..#.",
        "####",
        "....",
    )
    print("Step 2: counterexample to lemma 4.12 itself, with p' = 0, p = 2 and q = 5,")
    print("where the proof of lemma 4.13 uses it, figure 12 (7)\n")
    print("  Without (3, 3), as condition (Q4) for p = 3 asks:\n")
    print_exchange(D, D.exchange(remove={(3, 3)}))

    for p in (2, 3):
        regular = Pattern(
            4,
            5,
            stones=row(2, 1, 4) | row(5, 1, p),
            empty=row(1, 1, 4) | row(3, 1, p) | row(4, 1, p - 1),
        )
        exists = bool(random_minimum_sets(regular, 1, random.Random()))
        print(f"  Is there a (0,5)-({p},5)-regular MCDS? {yes_or_no(exists)}")

    smaller, _ = cds_of_smaller_grid(D)
    print("\n  Lemma B makes a CDS of the grid with 3 rows fewer, which has at least")
    print("  m + 1 = 5 stones fewer:\n")
    print_side_by_side(["before", *picture(D)], ["smaller grid", *picture(smaller)])
    print(f"    {len(D)} stones before, {len(smaller)} in the smaller grid.\n")


def fewest_irregular_stones(regular: VertexSet, must_be_connected: bool) -> int:
    """
    The fewest stones that make `regular` a dominating set or a CDS.

    The stones may only be added in the corner above row 2 and to the right of column 2.
    """
    corner = [(x, y) for x, y in grid_vertices(regular.m, regular.n) if x > 2 and y > 2]
    for amount in count():
        for added in combinations(corner, amount):
            D = regular.exchange(add=set(added))
            if D.is_dominating() and (D.is_connected() or not must_be_connected):
                return amount
    raise AssertionError("a full corner is always a CDS")


def show_counterexample_to_reason_in_lemma_4_7() -> None:
    """Step 3 in REPAIRS.md: lemma 4.7, case (c)"""
    two_stones = VertexSet.from_picture(
        ".#.#.",
        ".#.#.",
        ".#...",
        "#####",
        ".....",
    )
    print("Step 3: counterexample to the reason in the proof of lemma 4.7,")
    print("case (c-1), in the 5 x 5 grid\n")
    print("  Two irregular stones dominate the last 4 vertices, and the third one is")
    print("  needed to connect them:\n")
    print_exchange(two_stones, two_stones.exchange(add={(4, 3)}))

    print("  The fewest irregular stones if row 2 and column 2 are full:\n")
    for m, n in ((5, 5), (5, 4), (4, 5), (4, 4)):
        regular = VertexSet(m, n, row(2, 1, m) | column(2, 2, n))
        print(
            f"    {m} x {n} grid: {fewest_irregular_stones(regular, False)} to dominate"
            f" all vertices, {fewest_irregular_stones(regular, True)} if the set must"
            " also be connected"
        )
    print()


# ------------------------------------------------------------------------------------


def grid_sizes(max_vertices: int) -> Iterator[tuple[int, int]]:
    """All m, n >= 4 for which the m x n grid has at most `max_vertices` vertices"""
    for m in range(4, max_vertices // 4 + 1):
        for n in range(4, max_vertices // m + 1):
            yield m, n


def estimated_work(size: tuple[int, int]) -> float:
    """
    Roughly proportional to the time that the tests in one grid take.

    Nearly all of that time is needed to find the minimum sets. The number of fronts
    grows exponentially with the length of a row, which is the shorter side.
    """
    m, n = size
    return (m * n) ** 2 * 2.5 ** min(m, n)


def test_all_grids(
    sizes: list[tuple[int, int]], sets_per_pattern: int, processes: int | None
) -> Counter[str]:
    """
    Tests the grids in parallel, and returns how often each case occurred.

    Reports the progress every 10 seconds.
    """
    if processes is not None and sys.platform == "win32":
        processes = min(processes, 61)  # the most that Windows allows
    case_count: Counter[str] = Counter()
    total_work = sum(map(estimated_work, sizes))
    with ProcessPoolExecutor(processes) as executor:
        size_of_test = {
            executor.submit(test_grid, *size, sets_per_pattern): size
            for size in sorted(sizes, key=estimated_work, reverse=True)
        }
        running = set(size_of_test)
        try:
            while running:
                finished, running = wait(
                    running, timeout=10, return_when=FIRST_EXCEPTION
                )
                for test in finished:
                    case_count += test.result()
                if running:
                    work_left = sum(estimated_work(size_of_test[t]) for t in running)
                    report_progress(
                        len(sizes) - len(running),
                        len(sizes),
                        1 - work_left / total_work,
                    )
        finally:
            executor.shutdown(cancel_futures=True)
    return case_count


def report_progress(grids_done: int, grids: int, work_done: float) -> None:
    """Prints to stderr, so that the normal output is the same for every run"""
    print(
        f"{grids_done:>{len(str(grids))}} of {grids} grids ({work_done:4.0%} done)",
        file=sys.stderr,
        flush=True,
    )


def positive_number(text: str) -> int:
    number = int(text)
    if number < 1:
        raise argparse.ArgumentTypeError("must be at least 1")
    return number


def main() -> None:
    parser = argparse.ArgumentParser(
        description="Shows the counterexamples of REPAIRS.md and tests the repairs."
    )
    parser.add_argument(
        "max_vertices",
        type=positive_number,
        nargs="?",
        default=90,
        help="test all grids with at most so many vertices (default: %(default)s)",
    )
    parser.add_argument(
        "sets_per_pattern",
        type=positive_number,
        nargs="?",
        default=150,
        help="number of random minimum sets for each pattern of filled rows and"
        " columns (default: %(default)s)",
    )
    parser.add_argument(
        "--processes",
        type=positive_number,
        help="number of grids to test at the same time (default: one per processor)",
    )
    arguments = parser.parse_args()
    sizes = list(grid_sizes(arguments.max_vertices))
    if not sizes:
        parser.error("the smallest grid, 4 x 4, has 16 vertices")

    print("The vertices in the set are called stones (after the game of Go).")
    print("In the pictures # is a stone and . is an empty vertex.\n")
    try:
        show_counterexample_to_exchange()
        show_counterexample_to_lemma_4_12()
        show_counterexample_to_reason_in_lemma_4_7()
        print(
            f"Testing {len(sizes)} grids of at most {arguments.max_vertices} vertices."
            " This can take a few minutes ...\n",
            flush=True,
        )
        case_count = test_all_grids(
            sizes, arguments.sets_per_pattern, arguments.processes
        )
    except StepFailed as failure:
        sys.exit(f"FAILED: {failure}")
    print("This is how often each case occurred:\n")
    for case, times in sorted(case_count.items()):
        print(f"{times:>9}  {case}")
    print("\nNo step failed.")


if __name__ == "__main__":
    main()
