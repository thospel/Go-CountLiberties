#!/usr/bin/env python3
"""Checks both tables of PROOF.md for all heights from 4 at once. See part 5 there.

usage: check_proof.py [table_a table_b]

A front is one column of the board after everything at its left is known. Its points are
    X   a stone
    -   an empty point next to a stone (at its left, above or below)
    o   any other empty point
Above row 1 a "-" is imagined in row 0 and an "X" in row -1. These have no cost.

Each check is about a sum over the rows of one column. It must be at least some number for
every height and every pair of an old front and a new front next to it. A situation is all
that matters for the rows below. The lowest sum for every situation is calculated by going
on until nothing gets lower.
"""
import sys
from collections import deque, namedtuple

POINTS = 'o-X'
TOO_LOW = -200

Situation = namedtuple('Situation', [
    'row',
    # The points in the row above this one and in this row
    'old_points', 'new_points',
    # What the stones of these fronts are until this row, see stones_until()
    'old_stones', 'new_stones'])
# Before row 1
ABOVE_THE_BOARD = Situation(0, 'X-', 'X-', 'straight', 'straight')


def read_table(file_name):
    table = {}
    with open(file_name) as lines:
        for line in lines:
            if line.startswith('#'): continue
            points, *numbers = line.split()
            table[points] = [int(number) for number in numbers]
    if len(table) != 17: raise SystemExit('Wrong number of lines in ' + file_name)
    return table


def next_row(row):
    """Rows 4, 5 and 6 stand for all rows from 4 with the same remainder modulo 3"""
    return row + 1 if row < 6 else 4


def can_be_last(row):
    return row >= 4


def can_be_below(above, point):
    return {above, point} != {'o', 'X'}


def cost(left, left_above, above, point):
    if point == 'o': return 2
    if point == '-': return -1
    return (5 - 3 * (left == 'X') - 3 * (above == 'X') + 3 * (left == left_above == above == 'X')
            - 3 * (left == 'o'))


def stones_until(row, point, stones_above):
    """straight: exactly in rows 2, 5, 8, ...   none: no stones   other: anything else"""
    is_stone = point == 'X'
    if stones_above == 'straight' and is_stone == (row % 3 == 2): return 'straight'
    if is_stone or stones_above == 'other': return 'other'
    # Without a stone in row 2 there still is none
    return 'none' if stones_above == 'none' or row <= 2 else 'other'


def not_followed(row, point, stones_above):
    return 'not followed'


def straight_or_not(row, point, stones_above):
    return 'straight' if stones_until(row, point, stones_above) == 'straight' else 'other'


def is_not_straight(row, stones):
    """Of a complete front. Only heights that are a multiple of 3 have straight fronts"""
    return stones != 'straight' or row % 3 != 0


def has_reason(liberty, left, above):
    """An empty point next to a stone has that stone at its left, above it, or still below it"""
    return liberty != '-' or left == 'X' or above == 'X'


def lowest_sums(first, steps):
    """The lowest sum for every situation. steps(situation) gives the situations for the next
    row, and what that row adds to the sum"""
    lowest, to_do = {first: 0}, deque([first])
    while to_do:
        situation = to_do.popleft()
        for following, added in steps(situation):
            total = lowest[situation] + added
            if following in lowest and lowest[following] <= total: continue
            if total < TOO_LOW: raise SystemExit('WRONG: a sum can go down forever')
            lowest[following] = total
            to_do.append(following)
    return lowest


class Checks:
    def __init__(self):
        self.nr_situations = []
        self.is_right = True

    def report(self, what, lowest, needed):
        is_right = lowest >= needed
        self.is_right = self.is_right and is_right
        print('  %-72s %2d, needed %d%s' % (what, lowest, needed, '' if is_right else '   WRONG'))

    def column(self, what, needed, old_number, new_number, old_points=POINTS, new_points=POINTS,
               is_only_front_with_stones=False, old_stones=not_followed, new_stones=not_followed,
               is_allowed=lambda situation: True, constant=0):
        """The lowest sum of cost + old_number - new_number over the rows of a column. These
        functions get the row and the last 3 points of a front. old_stones and new_stones say
        what must be known of the stones above. The front at the left of the old one is not
        known, so a "-" of the old front needs no stone above or below it, except with
        is_only_front_with_stones"""
        def steps(now):
            row = next_row(now.row)
            above, left_above = now.new_points[-1], now.old_points[-1]
            for left in old_points:
                if now.row and not can_be_below(left_above, left): continue
                if (now.row and is_only_front_with_stones and left != 'X'
                    and not has_reason(left_above, '-', now.old_points[0])): continue
                for point in new_points:
                    if now.row and not can_be_below(above, point): continue
                    if point == 'o' and 'X' in (left, above): continue
                    if now.row and point != 'X' and not has_reason(above, left_above, now.new_points[0]): continue
                    old, new = now.old_points + left, now.new_points + point
                    yield (Situation(row, old[1:], new[1:], old_stones(row, left, now.old_stones),
                                     new_stones(row, point, now.new_stones)),
                           cost(left, left_above, above, point) + old_number(row, old) - new_number(row, new))

        lowest = lowest_sums(ABOVE_THE_BOARD, steps)
        self.nr_situations.append(len(lowest))
        ends = [total for situation, total in lowest.items()
                if can_be_last(situation.row) and is_allowed(situation)
                and has_reason(situation.new_points[-1], situation.old_points[-1], situation.new_points[0])
                and (not is_only_front_with_stones
                     or has_reason(situation.old_points[-1], '-', situation.old_points[0]))]
        if not ends: raise SystemExit('WRONG: no last row was reached')
        self.report(what, min(ends) + constant, needed)

    def last_front(self, what, needed, number, height):
        """The lowest sum of number - 1 over the rows of a front, for heights with the same
        remainder modulo 3 as this one"""
        def steps(now):
            row = next_row(now.row)
            for point in POINTS:
                if now.row and not can_be_below(now.old_points[-1], point): continue
                points = now.old_points + point
                yield ABOVE_THE_BOARD._replace(row=row, old_points=points[1:]), number(row, points) - 1

        lowest = lowest_sums(ABOVE_THE_BOARD, steps)
        self.nr_situations.append(len(lowest))
        ends = [total for situation, total in lowest.items()
                if can_be_last(situation.row) and situation.row % 3 == height % 3]
        if not ends: raise SystemExit('WRONG: no last row was reached')
        self.report(what, min(ends), needed)


def no_number(row, points):
    return 0


def check_table_a(checks, table):
    def numbers(nr_columns):
        return lambda row, points: table[points][3 * (nr_columns % 3) + row % 3]

    print('Table A, for heights that are not a multiple of 3')
    front_0 = [abs(numbers(0)(row, 'X--' if row == 1 else '---')) for row in range(1, 7)]
    checks.report('minus A of front 0', -max(front_0), 0)
    for nr_columns in range(3):
        # All fronts are allowed
        checks.column('A(old front) + cost - 1 - A(new front), old front at column %d mod 3' % nr_columns, 0,
                      numbers(nr_columns), numbers(nr_columns + 1),
                      is_allowed=lambda situation: situation.row % 3 != 0, constant=-1)
    for width in 1, 2:
        for height in 1, 2:
            checks.last_front('A(last front) - height, height %d mod 3, width %d mod 3' % (height, width),
                              0 if height == width == 1 else 1, numbers(width), height)


def check_table_b(checks, table):
    CONSTANT = 1

    def number(row, points):
        return table[points][0]

    def cost_until_column_2(row, points):
        """Of this row in column 1 without stones, and in column 2 with these points"""
        return cost('-', '-', '-', 'o') + cost('o', 'o', points[-2] if row > 1 else '-', points[-1])

    def old_is_not_straight(situation): return is_not_straight(situation.row, situation.old_stones)
    def new_is_not_straight(situation): return is_not_straight(situation.row, situation.new_stones)
    def both_are_not_straight(situation): return old_is_not_straight(situation) and new_is_not_straight(situation)
    def new_has_stones_not_straight(situation): return situation.new_stones != 'none' and new_is_not_straight(situation)

    print('Table B, for all heights')
    # The edge of the board costs the same as a column with only "-"
    checks.column('first stones in column 1: cost of column 1 - 1 - B(front 1)', 0, no_number, number,
                  old_points='-', new_stones=stones_until, is_allowed=new_has_stones_not_straight,
                  constant=-1 - CONSTANT)
    checks.column('first stones in column 2: cost of columns 1 to 3 - 3 - B(front 3)', 0, cost_until_column_2, number,
                  is_only_front_with_stones=True, old_stones=straight_or_not, new_stones=stones_until,
                  is_allowed=lambda situation: old_is_not_straight(situation) and new_has_stones_not_straight(situation),
                  constant=-3 - CONSTANT)
    checks.column('columns 1 and 2 without stones: cost of these columns - 2 - B(front 2)', 0,
                  lambda row, points: cost('-', '-', '-', 'o'), number, old_points='o', new_points='o',
                  constant=-2 - CONSTANT)
    checks.column('B(old front) + cost - 1 - B(new front)', 0, number, number,
                  old_stones=straight_or_not, new_stones=straight_or_not,
                  is_allowed=both_are_not_straight, constant=CONSTANT - 1 - CONSTANT)
    checks.report('lowest number in the table', min(numbers[0] for numbers in table.values()), 0)


def main():
    file_names = sys.argv[1:] or ['proof_table_a.txt', 'proof_table_b.txt']
    if len(file_names) != 2: raise SystemExit('usage: check_proof.py [table_a table_b]')
    checks = Checks()
    check_table_a(checks, read_table(file_names[0]))
    check_table_b(checks, read_table(file_names[1]))
    print('%d situations, at most %d in one check: %s' % (
        sum(checks.nr_situations), max(checks.nr_situations), 'everything is right' if checks.is_right else 'WRONG'))
    return not checks.is_right


if __name__ == '__main__':
    sys.exit(main())
