#!/usr/bin/env python3
"""Checks part 6 of PROOF.md: the combs are groups with as many liberties as the formula, for
all boards with sides from 4 to 40. Everything is counted from the stones."""

HIGHEST_SIDE = 40


def formula(height, width):
    short, long = sorted((height, width))
    if short % 3 == 0: return short * (2 * long - 1) // 3
    if long % 3 == 0: return long * (2 * short - 1) // 3
    both_1 = short % 3 == long % 3 == 1
    return (2 * short * long - short - long + 2 + both_1) // 3


def choose_width(side, other_side):
    """Which side of the board is the width of the comb"""
    sides = side, other_side
    multiples_of_3 = [length for length in sides if length % 3 == 0]
    if multiples_of_3: return min(multiples_of_3)
    return next((length for length in sides if length % 3 == 2), side)


def comb(height, width):
    """The points (row, column) with a stone"""
    if width % 3 == 0:
        teeth, end_of_bar = range(2, width, 3), width - 1
    elif width % 3 == 2:
        teeth, end_of_bar = [*range(2, width - 2, 3), width - 1], width - 1
    else:
        teeth, end_of_bar = range(2, width - 1, 3), width
    stones = {(2, column) for column in range(2, end_of_bar + 1)}
    stones |= {(row, column) for column in teeth for row in range(2, height + 1)}
    if width % 3 == 1:
        stones |= {(row, column) for row in range(5, height - 1, 3) for column in (width - 1, width)}
    return stones


def neighbours(point, height, width):
    row, column = point
    return [(r, c) for r, c in ((row - 1, column), (row + 1, column), (row, column - 1), (row, column + 1))
            if 1 <= r <= height and 1 <= c <= width]


def is_group(stones, height, width):
    to_do = [min(stones)]
    connected = set(to_do)
    while to_do:
        for point in neighbours(to_do.pop(), height, width):
            if point in stones and point not in connected:
                connected.add(point)
                to_do.append(point)
    return connected == stones


def main():
    for side in range(4, HIGHEST_SIDE + 1):
        for other_side in range(4, side + 1):
            width = choose_width(side, other_side)
            height = side + other_side - width
            stones = comb(height, width)
            liberties = {point for stone in stones for point in neighbours(stone, height, width)} - stones
            nr_untouched = height * width - len(stones) - len(liberties)
            if not is_group(stones, height, width) or nr_untouched != 2 or len(liberties) != formula(side, other_side):
                raise SystemExit('WRONG for %d rows and %d columns' % (height, width))
    print('The combs reach the formula for all boards with sides from 4 to %d' % HIGHEST_SIDE)


if __name__ == '__main__':
    main()
