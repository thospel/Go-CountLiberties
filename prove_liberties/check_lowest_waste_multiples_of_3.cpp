// Checks lemma 22 of README.md ("All boards with 2 sides that are multiples of 3") for
// all heights from 6 that are a multiple of 3 at once, with the numbers T(front) of
// lowest_waste_multiples_of_3.txt. It is only about fronts with a stone that are not
// straight (stones in exactly rows 2, 5, 8, ...):
//
//   T(front) <= cost of the first board column with a stone, which is 1 or 2
//   T(new front) <= T(old front) + cost of a board column between these
//   width <= the waste that follows from T(front) at the right edge, also if the last
//   board column has no stones
//
// The cost is the same as in check_lowest_waste.cpp, and so is the method. It does not
// matter how the table was found.

#include <climits>
#include <cstdio>
#include <cstdlib>

#include "lowest_waste_multiples_of_3.hpp"
#include "row_by_row.hpp"

typedef LowestWasteMultiplesOf3 Table;

// Stands for all heights
static int const HEIGHT = 6;

// What is at the left of a board column
enum Left { EDGE, BOARD_COLUMN_1_WITHOUT_STONES, SECOND_FRONT, ANY_FRONT };

// Before a point of the new front is added
struct Situation {
    BoardRow row;
    // The last points of what is at the left until this row, and of the new front until
    // the row above
    std::string old_points, new_points;
    // The stones of the old front until this row, and of the new front until 2 rows above
    // this one
    StonesSoFar old_stones, new_stones;
    // The point above and the one at its left are stones, and so is the one at the left
    bool is_joined;

    bool operator<(Situation const& other) const {
        return std::make_tuple(row.all(), old_points, new_points, old_stones, new_stones, is_joined) <
            std::make_tuple(other.row.all(), other.old_points, other.new_points, other.old_stones, other.new_stones, other.is_joined);
    }
};

// The lowest T(old front) + cost - T(new front) of a board column. T(old front) is 0 if
// there are no stones at the left
static int lowest_rest(Table const& table, Left left_side, size_t& nr_situations) {
    bool const has_old_front = left_side == SECOND_FRONT || left_side == ANY_FRONT;
    Table::Front const old_front = left_side == SECOND_FRONT ? Table::SECOND : Table::ANY;
    Table::Front const new_front = left_side == BOARD_COLUMN_1_WITHOUT_STONES ? Table::SECOND : Table::ANY;
    std::string const left_points =
        left_side == EDGE ? std::string(1, OUTSIDE_BOARD) :
        left_side == BOARD_COLUMN_1_WITHOUT_STONES ? std::string(1, OPEN_POINT) :
        std::string(POINTS, sizeof(POINTS));

    LowestSums<Situation> sums;
    // Adds the number of the table for the point at the left in this row
    auto add = [&](BoardRow row, std::string const& old_points, std::string const& new_points,
                   StonesSoFar stones_above, StonesSoFar new_stones, bool is_joined, int sum) {
        if (has_old_front) {
            stones_above = Table::add_point(stones_above, row.number, old_points.back());
            sum += table.number(old_front, row.number, stones_above, old_points);
        }
        sums.add(Situation{row, old_points, new_points, stones_above, new_stones, is_joined}, sum);
    };
    for (char left: left_points)
        add(BoardRow::top(), std::string(1, left), "", STRAIGHT, STRAIGHT, false, 0);

    int lowest = INT_MAX;
    sums.for_all([&](Situation const& now, int sum) {
        char const left = now.old_points.back(), above = now.new_points.empty() ? OUTSIDE_BOARD : now.new_points.back();
        // The number of the row above is only subtracted now, since a stone changes an
        // open point above it to a liberty
        auto with_row_above = [&](char new_point, std::string& new_points, StonesSoFar& new_stones) {
            if (new_points.empty()) return 0;
            if (new_point == STONE_POINT && above == OPEN_POINT) new_points.back() = LIBERTY_POINT;
            int const row = now.row.number_above();
            new_stones = Table::add_point(new_stones, row, new_points.back());
            return table.number(new_front, row, new_stones, new_points);
        };

        if (now.row.can_be_last(HEIGHT) && (!has_old_front || now.old_stones == OTHER_STONES))
            add_new_point(left, above, true, now.is_joined, [&](char new_point, int cost) {
                std::string new_points = now.new_points;
                StonesSoFar new_stones = now.new_stones;
                int rest = sum + cost - with_row_above(new_point, new_points, new_stones);
                new_stones = Table::add_point(new_stones, now.row.number, new_point);
                if (new_stones != OTHER_STONES) return;
                new_points = LowestWaste::add_point(new_points, new_point);
                rest -= table.number(new_front, now.row.number, new_stones, new_points) + table.end_number(new_front, new_points);
                if (has_old_front) rest += table.end_number(old_front, now.old_points);
                // 2 for each complete board column
                rest -= left_side == BOARD_COLUMN_1_WITHOUT_STONES ? 4 : 2;
                lowest = std::min(lowest, rest);
            });

        for (char below_left: left_points) {
            if (!can_be_neighbours(left, below_left)) continue;
            add_new_point(left, above, false, now.is_joined, [&](char new_point, int cost) {
                std::string new_points = now.new_points;
                StonesSoFar new_stones = now.new_stones;
                int const after = sum + cost - with_row_above(new_point, new_points, new_stones);
                bool const is_joined = new_point == STONE_POINT && left == STONE_POINT && below_left == STONE_POINT;
                add(now.row.next(), has_old_front ? LowestWaste::add_point(now.old_points, below_left) : now.old_points,
                    LowestWaste::add_point(new_points, new_point), now.old_stones, new_stones, is_joined, after);
            });
        }
    });
    nr_situations += sums.size();
    if (lowest == INT_MAX) throw std::runtime_error("No board column was completed");
    return lowest;
}

// The lowest of 2 times the waste of a complete group minus 2 times the width, that
// follows from T(last front with a stone). That is the front of the last board column or
// of the one before it
static int lowest_at_right_edge(Table const& table, bool has_board_column_without_stones) {
    typedef std::tuple<std::tuple<int, bool>, StonesSoFar, std::string> Rows;
    auto cost = [&](char point) {
        // An open point wastes 2, and so does a point in the last board column that
        // touches no stone
        if (has_board_column_without_stones) return point == STONE_POINT ? 0 : point == OPEN_POINT ? 8 : 4;
        return point == STONE_POINT ? 2 : point == OPEN_POINT ? 4 : 0;
    };
    LowestSums<Rows> sums;
    auto add = [&](BoardRow row, StonesSoFar stones_above, std::string const& points, int sum) {
        StonesSoFar const stones = Table::add_point(stones_above, row.number, points.back());
        sums.add(Rows{row.all(), stones, points},
                 sum + cost(points.back()) + table.number(Table::ANY, row.number, stones, points));
    };
    for (char point: POINTS) add(BoardRow::top(), STRAIGHT, std::string(1, point), 0);
    int lowest = INT_MAX;
    sums.for_all([&](Rows const& now, int sum) {
        BoardRow const row{std::get<0>(std::get<0>(now)), std::get<1>(std::get<0>(now))};
        StonesSoFar const stones = std::get<1>(now);
        std::string const& points = std::get<2>(now);
        if (row.can_be_last(HEIGHT) && stones == OTHER_STONES)
            // 2 for the 1 chain of the group, and 2 for a complete board column
            lowest = std::min(lowest, sum + table.end_number(Table::ANY, points) - 2 - 2 * has_board_column_without_stones);
        for (char point: POINTS)
            if (can_be_neighbours(points.back(), point))
                add(row.next(), stones, LowestWaste::add_point(points, point), sum);
    });
    if (lowest == INT_MAX) throw std::runtime_error("No front was completed");
    return lowest;
}

int main(int argc, char** argv) {
    try {
        Table const table(argc > 1 ? argv[1] : "lowest_waste_multiples_of_3.txt");
        size_t nr_situations = 0;
        int lowest = INT_MAX;
        for (Left left_side: { EDGE, BOARD_COLUMN_1_WITHOUT_STONES, SECOND_FRONT, ANY_FRONT })
            lowest = std::min(lowest, lowest_rest(table, left_side, nr_situations));
        printf("Heights 6, 9, 12 ...: %zu situations, T goes up by at most the cost of a board column%s\n",
               nr_situations, lowest < 0 ? ": WRONG" : "");
        int const at_edge = std::min(lowest_at_right_edge(table, false), lowest_at_right_edge(table, true));
        printf("Without a straight board column the waste is at least the width%s\n", at_edge < 0 ? ": WRONG" : "");
        if (lowest < 0 || at_edge < 0) return EXIT_FAILURE;
        printf("With lemma 19 the formula is right for every board with 2 sides that are multiples of 3, from 6 up\n");
        return EXIT_SUCCESS;
    } catch (std::exception const& e) {
        fprintf(stderr, "%s\n", e.what());
        return EXIT_FAILURE;
    }
}
