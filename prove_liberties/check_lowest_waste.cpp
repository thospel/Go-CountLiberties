// Checks lemma 20 of README.md ("All boards with no side that is a multiple of 3") for
// all heights from 4 that are not a multiple of 3 at once, with the numbers T(front) of
// lowest_waste.txt:
//
//   T(front) <= cost of the first board column
//   T(new front) <= T(old front) + cost of a board column between these
//   waste of the formula <= the waste that follows from T(front) at the right edge
//
// Here cost is 2 times the waste plus 2 times the new chains, minus 2 for the complete
// board column. It is counted from the stones near each new point only. It does not
// matter how the table was found.
//
// Each check goes through the rows of a board column from top to bottom. What matters
// for the rows below is a small number of situations. For each of these the lowest
// result of all rows above is calculated with the shortest path method: go on until
// nothing gets lower.

#include <climits>
#include <cstdio>
#include <cstdlib>
#include <deque>

#include "lowest_waste.hpp"

// Above the top row, below the bottom row, or left of the first board column
static char const OUTSIDE_BOARD = ' ';
static char const POINTS[] = { LIBERTY_POINT, OPEN_POINT, STONE_POINT };

// In a front an open point is never next to a stone
static bool can_be_neighbours(char a, char b) {
    return !(a == OPEN_POINT && b == STONE_POINT) && !(a == STONE_POINT && b == OPEN_POINT);
}

// The row of a point, for all heights together
struct BoardRow {
    // See LowestWaste::own_row()
    int number;
    bool is_at_least_4;

    static BoardRow top() { return BoardRow{1, false}; }
    BoardRow next() const { return BoardRow{LowestWaste::own_row(number + 1), is_at_least_4 || number == 3}; }
    // Rows from 3 have the same number modulo 3 as the real row
    bool can_be_last(int height) const { return is_at_least_4 && number % 3 == height % 3; }
    std::tuple<int, bool> all() const { return std::make_tuple(number, is_at_least_4); }
};

// The lowest sum that is known for each situation
template <class Situation>
class LowestSums {
  public:
    void add(Situation const& situation, int sum) {
        auto const inserted = sums_.emplace(situation, sum);
        if (!inserted.second) {
            if (inserted.first->second <= sum) return;
            inserted.first->second = sum;
        }
        if (sum < -1000) throw std::runtime_error("The sum has no limit");
        to_do_.push_back(situation);
    }
    // Calls f(situation, sum). That can add more of them
    template <class Function>
    void for_all(Function const& f) {
        while (!to_do_.empty()) {
            Situation const situation = to_do_.front();
            to_do_.pop_front();
            f(situation, sums_.at(situation));
        }
    }
    size_t size() const { return sums_.size(); }

  private:
    std::map<Situation, int> sums_;
    std::deque<Situation> to_do_;
};

// Before a point of the new front is added
struct Situation {
    BoardRow row;
    // The last points of the old front until this row (outside the board for the first
    // board column), and of the new front until the row above
    std::string old_points, new_points;
    // The point above and the one at its left are stones, and so is the one at the left
    bool is_joined;

    bool operator<(Situation const& other) const {
        return std::make_tuple(row.all(), old_points, new_points, is_joined) <
            std::make_tuple(other.row.all(), other.old_points, other.new_points, other.is_joined);
    }
};

// Calls f(new point, cost) for an empty point and for a stone
template <class Function>
static void add_new_point(char left, char above, bool is_last_row, bool is_joined, Function const& f) {
    int const nr_touching = (left == STONE_POINT) + (above == STONE_POINT);
    // An open point at the left never gets a stone next to it anymore
    int const empty_waste = (nr_touching == 2) + 2 * (left == OPEN_POINT);
    f(nr_touching ? LIBERTY_POINT : OPEN_POINT, 2 * empty_waste);

    int const stone_waste = (left == OUTSIDE_BOARD) + (above == OUTSIDE_BOARD) + is_last_row +
        (left == LIBERTY_POINT) + (above == LIBERTY_POINT);
    // A solid square of 2 by 2 stones is a loop, which is a waste of 2. Other stones
    // between 2 stones may join 2 chains
    int const new_chains_and_loops = nr_touching == 0 ? 1 : nr_touching == 1 ? 0 : is_joined ? 2 : -1;
    f(STONE_POINT, 2 * stone_waste + 2 * new_chains_and_loops);
}

// The lowest T(old front) + cost - T(new front) of a board column that has this many
// board columns at its left
static int lowest_rest(LowestWaste const& table, int height, int nr_at_left, size_t& nr_situations) {
    bool const is_first = nr_at_left == 0;
    LowestSums<Situation> sums;
    if (is_first) sums.add(Situation{BoardRow::top(), std::string(1, OUTSIDE_BOARD), "", false}, 0);
    else for (char left: POINTS) {
        std::string const old_points(1, left);
        sums.add(Situation{BoardRow::top(), old_points, "", false}, table.number(height, nr_at_left, 1, old_points));
    }
    int lowest = INT_MAX;
    sums.for_all([&](Situation const& now, int sum) {
        char const left = now.old_points.back(), above = now.new_points.empty() ? OUTSIDE_BOARD : now.new_points.back();
        auto new_number = [&](int row, std::string const& points) { return table.number(height, nr_at_left + 1, row, points); };
        // The number of the row above is only subtracted now, since a stone changes an
        // open point above it to a liberty
        auto with_row_above = [&](char new_point, std::string& new_points) {
            if (new_points.empty()) return 0;
            if (new_point == STONE_POINT && above == OPEN_POINT) new_points.back() = LIBERTY_POINT;
            // Row 5 is above row 6, which has the numbers of row 3
            bool const is_row_6 = now.row.number == 3 && now.row.is_at_least_4;
            return new_number(is_row_6 ? 5 : now.row.number - 1, new_points);
        };

        if (now.row.can_be_last(height))
            add_new_point(left, above, true, now.is_joined, [&](char new_point, int cost) {
                std::string new_points = now.new_points;
                int rest = sum + cost - 2 - with_row_above(new_point, new_points);
                new_points = LowestWaste::add_point(new_points, new_point);
                rest -= new_number(now.row.number, new_points) + new_number(LowestWaste::END, new_points);
                if (!is_first) rest += table.number(height, nr_at_left, LowestWaste::END, now.old_points);
                lowest = std::min(lowest, rest);
            });

        BoardRow const next_row = now.row.next();
        auto add_with_below_left = [&](std::string const& old_points, int old_number) {
            add_new_point(left, above, false, now.is_joined, [&](char new_point, int cost) {
                std::string new_points = now.new_points;
                int const after = sum + cost + old_number - with_row_above(new_point, new_points);
                bool const is_joined = new_point == STONE_POINT && left == STONE_POINT && old_points.back() == STONE_POINT;
                sums.add(Situation{next_row, old_points, LowestWaste::add_point(new_points, new_point), is_joined}, after);
            });
        };
        if (is_first) add_with_below_left(now.old_points, 0);
        else for (char below_left: POINTS) {
            if (!can_be_neighbours(left, below_left)) continue;
            std::string const old_points = LowestWaste::add_point(now.old_points, below_left);
            add_with_below_left(old_points, table.number(height, nr_at_left, next_row.number, old_points));
        }
    });
    nr_situations += sums.size();
    if (lowest == INT_MAX) throw std::runtime_error("No board column was completed");
    return lowest;
}

// The lowest of 2 times the waste of a complete group minus 2 times the waste of the
// formula, that follows from T(last front)
static int lowest_at_right_edge(LowestWaste const& table, int height, int width) {
    typedef std::tuple<std::tuple<int, bool>, std::string> Rows;
    // The formula wastes height + width, or 1 less if both are 1 more than a multiple
    // of 3. Here the 2 for each row of the height is subtracted
    auto cost = [](char point) { return (point == STONE_POINT ? 2 : point == OPEN_POINT ? 4 : 0) - 2; };
    LowestSums<Rows> sums;
    for (char point: POINTS) {
        std::string const points(1, point);
        sums.add(Rows{BoardRow::top().all(), points}, table.number(height, width, 1, points) + cost(point));
    }
    int lowest = INT_MAX;
    sums.for_all([&](Rows const& now, int sum) {
        BoardRow const row{std::get<0>(std::get<0>(now)), std::get<1>(std::get<0>(now))};
        std::string const& points = std::get<1>(now);
        if (row.can_be_last(height))
            // The -2 is for the 1 chain of the group
            lowest = std::min(lowest, sum + table.number(height, width, LowestWaste::END, points) - 2 +
                              2 * (height % 3 == 1 && width % 3 == 1));
        for (char point: POINTS) {
            if (!can_be_neighbours(points.back(), point)) continue;
            std::string const more_points = LowestWaste::add_point(points, point);
            sums.add(Rows{row.next().all(), more_points},
                     sum + table.number(height, width, row.next().number, more_points) + cost(point));
        }
    });
    if (lowest == INT_MAX) throw std::runtime_error("No front was completed");
    return lowest;
}

int main(int argc, char** argv) {
    try {
        LowestWaste const table(argc > 1 ? argv[1] : "lowest_waste.txt");
        bool is_right = true;
        for (int height: { 1, 2 }) {
            // The first board column, and one with each remainder at its left
            size_t nr_situations = 0;
            int lowest = INT_MAX;
            for (int nr_at_left = 0; nr_at_left <= 3; ++nr_at_left)
                lowest = std::min(lowest, lowest_rest(table, height, nr_at_left, nr_situations));
            printf("Heights %d, %d, %d ...: %zu situations, T goes up by at most the cost of a board column%s\n",
                   height + 3, height + 6, height + 9, nr_situations, lowest < 0 ? ": WRONG" : "");
            if (lowest < 0) is_right = false;
            for (int width: { 1, 2 }) {
                int const at_edge = lowest_at_right_edge(table, height, width);
                printf("  widths %d, %d, %d ...: waste at least that of the formula%s\n",
                       width + 3, width + 6, width + 9, at_edge < 0 ? ": WRONG" : "");
                if (at_edge < 0) is_right = false;
            }
        }
        if (!is_right) return EXIT_FAILURE;
        printf("The formula is right for every board with both sides at least 4 and no side that is a multiple of 3\n");
        return EXIT_SUCCESS;
    } catch (std::exception const& e) {
        fprintf(stderr, "%s\n", e.what());
        return EXIT_FAILURE;
    }
}
