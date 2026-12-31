// Checks lemma 10 of README.md ("How much the sum can go down") for all heights
// from 4 that are not a multiple of 3 at once. Uses a table with a number V for
// each front, that says how much the sum of that front can go down at most:
//
//   -3 <= V(front) <= 0
//   V(old front) <= change of the sum by a board column + V(new front)
//
// The sum is 2 times the relative waste plus 2 times the number of chains minus the
// number of series of stones in the front. If both are true for every board column
// between 2 fronts with a stone, the sum never goes down by more than 3. It does
// not matter how the table was found.
//
// With the same table it checks lemma 19: the sum after the first board column with a
// stone is at least 1 - V(front). So the sum is at least 1 there, and after every later
// front with a stone.
//
// A front is read row by row from the top. Each line of the table is a node: the
// next node if the next point is a liberty, an open point or a stone, and V if
// the front ends there ("-" if V is not known). The first line is the start.

#include <algorithm>
#include <climits>
#include <cstdio>
#include <cstdlib>
#include <deque>
#include <fstream>
#include <map>
#include <sstream>
#include <stdexcept>
#include <string>
#include <tuple>
#include <vector>

#include "look_ahead.hpp"

struct Node {
    // Index is a Point
    int next[3];
    int lowest_change;
};
static int const UNKNOWN_CHANGE = INT_MIN, LOWEST = -3, LOWEST_SUM = 1;

static std::vector<Node> read_table(std::string const& file_name) {
    std::ifstream file(file_name);
    if (!file) throw std::runtime_error("Can't open " + file_name);
    std::vector<Node> nodes;
    for (std::string line; std::getline(file, line);) {
        if (line.empty() || line[0] == '#') continue;
        std::istringstream words(line);
        Node node;
        std::string change;
        if (!(words >> node.next[LIBERTY] >> node.next[OPEN] >> node.next[STONE] >> change))
            throw std::runtime_error("Wrong line in " + file_name + ": " + line);
        node.lowest_change = change == "-" ? UNKNOWN_CHANGE : std::stoi(change);
        nodes.push_back(node);
    }
    if (nodes.empty()) throw std::runtime_error("No nodes in " + file_name);
    for (Node const& node: nodes) {
        for (int next: node.next)
            if (next < 0 || next >= static_cast<int>(nodes.size())) throw std::runtime_error("A node that does not exist");
        if (node.lowest_change != UNKNOWN_CHANGE && (node.lowest_change < LOWEST || node.lowest_change > 0))
            throw std::runtime_error("A change that is too low or too high");
    }
    return nodes;
}

// The rows that have their own rules, for any height from 4
enum BoardRow { TOP, SECOND, MIDDLE, SECOND_LAST, LAST };
// Rows of a board of this height that stand for these
static int const SOME_HEIGHT = 6;
static int const SOME_ROW[] = { 0, 1, 2, SOME_HEIGHT - 2, SOME_HEIGHT - 1 };

// Before a point of the new front is added. This is all that matters for the rest
// of the board column
struct Situation {
    BoardRow row;
    // The number of rows until this one, including it, modulo 3
    int nr_rows;
    // The old front until this row, the new front until 2 rows above this one: the
    // point above can still change from open to a liberty
    int old_node, new_node;
    Point left, above;
    bool is_joined, old_has_stone, new_has_stone;

    std::tuple<int, int, int, int, int, int, bool, bool, bool> all() const {
        return std::make_tuple(row, nr_rows, old_node, new_node, left, above, is_joined, old_has_stone, new_has_stone);
    }
    bool operator<(Situation const& other) const { return all() < other.all(); }
};

static bool can_be_neighbours(Point a, Point b) {
    return !(a == OPEN && b == STONE) && !(a == STONE && b == OPEN);
}

static BoardRow next_row(BoardRow row) { return row == TOP ? SECOND : row == SECOND_LAST ? LAST : MIDDLE; }

// The lowest sum plus V of the front, after the first board column with a stone. That
// is either the first one of the board, with left == OUTSIDE_BOARD, or the second one,
// with left == OPEN
static int lowest_start(std::vector<Node> const& nodes, Point left) {
    // Before a point is added: its row, the number of rows until this one modulo 3, the
    // node of the front until 2 rows above it, the point above, and if there is a stone
    typedef std::tuple<BoardRow, int, int, Point, bool> Start;
    std::map<Start, int> lowest;
    std::deque<Start> to_do;
    auto add = [&](Start const& start, int sum) {
        auto const inserted = lowest.emplace(start, sum);
        if (!inserted.second) {
            if (inserted.first->second <= sum) return;
            inserted.first->second = sum;
        }
        if (sum < -1000) throw std::runtime_error("The sum has no limit");
        to_do.push_back(start);
    };
    // The relative waste is -1 after each board column without waste
    add(Start{TOP, 1, 0, OUTSIDE_BOARD, false}, left == OPEN ? -4 : -2);
    int lowest_result = INT_MAX;
    while (!to_do.empty()) {
        Start const start = to_do.front();
        to_do.pop_front();
        int const sum = lowest.at(start);
        BoardRow row;
        int nr_rows, node;
        Point above;
        bool has_stone;
        std::tie(row, nr_rows, node, above, has_stone) = start;
        add_point_in_strip(SOME_HEIGHT, SOME_ROW[row], left, above, false, false,
                           [&](int waste, int new_chains, Point new_point) {
            int const after = sum + 2 * waste + 2 * new_chains - (new_point == STONE && above != STONE);
            Point const point_above = above == OPEN && new_point == STONE ? LIBERTY : above;
            int const new_node = above == OUTSIDE_BOARD ? node : nodes[node].next[point_above];
            bool const new_has_stone = has_stone || new_point == STONE;
            if (row == LAST) {
                if (nr_rows == 0 || !new_has_stone) return;
                int const change = nodes[nodes[new_node].next[new_point]].lowest_change;
                if (change == UNKNOWN_CHANGE) throw std::runtime_error("A front that is not in the table");
                lowest_result = std::min(lowest_result, after + change);
                return;
            }
            BoardRow const next = next_row(row);
            add(Start{next, (nr_rows + 1) % 3, new_node, new_point, new_has_stone}, after);
            if (next == MIDDLE) add(Start{SECOND_LAST, (nr_rows + 1) % 3, new_node, new_point, new_has_stone}, after);
        });
    }
    if (lowest_result == INT_MAX) throw std::runtime_error("No front was completed");
    return lowest_result;
}

int main(int argc, char** argv) {
    try {
        std::vector<Node> const nodes = read_table(argc > 1 ? argv[1] : "lowest_change.txt");
        // The lowest change of the sum for the rows above, without -2 for the
        // complete board column. In the new front series are counted when they start
        std::map<Situation, int> lowest;
        std::deque<Situation> to_do;
        auto add = [&](Situation const& situation, int change) {
            auto const inserted = lowest.emplace(situation, change);
            if (!inserted.second) {
                if (inserted.first->second <= change) return;
                inserted.first->second = change;
            }
            if (change < -1000) throw std::runtime_error("The change has no limit");
            to_do.push_back(situation);
        };
        for (Point left: { LIBERTY, OPEN, STONE })
            add(Situation{TOP, 1, nodes[0].next[left], 0, left, OUTSIDE_BOARD, false, left == STONE, false}, left == STONE);

        long nr_ends = 0, nr_wrong = 0, nr_exact = 0;
        while (!to_do.empty()) {
            Situation const now = to_do.front();
            to_do.pop_front();
            int const change = lowest.at(now);
            for (Point below_left: { LIBERTY, OPEN, STONE }) {
                // The last row has nothing below it
                if (now.row == LAST ? below_left != LIBERTY : !can_be_neighbours(now.left, below_left)) continue;
                bool const has_stone_below_left = below_left == STONE;
                add_point_in_strip(SOME_HEIGHT, SOME_ROW[now.row], now.left, now.above, has_stone_below_left, now.is_joined,
                                   [&](int waste, int new_chains, Point new_point) {
                    int after = change + 2 * waste + 2 * new_chains - (new_point == STONE && now.above != STONE);
                    Point const above = now.above == OPEN && new_point == STONE ? LIBERTY : now.above;
                    int const new_node = above == OUTSIDE_BOARD ? now.new_node : nodes[now.new_node].next[above];
                    bool const new_has_stone = now.new_has_stone || new_point == STONE;
                    if (now.row == LAST) {
                        if (now.nr_rows == 0 || !now.old_has_stone || !new_has_stone) return;
                        int const old_lowest = nodes[now.old_node].lowest_change;
                        int const new_lowest = nodes[nodes[new_node].next[new_point]].lowest_change;
                        if (old_lowest == UNKNOWN_CHANGE || new_lowest == UNKNOWN_CHANGE)
                            throw std::runtime_error("A front that is not in the table");
                        after += new_lowest - 2;
                        ++nr_ends;
                        nr_wrong += old_lowest > after;
                        nr_exact += old_lowest == after;
                        return;
                    }
                    after += has_stone_below_left && now.left != STONE;
                    Situation next{MIDDLE, (now.nr_rows + 1) % 3, nodes[now.old_node].next[below_left], new_node, below_left,
                                   new_point, new_point == STONE && now.left == STONE && has_stone_below_left,
                                   now.old_has_stone || has_stone_below_left, new_has_stone};
                    next.row = next_row(now.row);
                    add(next, after);
                    if (next.row == MIDDLE) {
                        next.row = SECOND_LAST;
                        add(next, after);
                    }
                });
            }
        }
        printf("%zu nodes, %zu situations, %ld ends of a board column: %ld wrong, %ld exactly equal\n",
               nodes.size(), lowest.size(), nr_ends, nr_wrong, nr_exact);
        if (nr_wrong || !nr_ends) return EXIT_FAILURE;
        printf("The sum never goes down by more than %d, for every height from 4 that is not a multiple of 3\n", -LOWEST);
        int const first = lowest_start(nodes, OUTSIDE_BOARD), second = lowest_start(nodes, OPEN);
        printf("Lowest sum plus V if the first stones are in board column 1: %d, in board column 2: %d\n", first, second);
        if (std::min(first, second) < LOWEST_SUM) return EXIT_FAILURE;
        printf("The sum is always at least %d after a board column with a stone, for the same heights\n", LOWEST_SUM);
        return EXIT_SUCCESS;
    } catch (std::exception const& e) {
        fprintf(stderr, "%s\n", e.what());
        return EXIT_FAILURE;
    }
}
