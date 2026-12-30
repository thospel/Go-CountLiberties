// Checks the rules of prove_liberties with all groups on some small boards that
// follow lemma 2 of README.md. See "Testing" there.

#define NO_MAIN
#include "prove_liberties.cpp"

#include <set>

// Bit x * height + y is the point in board column x and row y
typedef uint32_t Board;

static long nr_errors = 0;

static void check(bool is_right, char const* what, int height, int width, Board board) {
    if (is_right) return;
    if (++nr_errors <= 10)
        printf("ERROR on %dx%d, board %x: %s\n", width, height, board, what);
}

// The neighbours of a point that are on the board
static std::vector<int> neighbours(int point, int height, int nr_points) {
    std::vector<int> result;
    if (point % height)              result.push_back(point - 1);
    if (point % height < height - 1) result.push_back(point + 1);
    if (point >= height)             result.push_back(point - height);
    if (point + height < nr_points)  result.push_back(point + height);
    return result;
}

static int count_touching(Board board, int point, int height, int nr_points) {
    int nr_stones = 0;
    for (int neighbour: neighbours(point, height, nr_points)) nr_stones += board >> neighbour & 1;
    return nr_stones;
}

static bool follows_lemma_2(Board board, int height, int nr_points) {
    for (int point = 0; point < nr_points; ++point) {
        int row = point % height;
        if (!(board >> point & 1) || (row != 0 && row != height - 1)) continue;
        if (!(board >> (row ? point - 1 : point + 1) & 1)) return false;
        for (int side: { point - height, point + height })
            if (side < 0 || side >= nr_points || board >> side & 1 ||
                count_touching(board, side, height, nr_points) != 1) return false;
    }
    return true;
}

// The column for the first nr_known points, counted directly from the stones
static Column count_column(Board board, int nr_known, int height) {
    std::vector<int> chain_of(nr_known, -1);
    Column column{0, 0, 0, false, 0};
    auto is_stone = [&](int point) { return point >= 0 && point < nr_known && (board >> point & 1); };
    int nr_stones = 0, nr_contacts = 0;
    for (int point = 0; point < nr_known; ++point) {
        int row = point % height;
        bool is_front = point + height >= nr_known;
        int nr_touching = 0;
        // Points of this board column below the newest one are not known
        for (int neighbour: neighbours(point, height, nr_known))
            if (neighbour < nr_known) nr_touching += is_stone(neighbour);
        if (is_stone(point)) {
            ++nr_stones;
            nr_contacts += nr_touching;
            column.waste += (row == 0) + (row == height - 1) + (point < height);
            if (is_front) column.stones |= static_cast<Rows>(1) << row;
            if (chain_of[point] >= 0) continue;
            // Give the same number to all connected stones
            std::vector<int> to_do(1, point);
            chain_of[point] = column.nr_chains;
            while (!to_do.empty()) {
                int stone = to_do.back();
                to_do.pop_back();
                for (int neighbour: neighbours(stone, height, nr_known))
                    if (neighbour < nr_known && is_stone(neighbour) && chain_of[neighbour] < 0) {
                        chain_of[neighbour] = column.nr_chains;
                        to_do.push_back(neighbour);
                    }
            }
            ++column.nr_chains;
        } else if (nr_touching)
            column.waste += nr_touching - 1;
        else if (is_front)
            column.open |= static_cast<Rows>(1) << row;
        else
            column.waste += 2;
    }
    column.waste += 2 * (nr_contacts / 2 - (nr_stones - column.nr_chains));
    int newest = nr_known - 1;
    column.is_joined = newest % height != height - 1 &&
        is_stone(newest) && is_stone(newest - height) && is_stone(newest - height + 1);
    return column;
}

// Follow the group with the rules of the program. Gives the column after every
// number of points
template <class Tested>
static std::vector<Column> follow(Tested const& prover, Board board, int height, int width) {
    std::vector<Column> followed(1, Column{0, 0, 0, false, 0});
    for (int point = 0; point < height * width; ++point) {
        Column const column = followed.back();
        Column const expected = count_column(board, point + 1, height);
        bool is_found = false;
        prover.add_point(column, point % height, point < height, [&](Column const& result) {
            if (result.stones    == expected.stones &&
                result.open      == expected.open &&
                result.nr_chains == expected.nr_chains &&
                result.is_joined == expected.is_joined) {
                is_found = true;
                followed.push_back(result);
            }
        });
        check(is_found, "the rules do not allow the next point", height, width, board);
        if (!is_found) return followed;
        check(followed.back().waste == expected.waste, "wrong waste", height, width, board);
        check(followed.back().waste >= column.waste, "the waste decreases", height, width, board);
    }
    return followed;
}

// Looking ahead must never drop a real group, if the waste it is allowed is
// exactly what the group needs until the target
struct TestedLookAhead {
    int first_board_column, nr_board_columns;
    LookAhead::Target target;
    // Index is the board column
    std::vector<LookAhead> look_aheads;
};

static std::vector<TestedLookAhead> all_look_aheads(int height, int width, int most_waste) {
    std::vector<TestedLookAhead> tested;
    for (int nr_strips = 1; nr_strips <= std::min(height, 4); ++nr_strips)
        for (int first = 0; first < width; ++first)
            for (int last = first + 1; last <= width; ++last)
                for (auto target: { LookAhead::BETWEEN_COLUMNS, LookAhead::RIGHT_EDGE }) {
                    if ((target == LookAhead::RIGHT_EDGE) != (last == width)) continue;
                    LookAhead look_ahead(height, last - first, first == 0, target, most_waste, nr_strips);
                    tested.push_back(TestedLookAhead{first, last - first, target, {}});
                    for (int board_column = 0; board_column < last - first; ++board_column) {
                        look_ahead.go_to(board_column);
                        tested.back().look_aheads.push_back(look_ahead);
                    }
                }
    return tested;
}

static void test_look_aheads(std::vector<TestedLookAhead> const& tested, std::vector<Column> const& followed,
                             int waste, int height, int width, Board board) {
    for (auto const& look_ahead: tested) {
        int const first_point = look_ahead.first_board_column * height;
        int const nr_points = look_ahead.nr_board_columns * height;
        Column const& at_target = followed[first_point + nr_points];
        // Lemma 6 is not true for groups that waste more
        if (look_ahead.target == LookAhead::BETWEEN_COLUMNS &&
            at_target.nr_chains > count_runs(at_target.stones)) continue;
        int const needed = look_ahead.target == LookAhead::RIGHT_EDGE ? waste : at_target.waste;
        for (int point = 0; point < nr_points; ++point)
            check(look_ahead.look_aheads[point / height].can_finish
                  (followed[first_point + point + 1], point % height, needed),
                  "looking ahead drops a real group", height, width, board);
    }
}

static void test_board_size(int height, int width) {
    int const nr_points = height * width;
    Prover<uint64_t> const prover(height, true, true);
    // More than any group on these boards can waste
    std::vector<TestedLookAhead> const look_aheads = all_look_aheads(height, width, 2 * nr_points + 2);
    long nr_groups = 0, nr_with_edge_stones = 0;
    Board edge_rows = 0;
    for (int x = 0; x < width; ++x) edge_rows |= (1U | 1U << (height-1)) << x * height;

    #pragma omp parallel for schedule(dynamic, 4096) reduction(+:nr_groups, nr_with_edge_stones)
    for (Board board = 1; board < 1U << nr_points; ++board) {
        // Skips most boards quickly
        if (!follows_lemma_2(board, height, nr_points)) continue;
        if (!(board & (board - 1))) continue;
        if (count_column(board, nr_points, height).nr_chains != 1) continue;
        Board turned = 0;
        int nr_liberties = 0;
        for (int point = 0; point < nr_points; ++point)
            if (board >> point & 1) turned |= 1U << (nr_points - 1 - point);
            else nr_liberties += count_touching(board, point, height, nr_points) > 0;
        int const waste = 2 * nr_points + 2 - 3 * nr_liberties;

        auto left  = follow(prover, board,  height, width);
        auto right = follow(prover, turned, height, width);
        if (static_cast<int>(left.size()) <= nr_points || static_cast<int>(right.size()) <= nr_points) continue;
        check(left.back().waste + prover.edge_cost(left.back()) == waste, "wrong waste at the edge", height, width, board);
        for (int x = 1; x < width; ++x) {
            Column const& left_part  = left[x * height];
            Column const& right_part = right[(width - x) * height];
            check(left_part.waste + right_part.waste + prover.contact_cost(left_part, right_part) == waste,
                  "the parts do not waste the same as the group", height, width, board);
            if (waste < 2 * height)
                check(left_part.nr_chains <= count_runs(left_part.stones),
                      "more chains than series of stones", height, width, board);
        }
        test_look_aheads(look_aheads, left, waste, height, width, board);
        ++nr_groups;
        nr_with_edge_stones += (board & edge_rows) != 0;
    }
    printf("Board %dx%d: %ld groups followed, %ld with stones in the top or bottom row\n",
           width, height, nr_groups, nr_with_edge_stones);
}

// The columns after half a board must be the same without looking ahead, when
// only columns with too much waste are dropped. Except for finished groups: by
// lemma 6 these are not needed, and only looking ahead drops them
struct HalfBoardTest {
    static void run(int height) {
        Prover<uint64_t> prover(height, true, true), without_look_ahead(height, true, true);
        prover.make_first_half_board();
        auto is_kept = [&](Column const& column, int) { return column.waste <= without_look_ahead.limit_; };
        without_look_ahead.add_first_board_column(is_kept);
        for (int width = 2; width <= without_look_ahead.half_width_; ++width)
            without_look_ahead.add_board_column(is_kept);
        auto& all_columns = without_look_ahead.columns_;
        all_columns.erase(std::remove_if(all_columns.begin(), all_columns.end(), [&](uint64_t packed) {
            return prover.stones(packed) == 0;
        }), all_columns.end());
        check(prover.columns_ == all_columns, "looking ahead changes the columns after half a board", height, 0, 0);
        printf("Height %d: %zu columns after half a board\n", height, prover.columns_.size());
    }
};

// Going back must find every group with a waste within the budget that follows
// lemma 2, and nothing that isn't a group. The highest budget below 2 * height is
// used, since lemma 6 needs that. It gives more groups
struct GoBackTest {
    // The other groups that are the same after turning or upside down
    static void add_with_symmetric(std::set<Stones>& groups, Prover<uint64_t> const& prover, Stones const& stones) {
        Stones upside_down = stones;
        for (Rows& rows: upside_down) rows = prover.upside_down_rows(rows);
        groups.insert(stones);
        groups.insert(upside_down);
        groups.insert(Stones(stones.rbegin(), stones.rend()));
        groups.insert(Stones(upside_down.rbegin(), upside_down.rend()));
    }

    static void run(int height, int width) {
        Prover<uint64_t> prover(height, true, true, height - 3);
        int const nr_points = height * width;
        std::set<Stones> expected, found;
        int lowest = INFINITE;
        #pragma omp parallel for schedule(dynamic, 4096) reduction(min:lowest)
        for (Board board = 1; board < 1U << nr_points; ++board) {
            if (!follows_lemma_2(board, height, nr_points)) continue;
            Column const column = count_column(board, nr_points, height);
            int const waste = column.waste + prover.edge_cost(column);
            // One stone is not a lean group
            if (waste > prover.budget_ || !(board & (board - 1))) continue;
            lowest = std::min(lowest, waste);
            Stones stones;
            for (int x = 0; x < width; ++x) stones.push_back(board >> x * height & prover.all_rows_);
            #pragma omp critical
            expected.insert(stones);
        }

        auto check_waste = [&](Stones const& stones, int waste) {
            check(find_chains(stones, height).size() == 1, "more than one group", height, width, 0);
            check(waste == 2 * nr_points + 2 - 3 * count_liberties(stones, height), "wrong waste", height, width, 0);
            check(waste <= prover.budget_, "too much waste", height, width, 0);
        };
        Prover<uint64_t>::GoBack find_all(prover, prover.budget_, [&](Stones const& stones, int waste) {
            check_waste(stones, waste);
            add_with_symmetric(found, prover, stones);
            return prover.budget_;
        });
        prover.go_back_from_all(find_all, width);
        for (Stones const& stones: expected)
            check(found.count(stones), "going back does not find a group", height, width, 0);

        // Only look for something better after each group
        int best = INFINITE;
        Prover<uint64_t>::GoBack find_best(prover, prover.budget_, [&](Stones const& stones, int waste) {
            check_waste(stones, waste);
            check(waste < best, "the next group is not better", height, width, 0);
            best = waste;
            return waste - 3;
        });
        prover.go_back_from_all(find_best, width);
        check(best == lowest, "going back does not find the best group", height, width, 0);
        printf("Board %dx%d: going back finds all %zu groups (%zu found), lowest waste %d\n",
               width, height, expected.size(), found.size(), lowest);
    }

    // On boards that are too big to try everything: groups can also be found by
    // starting at any place where both parts waste little. Starting everywhere
    // must find all of these
    static void compare_starts(int height, int width, int added_budget) {
        Prover<uint64_t> prover(height, true, true, added_budget);
        std::set<Stones> found, found_by_cut;
        std::set<Stones>* groups = &found;
        Prover<uint64_t>::GoBack go_back(prover, prover.budget_, [&](Stones const& stones, int waste) {
            check(find_chains(stones, height).size() == 1, "more than one group", height, width, 0);
            check(waste == 2 * height * width + 2 - 3 * count_liberties(stones, height), "wrong waste", height, width, 0);
            add_with_symmetric(*groups, prover, stones);
            return prover.budget_;
        });
        prover.go_back_from_all(go_back, width);
        groups = &found_by_cut;
        for (int left_width = prover.half_width_; left_width + prover.half_width_ <= width; ++left_width)
            go_back.search(prover.columns_until(left_width), prover.columns_until(width - left_width));
        for (Stones const& stones: found_by_cut)
            check(found.count(stones), "a group is only found by starting at one place", height, width, 0);
        printf("Board %dx%d: %zu groups found, %zu of them by starting between two parts\n",
               width, height, found.size(), found_by_cut.size());
    }
};

int main() {
    for (int width = 2; width <= 6; ++width) GoBackTest::run(4, width);
    for (int width = 4; width <= 5; ++width) GoBackTest::run(5, width);
    for (int width = 4; width <= 5; ++width) GoBackTest::run(6, width);
    for (int width = 8; width <= 11; ++width) GoBackTest::compare_starts(9, width, 3);
    for (int width = 10; width <= 13; ++width) GoBackTest::compare_starts(12, width, 3);
    for (int width = 6; width <= 9; ++width) GoBackTest::compare_starts(6, width, 3);
    test_board_size(4, 4);
    test_board_size(4, 5);
    test_board_size(5, 4);
    test_board_size(6, 3);
    test_board_size(7, 3);
    test_board_size(4, 6);
    test_board_size(6, 4);
    for (int height: { 6, 9, 12, 15, 18, 21 }) HalfBoardTest::run(height);
    // Normally only used for higher boards
    check(Prover<unsigned __int128>(18, false, true).run(), "not proven with 128 bits", 18, 0, 0);
    printf(nr_errors ? "%ld ERRORS\n" : "No errors\n", nr_errors);
    return nr_errors != 0;
}
