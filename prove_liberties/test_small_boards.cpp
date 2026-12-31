// Checks the rules of prove_liberties with all groups on some small boards that
// follow lemma 2 of README.md. See "Testing" there.

#define NO_MAIN
#include "lowest_waste_multiples_of_3.hpp"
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

static std::string front_points(Rows stones, Rows open, int height) {
    std::string points;
    for (int row = 0; row < height; ++row)
        points += stones >> row & 1 ? STONE_POINT : open >> row & 1 ? OPEN_POINT : LIBERTY_POINT;
    return points;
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
static std::vector<Column> follow(Board board, int height, int width) {
    std::vector<Column> followed(1, Column{0, 0, 0, false, 0});
    for (int point = 0; point < height * width; ++point) {
        Column const column = followed.back();
        Column const expected = count_column(board, point + 1, height);
        bool is_found = false;
        add_point(height, column, point % height, point < height, [&](Column const& result) {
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

        auto left  = follow(board,  height, width);
        auto right = follow(turned, height, width);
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
    printf("Board %2dx%-2d: %5ld groups followed, %4ld with stones in the top or bottom row\n",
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
        printf("Height %2d: %3zu columns after half a board\n", height, prover.columns_.size());
    }
};

// Going back must find every group with a waste within the budget that follows
// lemma 2, and nothing that isn't a group. The highest budget below 2 * height is
// used, since lemma 6 needs that. It gives more groups
struct GoBackTest {
    // The other groups that are the same after turning or upside down
    static void add_with_symmetric(std::set<Stones>& groups, Prover<uint64_t> const& prover, Stones const& stones) {
        Stones upside_down = stones;
        for (Rows& rows: upside_down) rows = upside_down_rows(rows, prover.height_);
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
        GoBack<Prover<uint64_t>::CompleteColumns> find_all(height, prover.budget_, [&](Stones const& stones, int waste) {
            check_waste(stones, waste);
            add_with_symmetric(found, prover, stones);
            return prover.budget_;
        });
        prover.go_back_from_all(find_all, width);
        for (Stones const& stones: expected)
            check(found.count(stones), "going back does not find a group", height, width, 0);

        // Only look for something better after each group
        int best = INFINITE;
        GoBack<Prover<uint64_t>::CompleteColumns> find_best(height, prover.budget_, [&](Stones const& stones, int waste) {
            check_waste(stones, waste);
            check(waste < best, "the next group is not better", height, width, 0);
            best = waste;
            return waste - 3;
        });
        prover.go_back_from_all(find_best, width);
        check(best == lowest, "going back does not find the best group", height, width, 0);
        printf("Board %2dx%-2d: going back finds all %3zu groups (%3zu found), lowest waste %5d\n",
               width, height, expected.size(), found.size(), lowest);
    }

    // On boards that are too big to try everything: groups can also be found by
    // starting at any place where both parts waste little. Starting everywhere
    // must find all of these
    static void compare_starts(int height, int width, int added_budget) {
        Prover<uint64_t> prover(height, true, true, added_budget);
        std::set<Stones> found, found_by_cut;
        std::set<Stones>* groups = &found;
        GoBack<Prover<uint64_t>::CompleteColumns> go_back(height, prover.budget_, [&](Stones const& stones, int waste) {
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
        printf("Board %2dx%-2d: %5zu groups found, %4zu of them by starting between two parts\n",
               width, height, found.size(), found_by_cut.size());
    }
};

/* ========================================================================= */

// Checks the lemmas for heights that are not a multiple of 3 with all groups on
// small boards that follow lemma 2 and beat the formula or equal it, and that the
// lists of the program have a column that is good for each of them
struct RelativeProverTest {
    typedef RelativeProver<uint64_t> Tested;

    // The first points of a group, counted directly from the stones
    struct RealPart {
        // With relative waste
        Column column;
        // Each chain has the rows of its stones in the front
        std::vector<Rows> chains;
        int nr_runs() const { return count_runs(column.stones); }
        // The number the limits are for
        int sum() const { return 2 * (column.waste + column.nr_chains) - nr_runs(); }
    };
    // nr_complete board columns, and nr_rows of the next one
    static RealPart count_part(Stones const& stones, int height, int nr_complete, int nr_rows) {
        Rows const all_rows = (static_cast<Rows>(1) << height) - 1, known_rows = (static_cast<Rows>(1) << nr_rows) - 1;
        Stones known(stones.begin(), stones.begin() + nr_complete);
        if (nr_rows) known.push_back(stones[nr_complete] & known_rows);
        int const width = known.size();
        auto front = [&](Stones const& rows) {
            if (!nr_rows) return rows.back();
            return (rows.back() & known_rows) | (width > 1 ? rows[width-2] & ~known_rows : 0);
        };
        RealPart part{Column{front(known), 0, 0, false, -nr_complete}, {}};
        int nr_stones = 0, nr_contacts = 0;
        for (int x = 0; x < width; ++x) {
            Rows const is_known = nr_rows && x == width - 1 ? known_rows : all_rows;
            Rows const here = known[x], left = x ? known[x-1] : 0, right = x + 1 < width ? known[x+1] : 0;
            nr_stones += count_rows(here);
            nr_contacts += count_rows(here & here >> 1) + count_rows(here & left);
            part.column.waste += (here & 1) + (here >> (height - 1) & 1) + (x ? 0 : count_rows(here));
            Rows const is_front = x == width - 1 ? is_known : x == width - 2 && nr_rows ? all_rows & ~known_rows : 0;
            for (int row = 0; row < height; ++row) {
                Rows const point = static_cast<Rows>(1) << row;
                if (!(is_known & point) || here & point) continue;
                int const nr_touching = ((here << 1 & point) != 0) + ((here >> 1 & point) != 0) +
                    ((left & point) != 0) + ((right & point) != 0);
                if (nr_touching)           part.column.waste += nr_touching - 1;
                else if (is_front & point) part.column.open |= point;
                else                       part.column.waste += 2;
            }
        }
        for (Stones const& chain: find_chains(known, height)) part.chains.push_back(front(chain));
        part.column.nr_chains = part.chains.size();
        part.column.waste += 2 * (nr_contacts - (nr_stones - part.column.nr_chains));
        if (nr_rows && nr_complete && nr_rows < height)
            part.column.is_joined = (known.back() >> (nr_rows - 1) & 1) && (known[width-2] >> (nr_rows - 1) & 3) == 3;
        return part;
    }

    // Can the column do everything the real part can? After a complete board column
    static bool is_good(Column const& column, RealPart const& real, int height) {
        Column const& other = real.column;
        Rows const edge_rows = 1 | static_cast<Rows>(1) << (height - 1);
        if (!column.nr_chains != !other.nr_chains || other.stones & ~column.stones || column.waste > other.waste ||
            (column.stones ^ other.stones) & edge_rows || (column.open ^ other.open) & edge_rows) return false;
        // 3 times the number of liberties, plus a constant
        auto liberties = [](Column const& c) {
            return 2 * c.nr_chains - count_rows(c.stones) - 2 * count_rows(c.open) - c.waste;
        };
        if (liberties(column) - liberties(other) < 3 * count_rows(other.open & ~column.open)) return false;
        // The sets of chains that are left if chains in the same series are joined
        std::vector<Rows> sets = real.chains;
        for (Rows to_do = column.stones; to_do;) {
            Rows const rest = to_do & (to_do + (to_do & -to_do)), run = to_do & ~rest;
            Rows joined = 0;
            std::vector<Rows> others;
            for (Rows set: sets) if (set & run) joined |= set; else others.push_back(set);
            if (joined) others.push_back(joined);
            sets.swap(others);
            to_do = rest;
        }
        return column.nr_chains <= static_cast<int>(sets.size());
    }
    static bool has_good(std::vector<Column> const& columns, RealPart const& real, int height) {
        return std::any_of(columns.begin(), columns.end(), [&](Column const& column) {
            Column turned = column;
            turned.stones = upside_down_rows(column.stones, height);
            turned.open   = upside_down_rows(column.open,   height);
            return is_good(column, real, height) || is_good(turned, real, height);
        });
    }

    static bool follows_lemma_2(Stones const& stones, int height) {
        int const width = stones.size();
        for (int x = 0; x < width; ++x) {
            if (!stones[x]) return false;
            for (int row: { 0, height - 1 }) {
                if (!is_stone(stones, x, row)) continue;
                int const inwards = row ? row - 1 : 1;
                if (!is_stone(stones, x, inwards) || x == 0 || x == width - 1) return false;
                for (int side: { x - 1, x + 1 }) {
                    int const other_side = 2 * side - x;
                    if (is_stone(stones, side, row) || is_stone(stones, side, inwards) ||
                        (other_side >= 0 && other_side < width && is_stone(stones, other_side, row))) return false;
                }
            }
        }
        return true;
    }
    // All groups with at most this relative waste. Uses only that waste never goes
    // down, and that a chain without a stone in the front can't be connected anymore
    static void find_groups(Stones const& stones, int height, int width, int most_waste, std::vector<Stones>& groups) {
        if (!stones.empty()) {
            RealPart const part = count_part(stones, height, stones.size(), 0);
            if (part.column.waste + static_cast<int>(stones.size()) > most_waste + width) return;
            if (part.chains.size() > 1 && std::count(part.chains.begin(), part.chains.end(), Rows{0})) return;
            if (static_cast<int>(stones.size()) == width) {
                int const at_edge = count_rows(part.column.stones) + 2 * count_rows(part.column.open);
                if (part.chains.size() == 1 && part.column.waste + at_edge <= most_waste && follows_lemma_2(stones, height))
                    groups.push_back(stones);
                return;
            }
        }
        #pragma omp parallel for schedule(dynamic, 1) if(stones.empty())
        for (Rows next = 1; next < static_cast<Rows>(1) << height; ++next) {
            Stones longer = stones;
            longer.push_back(next);
            std::vector<Stones> found;
            find_groups(longer, height, width, most_waste, found);
            #pragma omp critical (find_groups)
            groups.insert(groups.end(), found.begin(), found.end());
        }
    }

    static std::vector<Column> unpack(Tested const& prover, std::vector<uint64_t> const& packed_columns) {
        std::vector<Column> columns;
        for (uint64_t packed: packed_columns) columns.push_back(prover.format_.unpack(packed));
        return columns;
    }

    // For every width the edge of the board must be one of the right parts, also with
    // the budget for groups that beat the formula
    static void check_right_edge(int height) {
        for (bool finds_equal: { false, true }) {
            Tested prover(height, Tested::all_widths(height, finds_equal), false, true, "");
            prover.right_parts_.push_back(prover.empty_list());
            for (int width = height; width < height + 3; ++width) {
                std::vector<Column> const right_parts = unpack(prover, prover.gather_right_parts({{ 0, prover.budget(width) }}));
                check(right_parts.size() == 1 && !right_parts[0].stones && !right_parts[0].nr_chains &&
                      right_parts[0].waste + prover.budget(width) == prover.budget_,
                      "the right edge is missing", height, width, 0);
            }
        }
    }

    // Without some_groups it finds all groups. Of the widths only those are used that
    // belong to the search
    static void run(int height, Tested::Search const& search, int first_width, int last_width, bool uses_less_memory,
                    std::vector<Stones> const& some_groups = std::vector<Stones>()) {
        LowestWaste const lowest_waste("lowest_waste.txt");
        Tested prover(height, search, uses_less_memory, true, "");
        prover.make_left_parts(INT_MAX, false);
        prover.make_right_parts();
        std::vector<std::vector<Column>> left_lists, right_lists;
        for (auto const& list: prover.left_parts_)  left_lists.push_back(unpack(prover, list.read_all()));
        for (auto const& list: prover.right_parts_) right_lists.push_back(unpack(prover, list.read_all()));
        // With fewer board columns nothing is joined
        int const first_joined = (search.first_width + 1) / 2;
        long nr_groups = 0, nr_with_right_part = 0;
        for (int width = first_width; width <= last_width; ++width) {
            if (search.only_multiples_of_3 && width % 3) continue;
            // The result of joining for each number of board columns at the left
            std::vector<std::vector<Column>> joined(width + 1);
            for (int left_width = first_joined; left_width <= width; ++left_width) {
                std::map<int, int> right{{ prover.right_index(width - left_width), prover.budget(width) }};
                auto const right_parts = prover.gather_right_parts(right);
                ContactLookAhead look_ahead(prover.format_, 1, Tested::NR_STRIPS, prover.budget_,
                                            prover.group_right_parts(right_parts));
                if (!look_ahead.has_groups()) continue;
                Tested::WithinLimitFilter first_filter(prover);
                Tested::JoiningFilter last_filter(look_ahead);
                auto const between = prover.add_board_column
                    (prover.left_parts_[prover.left_index(left_width - Tested::NR_AHEAD)], false, first_filter);
                joined[left_width] = unpack(prover, prover.add_board_column(between, false, last_filter).read_all());
            }

            std::vector<Stones> groups = some_groups;
            if (groups.empty()) find_groups(Stones(), height, width, prover.budget(width), groups);
            #pragma omp parallel for schedule(dynamic, 8) reduction(+:nr_groups, nr_with_right_part)
            for (size_t i = 0; i < groups.size(); ++i) {
                Stones const& stones = groups[i];
                Stones turned(stones.rbegin(), stones.rend());
                for (Rows& rows: turned) rows = upside_down_rows(rows, height);
                // Index is the number of board columns
                std::vector<RealPart> left(1, RealPart{Column{0, 0, 0, false, 0}, {}}), right = left;
                for (int x = 1; x <= width; ++x) {
                    left.push_back(count_part(stones, height, x, 0));
                    right.push_back(count_part(turned, height, x, 0));
                }
                RealPart const& all = left.back();
                int const waste = all.column.waste + count_rows(all.column.stones) + 2 * count_rows(all.column.open);
                auto expect = [&](bool is_right, char const* what) { check(is_right, what, height, width, 0); };
                expect(waste + width == 2 * height * width + 2 - 3 * count_liberties(stones, height), "wrong relative waste");

                for (int a = 1; a < width; ++a)
                    for (int b = a + 1; b < width; ++b)
                        expect(left[b].sum() >= left[a].sum() - 3, "lemma 10");
                for (int x = 1; x < width; ++x)
                    expect(!left[x].column.stones || left[x].sum() >= 1, "lemma 19");
                for (int x = 1; x < width; ++x) {
                    std::string const front = front_points(left[x].column.stones, left[x].column.open, height);
                    // count_part() already subtracts 1 for each board column
                    expect(2 * left[x].column.waste + 2 * left[x].column.nr_chains >= lowest_waste.total(height, x, front),
                           "lemma 20");
                }
                for (int x = 1; x < width; ++x) {
                    int const cost = waste - left[x].column.waste - right[width-x].column.waste;
                    expect(left[x].column.nr_chains + right[width-x].column.nr_chains - cost <=
                           std::min(left[x].nr_runs(), right[width-x].nr_runs()) + 1, "lemma 11");
                }
                for (int point = 0; point < width * height; ++point) {
                    int const x = point / height, row = point % height;
                    bool const is_last_row = row + 1 == height;
                    // After the last row this board column is counted as complete
                    RealPart const newest = is_last_row ? left[x+1] : count_part(stones, height, x, row + 1);
                    for (int nr_more = 0; nr_more < Tested::NR_AHEAD && x + nr_more + 1 < width; ++nr_more) {
                        RealPart const& later = left[x + nr_more + 1];
                        Column column = newest.column;
                        column.waste += is_last_row;
                        expect(prover.lowest_sum(column, row, nr_more) <= later.sum(), "looking ahead with the sum");
                        expect(prover.lowest_sum_with_1_chain(column, row, nr_more) <= later.sum(), "looking ahead with 1 chain");
                    }
                }

                // The first number of board columns above the limit
                auto first_above = [&](std::vector<RealPart> const& parts) {
                    int x = 1;
                    while (x < width && parts[x].sum() <= prover.limit_) ++x;
                    return x;
                };
                int left_width = first_above(left), right_width = first_above(right);
                expect(left_width == width || right_width == width || left_width + right_width > width, "lemma 12");
                if (left_width < right_width) {
                    left.swap(right);
                    left_width = right_width;
                }
                ++nr_groups;
                if (left_width < first_joined) continue;
                right_width = width - left_width;
                nr_with_right_part += right_width > 0;
                for (int x = 1; x <= left_width - Tested::NR_AHEAD; ++x)
                    // Lists that aren't needed for joining are emptied
                    if (x >= first_joined - Tested::NR_AHEAD || !left_lists[prover.left_index(x)].empty())
                        expect(has_good(left_lists[prover.left_index(x)], left[x], height), "no good left part");
                if (right_width > 0)
                    expect(has_good(right_lists[prover.right_index(right_width)], right[right_width], height), "no good right part");
                expect(has_good(joined[left_width], left[left_width], height), "no good column after joining");
            }
        }
        printf("Height %2d, widths %d to %2d%-23s %3ld groups for the lemmas of other heights, %3ld with a right part\n",
               height, first_width, last_width, search.only_multiples_of_3 ? ", only multiples of 3:" : ":",
               nr_groups, nr_with_right_part);
    }
};

// Lemma 20 for every way to put stones on the board, also if they are not one group
static void test_lowest_waste(int height, int width) {
    LowestWaste const table("lowest_waste.txt");
    // Index is the number of board columns modulo 3 and the stones and the open points of a front
    std::vector<std::vector<int>> totals(3, std::vector<int>(static_cast<size_t>(1) << 2 * height));
    for (int nr_columns = 0; nr_columns < 3; ++nr_columns)
        for (Rows stones = 0; stones < static_cast<Rows>(1) << height; ++stones)
            for (Rows open = 0; open < static_cast<Rows>(1) << height; ++open) {
                if (open & (stones | stones << 1 | stones >> 1)) continue;
                totals[nr_columns][stones << height | open] =
                    table.total(height, nr_columns, front_points(stones, open, height));
            }
    // The formula wastes this much if the width is no multiple of 3
    int const formula_waste = height + width - (height % 3 == 1 && width % 3 == 1);
    long nr_equal = 0, nr_formula = 0;
    #pragma omp parallel for schedule(dynamic, 1024) reduction(+:nr_equal, nr_formula)
    for (Board board = 1; board < static_cast<Board>(1) << height * width; ++board) {
        Column column{0, 0, 0, false, 0};
        for (int x = 1; x <= width; ++x) {
            column = count_column(board, x * height, height);
            int const rest = 2 * column.waste + 2 * column.nr_chains - 2 * x - totals[x % 3][column.stones << height | column.open];
            if (rest < 0) {
                #pragma omp critical (errors)
                check(false, "lemma 20", height, width, board);
            }
            nr_equal += rest == 0;
        }
        if (width % 3 == 0 || column.nr_chains != 1) continue;
        int const waste = column.waste + count_rows(column.stones) + 2 * count_rows(column.open);
        if (waste < formula_waste) {
            #pragma omp critical (errors)
            check(false, "less waste than the formula", height, width, board);
        }
        nr_formula += waste == formula_waste;
    }
    printf("Height %2d, width %2d: %7ld times exactly the number of lemma 20, %3ld groups with the waste of the formula\n",
           height, width, nr_equal, nr_formula);
}

static int count_liberties(Board board, int height, int nr_points) {
    int nr_liberties = 0;
    for (int point = 0; point < nr_points; ++point)
        nr_liberties += !(board >> point & 1) && count_touching(board, point, height, nr_points);
    return nr_liberties;
}

// Lemma 22 for every way to put stones on the board without straight board columns, also
// if they are not one group, and lemma 21 and the lowest waste for every group. The table
// is for heights from 6, but it is also right for height 3
static void test_multiples_of_3(int height, int width) {
    typedef LowestWasteMultiplesOf3 Table;
    Table const table("lowest_waste_multiples_of_3.txt");
    Rows const all_rows = (static_cast<Rows>(1) << height) - 1, straight = UINT64_C(0x2492492492492492) & all_rows;
    // Index is the Front, and the stones and the open points of a front
    std::vector<std::vector<int>> totals(2, std::vector<int>(static_cast<size_t>(1) << 2 * height));
    for (Table::Front front: { Table::ANY, Table::SECOND })
        for (Rows stones = 1; stones <= all_rows; ++stones)
            for (Rows open = 0; open <= all_rows; ++open)
                if (stones != straight && !(open & (stones | stones << 1 | stones >> 1)))
                    totals[front][stones << height | open] = table.total(front, front_points(stones, open, height));

    long nr_not_straight = 0, nr_copied = 0;
    #pragma omp parallel for schedule(dynamic, 1024) reduction(+:nr_not_straight, nr_copied)
    for (Board board = 1; board < static_cast<Board>(1) << height * width; ++board) {
        auto expect = [&](bool is_right, char const* what) {
            if (is_right) return;
            #pragma omp critical (errors)
            check(false, what, height, width, board);
        };
        auto stones_in = [&](int board_column) { return board >> (board_column - 1) * height & all_rows; };
        int first = 1, last = width;
        while (!stones_in(first)) ++first;
        while (!stones_in(last)) --last;
        bool has_straight = false, has_gap = false;
        for (int x = first; x <= last; ++x) {
            has_straight = has_straight || stones_in(x) == straight;
            has_gap = has_gap || !stones_in(x);
        }
        if (first <= 2 && !has_gap && !has_straight)
            for (int x = first; x <= last; ++x) {
                Column const column = count_column(board, x * height, height);
                Table::Front const front = x == 2 && first == 2 ? Table::SECOND : Table::ANY;
                expect(2 * column.waste + 2 * column.nr_chains - 2 * x >= totals[front][column.stones << height | column.open],
                       "lemma 22");
            }

        Column const complete = count_column(board, width * height, height);
        if (complete.nr_chains != 1) continue;
        int const waste = complete.waste + count_rows(complete.stones) + 2 * count_rows(complete.open);
        if (!has_straight && first < last) {
            ++nr_not_straight;
            expect(waste >= width, "less waste than the width");
        }
        if (height * (width + 1) >= 32) continue;
        for (int x = first; x <= last; ++x) {
            if (stones_in(x) != straight) continue;
            ++nr_copied;
            Board const until_x = (static_cast<Board>(1) << x * height) - 1;
            Board const longer = (board & until_x) | (board & ~(until_x >> height)) << height;
            expect(count_column(longer, (width + 1) * height, height).nr_chains == 1 &&
                   count_liberties(longer, height, (width + 1) * height) ==
                   count_liberties(board, height, width * height) + 2 * height / 3, "lemma 21");
        }
    }
    printf("Height %2d, width %2d: %7ld groups without a straight board column, %6ld copied board columns\n",
           height, width, nr_not_straight, nr_copied);
}

// The general rule that the program prints gives the formula for every wider board
static void test_general_rule() {
    for (int height = 6; height <= 40; ++height) {
        int const first_width = height % 3 ? RelativeProver<uint64_t>::all_widths(height, false).first_width :
            Prover<uint64_t>::first_width(height);
        GeneralRule const rule = GeneralRule::of_formula(height, first_width);
        for (int width = first_width; width <= 100; ++width)
            check(rule.liberties(width) == formula_liberties(height, width),
                  "the general rule differs from the formula", height, width, 0);
    }
}

int main() {
    test_general_rule();
    test_multiples_of_3(3, 6);
    test_multiples_of_3(3, 7);
    test_multiples_of_3(6, 3);
    test_multiples_of_3(6, 4);
    test_lowest_waste(4, 4);
    test_lowest_waste(4, 5);
    test_lowest_waste(5, 4);
    test_lowest_waste(7, 3);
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
    auto const all_widths = RelativeProverTest::Tested::all_widths;
    for (int height: { 7, 8, 10, 11, 22, 23, 25 }) RelativeProverTest::check_right_edge(height);
    RelativeProverTest::run(5, all_widths(5, true), 3, 10, false);
    RelativeProverTest::run(7, all_widths(7, true), 3, 6, false);
    RelativeProverTest::run(8, all_widths(8, true), 3, 5, false);
    auto const multiples_of_3 = RelativeProverTest::Tested::multiples_of_3;
    RelativeProverTest::run(4, multiples_of_3(4, true), 6, 12, false);
    RelativeProverTest::run(5, multiples_of_3(5, true), 6, 12, false);
    RelativeProverTest::run(7, multiples_of_3(7, true), 6, 6, false);
    // Groups on the board of height 7 and width 8 with 33 liberties, as many as the
    // formula. Lemma 12 is not true for these if the limit is 1 lower
    for (bool uses_less_memory: { false, true })
        RelativeProverTest::run(7, all_widths(7, true), 8, 8, uses_less_memory, {
            // ........
            // OOOOOOOO
            // ......O.
            // .OO..OO.
            // .O....O.
            // .OOOOOO.
            // ........
            { 0x02, 0x3a, 0x2a, 0x22, 0x22, 0x2a, 0x3e, 0x02 },
            // The same with the stone in the last column 4 rows lower, or in both rows
            { 0x02, 0x3a, 0x2a, 0x22, 0x22, 0x2a, 0x3e, 0x20 },
            { 0x02, 0x3a, 0x2a, 0x22, 0x22, 0x2a, 0x3e, 0x22 }});
    RelativeProverTest::run(5, all_widths(5, true), 3, 9, true);
    RelativeProverTest::run(8, all_widths(8, true), 3, 4, true);
    // Normally only used for higher boards
    check(Prover<unsigned __int128>(18, false, true).run(), "not proven with 128 bits", 18, 0, 0);
    check(RelativeProver<unsigned __int128>(14, RelativeProver<unsigned __int128>::all_widths(14, false), false, true, "").run(), "not proven with 128 bits", 14, 0, 0);
    printf(nr_errors ? "%ld ERRORS\n" : "No errors\n", nr_errors);
    return nr_errors != 0;
}
