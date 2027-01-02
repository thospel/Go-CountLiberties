// Tests the search for the groups with the most liberties: on small boards against
// trying every group, and on larger ones by calculating the same number in several ways.
// Also compares the limits with a simple calculation

#include <cstdint>
#include <cstdio>
#include <functional>
#include <map>
#include <random>
#include <string>
#include <vector>

#include "count_groups.hpp"
#include "group_search.hpp"

// Up to this width the formula is different, so these boards need their own limits
static int const LAST_NARROW_WIDTH = 3;

static int nr_failed = 0;

static void check(bool is_ok, std::string const& what) {
    if (is_ok) return;
    printf("FAILED: %s\n", what.c_str());
    ++nr_failed;
}

static std::string board_name(int height, int width, bool must_cover) {
    return std::to_string(width) + "x" + std::to_string(height) + (must_cover ? " covered" : "");
}

/* ========================================================================= */

// Tries every set of stones on a board of at most 25 points
static GroupSearch::BestGroups try_every_group(int height, int width, bool must_cover) {
    int const area = height * width;
    uint32_t const all = (UINT32_C(1) << area) - 1;
    // Bit row * width + board column
    uint32_t left_edge = 0;
    for (int row = 0; row < height; ++row) left_edge |= UINT32_C(1) << row * width;
    uint32_t const right_edge = left_edge << (width - 1);
    auto neighbours = [=](uint32_t points) {
        return ((points & ~right_edge) << 1 | (points & ~left_edge) >> 1 | points << width | points >> width) & all;
    };
    uint64_t counts[26] = {};
    #pragma omp parallel for reduction(+: counts)
    for (uint32_t stones = 1; stones <= all; ++stones) {
        uint32_t chain = stones & -stones, before;
        do {
            before = chain;
            chain |= neighbours(chain) & stones;
        } while (chain != before);
        if (chain != stones) continue;
        uint32_t const liberties = neighbours(stones) & ~stones;
        if (must_cover && (stones | liberties) != all) continue;
        ++counts[__builtin_popcount(liberties)];
    }
    int most = 25;
    while (!counts[most]) --most;
    return GroupSearch::BestGroups{most, counts[most]};
}

// The best groups for width 1, 2, ... last_width. added_liberties has the same meaning as
// for GroupSearch
static std::vector<GroupSearch::BestGroups> search(int height, int last_width, bool must_cover, int added_liberties = 0) {
    std::vector<GroupSearch::BestGroups> best;
    GroupSearch narrow(height, 1, LAST_NARROW_WIDTH, added_liberties, must_cover);
    GroupSearch wide(height, LAST_NARROW_WIDTH + 1, WasteLimits::EVERY_WIDTH, added_liberties, must_cover);
    for (int width = 1; width <= last_width; ++width) {
        wide.add_board_column();
        if (width <= LAST_NARROW_WIDTH) narrow.add_board_column();
        best.push_back((width <= LAST_NARROW_WIDTH ? narrow : wide).best_groups(width));
    }
    return best;
}

static bool is_equal(GroupSearch::BestGroups const& a, GroupSearch::BestGroups const& b) {
    return a.liberties == b.liberties && a.count == b.count;
}

/* ========================================================================= */

static void test_against_every_group() {
    for (bool must_cover: {false, true})
        for (int height = 1; height <= 8; ++height) {
            int const last_width = std::min(8, 25 / height);
            auto const best = search(height, last_width, must_cover);
            for (int width = 1; width <= last_width; ++width)
                check(is_equal(best[width - 1], try_every_group(height, width, must_cover)),
                      board_name(height, width, must_cover) + " differs from trying every group");
        }
}

// Calculates the limits of WasteLimits in the most simple way, for every front after every
// point of a board column
class SimpleLimits {
  public:
    typedef std::vector<FrontPoint> Front;

    // highest_waste(width) is for a board that ends there, or -INFINITE if it can't
    SimpleLimits(int height, int last_width, bool must_cover, std::function<int(int)> const& highest_waste) :
        height_{height}, must_cover_{must_cover}
    {
        for (int number = 0; number < 2 * pow3(height); ++number) before_column_.push_back(-INFINITE);
        for (int width = last_width; width > 0; --width) {
            // After the last point: the board ends or continues
            std::vector<int> limits(before_column_);
            for (size_t i = 0; i < limits.size(); ++i) {
                int waste = 0;
                for (FrontPoint point: front(i))
                    waste += point == FrontPoint::STONE ? 1 : point == FrontPoint::LIBERTY ? 0 : must_cover ? INFINITE : 2;
                limits[i] = std::max(limits[i], highest_waste(width) - waste);
            }
            std::vector<std::vector<int>> column(height);
            for (int row = height - 1; row >= 0; --row) {
                column[row] = limits;
                for (size_t i = 0; i < limits.size(); ++i) limits[i] = before_point(row, front(i), i % 2, column[row]);
            }
            before_column_ = limits;
            columns_.insert(columns_.begin(), column);
        }
    }
    // After the point in this row of this board column
    int limit(int board_column, int row, Front const& front, bool is_joined) const {
        return columns_[board_column][row][number(front, is_joined)];
    }
    std::vector<Front> possible_fronts(int newest_row) const {
        std::vector<Front> fronts;
        for (int i = 0; i < pow3(height_); ++i) {
            Front const points = front(2 * i);
            bool is_possible = true;
            for (int row = 1; row < height_; ++row)
                if (row != newest_row + 1 && is_open_next_to_stone(points[row - 1], points[row])) is_possible = false;
            if (is_possible) fronts.push_back(points);
        }
        return fronts;
    }

  private:
    static int pow3(int exponent) { return exponent ? 3 * pow3(exponent - 1) : 1; }
    static int number(Front const& front, bool is_joined) {
        int number = 0;
        for (FrontPoint point: front) number = 3 * number + static_cast<int>(point);
        return 2 * number + is_joined;
    }
    Front front(int number) const {
        Front front(height_);
        number /= 2;
        for (int row = height_ - 1; row >= 0; --row, number /= 3) front[row] = static_cast<FrontPoint>(number % 3);
        return front;
    }
    int before_point(int row, Front const& front, bool is_joined, std::vector<int> const& after) const {
        bool const left_stone = front[row] == FrontPoint::STONE, above_stone = row > 0 && front[row - 1] == FrontPoint::STONE;
        int best = -INFINITE;
        if (!(must_cover_ && front[row] == FrontPoint::OPEN)) {
            Front with_empty(front);
            with_empty[row] = left_stone || above_stone ? FrontPoint::LIBERTY : FrontPoint::OPEN;
            int const waste = (left_stone && above_stone) + 2 * (front[row] == FrontPoint::OPEN);
            best = after[number(with_empty, false)] - waste;
        }
        Front with_stone(front);
        with_stone[row] = FrontPoint::STONE;
        int waste = (row == 0) + (row == height_ - 1) + (front[row] == FrontPoint::LIBERTY);
        if (row > 0) {
            waste += front[row - 1] == FrontPoint::LIBERTY;
            if (front[row - 1] == FrontPoint::OPEN) with_stone[row - 1] = FrontPoint::LIBERTY;
        }
        if (left_stone && above_stone) waste += is_joined ? 2 : -1;
        else if (!left_stone && !above_stone) ++waste;
        bool const joins = left_stone && row + 1 < height_ && front[row + 1] == FrontPoint::STONE;
        return std::max(best, after[number(with_stone, joins)] - waste);
    }

    int const height_;
    bool const must_cover_;
    // Index is the board column, then the row of the newest point
    std::vector<std::vector<std::vector<int>>> columns_;
    std::vector<int> before_column_;
};

// Compares all limits of these board columns
static bool has_limits(WasteLimits const& limits, SimpleLimits const& simple_limits, int height, int nr_board_columns) {
    bool is_right = true;
    // All impossible limits are equal
    auto is_same = [](int a, int b) { return a == b || (a < -INFINITE / 2 && b < -INFINITE / 2); };
    for (int x = 0; x < nr_board_columns; ++x)
        for (int i = 0; i < limits.nr_stretches(); ++i) {
            WasteLimits::Stretch const& stretch = limits.stretch(i);
            std::vector<int8_t> calculated(stretch.size() * WasteLimits::NR_LANES);
            for (int nr_known = 1; nr_known <= stretch.nr_rows(); ++nr_known) {
                int const row = stretch.first_row() + nr_known - 1;
                // For fronts with the same surroundings the limits are calculated only once
                std::map<size_t, std::vector<SimpleLimits::Front>> by_surroundings;
                for (auto const& front: simple_limits.possible_fronts(row))
                    by_surroundings[limits.surroundings(i, [&](int j) { return front[j]; }).normal_place].push_back(front);
                for (auto const& entry: by_surroundings) {
                    auto const surroundings = limits.surroundings(i, [&](int j) { return entry.second[0][j]; });
                    limits.calculate(x, i, std::vector<WasteLimits::Surroundings>(WasteLimits::NR_LANES, surroundings), calculated.data());
                    for (auto const& front: entry.second)
                        for (bool is_joined: {false, true}) {
                            if (is_joined && !(row + 1 < height && front[row] == FrontPoint::STONE && front[row + 1] == FrontPoint::STONE)) continue;
                            TablePlaces const& places = is_joined ? stretch.joined(nr_known) : stretch.normal(nr_known);
                            size_t place = places.start();
                            for (int j = stretch.first_window_row(); j < stretch.end_row(); ++j)
                                place += places.term(j - stretch.first_window_row(), front[j]);
                            int const limit = WasteLimits::real_limit(calculated[place * WasteLimits::NR_LANES + row % WasteLimits::NR_LANES],
                                                                      limits.reference_waste(x));
                            is_right &= is_same(limit, simple_limits.limit(x, row, front, is_joined));
                        }
                }
            }
        }
    return is_right;
}

static void test_limits() {
    for (bool must_cover: {false, true})
        for (int height = 2; height <= 6; ++height)
            for (int most_rows = 1; most_rows <= height; ++most_rows) {
                std::string const name = "The limits for height " + std::to_string(height) + (must_cover ? " covered" : "") +
                    " with stretches of " + std::to_string(most_rows) + " rows";
                WasteLimits const narrow(height, 1, LAST_NARROW_WIDTH, 0, must_cover, most_rows);
                SimpleLimits const simple_narrow(height, LAST_NARROW_WIDTH, must_cover, [&](int width) {
                    return waste_of_liberties(height, width, formula_liberties(height, width));
                });
                check(has_limits(narrow, simple_narrow, height, LAST_NARROW_WIDTH), name + " are wrong for narrow boards");
                WasteLimits const wide(height, LAST_NARROW_WIDTH + 1, WasteLimits::EVERY_WIDTH, 0, must_cover, most_rows);
                // Wide enough to have the same limits at the left as every wider board
                SimpleLimits const simple_wide(height, 24, must_cover, [&](int width) { return wide.reference_waste(width); });
                check(has_limits(wide, simple_wide, height, 6), name + " are wrong");
            }
}

static void test_larger_boards() {
    int const MOST = 13;
    for (bool must_cover: {false, true}) {
        std::vector<std::vector<GroupSearch::BestGroups>> best;
        for (int height = 1; height <= MOST; ++height) {
            best.push_back(search(height, MOST, must_cover));
            for (int width = 1; width <= MOST; ++width)
                check(best.back()[width - 1].liberties == formula_liberties(height, width),
                      board_name(height, width, must_cover) + " differs from the formula");
        }
        for (int height = 1; height <= MOST; ++height)
            for (int width = 1; width < height; ++width)
                check(is_equal(best[height - 1][width - 1], best[width - 1][height - 1]),
                      board_name(height, width, must_cover) + " changes if the board is turned");
        // If groups with 2 liberties less than the formula are also wanted, the limits are
        // higher and fewer columns are dropped
        for (int height = 1; height <= 11; ++height) {
            auto const with_higher_limits = search(height, MOST, must_cover, -2);
            for (int width = 1; width <= MOST; ++width)
                check(is_equal(best[height - 1][width - 1], with_higher_limits[width - 1]),
                      board_name(height, width, must_cover) + " changes if the limits are higher");
        }
    }
}

// Only for one size, because high limits make the search slow on large boards
static void test_higher_limits_on_a_large_board() {
    int const SIZE = 14;
    for (bool must_cover: {false, true})
        check(is_equal(search(SIZE, SIZE, must_cover).back(), search(SIZE, SIZE, must_cover, -1).back()),
              board_name(SIZE, SIZE, must_cover) + " changes if the limits are higher");
}

// Stops the search as soon as the columns repeat, and compares the rule that follows from
// that with the formula, also for much wider boards
static void test_general_rule() {
    int const LAST_WIDTH = 60;
    for (bool must_cover: {false, true})
        for (int height = 1; height <= 13; ++height) {
            std::vector<int> most_liberties;
            for (auto const& best: search(height, LAST_NARROW_WIDTH, must_cover)) most_liberties.push_back(best.liberties);
            GroupSearch wide(height, LAST_NARROW_WIDTH + 1, WasteLimits::EVERY_WIDTH, 0, must_cover);
            int earlier_width = 0;
            while (earlier_width <= LAST_NARROW_WIDTH && wide.width() < LAST_WIDTH) {
                wide.add_board_column();
                earlier_width = wide.earlier_width_with_same_columns();
                if (wide.width() > LAST_NARROW_WIDTH) most_liberties.push_back(wide.best_groups(wide.width()).liberties);
            }
            std::string const name = "Height " + std::to_string(height) + (must_cover ? " covered" : "");
            check(earlier_width > LAST_NARROW_WIDTH, name + " has no general rule");
            if (earlier_width <= LAST_NARROW_WIDTH) continue;
            GeneralRule const rule(most_liberties, earlier_width);
            for (int width = rule.first_width(); width <= LAST_WIDTH; ++width)
                check(rule.liberties(width) == formula_liberties(height, width),
                      name + " has a general rule that differs from the formula for width " + std::to_string(width));
        }
}

// The recurrences and adding counts must give the numbers that the search finds on wide
// boards, also after starting to repeat at any of the 3 remainders after division of the
// width by 3
static void test_recurrences() {
    for (bool must_cover: {false, true})
        for (int height = 1; height <= 11; ++height) {
            std::string const name = "Height " + std::to_string(height) + (must_cover ? " covered" : "");
            // Wide enough to use every recurrence a few times
            int const last_width = height < 8 ? 60 : height == 8 ? 70 : height == 11 ? 98 : 80;
            std::vector<BigNumber> counts;
            for (auto const& best: search(height, last_width, must_cover)) counts.push_back(to_big_number(best.count));
            for (int nr_more = 0; nr_more < 3; ++nr_more) {
                GroupSearch wide(height, LAST_NARROW_WIDTH + 1, WasteLimits::EVERY_WIDTH, 0, must_cover);
                do wide.add_board_column(); while (wide.earlier_width_with_same_columns() <= LAST_NARROW_WIDTH);
                for (int i = 0; i < nr_more; ++i) wide.add_board_column();
                ColumnSteps const steps = wide.add_repeating_board_columns();
                CountRecurrences const recurrences(steps, std::vector<BigNumber>(counts.begin(), counts.begin() + steps.width));
                check(recurrences.counts(1, last_width) == counts, name + " has recurrences that give a wrong number of groups");
                check(counts_by_adding(steps, steps.width, last_width) ==
                      std::vector<BigNumber>(counts.begin() + steps.width - 1, counts.end()),
                      name + " gets a wrong number of groups by adding counts");
                int nr_compared = 0;
                std::vector<bool> has_rule(last_width + 1, false);
                for (CountRule const& rule: recurrences.rules()) {
                    std::vector<BigNumber> series(rule.start);
                    extend_series(rule.polynomial, series, last_width);
                    for (int i = 0; rule.first_width + i * rule.step <= last_width; ++i) {
                        int const width = rule.first_width + i * rule.step;
                        has_rule[width] = true;
                        check(series[i] == counts[width - 1],
                              name + " has a recurrence with a wrong number of groups for width " + std::to_string(width));
                        nr_compared += i >= static_cast<int>(rule.start.size());
                    }
                    // Starting a step earlier must not be possible
                    int const earlier = rule.first_width - rule.step;
                    if (earlier < 1) continue;
                    series.assign(1, counts[earlier - 1]);
                    series.insert(series.end(), rule.start.begin(), rule.start.end());
                    check(recurrence_error(rule.polynomial, series, 0) != 0, name + " has a recurrence that starts too late");
                }
                check(nr_compared >= 20, name + " has too few widths to test the recurrence");
                check(has_rule[last_width] && has_rule[last_width - 1] && has_rule[last_width - 2], name + " has widths without recurrence");
            }
        }
}

static void test_big_numbers() {
    std::mt19937_64 random(1);
    auto big = [](__int128 number) {
        return BigNumber(std::vector<uint64_t>{static_cast<uint64_t>(number), static_cast<uint64_t>(number >> 64)});
    };
    for (int i = 0; i < 100000; ++i) {
        // Many sizes, with both signs
        int64_t const a = static_cast<int64_t>(random()) >> random() % 64, b = static_cast<int64_t>(random()) >> random() % 64;
        __int128 const product = static_cast<__int128>(a) * b;
        uint64_t const divisor = (random() >> 1 >> random() % 62) + 1;
        bool const is_right = BigNumber(a) + b == big(static_cast<__int128>(a) + b) && BigNumber(a) - b == big(static_cast<__int128>(a) - b) &&
            BigNumber(a) * b == big(product) && BigNumber(a).to_string() == std::to_string(a) &&
            big(product).modulo(divisor) == static_cast<uint64_t>((product % divisor + divisor) % divisor) &&
            big(product).to_string() == (product < 0 ? "-" : "") + to_string(static_cast<GroupCount>(product < 0 ? -product : product)) &&
            (big(product) * big(product) - 1) == (big(product) + 1) * (big(product) - 1);
        check(is_right, "Calculating with " + std::to_string(a) + " and " + std::to_string(b) + " is wrong");
        if (!is_right) return;
    }
    BigNumber power(1);
    for (int i = 0; i <= 100; ++i, power = power * 10)
        check(power.to_string() == "1" + std::string(i, '0') && (-power).to_string() == "-" + power.to_string(),
              "10 to the power " + std::to_string(i) + " has wrong digits");
}

// On a board of height 1 the best groups are series of width - 2 or fewer stones that
// don't touch the edges
static void test_height_1() {
    auto const best = search(1, 300, false);
    for (int width = 3; width <= 300; ++width)
        check(is_equal(best[width - 1], GroupSearch::BestGroups{2, static_cast<GroupCount>((width - 2) * (width - 1) / 2)}),
              board_name(1, width, false) + " has a wrong number of groups");
}

// The waste of these boards is much higher than the height
static void test_very_wide_boards() {
    int const WIDTH = 30000;
    for (int height: {1, 2, 4}) {
        GroupSearch search(height, LAST_NARROW_WIDTH + 1, WasteLimits::EVERY_WIDTH, 0, false);
        while (search.width() < WIDTH) search.add_board_column();
        check(search.best_groups(WIDTH).liberties == formula_liberties(height, WIDTH),
              board_name(height, WIDTH, false) + " differs from the formula");
    }
}

// Every best group must be found, and about equally often
static void test_random_groups() {
    int const PER_GROUP = 100;
    std::mt19937_64 random(1);
    struct Board { int height, width; };
    for (Board board: {Board{4, 2}, Board{4, 4}, Board{4, 6}, Board{5, 5}, Board{6, 6}}) {
        int const height = board.height, width = board.width;
        bool const is_narrow = width < 4;
        GroupSearch search(height, is_narrow ? 1 : 4, is_narrow ? width : WasteLimits::EVERY_WIDTH, 0, false, true);
        while (search.width() < width) search.add_board_column();
        auto const best = search.best_groups(width);
        int const nr_groups = static_cast<int>(best.count);
        std::map<Stones, int> found;
        for (int i = 0; i < nr_groups * PER_GROUP; ++i) ++found[search.random_best_group(width, random)];
        std::string const name = board_name(height, width, false);
        check(static_cast<int>(found.size()) == nr_groups, name + " does not find every best group");
        for (auto const& group: found) {
            check(find_chains(group.first, height).size() == 1 && count_liberties(group.first, height) == best.liberties,
                  name + " finds something that is not a best group");
            // 7 times the standard deviation
            check(std::abs(group.second - PER_GROUP) < 7 * 10, name + " prefers some groups");
        }
    }
}

// Too many best groups to find all of them
static void test_random_groups_on_larger_boards() {
    std::mt19937_64 random(1);
    for (bool must_cover: {false, true})
        for (int height = 7; height <= 14; ++height) {
            int const width = height;
            GroupSearch search(height, 4, WasteLimits::EVERY_WIDTH, 0, must_cover, true);
            // More board columns than the width must not matter
            while (search.width() < width + height % 3) search.add_board_column();
            for (int i = 0; i < 20; ++i) {
                Stones const stones = search.random_best_group(width, random);
                int const nr_liberties = count_liberties(stones, height);
                int nr_stones = 0;
                for (Rows column: stones) nr_stones += count_rows(column);
                check(find_chains(stones, height).size() == 1 && nr_liberties == formula_liberties(height, height) &&
                      (!must_cover || nr_stones + nr_liberties == height * height),
                      board_name(height, height, must_cover) + " finds something that is not a best group");
            }
        }
}

int main() {
    test_limits();
    test_against_every_group();
    test_larger_boards();
    test_higher_limits_on_a_large_board();
    test_general_rule();
    test_big_numbers();
    test_recurrences();
    test_height_1();
    test_very_wide_boards();
    test_random_groups();
    test_random_groups_on_larger_boards();
    if (nr_failed) printf("%d tests failed\n", nr_failed);
    else printf("Counting and finding the best groups: all tests passed\n");
    return nr_failed ? 1 : 0;
}
