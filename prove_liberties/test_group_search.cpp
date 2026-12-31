// Tests the search for the groups with the most liberties: on small boards against
// trying every group, and on larger ones by calculating the same number in several ways

#include <cstdint>
#include <cstdio>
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

// On a board of height 1 the best groups are series of width - 2 or fewer stones that
// don't touch the edges
static void test_height_1() {
    auto const best = search(1, 300, false);
    for (int width = 3; width <= 300; ++width)
        check(is_equal(best[width - 1], GroupSearch::BestGroups{2, static_cast<GroupCount>((width - 2) * (width - 1) / 2)}),
              board_name(1, width, false) + " has a wrong number of groups");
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
    test_against_every_group();
    test_larger_boards();
    test_higher_limits_on_a_large_board();
    test_general_rule();
    test_height_1();
    test_random_groups();
    test_random_groups_on_larger_boards();
    if (nr_failed) printf("%d tests failed\n", nr_failed);
    else printf("Counting and finding the best groups: all tests passed\n");
    return nr_failed ? 1 : 0;
}
