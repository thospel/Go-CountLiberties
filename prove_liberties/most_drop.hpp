// How much the relative waste can drop in the middle of a board: the constant C.
// See "How much the relative waste can drop" in README.md

#ifndef MOST_DROP_HPP
#define MOST_DROP_HPP

#include <algorithm>
#include <array>
#include <climits>
#include <cstdint>
#include <cstdio>
#include <random>
#include <stdexcept>
#include <vector>

#include <omp.h>
#include <parallel/algorithm>

#include "board_rules.hpp"
#include "look_ahead.hpp"
#include "lowest_sum.hpp"

// Packed is an unsigned integer that is big enough for a front
template <class Packed>
class MostDrop {
  public:
    static bool fits(int height) {
        // Base 3 needs less than 1.6 bits per row, rounded up to complete digits
        // of PackedRows
        return height * 1585 / 1000 + 1 + 1 + SUM_BITS <= int{sizeof(Packed) * CHAR_BIT};
    }
    // Every front that shows a higher drop than expected will be found
    MostDrop(int height, int expected, bool is_quiet);
    // The highest drop that was found. Not more than expected proves that it is
    // never more than expected
    int run();

  private:
    // Of a number of adjacent board columns
    struct Front {
        Rows stones, open;
        bool is_joined;
        // Waste minus board columns, plus the change of the number of chains
        int sum;
    };
    typedef std::vector<Packed> Fronts;
    // Lowest sum of the first board column, if the point at the left of the newest
    // one is a LIBERTY, OPEN or a STONE
    typedef std::array<int, 3> SumByLeft;
    struct TopRows {
        Rows stones, open;
        SumByLeft sums;
    };

    static int const SUM_BITS = 7, SUM_OF_ZERO = 40, IMPOSSIBLE = 1000;
    // Board columns that are looked ahead, and strips for that. For the first
    // board column more strips are used, so some are complete early
    static int const NR_AHEAD = 5, NR_STRIPS = 2;
    // The first board column is divided in jobs that share all but these rows
    static int const NR_JOB_ROWS = 17;
    // Rows that are converted to base 3 at once, and 3 to that power
    static int const DIGIT_ROWS = 10, NR_DIGITS = 59049;
    static Rows const DIGIT_MASK = (1 << DIGIT_ROWS) - 1;

    Packed pack(Front const& front) const;
    Front unpack(Packed packed) const;
    Packed upside_down(Packed packed) const {
        Front front = unpack(packed);
        front.stones = upside_down_rows(front.stones, height_);
        front.open   = upside_down_rows(front.open,   height_);
        return pack(front);
    }
    static bool is_same_front(Packed a, Packed b) { return a >> SUM_BITS == b >> SUM_BITS; }
    // Keeps the lowest sum for each front
    static void keep_lowest(Fronts& fronts) {
        std::sort(fronts.begin(), fronts.end());
        fronts.erase(std::unique(fronts.begin(), fronts.end(), is_same_front), fronts.end());
    }
    static void keep_lowest_parallel(Fronts& fronts) {
        __gnu_parallel::sort(fronts.begin(), fronts.end(), __gnu_parallel::balanced_quicksort_tag());
        fronts.erase(std::unique(fronts.begin(), fronts.end(), is_same_front), fronts.end());
    }

    // The drop that a front shows after a complete board column
    static int drop(Front const& front) { return count_runs(front.stones) - 1 - front.sum; }
    // Can the sum that is reached at the end of the board columns ahead matter?
    // sum_after(board columns after this one) gives the lowest one minus series
    template <class SumAfter>
    bool can_matter(int nr_ahead, SumAfter const& sum_after) const {
        for (int nr_more = 0; nr_more < nr_ahead; ++nr_more) {
            int const sum = sum_after(nr_more);
            // Shows a higher drop than expected
            if (sum < -1 - expected_) return true;
            if (sum > -2) return false;
        }
        return true;
    }
    template <class Function>
    void add_row(Packed packed, int row, Function const& f) const;
    void add_upside_down(Fronts& fronts) const;
    // After a complete board column. Of a front and its upside down version the
    // lowest one is stored
    void finish_board_column(Fronts& fronts) const;
    // By one thread
    void add_board_column(Fronts& fronts, bool adds_upside_down) const;
    void add_board_column_parallel(Fronts& fronts) const;

    // Everything is possible at the left of the first board column. Adds the rows
    // from this row until end_row, and calls f(TopRows) for each result
    template <class Function>
    void add_first_rows(TopRows const& top, int row, int end_row, Function const& f) const;
    // Can fronts with these rows at the top matter?
    bool can_top_matter(Rows stones, Rows open, int nr_rows, int sum) const;
    // The fronts after 2 board columns
    Fronts first_two_board_columns();
    void look_at_drops(Fronts const& fronts);

    int const height_, expected_;
    bool const is_quiet_;
    int highest_ = 0;
    std::vector<uint32_t> powers_of_rows_;
    std::vector<uint16_t> stones_of_digit_, open_of_digit_;
    LowestSum const ahead_, ahead_small_strips_;
    // Index is board columns after this one, then the strip. The lowest sum of all
    // strips below that one
    std::vector<std::vector<int>> lowest_below_;
};

template <class Packed>
MostDrop<Packed>::MostDrop(int height, int expected, bool is_quiet) :
    height_{height},
    expected_{expected},
    is_quiet_{is_quiet},
    powers_of_rows_(1 << DIGIT_ROWS, 0),
    stones_of_digit_(NR_DIGITS),
    open_of_digit_(NR_DIGITS),
    ahead_{height, NR_AHEAD, NR_STRIPS, true},
    ahead_small_strips_{height, NR_AHEAD, std::max(2, height / 4), true}
{
    if (!fits(height)) throw std::out_of_range("A front does not fit in the available bits");
    for (int rows = 1; rows <= static_cast<int>(DIGIT_MASK); ++rows) {
        int power = 1;
        for (int row = __builtin_ctz(rows); row > 0; --row) power *= 3;
        powers_of_rows_[rows] = powers_of_rows_[rows & (rows - 1)] + power;
    }
    for (int stones = 0; stones <= static_cast<int>(DIGIT_MASK); ++stones)
        for (int open = 0; open <= static_cast<int>(DIGIT_MASK); ++open) {
            if (stones & open) continue;
            int const digit = 2 * powers_of_rows_[stones] + powers_of_rows_[open];
            stones_of_digit_[digit] = stones;
            open_of_digit_[digit] = open;
        }
    int const nr_strips = ahead_small_strips_.nr_strips();
    for (int nr_more = 0; nr_more + 1 < NR_AHEAD; ++nr_more) {
        std::vector<int> lowest(nr_strips, 0);
        for (int strip = nr_strips - 1; strip > 0; --strip)
            lowest[strip-1] = lowest[strip] + ahead_small_strips_.lowest_of_strip(strip, nr_more + 1);
        lowest_below_.push_back(lowest);
    }
}

// From high to low: base 3 number of the rows (2 for a stone, 1 for an open
// point), is_joined, sum
template <class Packed>
Packed MostDrop<Packed>::pack(Front const& front) const {
    int const sum = front.sum + SUM_OF_ZERO;
    if (sum < 0 || sum >> SUM_BITS)
        throw std::overflow_error("Sum " + std::to_string(front.sum) + " of a front does not fit");
    Packed number = 0;
    for (int shift = (height_ - 1) / DIGIT_ROWS * DIGIT_ROWS; shift >= 0; shift -= DIGIT_ROWS)
        number = number * NR_DIGITS + 2 * powers_of_rows_[front.stones >> shift & DIGIT_MASK] +
            powers_of_rows_[front.open >> shift & DIGIT_MASK];
    return (number << 1 | static_cast<Packed>(front.is_joined)) << SUM_BITS | static_cast<Packed>(sum);
}

template <class Packed>
auto MostDrop<Packed>::unpack(Packed packed) const -> Front {
    Front front{0, 0, (packed >> SUM_BITS & 1) != 0,
                static_cast<int>(packed & ((1 << SUM_BITS) - 1)) - SUM_OF_ZERO};
    Packed number = packed >> (SUM_BITS + 1);
    for (int shift = 0; shift < height_; shift += DIGIT_ROWS, number /= NR_DIGITS) {
        int const digit = static_cast<int>(number % NR_DIGITS);
        front.stones |= static_cast<Rows>(stones_of_digit_[digit]) << shift;
        front.open   |= static_cast<Rows>(open_of_digit_[digit])   << shift;
    }
    return front;
}

template <class Packed>
template <class Function>
inline void MostDrop<Packed>::add_row(Packed packed, int row, Function const& f) const {
    Front const front = unpack(packed);
    Point const left  = front.stones >> row & 1 ? STONE : front.open >> row & 1 ? OPEN : LIBERTY;
    Point const above = !row ? OUTSIDE_BOARD :
        front.stones >> (row - 1) & 1 ? STONE : front.open >> (row - 1) & 1 ? OPEN : LIBERTY;
    bool const has_stone_below_left = row + 1 < height_ && (front.stones >> (row + 1) & 1);
    Rows const here = static_cast<Rows>(1) << row;
    auto add = [&](Front const& result) {
        if (can_matter(NR_AHEAD, [&](int nr_more) {
            return result.sum - (nr_more + 1) + ahead_.until_end(result.stones, result.open, result.is_joined, row, nr_more);
        })) f(pack(result));
    };
    add_point_in_strip(height_, row, left, above, has_stone_below_left, front.is_joined,
                       [&](int waste, int new_chains, Point new_point) {
        // If the new stone may join 2 chains, a loop is never better
        if (new_point == STONE && left == STONE && above == STONE && !new_chains && !front.is_joined) return;
        Front result{front.stones & ~here, front.open & ~here, false, front.sum + waste + new_chains};
        if (new_point == OPEN) result.open |= here;
        if (new_point == STONE) {
            result.stones |= here;
            result.open &= ~(here >> 1);
            result.is_joined = left == STONE && has_stone_below_left;
        }
        add(result);
    });
}

template <class Packed>
void MostDrop<Packed>::add_upside_down(Fronts& fronts) const {
    size_t const nr_fronts = fronts.size();
    for (size_t i = 0; i < nr_fronts; ++i) {
        Packed const turned = upside_down(fronts[i]);
        if (turned != fronts[i]) fronts.push_back(turned);
    }
}

template <class Packed>
void MostDrop<Packed>::finish_board_column(Fronts& fronts) const {
    size_t nr_kept = 0;
    for (Packed packed: fronts) {
        Front front = unpack(packed);
        --front.sum;
        // Every front in the middle of a group has a stone
        if (!front.stones) continue;
        Packed const finished = pack(front);
        fronts[nr_kept++] = std::min(finished, upside_down(finished));
    }
    fronts.resize(nr_kept);
}

template <class Packed>
void MostDrop<Packed>::add_board_column(Fronts& fronts, bool adds_upside_down) const {
    if (adds_upside_down) add_upside_down(fronts);
    Fronts next;
    for (int row = 0; row < height_; ++row) {
        next.clear();
        for (Packed packed: fronts) add_row(packed, row, [&](Packed result) { next.push_back(result); });
        keep_lowest(next);
        fronts.swap(next);
    }
    finish_board_column(fronts);
    keep_lowest(fronts);
}

template <class Packed>
void MostDrop<Packed>::add_board_column_parallel(Fronts& fronts) const {
    add_upside_down(fronts);
    for (int row = 0; row < height_; ++row) {
        std::vector<Fronts> made(omp_get_max_threads());
        #pragma omp parallel for schedule(dynamic, 512)
        for (size_t i = 0; i < fronts.size(); ++i)
            add_row(fronts[i], row, [&](Packed result) { made[omp_get_thread_num()].push_back(result); });
        fronts.clear();
        for (auto& by_thread: made) {
            fronts.insert(fronts.end(), by_thread.begin(), by_thread.end());
            Fronts().swap(by_thread);
        }
        keep_lowest_parallel(fronts);
    }
    finish_board_column(fronts);
    keep_lowest_parallel(fronts);
}

template <class Packed>
bool MostDrop<Packed>::can_top_matter(Rows stones, Rows open, int nr_rows, int sum) const {
    int last = 0;
    while (last < ahead_small_strips_.nr_strips() && ahead_small_strips_.end_row(last) != nr_rows) ++last;
    // Only looks if some strips are complete. The full front is tested elsewhere
    if (last == ahead_small_strips_.nr_strips() || nr_rows == height_) return true;
    Rows const last_row = static_cast<Rows>(1) << (nr_rows - 1);
    return can_matter(NR_AHEAD - 1, [&](int nr_more) {
        int lowest = sum - (nr_more + 1) + lowest_below_[nr_more][last];
        for (int strip = 0; strip <= last; ++strip) {
            int of_strip = ahead_small_strips_.of_strip(strip, stones, open, nr_more + 1);
            // The point below can still make a liberty of an open point
            if (strip == last && (open & last_row))
                of_strip = std::min(of_strip, ahead_small_strips_.of_strip(strip, stones, open & ~last_row, nr_more + 1));
            lowest += of_strip;
        }
        return lowest;
    });
}

template <class Packed>
template <class Function>
void MostDrop<Packed>::add_first_rows(TopRows const& top, int row, int end_row, Function const& f) const {
    SumByLeft const& sums = top.sums;
    int const lowest = std::min({sums[LIBERTY], sums[OPEN], sums[STONE]});
    if (row && !can_top_matter(top.stones, top.open, row, lowest - 1)) return;
    if (row == end_row) {
        f(top);
        return;
    }
    Rows const here = static_cast<Rows>(1) << row, above_row = here >> 1;
    bool const above_stone = top.stones & above_row, above_open = top.open & above_row;
    bool const above_liberty = row && !above_stone && !above_open;
    bool const is_edge = row == 0 || row == height_ - 1;
    // The lowest sum if the point at the left is this one. At the left an open point
    // is never directly above or below a stone
    auto sum_if_left = [&](int left) {
        int best = IMPOSSIBLE;
        for (int above_left: { LIBERTY, OPEN, STONE })
            if (above_left + left != OPEN + STONE || above_left == left) best = std::min(best, sums[above_left]);
        return best;
    };
    auto add = [](int sum, int added) { return sum >= IMPOSSIBLE ? IMPOSSIBLE : sum + added; };

    // An empty point
    if (!(row == 1 && above_stone)) {
        SumByLeft const next{{ sum_if_left(LIBERTY), add(sum_if_left(OPEN), 2), add(sum_if_left(STONE), above_stone) }};
        if (above_stone)
            add_first_rows(TopRows{top.stones, top.open, next}, row + 1, end_row, f);
        else {
            add_first_rows(TopRows{top.stones, top.open | here, {{ next[LIBERTY], next[OPEN], IMPOSSIBLE }}}, row + 1, end_row, f);
            add_first_rows(TopRows{top.stones, top.open, {{ IMPOSSIBLE, IMPOSSIBLE, next[STONE] }}}, row + 1, end_row, f);
        }
    }

    // A stone
    if ((row == height_ - 1 && !above_stone) || (row == 1 && above_liberty)) return;
    int const waste = is_edge + above_liberty;
    int const starts_chain = !above_stone;
    // With stones at the left and above: a loop if there is a stone above the left
    // one too, otherwise it may join 2 chains
    int const if_left_stone = !above_stone ? sum_if_left(STONE) :
        std::min(add(sums[STONE], 2), add(std::min(sums[LIBERTY], int{IMPOSSIBLE}), -1));
    SumByLeft next{{ add(sum_if_left(LIBERTY), waste + 1 + starts_chain), add(sum_if_left(OPEN), waste + starts_chain),
                     add(if_left_stone, waste) }};
    if (is_edge) next[LIBERTY] = next[STONE] = IMPOSSIBLE;
    if (std::min({next[LIBERTY], next[OPEN], next[STONE]}) < IMPOSSIBLE)
        add_first_rows(TopRows{top.stones | here, top.open & ~above_row, next}, row + 1, end_row, f);
}

template <class Packed>
auto MostDrop<Packed>::first_two_board_columns() -> Fronts {
    int const nr_top_rows = std::max(1, height_ - NR_JOB_ROWS);
    std::vector<TopRows> jobs;
    add_first_rows(TopRows{0, 0, {{ 0, IMPOSSIBLE, IMPOSSIBLE }}}, 0, nr_top_rows, [&](TopRows const& top) { jobs.push_back(top); });
    // Jobs that need much time follow each other
    std::shuffle(jobs.begin(), jobs.end(), std::mt19937(1));

    Fronts fronts;
    size_t nr_done = 0;
    double const start = seconds();
    double next_message = start + 60;
    #pragma omp parallel
    {
        Fronts by_thread;
        size_t many = 1000000;
        #pragma omp for schedule(dynamic, 1)
        for (size_t i = 0; i < jobs.size(); ++i) {
            Fronts from_job;
            int highest = 0;
            add_first_rows(jobs[i], nr_top_rows, height_, [&](TopRows const& all) {
                int const lowest = std::min({all.sums[LIBERTY], all.sums[OPEN], all.sums[STONE]});
                if (!all.stones || lowest >= IMPOSSIBLE) return;
                Front const front{all.stones, all.open, false, lowest - 1};
                if (drop(front) < 1) return;
                highest = std::max(highest, drop(front));
                if (!can_matter(NR_AHEAD - 1, [&](int nr_more) {
                    return front.sum - (nr_more + 1) + ahead_.from_complete(front.stones, front.open, nr_more + 1);
                })) return;
                // Every front is made here, so also the upside down version. That
                // way the fronts of a job have the same rows at the bottom, and stay
                // different from those of other jobs as long as possible
                from_job.push_back(upside_down(pack(front)));
            });
            keep_lowest(from_job);
            if (!from_job.empty()) add_board_column(from_job, false);
            by_thread.insert(by_thread.end(), from_job.begin(), from_job.end());
            if (by_thread.size() > many) {
                keep_lowest(by_thread);
                many = std::max(many, 2 * by_thread.size());
            }
            #pragma omp critical
            {
                highest_ = std::max(highest_, highest);
                ++nr_done;
                if (!is_quiet_ && seconds() > next_message) {
                    printf(" drop of the waste, board columns 1 and 2: %.0f%% done (%.0f s, %.0f MB)\n",
                           100. * nr_done / jobs.size(), seconds() - start, peak_megabytes());
                    fflush(stdout);
                    next_message = seconds() + 60;
                }
            }
        }
        keep_lowest(by_thread);
        #pragma omp critical
        {
            fronts.insert(fronts.end(), by_thread.begin(), by_thread.end());
            Fronts().swap(by_thread);
            keep_lowest(fronts);
        }
    }
    return fronts;
}

template <class Packed>
void MostDrop<Packed>::look_at_drops(Fronts const& fronts) {
    for (Packed packed: fronts) highest_ = std::max(highest_, drop(unpack(packed)));
}

template <class Packed>
int MostDrop<Packed>::run() {
    // Enough to notice that they repeat
    size_t const NR_REMEMBERED = 4;
    std::vector<Fronts> before;
    Fronts fronts = first_two_board_columns();
    look_at_drops(fronts);
    // No repeat is possible without fronts, but then nothing follows either
    while (!fronts.empty() && std::find(before.begin(), before.end(), fronts) == before.end()) {
        before.push_back(fronts);
        if (before.size() > NR_REMEMBERED) before.erase(before.begin());
        add_board_column_parallel(fronts);
        look_at_drops(fronts);
    }
    return highest_;
}

// The relative waste never drops more than this in the middle of a board
inline int find_most_drop(int height, bool is_quiet) {
    // This is right at every height that was tried. If it isn't the number that is
    // found is still right, but it takes longer
    int expected = height / 3 + 1;
    while (true) {
        int const found = MostDrop<uint64_t>::fits(height) ?
            MostDrop<uint64_t>(height, expected, is_quiet).run() :
            MostDrop<unsigned __int128>(height, expected, is_quiet).run();
        if (found <= expected) return expected;
        expected = found;
    }
}

#endif /* MOST_DROP_HPP */
