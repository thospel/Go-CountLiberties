// What the searches for all heights have in common: fronts, and the rules for adding
// a point to them

#ifndef BOARD_RULES_HPP
#define BOARD_RULES_HPP

#include <algorithm>
#include <chrono>
#include <cstddef>
#include <cstdint>
#include <cstdio>
#include <string>
#include <vector>

#include <omp.h>
#include <sys/resource.h>
#include <unistd.h>

// One bit per row. Bit 0 is the top row
typedef uint64_t Rows;

// More than the waste of any board: by lemma 1 in README.md that is at most 2 for each
// point plus 2, and the widest board for --count has 24 rows of 1,000,000 points. The sum
// of this number for each of 24 rows still fits in an int
int const INFINITE = 50000000;

inline int count_rows(Rows rows) { return __builtin_popcountll(rows); }
// Number of series of stones directly below each other
inline int count_runs(Rows stones) { return count_rows(stones & ~(stones << 1)); }
inline int bits_needed(unsigned highest) { return 32 - __builtin_clz(highest); }

// The widths that the user asks for, from the first one to the last one
struct WidthRange {
    int first = 0, last = 0;

    WidthRange() {}
    WidthRange(int first_width, int last_width) : first{first_width}, last{last_width} {}
    bool is_given() const { return last > 0; }
    bool has(int width) const { return first <= width && width <= last; }
};

inline double seconds() {
    return std::chrono::duration<double>
        (std::chrono::steady_clock::now().time_since_epoch()).count();
}

// Processor time of all threads together
inline double user_seconds() {
    rusage usage;
    getrusage(RUSAGE_SELF, &usage);
    return usage.ru_utime.tv_sec + usage.ru_utime.tv_usec / 1e6;
}

// Average processor time of a thread and real time, since the times when seconds() and
// user_seconds() were start and start_user
inline std::string used_time(double start, double start_user) {
    char text[100];
    int const nr_threads = omp_get_max_threads();
    snprintf(text, sizeof text, "%d * %.1fs user, %.1fs real",
             nr_threads, (user_seconds() - start_user) / nr_threads, seconds() - start);
    return text;
}

inline double peak_megabytes() {
    rusage usage;
    getrusage(RUSAGE_SELF, &usage);
    return usage.ru_maxrss / 1024.;
}

// Time since start and memory, with the same length on every line of output
inline std::string time_and_memory(double start) {
    char text[100];
    snprintf(text, sizeof text, "(%8.2f s, %6.0f MB)", seconds() - start, peak_megabytes());
    return text;
}

// With spaces in front, so that text after numbers with up to nr_digits digits lines up
inline std::string aligned(long number, int nr_digits = 2) {
    std::string const text = std::to_string(number);
    int const nr_spaces = nr_digits - static_cast<int>(text.size());
    return std::string(std::max(nr_spaces, 0), ' ') + text;
}

// The last known point of every row, and the waste up to there
struct Column {
    // Rows with a stone
    Rows stones;
    // Rows with an empty point that touches no stone so far
    Rows open;
    int  nr_chains;
    // The newest point is certainly connected to the front point below it, which
    // is still in the previous board column
    bool is_joined;
    int  waste;
};

// Divides the rows into strips of about the same size. If that is not possible the first
// ones are larger. Strip i has the rows from result[i] until result[i+1]
inline std::vector<int> strip_bounds(int height, int nr_strips) {
    std::vector<int> bounds(1, 0);
    for (int nr_left = nr_strips; nr_left > 0; --nr_left)
        bounds.push_back(bounds.back() + (height - bounds.back() + nr_left - 1) / nr_left);
    return bounds;
}

// The rows of a board of this height
inline Rows upside_down_rows(Rows rows, int height) {
    rows = (rows >> 1 & UINT64_C(0x5555555555555555)) | (rows & UINT64_C(0x5555555555555555)) << 1;
    rows = (rows >> 2 & UINT64_C(0x3333333333333333)) | (rows & UINT64_C(0x3333333333333333)) << 2;
    rows = (rows >> 4 & UINT64_C(0x0f0f0f0f0f0f0f0f)) | (rows & UINT64_C(0x0f0f0f0f0f0f0f0f)) << 4;
    return __builtin_bswap64(rows) >> (64 - height);
}

/* ========================================================================= */

// Add the point in this row. Calls f(column) for each possible result
template <class Function>
inline void add_point(int height, Column const& column, int row, bool is_first_board_column,
                      Function const& f) {
    Rows const here  = static_cast<Rows>(1) << row;
    // Nothing for the top row
    Rows const above = here >> 1;
    Rows const known_rows = (here << 1) - 1;
    bool const has_left   = !is_first_board_column;
    bool const has_above  = row > 0;
    bool const left_stone  = has_left  && (column.stones & here);
    bool const left_open   = has_left  && (column.open   & here);
    bool const above_stone = has_above && (column.stones & above);
    bool const above_open  = has_above && (column.open   & above);
    bool const above_liberty = has_above && !above_stone && !above_open;
    int  const last_row = height - 1;

    // Every chain needs a stone in the front
    auto has_place = [&](Rows stones, int nr_chains, bool is_joined) {
        return nr_chains <= count_runs(stones & known_rows) +
            count_runs(stones & ~known_rows) - is_joined;
    };

    // A stone in the top row must have a stone below it
    if (!(row == 1 && above_stone)) {
        Column result;
        result.stones    = column.stones & ~here;
        result.open      = left_stone || above_stone ? column.open & ~here : column.open | here;
        result.nr_chains = column.nr_chains;
        result.is_joined = false;
        // A liberty with 2 stones, and an open point that stays without stones
        result.waste     = column.waste + (left_stone && above_stone) + 2 * left_open;
        bool is_finished = result.nr_chains == 1 && !result.stones;
        if (is_finished || has_place(result.stones, result.nr_chains, false)) f(result);
    }

    // No stone if the group is finished
    if (column.nr_chains && !column.stones) return;
    // A stone in the top or bottom row has an open point at its left
    if ((row == 0 || row == last_row) && !left_open) return;
    // A stone in the bottom row must have a stone above it
    if (row == last_row && !above_stone) return;
    // The point at the right of a stone in the top or bottom row touches no other
    // stones. In the top row that point is the one above this one
    if (row == 1 && above_liberty) return;
    if (row == last_row - 1 && has_left && column.stones >> last_row) return;

    Column result;
    result.stones    = column.stones | here;
    result.open      = column.open & ~(here | above);
    result.nr_chains = column.nr_chains;
    result.is_joined = left_stone && row != last_row && (column.stones & here << 1);
    // Sides against the board edge and liberties that get another stone
    result.waste     = column.waste +
        is_first_board_column + (row == 0) + (row == last_row) +
        (has_left && !left_stone && !left_open) + above_liberty;
    if (left_stone && above_stone) {
        // Either this joins 2 chains or it makes a loop
        if (result.nr_chains > 1 && !column.is_joined) {
            Column joined = result;
            --joined.nr_chains;
            if (has_place(joined.stones, joined.nr_chains, joined.is_joined)) f(joined);
        }
        result.waste += 2;
    } else if (!left_stone && !above_stone)
        ++result.nr_chains;
    if (has_place(result.stones, result.nr_chains, result.is_joined)) f(result);
}

/* ========================================================================= */

// Numbers the patterns that a series of rows can have at the end of a board
// column. An open point is never directly above or below a stone, so there are
// far less than 3 to the power of the number of rows
class Patterns {
  public:
    struct Pattern {
        // Bit 0 is the top row
        uint32_t stones, open;
    };

    Patterns(int most_rows);
    // The number of patterns of this many rows. They are numbered from 0
    size_t count(int nr_rows) const { return counts_[nr_rows]; }
    Pattern operator[](size_t number) const { return patterns_[number]; }
    size_t number(Rows stones, Rows open) const {
        return numbers_[2 * powers_of_rows_[stones] + powers_of_rows_[open]];
    }

  private:
    std::vector<size_t> counts_;
    std::vector<Pattern> patterns_;
    // Index has a bit per row. The sum of the powers of 3 for these rows
    std::vector<uint32_t> powers_of_rows_;
    // Index has a base 3 digit per row: 0 for a liberty, 1 for an open point and
    // 2 for a stone
    std::vector<uint32_t> numbers_;
};

inline Patterns::Patterns(int most_rows) : counts_(1, 1), patterns_(1, Pattern{0, 0}), powers_of_rows_(1, 0) {
    size_t power = 1;
    for (int row = 0; row < most_rows; ++row, power *= 3) {
        uint32_t const here = UINT32_C(1) << row, above = here >> 1;
        for (size_t rows = 0; rows < here; ++rows)
            powers_of_rows_.push_back(powers_of_rows_[rows] + power);
        size_t const nr_without_row = patterns_.size();
        for (size_t i = 0; i < nr_without_row; ++i)
            if (!(patterns_[i].stones & above))
                patterns_.push_back(Pattern{patterns_[i].stones, patterns_[i].open | here});
        for (size_t i = 0; i < nr_without_row; ++i)
            if (!(patterns_[i].open & above))
                patterns_.push_back(Pattern{patterns_[i].stones | here, patterns_[i].open});
        counts_.push_back(patterns_.size());
    }
    numbers_.assign(power, 0);
    for (size_t i = 0; i < patterns_.size(); ++i)
        numbers_[2 * powers_of_rows_[patterns_[i].stones] + powers_of_rows_[patterns_[i].open]] = i;
}

#endif /* BOARD_RULES_HPP */
