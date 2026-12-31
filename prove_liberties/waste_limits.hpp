// The highest waste that a column can have if it must still lead to a group with a
// wanted number of liberties. The section "Counting the best groups" in README.md
// explains the method and proves that it never drops such a group.

#ifndef WASTE_LIMITS_HPP
#define WASTE_LIMITS_HPP

#include <algorithm>
#include <cstddef>
#include <cstdint>
#include <memory>
#include <new>
#include <vector>

#include "board_rules.hpp"

// What a point of the front can be
enum class FrontPoint { OPEN, LIBERTY, STONE };

// The formula in the README of this repository
inline int formula_liberties(int height, int width) {
    int const low = std::min(height, width), high = std::max(height, width);
    if (low == 1) return std::min(high - 1, 2);
    if (low == 2) return high == 3 ? 4 : high;
    if (low == 3) return 2 * high;
    if (high % 3 == 0) {
        if (low % 3 == 0) return low * (2 * high - 1) / 3;
        return high * (2 * low - 1) / 3;
    }
    if (low % 3 == 0) return low * (2 * high - 1) / 3;
    bool const both_1_more = low % 3 == 1 && high % 3 == 1;
    return (2 * low * high - low - high + (both_1_more ? 3 : 2)) / 3;
}

// Lemma 1 in README.md
inline int waste_of_liberties(int height, int width, int liberties) {
    return 2 * height * width + 2 - 3 * liberties;
}

/* ========================================================================= */

// Numbers the patterns of a series of rows in which no open point is next to a
// stone. Patterns are ordered by the point at one end of the series (first the open
// points, then the liberties, then the stones), and patterns with the same point
// there by the number of the pattern that is left without this point. The patterns
// that may be left are always a series of consecutive numbers.
class PatternNumbers {
  public:
    explicit PatternNumbers(int most_rows) : counts_(1, 1), nr_open_(1, 0) {
        for (int rows = 1; rows <= most_rows; ++rows) {
            // Next to an open point there can be anything but a stone
            nr_open_.push_back(counts_[rows - 1] - nr_open_[rows - 1]);
            counts_.push_back(2 * nr_open_[rows] + counts_[rows - 1]);
        }
    }
    size_t count(int rows) const { return counts_[rows]; }
    // The patterns with this point at the end are numbered from begin to end
    size_t begin(int rows, FrontPoint point) const {
        return point == FrontPoint::OPEN ? 0 : point == FrontPoint::LIBERTY ? nr_open_[rows] : nr_open_[rows] + counts_[rows - 1];
    }
    size_t end(int rows, FrontPoint point) const {
        return point == FrontPoint::STONE ? counts_[rows] : begin(rows, point == FrontPoint::OPEN ? FrontPoint::LIBERTY : FrontPoint::STONE);
    }
    // The number of the first pattern that can be left without this point
    size_t first_rest(int rows, FrontPoint point) const {
        // Next to a stone there can be anything but an open point
        return point == FrontPoint::STONE ? nr_open_[rows - 1] : 0;
    }
    // Add a point to the pattern of rows - 1 rows with number rest
    size_t add(int rows, FrontPoint point, size_t rest) const {
        return begin(rows, point) + rest - first_rest(rows, point);
    }

  private:
    // Index is the number of rows
    std::vector<size_t> counts_;
    // How many of these have an open point at the end (or a stone: that is as many)
    std::vector<size_t> nr_open_;
};

/* ========================================================================= */

// Lets a std::vector<T>(size) leave its numbers without a value, instead of setting
// them to 0 with 1 thread
template <class T>
struct WithoutValueAllocator : std::allocator<T> {
    template <class Other>
    struct rebind { typedef WithoutValueAllocator<Other> other; };
    template <class Other>
    void construct(Other* place) { ::new(static_cast<void*>(place)) Other; }
};

/* ========================================================================= */

// Limits for boards of one height and every width from first_width to last_width
class WasteLimits {
  public:
    // There is no last width
    static int const EVERY_WIDTH = 0;

    // Wanted are groups with at least added_liberties more than the formula. With
    // must_cover all empty points must be liberties. If there is no last width,
    // first_width must be at least 4: from there the formula is regular
    WasteLimits(int height, int first_width, int last_width, int added_liberties, bool must_cover);

    // The highest value of the waste plus the number of chains minus 1, for a front
    // where the newest point is in this row of this board column (both from 0).
    // Everything above it is impossible. A finished group counts as 1 chain
    int limit(int board_column, int row, FrontPoint const* front, bool is_joined) const;

    // The lowest number of liberties that is wanted
    int wanted_liberties(int width) const {
        return formula_liberties(height_, width) + added_liberties_;
    }
    // A waste to compare with after this many board columns. If there is no last width
    // it rises by the same amount for every 3 board columns, and it is at least the
    // highest waste of the wanted groups of this width, from width 4 up
    int reference_waste(int width) const;

  private:
    typedef std::vector<int8_t, WithoutValueAllocator<int8_t>> Limits;
    // The limits after each point of one board column
    struct BoardColumn {
        // Index is the number of points that are known in the board column, for 0 the
        // previous one has just been completed. Then the number of the pattern of
        // these points, times the number of patterns of the rows below them, plus the
        // number of the pattern of the rows below them
        std::vector<Limits> normal;
        // The same if the newest point is joined. Only for a stone above a stone
        std::vector<Limits> joined;
    };
    // Special limits. IMPOSSIBLE: no waste is low enough. NO_LIMIT: no waste is too high.
    // A limit that is too high for 8 bits becomes NO_LIMIT, which never drops a wanted
    // group. That only happens for height 1.
    // A limit that is too low for 8 bits becomes IMPOSSIBLE, which could drop a wanted
    // group. But limits are never close to that: for each height from 4 to 19 the lowest
    // one was calculated, and none is below 2 - 2 * height. For height 24 that is -46
    enum : int { IMPOSSIBLE = INT8_MIN, NO_LIMIT = INT8_MAX };

    // The highest waste of the wanted groups
    int budget(int width) const {
        return waste_of_liberties(height_, width, wanted_liberties(width));
    }
    // Calculate the limits of one board column. after_last has the limits after its last
    // point, which are relative to a reference waste that is higher by added_reference
    void calculate(BoardColumn& column, Limits const& after_last, int added_reference) const;
    void calculate(BoardColumn& column, int nr_known, Limits const& after, int added_reference) const;
    // The board may end here with this waste
    void allow_end(Limits& limits, int waste) const;
    static void raise(int8_t* limits, int8_t const* after, size_t size, int added_waste);

    int const height_, first_width_, last_width_, added_liberties_;
    bool const must_cover_;
    PatternNumbers const numbers_;
    // The waste at the right edge for each complete board column. INT8_MAX if the board
    // can't end there
    Limits edge_waste_;
    // Index is the board column, or its remainder after division by 3 if there is no
    // last width. The limits are relative to the reference waste of a board that ends
    // before this board column
    std::vector<BoardColumn> columns_;
};

inline WasteLimits::WasteLimits(int height, int first_width, int last_width, int added_liberties, bool must_cover) :
    height_{height}, first_width_{first_width}, last_width_{last_width}, added_liberties_{added_liberties},
    must_cover_{must_cover}, numbers_{height}, edge_waste_(1, 0)
{
    for (int rows = 1; rows <= height; ++rows) {
        Limits longer(numbers_.count(rows));
        for (FrontPoint point: {FrontPoint::OPEN, FrontPoint::LIBERTY, FrontPoint::STONE}) {
            int8_t const waste = point == FrontPoint::OPEN ? 2 : point == FrontPoint::STONE ? 1 : 0;
            size_t const begin = numbers_.begin(rows, point), rest = numbers_.first_rest(rows, point);
            for (size_t i = begin; i < numbers_.end(rows, point); ++i)
                longer[i] = must_cover && (point == FrontPoint::OPEN || edge_waste_[rest + i - begin] == INT8_MAX) ?
                    INT8_MAX : edge_waste_[rest + i - begin] + waste;
        }
        edge_waste_.swap(longer);
    }

    int const nr_columns = last_width ? last_width : 3;
    columns_.resize(nr_columns);
    for (auto& column: columns_) {
        for (int nr_known = 0; nr_known < height; ++nr_known) {
            // calculate() gives all limits a value
            column.normal.emplace_back(numbers_.count(nr_known) * numbers_.count(height - nr_known));
            size_t const nr_joined = nr_known ?
                (numbers_.end(nr_known, FrontPoint::STONE) - numbers_.begin(nr_known, FrontPoint::STONE)) *
                (numbers_.end(height - nr_known, FrontPoint::STONE) - numbers_.begin(height - nr_known, FrontPoint::STONE)) : 0;
            column.joined.emplace_back(nr_joined);
        }
        // Without last width these are used before they are calculated
        std::fill(column.normal[0].begin(), column.normal[0].end(), IMPOSSIBLE);
    }

    if (last_width) {
        Limits after_last(numbers_.count(height), IMPOSSIBLE);
        for (int i = last_width - 1; i >= 0; --i) {
            if (i + 1 >= first_width) allow_end(after_last, budget(i + 1));
            calculate(columns_[i], after_last, 0);
            after_last = columns_[i].normal[0];
        }
        return;
    }
    // Start with the last board column of an extremely wide board, and go to the left.
    // As soon as the limits are the same as 3 board columns more to the right, for 3
    // board columns in a row, they stay the same
    for (int width = 2, nr_same = 0; nr_same < 3; width = (width + 2) % 3) {
        Limits after_last = columns_[(width + 1) % 3].normal[0], previous = columns_[width].normal[0];
        allow_end(after_last, 0);
        calculate(columns_[width], after_last, reference_waste(width + 1) - reference_waste(width));
        nr_same = columns_[width].normal[0] == previous ? nr_same + 1 : 0;
    }
}

inline int WasteLimits::reference_waste(int width) const {
    if (last_width_) return 0;
    // The formula is regular from here
    int const regular = 3 * (height_ + 1);
    int const added_in_period = budget(regular + 3) - budget(regular);
    return budget(regular + width % 3) + (width / 3 - height_ - 1) * added_in_period;
}

inline void WasteLimits::allow_end(Limits& limits, int waste) const {
    for (size_t i = 0; i < limits.size(); ++i)
        if (edge_waste_[i] != INT8_MAX) limits[i] = std::max<int>(limits[i], waste - edge_waste_[i]);
}

inline void WasteLimits::calculate(BoardColumn& column, Limits const& after_last, int added_reference) const {
    calculate(column, height_ - 1, after_last, added_reference);
    for (int nr_known = height_ - 2; nr_known >= 0; --nr_known)
        calculate(column, nr_known, column.normal[nr_known + 1], 0);
}

inline void WasteLimits::raise(int8_t* __restrict limits, int8_t const* __restrict after, size_t size, int added_waste) {
    for (size_t i = 0; i < size; ++i) {
        int const limit = std::min<int>(after[i] - added_waste, NO_LIMIT);
        int8_t const possible =
            after[i] == NO_LIMIT ? NO_LIMIT :
            after[i] == IMPOSSIBLE || limit < IMPOSSIBLE ? IMPOSSIBLE : limit;
        limits[i] = std::max(limits[i], possible);
    }
}

inline void WasteLimits::calculate(BoardColumn& column, int nr_known, Limits const& after, int added_reference) const {
    // The new point is in this row
    int const row = nr_known;
    int const nr_below = height_ - nr_known;
    bool const has_above = row > 0, is_last_row = row == height_ - 1;
    // After the last row the number of the complete column counts its rows from the
    // other side. That doesn't matter, because upside down columns have the same limit
    size_t const below_size = numbers_.count(nr_below), after_size = numbers_.count(nr_below - 1);

    // The work for each pattern is not equal. With very small portions threads would
    // often write next to each other, which is slow
    size_t const NR_PORTIONS = 256;
    #pragma omp parallel for schedule(dynamic, numbers_.count(nr_known) / NR_PORTIONS + 1)
    for (size_t known = 0; known < numbers_.count(nr_known); ++known) {
        int8_t* const limits = &column.normal[nr_known][known * below_size];
        std::fill(limits, limits + below_size, IMPOSSIBLE);
        // The point above the new one
        bool const above_open  = has_above && known < numbers_.end(nr_known, FrontPoint::OPEN);
        bool const above_stone = has_above && known >= numbers_.begin(nr_known, FrontPoint::STONE);
        bool const above_liberty = has_above && !above_open && !above_stone;

        int8_t* joined_limits = nullptr;
        if (above_stone) {
            size_t const joined_size = below_size - numbers_.begin(nr_below, FrontPoint::STONE);
            joined_limits = &column.joined[nr_known][(known - numbers_.begin(nr_known, FrontPoint::STONE)) * joined_size];
            std::fill(joined_limits, joined_limits + joined_size, IMPOSSIBLE);
        }

        // A stone below an open point makes that point a liberty. The number of a pattern
        // with an open point at the end is the number of the rest
        size_t const known_above_stone = above_open ? numbers_.add(nr_known, FrontPoint::LIBERTY, known) : known;

        for (FrontPoint left: {FrontPoint::OPEN, FrontPoint::LIBERTY, FrontPoint::STONE}) {
            int8_t* const from = limits + numbers_.begin(nr_below, left);
            size_t const size = numbers_.end(nr_below, left) - numbers_.begin(nr_below, left);
            size_t const rest = numbers_.first_rest(nr_below, left);
            bool const is_loop_or_join = left == FrontPoint::STONE && above_stone;
            int8_t* const from_joined = left == FrontPoint::STONE ? joined_limits : nullptr;

            // The new point is empty
            if (!(must_cover_ && left == FrontPoint::OPEN)) {
                FrontPoint const point = left == FrontPoint::STONE || above_stone ? FrontPoint::LIBERTY : FrontPoint::OPEN;
                int const waste = is_loop_or_join + 2 * (left == FrontPoint::OPEN) - added_reference;
                int8_t const* const to = &after[numbers_.add(nr_known + 1, point, known) * after_size + rest];
                raise(from, to, size, waste);
                if (from_joined) raise(from_joined, to, size, waste);
            }

            // The new point is a stone
            int const waste = (row == 0) + is_last_row + (left == FrontPoint::LIBERTY) + above_liberty - added_reference;
            // See the proof in README.md: 1 for a stone that starts a chain, -1 for a
            // stone that joins 2 chains or makes a loop
            int const chain_waste = 1 - (left == FrontPoint::STONE) - above_stone;
            // A solid square of 2 by 2 stones is certainly a loop
            int const SQUARE_WASTE = 2;
            size_t const number = numbers_.add(nr_known + 1, FrontPoint::STONE, known_above_stone);
            int8_t const* const to = &after[number * after_size + rest];
            // The new point is joined if the point at the left and the one below that
            // are stones
            size_t const nr_not_joined = left != FrontPoint::STONE || is_last_row ? size :
                numbers_.begin(nr_below - 1, FrontPoint::STONE) - rest;
            raise(from, to, nr_not_joined, waste + chain_waste);
            if (from_joined) raise(from_joined, to, nr_not_joined, waste + SQUARE_WASTE);
            if (nr_not_joined < size) {
                size_t const nr_joined = size - nr_not_joined;
                int8_t const* const to_joined = &column.joined[nr_known + 1]
                    [(number - numbers_.begin(nr_known + 1, FrontPoint::STONE)) * nr_joined];
                raise(from + nr_not_joined, to_joined, nr_joined, waste + chain_waste);
                if (from_joined) raise(from_joined + nr_not_joined, to_joined, nr_joined, waste + SQUARE_WASTE);
            }
        }
    }
}

inline int WasteLimits::limit(int board_column, int row, FrontPoint const* front, bool is_joined) const {
    // The number of the pattern below the newest point, from the last row up
    auto number_below = [&](int first_row) {
        size_t number = 0;
        for (int i = height_ - 1; i >= first_row; --i) number = numbers_.add(height_ - i, front[i], number);
        return number;
    };
    int limit;
    int const width = board_column + 1;
    if (row == height_ - 1) {
        size_t const number = number_below(0);
        // The board may end here, and without last width it always may be wider
        limit = -INFINITE;
        if (width >= first_width_ && edge_waste_[number] != INT8_MAX)
            limit = (last_width_ ? budget(width) : reference_waste(width)) - edge_waste_[number];
        if (width == last_width_) return limit;
        int const wider = columns_[last_width_ ? width : width % 3].normal[0][number];
        if (wider == NO_LIMIT) return INFINITE;
        return wider == IMPOSSIBLE ? limit : std::max(limit, wider + reference_waste(width));
    }
    size_t known = 0;
    for (int i = 0; i <= row; ++i) known = numbers_.add(i + 1, front[i], known);
    int const nr_known = row + 1, nr_below = height_ - nr_known;
    size_t const below = number_below(nr_known), below_size = numbers_.count(nr_below);
    BoardColumn const& column = columns_[last_width_ ? board_column : board_column % 3];
    if (is_joined) {
        size_t const first = numbers_.begin(nr_below, FrontPoint::STONE);
        limit = column.joined[nr_known][(known - numbers_.begin(nr_known, FrontPoint::STONE)) * (below_size - first) + below - first];
    } else
        limit = column.normal[nr_known][known * below_size + below];
    if (limit == NO_LIMIT) return INFINITE;
    return limit == IMPOSSIBLE ? -INFINITE : limit + reference_waste(board_column);
}

#endif /* WASTE_LIMITS_HPP */
