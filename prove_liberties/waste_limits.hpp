// The highest waste that a column can have if it must still lead to a group with a
// wanted number of liberties. The section "Counting the best groups" in README.md
// explains the method and proves that it never drops such a group.

#ifndef WASTE_LIMITS_HPP
#define WASTE_LIMITS_HPP

#include <algorithm>
#include <array>
#include <cstddef>
#include <cstdint>
#include <vector>

#include "board_rules.hpp"
#include "parallel_lists.hpp"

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
    explicit PatternNumbers(int most_rows) : counts_(1, 1), nr_open_(1, 0), added_(most_rows) {
        for (int rows = 1; rows <= most_rows; ++rows) {
            // Next to an open point there can be anything but a stone
            nr_open_.push_back(counts_[rows - 1] - nr_open_[rows - 1]);
            counts_.push_back(2 * nr_open_[rows] + counts_[rows - 1]);
        }
        for (int rows = 1; rows <= most_rows; ++rows)
            for (FrontPoint point: {FrontPoint::OPEN, FrontPoint::LIBERTY, FrontPoint::STONE})
                added_[rows - 1][static_cast<int>(point)] = begin(rows, point) - first_rest(rows, point);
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
        return rest + added_[rows - 1][static_cast<int>(point)];
    }

  private:
    // Index is the number of rows
    std::vector<size_t> counts_;
    // How many of these have an open point at the end (or a stone: that is as many)
    std::vector<size_t> nr_open_;
    // What add() adds to the number. Index is the number of rows minus 1 and the point.
    // The type has no negative numbers, but the sum is right for those too
    std::vector<std::array<size_t, 3>> added_;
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

    PatternNumbers const& numbers() const { return numbers_; }
    // The highest value of the waste plus the number of chains minus 1, for a front
    // where the newest point is in this row of this board column (both from 0), but not
    // in the last row. Everything above it is impossible. A finished group counts as 1
    // chain. "known" is the number of the pattern from the top row to this row, and
    // "below" the number of the pattern from the last row up to the row below this one
    int limit(int board_column, int row, size_t known, size_t below, bool is_joined) const;
    // The same after the last row of this board column. "number" is the number of the
    // pattern of all rows, from any side
    int limit_after_last_row(int board_column, size_t number) const;

    // The lowest number of liberties that is wanted
    int wanted_liberties(int width) const {
        return formula_liberties(height_, width) + added_liberties_;
    }
    // A waste to compare with after this many board columns. If there is no last width
    // it rises by the same amount for every 3 board columns, and it is at least the
    // highest waste of the wanted groups of this width, from width 4 up
    int reference_waste(int width) const {
        return last_width_ ? 0 : first_references_[width % 3] + width / 3 * added_per_period_;
    }

  private:
    typedef LongList<int8_t> Limits;
    // The limits for a number of known points in the newest board column. Each limit
    // belongs to a pattern of these points, and one of the rows below them. The patterns
    // with neighbouring limits only differ in the side that has the most patterns. So
    // there are always long series of limits that are calculated in the same way
    struct Table {
        // For all patterns, or only for a stone above a stone
        Table(PatternNumbers const& numbers, int nr_known, int nr_below, bool is_for_joined);
        int8_t* at(size_t known, size_t below) { return limits.data() + index(known, below); }
        int8_t const* at(size_t known, size_t below) const { return limits.data() + index(known, below); }
        size_t index(size_t known, size_t below) const {
            return (known - first_known) * known_step + (below - first_below) * below_step;
        }

        // The numbers of the patterns
        size_t first_known, end_known, first_below, end_below;
        // How far limits are apart if the number of one of the patterns is 1 higher
        size_t known_step, below_step;
        Limits limits;
    };
    // The limits after each point of one board column
    struct BoardColumn {
        // Index is the number of points that are known in the board column, for 0 the
        // previous one has just been completed
        std::vector<Table> normal;
        // The same if the newest point is joined. Not used for 0 points
        std::vector<Table> joined;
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
    void calculate(BoardColumn& column, Table const& after_last, int added_reference) const;
    void calculate(BoardColumn& column, int nr_known, Table const& after, int added_reference) const;
    // The limits after the last point of a board column: those before the first point of
    // the next one, and if can_end is true the board may also end here with this waste
    Table after_last_point(Table const& before_next, bool can_end, int waste) const;
    // Raises limits to what is possible if the next point adds this waste. The limits
    // after that point are after_step apart
    static void raise(int8_t* limits, int8_t const* after, size_t after_step, size_t size, int added_waste);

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
    // For reference_waste(), if there is no last width
    int first_references_[3], added_per_period_;
};

inline WasteLimits::Table::Table(PatternNumbers const& numbers, int nr_known, int nr_below, bool is_for_joined) :
    first_known{is_for_joined ? numbers.begin(nr_known, FrontPoint::STONE) : 0}, end_known{numbers.count(nr_known)},
    first_below{is_for_joined ? numbers.begin(nr_below, FrontPoint::STONE) : 0}, end_below{numbers.count(nr_below)}
{
    bool const has_more_known = nr_known > nr_below;
    known_step = has_more_known ? 1 : end_below - first_below;
    below_step = has_more_known ? end_known - first_known : 1;
    limits = Limits((end_known - first_known) * (end_below - first_below));
    prefer_huge_pages(limits.data(), limits.size());
}

inline WasteLimits::WasteLimits(int height, int first_width, int last_width, int added_liberties, bool must_cover) :
    height_{height}, first_width_{first_width}, last_width_{last_width}, added_liberties_{added_liberties},
    must_cover_{must_cover}, numbers_{height}, edge_waste_(1, 0)
{
    // The formula is regular from here
    int const regular = 3 * (height + 1);
    added_per_period_ = budget(regular + 3) - budget(regular);
    for (int i = 0; i < 3; ++i) first_references_[i] = budget(regular + i) - (height + 1) * added_per_period_;

    // Starting the threads takes longer than the work for less rows
    int const MANY_ROWS = 10;
    for (int rows = 1; rows <= height; ++rows) {
        Limits longer(numbers_.count(rows));
        for (FrontPoint point: {FrontPoint::OPEN, FrontPoint::LIBERTY, FrontPoint::STONE}) {
            int8_t const waste = point == FrontPoint::OPEN ? 2 : point == FrontPoint::STONE ? 1 : 0;
            size_t const begin = numbers_.begin(rows, point), rest = numbers_.first_rest(rows, point);
            #pragma omp parallel for schedule(static) if(rows > MANY_ROWS)
            for (size_t i = begin; i < numbers_.end(rows, point); ++i)
                longer[i] = must_cover && (point == FrontPoint::OPEN || edge_waste_[rest + i - begin] == INT8_MAX) ?
                    INT8_MAX : edge_waste_[rest + i - begin] + waste;
        }
        edge_waste_.swap(longer);
    }

    columns_.resize(last_width ? last_width : 3);
    for (auto& column: columns_)
        for (int nr_known = 0; nr_known < height; ++nr_known) {
            column.normal.emplace_back(numbers_, nr_known, height - nr_known, false);
            if (nr_known) column.joined.emplace_back(numbers_, nr_known, height - nr_known, true);
            else column.joined.emplace_back(numbers_, 0, 0, false);
        }

    Table all_impossible(numbers_, 0, height, false);
    #pragma omp parallel for schedule(static)
    for (size_t i = 0; i < all_impossible.limits.size(); ++i) all_impossible.limits[i] = IMPOSSIBLE;
    if (last_width) {
        for (int i = last_width - 1; i >= 0; --i)
            calculate(columns_[i], after_last_point(i + 1 < last_width ? columns_[i + 1].normal[0] : all_impossible,
                                                    i + 1 >= first_width, budget(i + 1)), 0);
        return;
    }
    // Start with the last board column of an extremely wide board, and go to the left.
    // The limits of a board column only depend on those before the first point of the
    // next one. So as soon as these are the same as 3 board columns more to the right,
    // all limits repeat
    int const PERIOD = 3;
    bool is_same = false;
    for (int nr_done = 0, i = PERIOD - 1; !is_same; ++nr_done, i = (i + PERIOD - 1) % PERIOD) {
        Table const after_last = after_last_point(nr_done ? columns_[(i + 1) % PERIOD].normal[0] : all_impossible, true, 0);
        Limits& limits = columns_[i].normal[0].limits;
        Limits previous(limits.size());
        previous.swap(limits);
        calculate(columns_[i], after_last, reference_waste(i + 1) - reference_waste(i));
        if (nr_done < PERIOD) continue;
        is_same = true;
        #pragma omp parallel for schedule(static) reduction(&&: is_same)
        for (size_t j = 0; j < limits.size(); ++j) is_same = is_same && limits[j] == previous[j];
    }
}

inline auto WasteLimits::after_last_point(Table const& before_next, bool can_end, int waste) const -> Table {
    // The number of the complete column counts its rows from the other side here. That
    // doesn't matter, because upside down columns have the same limit
    Table result(numbers_, height_, 0, false);
    #pragma omp parallel for schedule(static)
    for (size_t i = 0; i < result.limits.size(); ++i) {
        int8_t const limit = before_next.limits[i];
        result.limits[i] = can_end && edge_waste_[i] != INT8_MAX ? std::max<int>(limit, waste - edge_waste_[i]) : limit;
    }
    return result;
}

inline void WasteLimits::calculate(BoardColumn& column, Table const& after_last, int added_reference) const {
    calculate(column, height_ - 1, after_last, added_reference);
    for (int nr_known = height_ - 2; nr_known >= 0; --nr_known)
        calculate(column, nr_known, column.normal[nr_known + 1], 0);
}

inline void WasteLimits::raise(int8_t* __restrict limits, int8_t const* __restrict after, size_t after_step, size_t size, int added_waste) {
    // Lower ones become IMPOSSIBLE and higher ones NO_LIMIT
    int8_t const lowest = IMPOSSIBLE + std::max(added_waste, 1), highest = NO_LIMIT + std::min(added_waste, -1);
    int8_t const waste = added_waste;
    auto raise_one = [&](int8_t& limit, int8_t next) {
        int8_t possible = static_cast<uint8_t>(next) - static_cast<uint8_t>(waste);
        possible = next < lowest  ? static_cast<int8_t>(IMPOSSIBLE) : possible;
        possible = next > highest ? static_cast<int8_t>(NO_LIMIT)   : possible;
        limit = limit > possible ? limit : possible;
    };
    // The compiler can do this for many limits at once, because everything fits in 8 bits
    if (after_step == 1) for (size_t i = 0; i < size; ++i) raise_one(limits[i], after[i]);
    else                 for (size_t i = 0; i < size; ++i) raise_one(limits[i], after[i * after_step]);
}

inline void WasteLimits::calculate(BoardColumn& column, int nr_known, Table const& after, int added_reference) const {
    // All patterns with the same point above the new one and the same point at its left
    // form a rectangle in the table. Adding an empty point or a stone leads to a
    // rectangle of the same size in the next table, and adds the same waste for all
    struct Rectangle {
        Table* to;
        size_t known, end_known, below, end_below;
        Table const* from;
        // The pattern in "from" for the first pattern in "to"
        size_t from_known, from_below;
        int waste;
    };
    std::vector<Rectangle> rectangles;
    // The new point is in this row
    int const row = nr_known;
    int const nr_below = height_ - nr_known;
    bool const is_last_row = row == height_ - 1;
    Table& normal = column.normal[nr_known];
    Table& joined = column.joined[nr_known];

    std::vector<FrontPoint> const points{FrontPoint::OPEN, FrontPoint::LIBERTY, FrontPoint::STONE};
    // The first row has no point above it. That has the same waste as an open point
    for (FrontPoint above: row ? points : std::vector<FrontPoint>{FrontPoint::OPEN}) {
        size_t const known     = row ? numbers_.begin(nr_known, above) : 0;
        size_t const end_known = row ? numbers_.end(nr_known, above) : 1;
        bool const above_stone = above == FrontPoint::STONE;
        // A stone below an open point makes that point a liberty. The number of a pattern
        // with an open point at the end is the number of the rest
        size_t const known_above_stone = row && above == FrontPoint::OPEN ? numbers_.add(nr_known, FrontPoint::LIBERTY, known) : known;
        for (FrontPoint left: points) {
            size_t const below = numbers_.begin(nr_below, left), end_below = numbers_.end(nr_below, left);
            size_t const rest = numbers_.first_rest(nr_below, left);
            bool const is_loop_or_join = left == FrontPoint::STONE && above_stone;

            // The new point is empty
            if (!(must_cover_ && left == FrontPoint::OPEN)) {
                FrontPoint const point = left == FrontPoint::STONE || above_stone ? FrontPoint::LIBERTY : FrontPoint::OPEN;
                int const waste = is_loop_or_join + 2 * (left == FrontPoint::OPEN) - added_reference;
                size_t const next_known = numbers_.add(nr_known + 1, point, known);
                rectangles.push_back({&normal, known, end_known, below, end_below, &after, next_known, rest, waste});
                if (is_loop_or_join)
                    rectangles.push_back({&joined, known, end_known, below, end_below, &after, next_known, rest, waste});
            }

            // The new point is a stone
            int const waste = (row == 0) + is_last_row + (left == FrontPoint::LIBERTY) + (above == FrontPoint::LIBERTY) - added_reference;
            // See the proof in README.md: 1 for a stone that starts a chain, -1 for a
            // stone that joins 2 chains or makes a loop
            int const chain_waste = 1 - (left == FrontPoint::STONE) - above_stone;
            // A solid square of 2 by 2 stones is certainly a loop
            int const SQUARE_WASTE = 2;
            size_t const next_known = numbers_.add(nr_known + 1, FrontPoint::STONE, known_above_stone);
            // The new point is joined if the point at the left and the one below that
            // are stones
            size_t const end_not_joined = left != FrontPoint::STONE || is_last_row ? end_below :
                below + numbers_.begin(nr_below - 1, FrontPoint::STONE) - rest;
            auto add_stone = [&](Table& to, int added_waste) {
                rectangles.push_back({&to, known, end_known, below, end_not_joined, &after, next_known, rest, added_waste});
                if (end_not_joined < end_below)
                    rectangles.push_back({&to, known, end_known, end_not_joined, end_below, &column.joined[nr_known + 1],
                                          next_known, rest + end_not_joined - below, added_waste});
            };
            add_stone(normal, waste + chain_waste);
            if (is_loop_or_join) add_stone(joined, waste + SQUARE_WASTE);
        }
    }

    // The table is calculated in tiles that fit in the cache of a processor together
    // with the limits they are made from. Every limit is raised several times
    size_t const TILE_SIZE = 1 << 15;
    bool const known_is_long = normal.known_step == 1;
    size_t const size_long  = known_is_long ? normal.end_known : normal.end_below;
    size_t const size_short = known_is_long ? normal.end_below : normal.end_known;
    size_t const tile_long = std::min(size_long, TILE_SIZE), tile_short = TILE_SIZE / tile_long;
    #pragma omp parallel for schedule(dynamic, 1) collapse(2)
    for (size_t first_short = 0; first_short < size_short; first_short += tile_short)
        for (size_t first_long = 0; first_long < size_long; first_long += tile_long) {
            size_t const end_short = std::min(first_short + tile_short, size_short);
            size_t const end_long  = std::min(first_long + tile_long, size_long);
            // Calls f(known, below, length) for each series of limits next to each other
            // that is in this tile and in this rectangle
            auto for_each_series = [&](size_t known, size_t end_known, size_t below, size_t end_below, auto const& f) {
                size_t const begin = std::max(first_long, known_is_long ? known : below);
                size_t const end = std::min(end_long, known_is_long ? end_known : end_below);
                if (begin >= end) return;
                size_t const last = std::min(end_short, known_is_long ? end_below : end_known);
                for (size_t i = std::max(first_short, known_is_long ? below : known); i < last; ++i)
                    f(known_is_long ? begin : i, known_is_long ? i : begin, end - begin);
            };
            for (Table* table: {&normal, &joined})
                if (table == &normal || row)
                    for_each_series(table->first_known, table->end_known, table->first_below, table->end_below,
                                    [&](size_t known, size_t below, size_t length) {
                        std::fill_n(table->at(known, below), length, IMPOSSIBLE);
                    });
            for (Rectangle const& rectangle: rectangles) {
                Table const& from = *rectangle.from;
                size_t const from_step = known_is_long ? from.known_step : from.below_step;
                for_each_series(rectangle.known, rectangle.end_known, rectangle.below, rectangle.end_below,
                                [&](size_t known, size_t below, size_t length) {
                    int8_t* const limits = rectangle.to->at(known, below);
                    int8_t const* const after_limits = from.at(known - rectangle.known + rectangle.from_known,
                                                               below - rectangle.below + rectangle.from_below);
                    raise(limits, after_limits, from_step, length, rectangle.waste);
                });
            }
        }
}

inline int WasteLimits::limit(int board_column, int row, size_t known, size_t below, bool is_joined) const {
    int const nr_known = row + 1;
    BoardColumn const& column = columns_[last_width_ ? board_column : board_column % 3];
    int const limit = *(is_joined ? column.joined : column.normal)[nr_known].at(known, below);
    if (limit == NO_LIMIT) return INFINITE;
    return limit == IMPOSSIBLE ? -INFINITE : limit + reference_waste(board_column);
}

inline int WasteLimits::limit_after_last_row(int board_column, size_t number) const {
    int const width = board_column + 1;
    // The board may end here, and without last width it always may be wider
    int limit = -INFINITE;
    if (width >= first_width_ && edge_waste_[number] != INT8_MAX)
        limit = (last_width_ ? budget(width) : reference_waste(width)) - edge_waste_[number];
    if (width == last_width_) return limit;
    int const wider = columns_[last_width_ ? width : width % 3].normal[0].limits[number];
    if (wider == NO_LIMIT) return INFINITE;
    return wider == IMPOSSIBLE ? limit : std::max(limit, wider + reference_waste(width));
}

#endif /* WASTE_LIMITS_HPP */
