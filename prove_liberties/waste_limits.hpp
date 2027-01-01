// The highest waste that a column can have if it must still lead to a group with a
// wanted number of liberties. The section "Counting the best groups" in README.md
// explains the method and proves that it never drops such a group.
//
// Most limits are not stored. The rows are divided into stretches of a few rows. Only
// the limits after the last row of every stretch are stored, and the limits after the
// other rows of a stretch are calculated from these when they are needed.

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
    // The number of the first pattern with this point at the end
    size_t begin(int rows, FrontPoint point) const {
        return point == FrontPoint::OPEN ? 0 : point == FrontPoint::LIBERTY ? nr_open_[rows] : nr_open_[rows] + counts_[rows - 1];
    }
    // The number of a pattern is the one of the pattern without the point at the end, of
    // rows - 1 rows, plus this. So it is a sum with one term for each row. The type has no
    // negative numbers, but the sum is right
    size_t added(int rows, FrontPoint point) const { return added_[rows - 1][static_cast<int>(point)]; }

  private:
    // The number of the first pattern that can be left without this point
    size_t first_rest(int rows, FrontPoint point) const {
        // Next to a stone there can be anything but an open point
        return point == FrontPoint::STONE ? nr_open_[rows - 1] : 0;
    }
    // Index is the number of rows
    std::vector<size_t> counts_;
    // How many of these have an open point at the end (or a stone: that is as many)
    std::vector<size_t> nr_open_;
    // For added(). Index is the number of rows minus 1 and the point
    std::vector<std::array<size_t, 3>> added_;
};

/* ========================================================================= */

// Gives every front of some set its own place in a table. That is a sum with one term
// for each row, which only depends on the point in that row
class TablePlaces {
  public:
    explicit TablePlaces(int nr_rows) : terms_(nr_rows) {}

    size_t start() const { return start_; }
    size_t term(int row, FrontPoint point) const { return terms_[row][static_cast<int>(point)]; }
    // These can be negative. The type has no negative numbers, but the sum is right
    void add_to_start(size_t places) { start_ += places; }
    void set_term(int row, FrontPoint point, size_t places) { terms_[row][static_cast<int>(point)] = places; }

  private:
    size_t start_ = 0;
    std::vector<std::array<size_t, 3>> terms_;
};

/* ========================================================================= */

// Limits for boards of one height and every width from first_width to last_width
class WasteLimits {
  public:
    // There is no last width
    static int const EVERY_WIDTH = 0;
    // For so many different surroundings limits are calculated at once, see calculate().
    // Each of them has its own lane
    static int const NR_LANES = 32;

    // A series of rows. Adding the points in these rows of a board column only changes the
    // front in these rows and in the row above them. All these rows together are the
    // window. The points of the front in the other rows are the surroundings, which stay
    // the same.
    // There are tables for each number of points of the stretch that are already in the
    // board column, from 0 to all of them. Each has a place for every pattern of the window
    class Stretch {
      public:
        Stretch(PatternNumbers const& numbers, int height, bool must_cover, int first_row, int end_row);

        int first_row() const { return first_row_; }
        int end_row() const { return end_row_; }
        int nr_rows() const { return end_row_ - first_row_; }
        int first_window_row() const { return first_row_ - has_row_above_; }
        int nr_window_rows() const { return end_row_ - first_window_row(); }
        // The places if nr_known points of the stretch are in the board column. Row 0 is the
        // first row of the window
        TablePlaces const& normal(int nr_known) const { return normal_[nr_known]; }
        // The same if the newest point is joined, so this point and the one below it are
        // stones. After the last point of the stretch the one below it is not in the window
        TablePlaces const& joined(int nr_known) const { return joined_[nr_known]; }
        size_t normal_size(int nr_known) const { return normal_sizes_[nr_known]; }
        size_t joined_size(int nr_known) const { return joined_sizes_[nr_known]; }
        // Of all these tables together
        size_t size() const { return size_; }

      private:
        friend class WasteLimits;
        typedef std::vector<FrontPoint> Window;

        // How a limit follows from those after the next point, which is a stone or empty
        struct Dependency {
            uint32_t place, after_stone, after_empty;
            int8_t stone_waste, empty_waste;
            bool can_be_empty;
        };

        static size_t place(TablePlaces const& places, Window const& window);
        // All patterns of the window that are possible
        std::vector<Window> windows(int nr_known) const;
        void add_dependencies(Window const& window, int nr_known, int height, bool must_cover);

        int first_row_, end_row_, has_row_above_;
        std::vector<TablePlaces> normal_, joined_;
        std::vector<size_t> normal_sizes_, joined_sizes_;
        size_t size_ = 0;
        // Index is the number of known points, without the next one
        std::vector<std::vector<Dependency>> dependencies_;
    };

    // What calculate() needs to know about the points outside a window
    struct Surroundings {
        // The terms of these points for the places in the stored tables
        size_t normal_place, joined_place;
        // See edge_waste()
        int waste_at_edge;
        bool has_stone_below;
    };

    // Wanted are groups with at least added_liberties more than the formula. With
    // must_cover all empty points must be liberties. If there is no last width,
    // first_width must be at least 4: from there the formula is regular.
    // Longer stretches need less memory. But the tables of a stretch must fit in the
    // cache of a processor, and for 1 row more these are about 2.4 times larger. The
    // limits don't depend on most_rows
    WasteLimits(int height, int first_width, int last_width, int added_liberties, bool must_cover, int most_rows = 8);

    int nr_stretches() const { return stretches_.size(); }
    Stretch const& stretch(int number) const { return stretches_[number]; }
    // point(row) is the point of the front in that row
    template <class GetPoint>
    Surroundings surroundings(int stretch_number, GetPoint const& point) const;
    // Calculates all limits in this stretch of this board column (from 0), for at most
    // NR_LANES surroundings. Each has its own lane: the limit for place p in lane i is
    // limits[p * NR_LANES + i]. There must be room for Stretch::size() places. The tables
    // for 0 known points are not calculated
    void calculate(int board_column, int stretch_number, std::vector<Surroundings> const& lanes, int8_t* limits) const;
    // A limit from calculate() is the highest value of the waste plus the number of
    // chains minus 1, for a front after adding a point. Everything above it is
    // impossible. A finished group counts as 1 chain. It is stored relative to
    // reference_waste(board_column), this returns the real one
    static int real_limit(int8_t limit, int reference_waste) {
        return limit == NO_LIMIT ? INFINITE : limit == IMPOSSIBLE ? -INFINITE : limit + reference_waste;
    }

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
    // The places of the limits after the last point of a stretch, for all fronts. These are
    // ordered by the pattern above the window, then by the one below it, then by the one
    // of the window. So all limits that calculate() needs for some surroundings are next
    // to each other
    struct StoredPlaces {
        TablePlaces normal, joined;
        size_t normal_size, joined_size;
    };
    // The tables of one board column. Index is the number of the stretch. Those after the
    // last stretch are not stored here: they follow from the limits at the start of the
    // next board column
    struct BoardColumn {
        std::vector<Limits> normal, joined;
        // Before the first point of this board column. The places are those after the last
        // stretch for the front upside down, which has the same limit
        Limits at_start;
    };
    // A pattern of all rows at one side of a window, with its terms of the sums for places
    struct Side {
        Surroundings surroundings;
        // For the tables with the limits before the first point of the stretch
        size_t to_normal, to_joined;
        // The point next to the window, if this side has rows
        bool has_rows;
        FrontPoint nearest;
    };
    // All patterns at both sides of a window
    struct Sides { std::vector<Side> above, below; };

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
    // The waste if the board ends at the right of a front is the sum of this for all its
    // points. INFINITE if the board can't end there
    static int edge_waste(FrontPoint point, bool must_cover) {
        return point == FrontPoint::OPEN ? must_cover ? INFINITE : 2 : point == FrontPoint::STONE;
    }
    StoredPlaces stored_places(int stretch_number) const;
    // The rows from first_row up to end_row are at one side of the window
    std::vector<Side> side(int stretch_number, int first_row, int end_row, bool is_below) const;
    // All limits of a board column that are stored. "next" is the next one, or nullptr if
    // the board can't be wider
    void calculate_stored(BoardColumn& column, int board_column, BoardColumn const* next, std::vector<Sides> const& sides) const;
    void calculate_stored(BoardColumn& column, int board_column, BoardColumn const* next, int stretch_number, Sides const& sides) const;
    // The limits after the last point of the stretch, from the stored ones
    void copy_stored(BoardColumn const& column, int board_column, BoardColumn const* next, int stretch_number,
                     std::vector<Surroundings> const& lanes, int8_t* limits) const;
    // The limits if nr_known points are known, from those with 1 point more
    static void calculate_before_point(Stretch const& stretch, int nr_known, int8_t* limits);

    int const height_, first_width_, last_width_, added_liberties_;
    bool const must_cover_;
    PatternNumbers const numbers_;
    std::vector<Stretch> stretches_;
    // Index is the number of the stretch
    std::vector<StoredPlaces> stored_;
    // See edge_waste(). For the window of the last stretch after its last point. Index is
    // the place in its table
    std::vector<int> window_edge_wastes_;
    // Index is the board column, or its remainder after division by 3 if there is no
    // last width. The limits are relative to the reference waste of a board that ends
    // before this board column
    std::vector<BoardColumn> columns_;
    // For reference_waste(), if there is no last width
    int first_references_[3], added_per_period_;
};

/* ========================================================================= */

inline size_t WasteLimits::Stretch::place(TablePlaces const& places, Window const& window) {
    size_t place = places.start();
    for (size_t row = 0; row < window.size(); ++row) place += places.term(row, window[row]);
    return place;
}

inline WasteLimits::Stretch::Stretch(PatternNumbers const& numbers, int height, bool must_cover, int first_row, int end_row) :
    first_row_{first_row}, end_row_{end_row}, has_row_above_{first_row > 0}
{
    int const nr_window = nr_window_rows();
    for (int nr_known = 0; nr_known <= nr_rows(); ++nr_known) {
        // Of the window: the patterns down to the newest point and those below it have
        // their own numbers, as in PatternNumbers
        int const nr_above = has_row_above_ + nr_known, nr_below = nr_window - nr_above;
        size_t const first_above = nr_above ? numbers.begin(nr_above, FrontPoint::STONE) : 0;
        size_t const first_below = nr_below ? numbers.begin(nr_below, FrontPoint::STONE) : 0;
        size_t const nr_joined_above = nr_above ? numbers.count(nr_above) - first_above : 0;
        size_t const nr_joined_below = numbers.count(nr_below) - first_below;
        TablePlaces normal(nr_window), joined(nr_window);
        for (int row = 0; row < nr_window; ++row)
            for (FrontPoint point: {FrontPoint::OPEN, FrontPoint::LIBERTY, FrontPoint::STONE}) {
                bool const is_above = row < nr_above;
                size_t const added = is_above ? numbers.added(row + 1, point) : numbers.added(nr_window - row, point);
                normal.set_term(row, point, is_above ? added * numbers.count(nr_below) : added);
                joined.set_term(row, point, is_above ? added * nr_joined_below : added);
            }
        normal_sizes_.push_back(numbers.count(nr_above) * numbers.count(nr_below));
        joined_sizes_.push_back(nr_joined_above * nr_joined_below);
        normal.add_to_start(size_);
        size_ += normal_sizes_.back();
        joined.add_to_start(size_ - first_above * nr_joined_below - first_below);
        size_ += joined_sizes_.back();
        normal_.push_back(normal);
        joined_.push_back(joined);
    }
    dependencies_.resize(nr_rows());
    for (int nr_known = 0; nr_known < nr_rows(); ++nr_known)
        for (Window const& window: windows(nr_known)) add_dependencies(window, nr_known, height, must_cover);
}

inline bool is_open_next_to_stone(FrontPoint a, FrontPoint b) {
    return (a == FrontPoint::OPEN && b == FrontPoint::STONE) || (a == FrontPoint::STONE && b == FrontPoint::OPEN);
}

inline auto WasteLimits::Stretch::windows(int nr_known) const -> std::vector<Window> {
    std::vector<Window> all(1);
    for (int row = 0; row < nr_window_rows(); ++row) {
        std::vector<Window> longer;
        for (Window const& window: all)
            for (FrontPoint point: {FrontPoint::OPEN, FrontPoint::LIBERTY, FrontPoint::STONE}) {
                // The newest point and the one below it are in different board columns
                bool const are_neighbours = row > 0 && row != has_row_above_ + nr_known;
                if (are_neighbours && is_open_next_to_stone(window.back(), point)) continue;
                longer.push_back(window);
                longer.back().push_back(point);
            }
        all.swap(longer);
    }
    return all;
}

inline void WasteLimits::Stretch::add_dependencies(Window const& window, int nr_known, int height, bool must_cover) {
    // The new point is in this row of the window, and in this row of the board
    int const new_row = has_row_above_ + nr_known, row = first_row_ + nr_known;
    FrontPoint const left = window[new_row];
    // The first row has no point above it. That has the same waste as an open point
    bool const above_open    = new_row > 0 && window[new_row - 1] == FrontPoint::OPEN;
    bool const above_liberty = new_row > 0 && window[new_row - 1] == FrontPoint::LIBERTY;
    bool const above_stone   = new_row > 0 && window[new_row - 1] == FrontPoint::STONE;
    bool const left_stone = left == FrontPoint::STONE, is_loop_or_join = left_stone && above_stone;

    Dependency normal;
    normal.place = place(normal_[nr_known], window);

    Window with_empty(window);
    with_empty[new_row] = left_stone || above_stone ? FrontPoint::LIBERTY : FrontPoint::OPEN;
    normal.can_be_empty = !(must_cover && left == FrontPoint::OPEN);
    normal.after_empty = normal.can_be_empty ? place(normal_[nr_known + 1], with_empty) : 0;
    normal.empty_waste = is_loop_or_join + 2 * (left == FrontPoint::OPEN);

    Window with_stone(window);
    with_stone[new_row] = FrontPoint::STONE;
    if (above_open) with_stone[new_row - 1] = FrontPoint::LIBERTY;
    // The new point is joined if the point at the left and the one below that are
    // stones. After the last point of the stretch the one below that is not known here:
    // copy_stored() gives each lane the right limits
    bool const is_last = nr_known + 1 == nr_rows();
    bool const is_joined = left_stone && (is_last || window[new_row + 1] == FrontPoint::STONE);
    normal.after_stone = place((is_joined ? joined_ : normal_)[nr_known + 1], with_stone);
    int const waste = (row == 0) + (row == height - 1) + (left == FrontPoint::LIBERTY) + above_liberty;
    // See the proof in README.md: 1 for a stone that starts a chain, -1 for a stone that
    // joins 2 chains or makes a loop
    normal.stone_waste = waste + 1 - left_stone - above_stone;
    dependencies_[nr_known].push_back(normal);

    // The newest point can be joined: it is the one above, and the one at the left is
    // below it
    if (!is_loop_or_join) return;
    Dependency joined(normal);
    joined.place = place(joined_[nr_known], window);
    // A solid square of 2 by 2 stones is certainly a loop
    int const SQUARE_WASTE = 2;
    joined.stone_waste = waste + SQUARE_WASTE;
    dependencies_[nr_known].push_back(joined);
}

/* ========================================================================= */

inline WasteLimits::WasteLimits(int height, int first_width, int last_width, int added_liberties, bool must_cover,
                                int most_rows) :
    height_{height}, first_width_{first_width}, last_width_{last_width}, added_liberties_{added_liberties},
    must_cover_{must_cover}, numbers_{height}
{
    // The formula is regular from here
    int const regular = 3 * (height + 1);
    added_per_period_ = budget(regular + 3) - budget(regular);
    for (int i = 0; i < 3; ++i) first_references_[i] = budget(regular + i) - (height + 1) * added_per_period_;

    int const nr_stretches = (height + most_rows - 1) / most_rows;
    for (int i = 0; i < nr_stretches; ++i)
        stretches_.emplace_back(numbers_, height, must_cover, height * i / nr_stretches, height * (i + 1) / nr_stretches);
    for (int i = 0; i < nr_stretches; ++i) stored_.push_back(stored_places(i));
    Stretch const& last = stretches_.back();
    TablePlaces const& last_places = last.normal(last.nr_rows());
    window_edge_wastes_.resize(last.normal_size(last.nr_rows()));
    for (Stretch::Window const& window: last.windows(last.nr_rows())) {
        int& waste = window_edge_wastes_[Stretch::place(last_places, window) - last_places.start()];
        for (FrontPoint point: window) waste += edge_waste(point, must_cover);
    }
    std::vector<Sides> sides;
    for (int i = 0; i < nr_stretches; ++i)
        sides.push_back(Sides{side(i, 0, stretches_[i].first_window_row(), false), side(i, stretches_[i].end_row(), height, true)});

    auto impossible_limits = [](size_t size) {
        Limits limits(size);
        prefer_huge_pages(limits.data(), size);
        // Not every place belongs to a front that is possible
        #pragma omp parallel for schedule(static)
        for (size_t i = 0; i < size; ++i) limits[i] = IMPOSSIBLE;
        return limits;
    };
    int const PERIOD = 3;
    columns_.resize(last_width ? last_width : PERIOD);
    for (BoardColumn& column: columns_) {
        for (int i = 0; i + 1 < nr_stretches; ++i) {
            column.normal.push_back(impossible_limits(stored_[i].normal_size));
            column.joined.push_back(impossible_limits(stored_[i].joined_size));
        }
        column.at_start = impossible_limits(stored_.back().normal_size);
    }

    if (last_width) {
        for (int i = last_width - 1; i >= 0; --i)
            calculate_stored(columns_[i], i, i + 1 < last_width ? &columns_[i + 1] : nullptr, sides);
        return;
    }
    // Start with the last board column of an extremely wide board, and go to the left.
    // The limits of a board column only depend on those before the first point of the
    // next one. So as soon as these are the same as 3 board columns more to the right,
    // all limits repeat
    bool is_same = false;
    for (int nr_done = 0, i = PERIOD - 1; !is_same; ++nr_done, i = (i + PERIOD - 1) % PERIOD) {
        Limits previous = impossible_limits(stored_.back().normal_size);
        previous.swap(columns_[i].at_start);
        calculate_stored(columns_[i], i, nr_done ? &columns_[(i + 1) % PERIOD] : nullptr, sides);
        if (nr_done < PERIOD) continue;
        Limits const& limits = columns_[i].at_start;
        is_same = true;
        #pragma omp parallel for schedule(static) reduction(&&: is_same)
        for (size_t j = 0; j < limits.size(); ++j) is_same = is_same && limits[j] == previous[j];
    }
}

inline auto WasteLimits::stored_places(int stretch_number) const -> StoredPlaces {
    Stretch const& stretch = stretches_[stretch_number];
    int const nr_above = stretch.first_window_row(), nr_below = height_ - stretch.end_row(), nr_window = stretch.nr_window_rows();
    size_t const first_below  = nr_below ? numbers_.begin(nr_below, FrontPoint::STONE) : 0;
    size_t const first_window = numbers_.begin(nr_window, FrontPoint::STONE);
    // For a stone above a stone: the lowest one of the window and the one below it
    size_t const nr_joined_below  = nr_below ? numbers_.count(nr_below) - first_below : 0;
    size_t const nr_joined_window = numbers_.count(nr_window) - first_window;
    StoredPlaces places{TablePlaces(height_), TablePlaces(height_),
        numbers_.count(nr_above) * numbers_.count(nr_below) * numbers_.count(nr_window),
        numbers_.count(nr_above) * nr_joined_below * nr_joined_window};
    places.joined.add_to_start(-first_below * nr_joined_window - first_window);
    for (int row = 0; row < height_; ++row)
        for (FrontPoint point: {FrontPoint::OPEN, FrontPoint::LIBERTY, FrontPoint::STONE}) {
            if (row < nr_above) {
                size_t const added = numbers_.added(row + 1, point);
                places.normal.set_term(row, point, added * numbers_.count(nr_below) * numbers_.count(nr_window));
                places.joined.set_term(row, point, added * nr_joined_below * nr_joined_window);
            } else if (row < stretch.end_row()) {
                size_t const added = numbers_.added(row - nr_above + 1, point);
                places.normal.set_term(row, point, added);
                places.joined.set_term(row, point, added);
            } else {
                size_t const added = numbers_.added(height_ - row, point);
                places.normal.set_term(row, point, added * numbers_.count(nr_window));
                places.joined.set_term(row, point, added * nr_joined_window);
            }
        }
    return places;
}

inline auto WasteLimits::side(int stretch_number, int first_row, int end_row, bool is_below) const -> std::vector<Side> {
    StoredPlaces const& from = stored_[stretch_number];
    std::vector<Side> sides(1, Side{Surroundings{0, 0, 0, false}, 0, 0, false, FrontPoint::LIBERTY});
    // Add the rows in the direction of the window
    for (int i = 0; i < end_row - first_row; ++i) {
        int const row = is_below ? end_row - 1 - i : first_row + i;
        std::vector<Side> longer;
        for (Side const& side: sides)
            for (FrontPoint point: {FrontPoint::OPEN, FrontPoint::LIBERTY, FrontPoint::STONE}) {
                if (side.has_rows && is_open_next_to_stone(side.nearest, point)) continue;
                Side next(side);
                next.surroundings.normal_place += from.normal.term(row, point);
                next.surroundings.joined_place += from.joined.term(row, point);
                next.surroundings.waste_at_edge += edge_waste(point, must_cover_);
                next.surroundings.has_stone_below = is_below && point == FrontPoint::STONE;
                if (stretch_number) {
                    next.to_normal += stored_[stretch_number - 1].normal.term(row, point);
                    next.to_joined += stored_[stretch_number - 1].joined.term(row, point);
                } else
                    next.to_normal += stored_.back().normal.term(height_ - 1 - row, point);
                next.has_rows = true;
                next.nearest = point;
                longer.push_back(next);
            }
        sides.swap(longer);
    }
    // Surroundings that are calculated together must have the same point next to the
    // window. Then order them in such a way that the results are close together
    std::sort(sides.begin(), sides.end(), [](Side const& a, Side const& b) {
        return a.nearest != b.nearest ? a.nearest < b.nearest : a.to_normal < b.to_normal;
    });
    return sides;
}

template <class GetPoint>
WasteLimits::Surroundings WasteLimits::surroundings(int stretch_number, GetPoint const& point) const {
    Stretch const& stretch = stretches_[stretch_number];
    StoredPlaces const& places = stored_[stretch_number];
    Surroundings result{0, 0, 0, false};
    for (int row = 0; row < height_; ++row) {
        if (row == stretch.first_window_row()) row = stretch.end_row();
        if (row == height_) break;
        result.normal_place += places.normal.term(row, point(row));
        result.joined_place += places.joined.term(row, point(row));
        result.waste_at_edge += edge_waste(point(row), must_cover_);
    }
    result.has_stone_below = stretch.end_row() < height_ && point(stretch.end_row()) == FrontPoint::STONE;
    return result;
}

inline void WasteLimits::calculate(int board_column, int stretch_number, std::vector<Surroundings> const& lanes, int8_t* limits) const {
    int const nr_columns = columns_.size();
    BoardColumn const* const next = board_column + 1 == last_width_ ? nullptr : &columns_[(board_column + 1) % nr_columns];
    copy_stored(columns_[board_column % nr_columns], board_column, next, stretch_number, lanes, limits);
    Stretch const& stretch = stretches_[stretch_number];
    for (int nr_known = stretch.nr_rows() - 1; nr_known > 0; --nr_known) calculate_before_point(stretch, nr_known, limits);
}

inline void WasteLimits::calculate_stored(BoardColumn& column, int board_column, BoardColumn const* next, std::vector<Sides> const& sides) const {
    for (int i = nr_stretches() - 1; i >= 0; --i) calculate_stored(column, board_column, next, i, sides[i]);
}

inline void WasteLimits::calculate_stored(BoardColumn& column, int board_column, BoardColumn const* next, int stretch_number,
                                          Sides const& sides) const {
    Stretch const& stretch = stretches_[stretch_number];
    bool const is_first = stretch_number == 0;
    // Where the limits before the stretch are stored. Before the first stretch the front
    // is stored upside down
    StoredPlaces const& to = is_first ? stored_.back() : stored_[stretch_number - 1];
    int8_t* const to_normal = (is_first ? column.at_start : column.normal[stretch_number - 1]).data();
    int8_t* const to_joined = is_first ? nullptr : column.joined[stretch_number - 1].data();
    struct Result { size_t from, to; FrontPoint top, bottom; };
    std::vector<Result> normal, joined;
    for (Stretch::Window const& window: stretch.windows(0)) {
        Result result{Stretch::place(stretch.normal(0), window), to.normal.start(), window.front(), window.back()};
        Result joined_result{0, to.joined.start(), window.front(), window.back()};
        for (size_t i = 0; i < window.size(); ++i) {
            int const row = stretch.first_window_row() + i;
            result.to += to.normal.term(is_first ? height_ - 1 - row : row, window[i]);
            joined_result.to += to.joined.term(row, window[i]);
        }
        normal.push_back(result);
        if (is_first || window[0] != FrontPoint::STONE || window[1] != FrontPoint::STONE) continue;
        joined_result.from = Stretch::place(stretch.joined(0), window);
        joined.push_back(joined_result);
    }

    // The lanes are different at the side that has the most patterns
    bool const are_lanes_above = sides.above.size() >= sides.below.size();
    std::vector<Side> const& lane_sides  = are_lanes_above ? sides.above : sides.below;
    std::vector<Side> const& other_sides = are_lanes_above ? sides.below : sides.above;
    std::vector<size_t> begins(1, 0);
    for (size_t i = 1; i < lane_sides.size(); ++i)
        if (i == begins.back() + NR_LANES || lane_sides[i].nearest != lane_sides[i-1].nearest) begins.push_back(i);
    begins.push_back(lane_sides.size());

    #pragma omp parallel
    {
        std::vector<int8_t> limits(stretch.size() * NR_LANES);
        std::vector<Surroundings> lanes;
        // The results of neighbouring iterations are often next to each other in memory.
        // So threads that do neighbouring iterations at the same time would be slow, and
        // most of these series are long
        #pragma omp for schedule(guided, 8) collapse(2)
        for (size_t i = 0; i < begins.size() - 1; ++i)
            for (size_t j = 0; j < other_sides.size(); ++j) {
                Side const* const lane_side = &lane_sides[begins[i]];
                Side const& other = other_sides[j];
                size_t const nr_lanes = begins[i+1] - begins[i];
                lanes.clear();
                for (size_t lane = 0; lane < nr_lanes; ++lane) {
                    Surroundings const &a = lane_side[lane].surroundings, &b = other.surroundings;
                    lanes.push_back(Surroundings{a.normal_place + b.normal_place, a.joined_place + b.joined_place,
                        a.waste_at_edge + b.waste_at_edge, a.has_stone_below || b.has_stone_below});
                }
                copy_stored(column, board_column, next, stretch_number, lanes, limits.data());
                for (int nr_known = stretch.nr_rows() - 1; nr_known >= 0; --nr_known)
                    calculate_before_point(stretch, nr_known, limits.data());

                Side const &above = are_lanes_above ? *lane_side : other, &below = are_lanes_above ? other : *lane_side;
                // In the old board column no open point is next to a stone
                auto is_possible = [&](Result const& result) {
                    return !(above.has_rows && is_open_next_to_stone(above.nearest, result.top)) &&
                        !(below.has_rows && is_open_next_to_stone(below.nearest, result.bottom));
                };
                for (Result const& result: normal)
                    if (is_possible(result))
                        for (size_t lane = 0; lane < nr_lanes; ++lane)
                            to_normal[result.to + lane_side[lane].to_normal + other.to_normal] = limits[result.from * NR_LANES + lane];
                for (Result const& result: joined)
                    if (is_possible(result))
                        for (size_t lane = 0; lane < nr_lanes; ++lane)
                            to_joined[result.to + lane_side[lane].to_joined + other.to_joined] = limits[result.from * NR_LANES + lane];
            }
    }
}

inline void WasteLimits::copy_stored(BoardColumn const& column, int board_column, BoardColumn const* next, int stretch_number,
                                     std::vector<Surroundings> const& lanes, int8_t* limits) const {
    Stretch const& stretch = stretches_[stretch_number];
    StoredPlaces const& places = stored_[stretch_number];
    int const nr_known = stretch.nr_rows();
    size_t const normal_size = stretch.normal_size(nr_known), joined_size = stretch.joined_size(nr_known);
    int8_t* const normal = limits + stretch.normal(nr_known).start() * NR_LANES;
    // These tables are for a stone at the end of the window. Those patterns have the
    // highest numbers
    size_t const first_joined = normal_size - joined_size;
    int8_t* const joined = normal + normal_size * NR_LANES;
    bool const is_last = stretch_number + 1 == nr_stretches();

    for (size_t lane = 0; lane < lanes.size(); ++lane) {
        Surroundings const& surroundings = lanes[lane];
        size_t const place = places.normal.start() + surroundings.normal_place;
        if (is_last) {
            // The board may end here, or be wider
            int const width = board_column + 1;
            bool const can_end = !last_width_ || width >= first_width_;
            int const highest_waste = can_end ? (last_width_ ? budget(width) : 0) - surroundings.waste_at_edge : -INFINITE;
            int const added_reference = reference_waste(width) - reference_waste(board_column);
            for (size_t i = 0; i < normal_size; ++i) {
                int const limit = std::max<int>(next ? next->at_start[place + i] : int{IMPOSSIBLE}, highest_waste - window_edge_wastes_[i]);
                normal[i * NR_LANES + lane] = limit == IMPOSSIBLE ? IMPOSSIBLE :
                    limit >= NO_LIMIT ? NO_LIMIT : std::min<int>(limit + added_reference, NO_LIMIT);
            }
        } else {
            int8_t const* const from = &column.normal[stretch_number][place];
            for (size_t i = 0; i < normal_size; ++i) normal[i * NR_LANES + lane] = from[i];
        }
        // A new stone with a stone at its left is joined if there is a stone below the
        // one at its left
        if (surroundings.has_stone_below) {
            int8_t const* const from = column.joined[stretch_number].data() + places.joined.start() + surroundings.joined_place + first_joined;
            for (size_t i = 0; i < joined_size; ++i) joined[i * NR_LANES + lane] = from[i];
        } else
            for (size_t i = 0; i < joined_size; ++i)
                joined[i * NR_LANES + lane] = normal[(first_joined + i) * NR_LANES + lane];
    }
}

inline void WasteLimits::calculate_before_point(Stretch const& stretch, int nr_known, int8_t* limits) {
    // The limit before a point that adds this waste, which is at least -1. So this can't
    // become more than NO_LIMIT. For the other side see IMPOSSIBLE
    auto before = [](int8_t after, int8_t waste) -> int8_t {
        return after - (after != IMPOSSIBLE && after != NO_LIMIT ? waste : 0);
    };
    // The compiler can do this for many lanes at once, because everything fits in 8 bits
    for (Stretch::Dependency const& dependency: stretch.dependencies_[nr_known]) {
        int8_t* __restrict const to = limits + static_cast<size_t>(dependency.place) * NR_LANES;
        int8_t const* __restrict const after_stone = limits + static_cast<size_t>(dependency.after_stone) * NR_LANES;
        int8_t const* __restrict const after_empty = limits + static_cast<size_t>(dependency.after_empty) * NR_LANES;
        int8_t const stone_waste = dependency.stone_waste, empty_waste = dependency.empty_waste;
        if (dependency.can_be_empty)
            #pragma omp simd
            for (int lane = 0; lane < NR_LANES; ++lane) {
                int8_t const with_stone = before(after_stone[lane], stone_waste), with_empty = before(after_empty[lane], empty_waste);
                to[lane] = with_stone > with_empty ? with_stone : with_empty;
            }
        else
            #pragma omp simd
            for (int lane = 0; lane < NR_LANES; ++lane) to[lane] = before(after_stone[lane], stone_waste);
    }
}

#endif /* WASTE_LIMITS_HPP */
