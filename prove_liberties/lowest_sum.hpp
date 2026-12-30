// The lowest sum of waste and new chains that is still possible until the end of
// a later board column. See "Looking ahead with the sum" in README.md

#ifndef LOWEST_SUM_HPP
#define LOWEST_SUM_HPP

#include <algorithm>
#include <cstdint>
#include <stdexcept>
#include <vector>

#include "board_rules.hpp"
#include "look_ahead.hpp"

class LowestSum {
  public:
    // Not a sum that is possible
    static int const IMPOSSIBLE = 100;

    // Up to nr_board_columns board columns are looked ahead. subtracts_runs: at
    // the end the number of series of stones is subtracted
    LowestSum(int height, int nr_board_columns, int nr_strips, bool subtracts_runs);
    LowestSum(LowestSum const&) = delete;
    LowestSum& operator=(LowestSum const&) = delete;

    // The lowest waste plus change of the number of chains of all points that
    // still have to be added, when the newest point is in this row, until
    // nr_more board columns after this one are complete
    int until_end(Rows stones, Rows open, bool is_joined, int row, int nr_more) const {
        int sum = 0;
        size_t const nr_strips = strips_.size();
        StripAfterRow const* const strips = &strips_after_rows_[(nr_more * height_ + row) * nr_strips];
        for (size_t i = 0; i < nr_strips; ++i) {
            StripAfterRow const& strip = strips[i];
            Rows const strip_stones = stones >> strip.top_row, strip_open = open >> strip.top_row;
            size_t const done = patterns_.number(strip_stones & strip.done_rows, strip_open & strip.done_rows);
            size_t const not_done = patterns_.number(strip_stones >> strip.nr_done & strip.other_rows,
                                                     strip_open   >> strip.nr_done & strip.other_rows);
            sum += (is_joined ? strip.sums_if_joined : strip.sums)[done * strip.nr_not_done_patterns + not_done];
        }
        return sum;
    }
    // The same from a complete board column until nr_board_columns after it
    int from_complete(Rows stones, Rows open, int nr_board_columns) const {
        int sum = 0;
        for (size_t i = 0; i < strips_.size(); ++i) sum += of_strip(i, stones, open, nr_board_columns);
        return sum;
    }

    int nr_strips() const { return strips_.size(); }
    int nr_board_columns() const { return nr_board_columns_; }
    // The part of one strip in from_complete()
    int of_strip(int strip, Rows stones, Rows open, int nr_board_columns) const {
        Strip const& s = strips_[strip];
        return s.complete[nr_board_columns][patterns_.number(s.rows(stones), s.rows(open))];
    }
    // The lowest of_strip() for any front
    int lowest_of_strip(int strip, int nr_board_columns) const {
        auto const& sums = strips_[strip].complete[nr_board_columns];
        return *std::min_element(sums.begin(), sums.end());
    }
    // The row below the strip
    int end_row(int strip) const { return strips_[strip].top_row + strips_[strip].nr_rows; }

  private:
    typedef std::vector<int8_t> Sums;

    struct Strip {
        Rows rows(Rows board_rows) const { return board_rows >> top_row & ((static_cast<Rows>(1) << nr_rows) - 1); }

        // Except for the first strip the top row belongs to the strip above, see
        // LookAhead
        int top_row, nr_rows;
        bool overlaps;
        // Index is the number of board columns until the end. For every pattern
        std::vector<Sums> complete;
        // Index is the number of board columns until the end after this one, then
        // the number of rows that are done. For every pattern in the rows that
        // are done and every pattern in the others. In the second one the newest
        // point is joined
        std::vector<std::vector<Sums>> after_rows, after_joined;
    };

    // The table of a strip when the newest point is in a certain row of the board
    struct StripAfterRow {
        // If the newest point is not in this strip it does not matter if it is joined
        int8_t const* sums;
        int8_t const* sums_if_joined;
        size_t nr_not_done_patterns;
        // Both without the rows above them
        Rows done_rows, other_rows;
        int top_row, nr_done;
    };

    Sums before_row_below(Strip const& strip, Sums const& sums) const;
    Sums before_point(Strip const& strip, Sums const& sums, Sums const& sums_if_joined, int row, bool is_joined) const;

    int const height_, nr_board_columns_;
    Patterns const patterns_;
    std::vector<Strip> strips_;
    // Index is board columns after this one, then the row, then the strip
    std::vector<StripAfterRow> strips_after_rows_;
};

inline LowestSum::LowestSum(int height, int nr_board_columns, int nr_strips, bool subtracts_runs) :
    height_{height},
    nr_board_columns_{nr_board_columns},
    patterns_{(height + nr_strips - 1) / nr_strips + (nr_strips > 1)}
{
    for (int i = 0, first_own_row = 0; i < nr_strips; ++i) {
        int const nr_own_rows = (height - first_own_row + nr_strips - i - 1) / (nr_strips - i);
        bool const overlaps = i > 0;
        Strip strip{first_own_row - overlaps, nr_own_rows + overlaps, overlaps, {}, {}, {}};
        first_own_row += nr_own_rows;

        Sums at_end(patterns_.count(strip.nr_rows), 0);
        if (subtracts_runs)
            for (size_t number = 0; number < at_end.size(); ++number) {
                Rows const stones = patterns_[number].stones;
                // A series that starts in the extra row is counted in the strip above
                at_end[number] = -count_rows(stones & ~(stones << 1) & ~static_cast<Rows>(overlaps));
            }
        strip.complete.push_back(at_end);
        for (int nr_more = 0; nr_more < nr_board_columns; ++nr_more) {
            std::vector<Sums> after_rows(strip.nr_rows + 1), after_joined(strip.nr_rows + 1);
            after_rows[strip.nr_rows] = before_row_below(strip, strip.complete[nr_more]);
            for (int row = strip.nr_rows - 1; row >= 0; --row) {
                after_rows[row] = before_point(strip, after_rows[row+1], after_joined[row+1], row, false);
                if (row) after_joined[row] = before_point(strip, after_rows[row+1], after_joined[row+1], row, true);
            }
            strip.complete.push_back(after_rows[0]);
            strip.after_rows.push_back(std::move(after_rows));
            strip.after_joined.push_back(std::move(after_joined));
        }
        strips_.push_back(std::move(strip));
    }

    for (int nr_more = 0; nr_more < nr_board_columns; ++nr_more)
        for (int row = 0; row < height; ++row)
            for (Strip const& strip: strips_) {
                // Is the point below the strip done too?
                bool const is_complete = row + 1 > strip.top_row + strip.nr_rows || row + 1 == height;
                int const nr_done = std::min(std::max(row + 1 - strip.top_row, 0), strip.nr_rows), nr_others = strip.nr_rows - nr_done;
                Sums const& sums = is_complete ? strip.complete[nr_more] : strip.after_rows[nr_more][nr_done];
                bool const can_be_joined = nr_done > 0 && nr_others > 0;
                strips_after_rows_.push_back(StripAfterRow{
                    sums.data(), can_be_joined ? strip.after_joined[nr_more][nr_done].data() : sums.data(), patterns_.count(nr_others),
                    (static_cast<Rows>(1) << nr_done) - 1, (static_cast<Rows>(1) << nr_others) - 1, strip.top_row, nr_done});
            }
}

// The point below the strip can still make a liberty of an open point
inline auto LowestSum::before_row_below(Strip const& strip, Sums const& sums) const -> Sums {
    Sums before = sums;
    if (strip.top_row + strip.nr_rows == height_) return before;
    uint32_t const last_row = UINT32_C(1) << (strip.nr_rows - 1);
    for (size_t number = 0; number < before.size(); ++number) {
        Patterns::Pattern const pattern = patterns_[number];
        if (pattern.open & last_row)
            before[number] = std::min(sums[number], sums[patterns_.number(pattern.stones, pattern.open & ~last_row)]);
    }
    return before;
}

// The sums before the point in this row of the strip is added. The first board
// column of a board needs no special tables: a liberty at the left costs the same
// as the edge, and allows more
inline auto LowestSum::before_point(Strip const& strip, Sums const& sums, Sums const& sums_if_joined,
                                    int row, bool is_joined) const -> Sums {
    size_t const nr_not_done = patterns_.count(strip.nr_rows - row), nr_next = patterns_.count(strip.nr_rows - row - 1);
    Sums before(patterns_.count(row) * nr_not_done, IMPOSSIBLE);
    int const board_row = strip.top_row + row;
    bool const is_counted = row > 0 || !strip.overlaps;
    uint32_t const here = UINT32_C(1) << row, above_row = here >> 1;
    int lowest = 0;
    #pragma omp parallel for schedule(static) reduction(min:lowest)
    for (size_t done_number = 0; done_number < patterns_.count(row); ++done_number) {
        Patterns::Pattern const done = patterns_[done_number];
        Point const above = row ? point(done, row - 1) : board_row ? UNKNOWN : OUTSIDE_BOARD;
        if (is_joined && above != STONE) continue;
        for (size_t number = 0; number < nr_not_done; ++number) {
            Patterns::Pattern const not_done = patterns_[number];
            Point const left = point(not_done, 0);
            if (is_joined && left != STONE) continue;
            bool const has_stone_below_left = not_done.stones & 2;
            size_t const next_number = patterns_.number(not_done.stones >> 1, not_done.open >> 1);
            int best = IMPOSSIBLE;
            add_point_in_strip(height_, board_row, left, above, has_stone_below_left, is_joined,
                               [&](int waste, int new_chains, Point new_point) {
                uint32_t stones = done.stones, open = done.open;
                if (new_point == OPEN) open |= here;
                if (new_point == STONE) {
                    stones |= here;
                    open &= ~above_row;
                }
                bool const joins_next = new_point == STONE && left == STONE && has_stone_below_left && row + 1 < strip.nr_rows;
                int const after = (joins_next ? sums_if_joined : sums)[patterns_.number(stones, open) * nr_next + next_number];
                if (after != IMPOSSIBLE) best = std::min(best, after + (is_counted ? waste + new_chains : 0));
            });
            if (best < IMPOSSIBLE) lowest = std::min(lowest, best);
            before[done_number * nr_not_done + number] = best;
        }
    }
    if (lowest < INT8_MIN / 2) throw std::overflow_error("The lowest sum of a strip does not fit in 8 bits");
    return before;
}

#endif /* LOWEST_SUM_HPP */
