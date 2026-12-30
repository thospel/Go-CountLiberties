// Looking ahead per strip of rows

#ifndef LOOK_AHEAD_HPP
#define LOOK_AHEAD_HPP

#include <algorithm>
#include <climits>
#include <cstdint>
#include <stdexcept>
#include <vector>

#include "board_rules.hpp"

/* ========================================================================= */

// What is known of a point in a strip of rows
enum Point { LIBERTY, OPEN, STONE, OUTSIDE_BOARD, UNKNOWN };

inline Point point(Patterns::Pattern pattern, int row) {
    return pattern.stones >> row & 1 ? STONE : pattern.open >> row & 1 ? OPEN : LIBERTY;
}

// The same rules as add_point(), but all stones between 2 stones may join
// unless the newest point is joined. The point above is unknown in the row that
// belongs to the strip above. Waste and chains are not counted there, so then it
// only matters which points are possible. Calls f(waste, new chains, new point) for
// each possible new point
template <class Function>
inline void add_point_in_strip(int height, int board_row, Point left, Point above, bool has_stone_below_left,
                               bool is_joined, Function const& f) {
    int const last_board_row = height - 1;
    if (!(board_row == 1 && above == STONE)) {
        int waste = (left == STONE && above == STONE) + 2 * (left == OPEN);
        if (left == STONE || above == STONE || above == UNKNOWN) f(waste, 0, LIBERTY);
        if (left != STONE && above != STONE) f(waste, 0, OPEN);
    }

    if ((board_row == 0 || board_row == last_board_row) && left != OPEN) return;
    if (board_row == last_board_row && above != STONE && above != UNKNOWN) return;
    if (board_row == 1 && above == LIBERTY) return;
    if (board_row == last_board_row - 1 && has_stone_below_left) return;

    int waste = (left == OUTSIDE_BOARD) + (board_row == 0) + (board_row == last_board_row) +
        (left == LIBERTY) + (above == LIBERTY);
    if (left == STONE && above == STONE) {
        if (!is_joined) f(waste, -1, STONE);
        f(waste + 2, 0, STONE);
    } else
        f(waste, left != STONE && above != STONE, STONE);
}

/* ========================================================================= */

// Checks if a column can still reach the end of a later board column, the target,
// without too much waste. See "Looking ahead" in README.md
class LookAhead {
  public:
    enum Target { BETWEEN_COLUMNS, RIGHT_EDGE };
    // Fewer strips drop more columns, but every extra row in a strip makes the
    // tables 2.4 times bigger
    static int const NR_STRIPS = 4;

    // The target is the end of the last of nr_board_columns board columns
    LookAhead(int height, int nr_board_columns, bool starts_at_left_edge, Target target,
              int most_waste, int nr_strips = NR_STRIPS);
    // Prepare for points in this board column (from 0)
    void go_to(int board_column);
    // Can this column, whose newest point is in this row, reach the target with
    // at most this waste, including what it already has?
    bool can_finish(Column const& column, int row, int waste) const;

  private:
    // For each front of a strip the highest room for every highest waste
    typedef std::vector<int8_t> Rooms;
    // The waste is not enough
    static int const NO_ROOM = -128;
    // The same in a sum over strips
    static int const NO_TOTAL_ROOM = -100000;

    struct Strip {
        // Except for the first strip the top row belongs to the strip above. It
        // is only there to know what is above the next row: its waste and chains
        // are not counted here
        int top_row, nr_rows;
        bool overlaps;
        // Index is the board column. The rooms at its start, for each pattern
        std::vector<Rooms> at_start;
        // The rooms in the current board column. Index is the number of rows of
        // this strip that are done. After the last one the point below the strip
        // is not yet done. Once it is the rooms are in at_start of the next one
        std::vector<Rooms> after_rows;
    };

    // In a board column the front consists of a pattern in the rows that are
    // done, one in the other rows, and whether the newest point is joined
    size_t nr_fronts(Strip const& strip, int nr_done) const {
        return patterns_.count(nr_done) * patterns_.count(strip.nr_rows - nr_done) * 2;
    }
    size_t front_number(Strip const& strip, int nr_done, size_t done, size_t not_done, bool is_joined) const {
        return (done * patterns_.count(strip.nr_rows - nr_done) + not_done) * 2 + is_joined;
    }
    Rooms rooms_at_target(Strip const& strip, Target target) const;
    // The rooms after the last row of the strip
    Rooms before_row_below(Strip const& strip, Rooms const& rooms) const;
    // The rooms before the point in this row of the strip is added
    Rooms before_point(Strip const& strip, Rooms const& rooms, int row, bool is_first_board_column) const;
    std::vector<Rooms> all_rows(Strip const& strip, Rooms const& at_end, bool is_first_board_column) const;
    // The rooms at the start of a board column
    Rooms at_start(Strip const& strip, Rooms const& before_first_row) const;
    static int most_strip_rows(int height, int nr_strips) {
        return (height + nr_strips - 1) / nr_strips + (nr_strips > 1);
    }

    int const height_, nr_board_columns_;
    bool const starts_at_left_edge_;
    // Number of different values for the highest waste
    int const nr_wastes_;
    Patterns const patterns_;
    std::vector<Strip> strips_;
    int board_column_ = -1;
};

inline LookAhead::LookAhead(int height, int nr_board_columns, bool starts_at_left_edge, Target target,
                     int most_waste, int nr_strips) :
    height_{height},
    nr_board_columns_{nr_board_columns},
    starts_at_left_edge_{starts_at_left_edge},
    nr_wastes_{most_waste + 1},
    patterns_{most_strip_rows(height, nr_strips)}
{
    for (int i = 0, first_own_row = 0; i < nr_strips; ++i) {
        // If the rows can't be divided equally the first strips are larger
        int const nr_own_rows = (height - first_own_row + nr_strips - i - 1) / (nr_strips - i);
        bool const overlaps = i > 0;
        strips_.push_back(Strip{first_own_row - overlaps, nr_own_rows + overlaps, overlaps,
                    std::vector<Rooms>(nr_board_columns + 1), std::vector<Rooms>()});
        first_own_row += nr_own_rows;
    }
    for (auto& strip: strips_) {
        strip.at_start[nr_board_columns] = rooms_at_target(strip, target);
        for (int board_column = nr_board_columns - 1; board_column >= 0; --board_column)
            strip.at_start[board_column] = at_start(strip, all_rows
                (strip, strip.at_start[board_column+1], starts_at_left_edge && board_column == 0)[0]);
    }
}

inline void LookAhead::go_to(int board_column) {
    board_column_ = board_column;
    for (auto& strip: strips_) {
        std::vector<Rooms>().swap(strip.after_rows);
        strip.after_rows = all_rows(strip, strip.at_start[board_column+1], starts_at_left_edge_ && board_column == 0);
    }
}

inline auto LookAhead::rooms_at_target(Strip const& strip, Target target) const -> Rooms {
    size_t const nr_patterns = patterns_.count(strip.nr_rows);
    Rooms rooms(nr_patterns * nr_wastes_, NO_ROOM);
    for (size_t number = 0; number < nr_patterns; ++number) {
        Patterns::Pattern const pattern = patterns_[number];
        int edge_waste = 0, nr_runs = 0;
        for (int row = strip.overlaps; row < strip.nr_rows; ++row) {
            Point here = point(pattern, row);
            edge_waste += here == STONE ? 1 : here == OPEN ? 2 : 0;
            nr_runs += here == STONE && (row == 0 || point(pattern, row - 1) != STONE);
        }
        // At the right edge there is 1 chain, which is counted in the top strip
        int room = target == RIGHT_EDGE ? !strip.overlaps : nr_runs;
        for (int waste = target == RIGHT_EDGE ? edge_waste : 0; waste < nr_wastes_; ++waste)
            rooms[number * nr_wastes_ + waste] = room;
    }
    return rooms;
}

// The point below the strip can still make a liberty of an open point
inline auto LookAhead::before_row_below(Strip const& strip, Rooms const& rooms) const -> Rooms {
    Rooms before(nr_fronts(strip, strip.nr_rows) * nr_wastes_, NO_ROOM);
    bool const has_row_below = strip.top_row + strip.nr_rows < height_;
    uint32_t const last_row = UINT32_C(1) << (strip.nr_rows - 1);
    for (size_t number = 0; number < patterns_.count(strip.nr_rows); ++number) {
        Patterns::Pattern const pattern = patterns_[number];
        int8_t* highest = &before[front_number(strip, strip.nr_rows, number, 0, false) * nr_wastes_];
        std::copy_n(&rooms[number * nr_wastes_], nr_wastes_, highest);
        if (!has_row_below || !(pattern.open & last_row)) continue;
        int8_t const* with_liberty = &rooms[patterns_.number(pattern.stones, pattern.open & ~last_row) * nr_wastes_];
        for (int waste = 0; waste < nr_wastes_; ++waste)
            highest[waste] = std::max(highest[waste], with_liberty[waste]);
    }
    return before;
}

inline auto LookAhead::at_start(Strip const& strip, Rooms const& before_first_row) const -> Rooms {
    size_t const nr_patterns = patterns_.count(strip.nr_rows);
    Rooms rooms(nr_patterns * nr_wastes_);
    for (size_t number = 0; number < nr_patterns; ++number)
        std::copy_n(&before_first_row[front_number(strip, 0, 0, number, false) * nr_wastes_], nr_wastes_,
                    &rooms[number * nr_wastes_]);
    return rooms;
}

inline auto LookAhead::before_point(Strip const& strip, Rooms const& rooms, int row, bool is_first_board_column) const -> Rooms {
    Rooms before(nr_fronts(strip, row) * nr_wastes_, NO_ROOM);
    int const board_row = strip.top_row + row;
    bool const is_last_row = row == strip.nr_rows - 1;
    bool const is_counted = row > 0 || !strip.overlaps;
    uint32_t const here = UINT32_C(1) << row, above_row = here >> 1;
    int lowest_room = 0, highest_room = 0;
    #pragma omp parallel for schedule(static) reduction(min:lowest_room) reduction(max:highest_room)
    for (size_t done_number = 0; done_number < patterns_.count(row); ++done_number) {
        Patterns::Pattern const done = patterns_[done_number];
        Point const above = row ? point(done, row - 1) : board_row ? UNKNOWN : OUTSIDE_BOARD;
        for (size_t number = 0; number < patterns_.count(strip.nr_rows - row); ++number) {
            // Row 0 of this pattern is the row of the new point
            Patterns::Pattern const not_done = patterns_[number];
            Point const left = is_first_board_column ? OUTSIDE_BOARD : point(not_done, 0);
            bool const has_stone_below_left = !is_first_board_column && (not_done.stones & 2);
            size_t const next_number = patterns_.number(not_done.stones >> 1, not_done.open >> 1);
            for (bool is_joined: { false, true }) {
                if (is_joined && !(above == STONE && left == STONE)) continue;
                int8_t* highest = &before[front_number(strip, row, done_number, number, is_joined) * nr_wastes_];
                add_point_in_strip(height_, board_row, left, above, has_stone_below_left, is_joined,
                                   [&](int point_waste, int new_chains, Point new_point) {
                    uint32_t stones = done.stones, open = done.open;
                    if (new_point == OPEN) open |= here;
                    if (new_point == STONE) {
                        stones |= here;
                        open &= ~above_row;
                    }
                    // The next strip knows if the last point of this one is joined
                    bool const joins_next = new_point == STONE && left == STONE && has_stone_below_left && !is_last_row;
                    int8_t const* after = &rooms
                        [front_number(strip, row + 1, patterns_.number(stones, open), next_number, joins_next) * nr_wastes_];
                    if (!is_counted) point_waste = new_chains = 0;
                    for (int waste = point_waste; waste < nr_wastes_; ++waste) {
                        int8_t room = after[waste - point_waste];
                        room = room == NO_ROOM ? room : room - new_chains;
                        highest[waste] = std::max(highest[waste], room);
                    }
                });
                // More waste never gives less room
                highest_room = std::max<int>(highest_room, highest[nr_wastes_ - 1]);
                for (int waste = 0; waste < nr_wastes_; ++waste)
                    if (highest[waste] != NO_ROOM) lowest_room = std::min<int>(lowest_room, highest[waste]);
            }
        }
    }
    // One more point could give a room that does not fit
    if (highest_room >= INT8_MAX || lowest_room <= NO_ROOM + 1)
        throw std::overflow_error("The room of a strip does not fit in 8 bits");
    return before;
}

inline auto LookAhead::all_rows(Strip const& strip, Rooms const& at_end, bool is_first_board_column) const -> std::vector<Rooms> {
    std::vector<Rooms> after_rows(strip.nr_rows + 1);
    after_rows[strip.nr_rows] = before_row_below(strip, at_end);
    for (int row = strip.nr_rows - 1; row >= 0; --row)
        after_rows[row] = before_point(strip, after_rows[row+1], row, is_first_board_column);
    return after_rows;
}

inline bool LookAhead::can_finish(Column const& column, int row, int waste) const {
    int const most_added = waste - column.waste;
    if (most_added < 0) return false;
    // Not in the tables. Keeping it is never wrong
    if (most_added >= nr_wastes_) return true;

    int const nr_strips = strips_.size();
    int8_t const* rooms[sizeof(Rows) * CHAR_BIT];
    int highest = 0;
    for (int i = 0; i < nr_strips; ++i) {
        Strip const& strip = strips_[i];
        Rows const rows = (static_cast<Rows>(1) << strip.nr_rows) - 1;
        Rows const stones = column.stones >> strip.top_row & rows, open = column.open >> strip.top_row & rows;
        int const nr_done = std::max(row + 1 - strip.top_row, 0);
        if (nr_done > strip.nr_rows)
            rooms[i] = &strip.at_start[board_column_+1][patterns_.number(stones, open) * nr_wastes_];
        else {
            Rows const done = (static_cast<Rows>(1) << nr_done) - 1;
            bool const is_joined = column.is_joined && nr_done > 0 && nr_done < strip.nr_rows;
            size_t const front = front_number
                (strip, nr_done, patterns_.number(stones & done, open & done),
                 patterns_.number(stones >> nr_done, open >> nr_done), is_joined);
            rooms[i] = &strip.after_rows[nr_done][front * nr_wastes_];
        }
        if (rooms[i][most_added] == NO_ROOM) return false;
        highest += rooms[i][most_added];
    }
    // Not even if every strip could use all waste
    if (highest < column.nr_chains) return false;
    if (nr_strips == 1) return true;

    // Divide the waste. The last strip can use all that is left
    int sums[2][sizeof(Rows) * CHAR_BIT * 2];
    for (int added = 0; added <= most_added; ++added)
        sums[0][added] = rooms[0][added] == NO_ROOM ? NO_TOTAL_ROOM : rooms[0][added];
    for (int i = 1; i < nr_strips; ++i) {
        int const* others = sums[(i-1) & 1];
        int* sum = sums[i & 1];
        bool const is_last = i == nr_strips - 1;
        std::fill_n(sum, most_added + 1, int{NO_TOTAL_ROOM});
        for (int here = 0; here <= most_added; ++here) {
            if (rooms[i][here] == NO_ROOM) continue;
            if (is_last) {
                if (others[most_added - here] + rooms[i][here] >= column.nr_chains) return true;
            } else
                for (int added = here; added <= most_added; ++added)
                    sum[added] = std::max(sum[added], others[added - here] + rooms[i][here]);
        }
    }
    return false;
}

#endif /* LOOK_AHEAD_HPP */
