// Checks if a column can still be put against one of many right parts. See
// "Looking ahead to the right parts" in README.md

#ifndef CONTACT_LOOK_AHEAD_HPP
#define CONTACT_LOOK_AHEAD_HPP

#include <algorithm>
#include <climits>
#include <cstdint>
#include <cstdlib>
#include <cstring>
#include <new>
#include <stdexcept>
#include <utility>
#include <vector>

#include <omp.h>

#include "board_rules.hpp"
#include "look_ahead.hpp"
#include "packed_columns.hpp"

// Right parts that are treated as one: any of their fronts can be combined with
// the lowest waste and the fewest chains
template <class Packed>
struct RightGroup {
    LongList<Packed> columns;
    int waste, nr_chains;
};

// The tables have for each front of a strip and each room: for all groups next to
// each other the lowest waste that gives at least that room. Each group has its
// own lane, so the computer can handle 16 or 32 groups at once. Lane 0 is the
// lowest of all groups.
// Here the room of a strip is: contacts at the end that can join chains, minus the
// series of stones in the front, minus the starts of chains plus the joins until
// the end, minus what the group needs from this strip
class ContactLookAhead {
  public:
    // The number of lanes is a multiple of this
    static int const LANES_AT_ONCE = 32;

    // The groups are put at the end of nr_board_columns board columns. The total
    // relative waste of a complete board is at most budget
    template <class Packed>
    ContactLookAhead(ColumnFormat<Packed> const& format, int nr_board_columns, int nr_strips, int budget,
                     std::vector<RightGroup<Packed>>&& groups);
    // Prepare for points in this board column (from 0). They must be done in order
    // but an earlier one can be done again
    void go_to(int board_column);
    // The rows of a board column are done in blocks. Prepare for points in the rows from
    // first_row until end_row, which is at most end_of_block(first_row)
    void go_to_rows(int first_row, int end_row);
    // The points in all rows before end_row are added to all columns. Frees the memory of
    // the tables for these rows
    void forget_rows(int end_row);
    // The block is at most KEPT_ROWS rows, in one strip
    int end_of_block(int first_row) const;
    // Can this column, whose newest point is in this row, be put against any right
    // part? Not for the first board column of a board. Columns that follow each other
    // are tested faster if they are equal outside the strip of the newest point
    bool can_finish(Column const& column, int row) const;
    bool has_groups() const { return nr_groups_ > 0; }

  private:
    // No right part can be reached. Two of these fit in 8 bits, and it is more
    // than any budget
    static int const NEVER = 100;
    // In the middle of a board column only the tables after every third row of a strip
    // stay in memory. The ones between these are made again for each block of rows
    static int const KEPT_ROWS = 3;

    // Aligned memory without initial value
    class Wastes {
      public:
        Wastes() {}
        explicit Wastes(size_t size) : size_{size} {
            if (posix_memalign(reinterpret_cast<void**>(&bytes_), 64, std::max<size_t>(size, 1))) throw std::bad_alloc();
        }
        Wastes(Wastes&& other) { *this = std::move(other); }
        Wastes& operator=(Wastes&& other) {
            std::swap(bytes_, other.bytes_);
            std::swap(size_, other.size_);
            return *this;
        }
        ~Wastes() { free(bytes_); }
        uint8_t* get() const { return bytes_; }
        size_t size() const { return size_; }

      private:
        uint8_t* bytes_ = nullptr;
        size_t size_ = 0;
    };
    struct Table {
        // Any room below the lowest one costs the same as the lowest one
        int lowest_room = 0, nr_rooms = 0;
        Wastes wastes;
    };
    struct Strip {
        // Except for the first strip the top row belongs to the strip above, see
        // LookAhead
        int top_row, nr_rows;
        Rows counted_rows;
        // For each group the different fronts in these rows, and how much of the
        // contacts it needs are asked from this strip
        std::vector<std::vector<Patterns::Pattern>> fronts_by_group;
        std::vector<int> needed_by_group;
        // Index is the board column. For complete board columns
        std::vector<Table> at_start;
        // In the current board column, index is the number of rows that are done.
        // In the second one the newest point is joined. That only has the fronts
        // for which this is possible: with a stone in the last row that is done and
        // in the first one that isn't
        std::vector<Table> after_rows, after_joined;
    };
    // Tables of all strips but one, combined
    struct OtherStrips {
        std::vector<uint8_t const*> made_from;
        int lowest_room = 0, nr_rooms = 0;
        Wastes wastes;
    };
    struct FromTable {
        uint8_t const* wastes;
        int lowest_room, nr_rooms;
    };

    // Calls f(number of the strip) for all strips at the same time. What f calls can
    // divide its work into more tasks, for threads that have nothing to do
    template <class Function>
    void for_each_strip(Function const& f) const {
        #pragma omp parallel
        #pragma omp single
        for (size_t i = 0; i < strips_.size(); ++i) {
            #pragma omp task default(shared) firstprivate(i)
            f(i);
        }
    }
    // Into how many tasks to divide the work on a table of this size
    static int nr_tasks(size_t nr_bytes) {
        size_t const BYTES_PER_TASK = 32 << 10, MOST_TASKS = 32;
        return std::min(nr_bytes / BYTES_PER_TASK + 1, MOST_TASKS);
    }
    static int most_strip_rows(int height, int nr_strips) {
        return (height + nr_strips - 1) / nr_strips + (nr_strips > 1);
    }
    int count_counted_runs(Strip const& strip, Rows stones) const { return count_rows(stones & ~(stones << 1) & strip.counted_rows); }
    // Of all patterns of this many rows, how many have no stone in the last one.
    // These have the lowest numbers
    size_t nr_without_last(int nr_rows) const { return nr_without_last_[nr_rows]; }
    // Of the patterns below this number, how many have a stone in the first row
    size_t nr_with_first(size_t number) const { return nr_with_first_[number]; }

    // new_lowest[lane] = min(new_lowest[lane], wastes[lane] + added)
    void lower(uint8_t* __restrict lowest, uint8_t const* __restrict wastes, int added) const {
        for (int begin = 0; begin < nr_lanes_; begin += LANES_AT_ONCE)
            for (int lane = begin; lane < begin + LANES_AT_ONCE; ++lane) {
                uint8_t const waste = wastes[lane] + added;
                lowest[lane] = std::min(lowest[lane], waste);
            }
    }
    // Is the sum in any lane except 0 at most this waste?
    bool is_any_within(uint8_t const* __restrict a, uint8_t const* __restrict b, int most_waste) const {
        uint8_t const most = most_waste;
        for (int begin = 0; begin < nr_lanes_; begin += LANES_AT_ONCE) {
            uint8_t nr_within = 0;
            for (int lane = begin; lane < begin + LANES_AT_ONCE; ++lane)
                nr_within += static_cast<uint8_t>(a[lane] + b[lane]) <= most;
            if (nr_within > (begin == 0 && static_cast<uint8_t>(a[0] + b[0]) <= most)) return true;
        }
        return false;
    }

    // The tables for the end of the last board column
    Table table_at_end(size_t strip_number) const;
    // Leaves out rooms that no front needs separately
    Table without_unused_rooms(Table const& table, size_t nr_fronts) const;
    Table before_row_below(Strip const& strip, Table const& table) const;
    // Before the point in this row of the strip is added
    Table before_point(Strip const& strip, Table const& after, Table const& after_if_joined, int row, bool is_joined) const;
    // The table at the start of a board column. Or if keeps_rows: stores the ones in the
    // middle that are kept in after_rows and after_joined, and returns an empty table
    Table make_rows(Strip& strip, Table const& at_end, bool keeps_rows) const;
    void make_missing_rows(Strip& strip, int nr_done) const;
    static void forget(Strip& strip, int nr_done) {
        strip.after_rows[nr_done] = Table();
        strip.after_joined[nr_done] = Table();
    }
    FromTable find(Strip const& strip, Column const& column, int row) const;
    void combine(OtherStrips& others, FromTable const* tables, int nr_tables) const;

    int const height_, nr_board_columns_, budget_;
    Patterns const patterns_;
    std::vector<size_t> nr_without_last_, nr_with_first_;
    int nr_groups_ = 0, nr_lanes_ = 0;
    std::vector<int> wastes_by_group_;
    // The highest waste that can still be added at the start, and the highest that
    // is stored. A column with a negative waste has more left than any right part
    // of which the waste is not negative
    int most_added_ = INT_MIN, most_stored_ = 0;
    int board_column_ = 0;
    std::vector<Strip> strips_;
    // Many columns have the same rows outside the strip of the newest point. For
    // each thread
    static int const NR_REMEMBERED = 256;
    mutable std::vector<std::vector<OtherStrips>> remembered_;
};

template <class Packed>
ContactLookAhead::ContactLookAhead(ColumnFormat<Packed> const& format, int nr_board_columns, int nr_strips, int budget,
                                   std::vector<RightGroup<Packed>>&& groups) :
    height_{format.height()},
    nr_board_columns_{nr_board_columns},
    budget_{budget},
    patterns_{most_strip_rows(height_, nr_strips)}
{
    // The relative waste can be negative, but seldom less than this
    int const LOWEST_WASTE = -2;
    int const nr_rows = most_strip_rows(height_, nr_strips);
    for (int rows = 0; rows <= nr_rows; ++rows) {
        size_t number = patterns_.count(rows);
        while (rows && number && patterns_[number-1].stones >> (rows - 1) & 1) --number;
        nr_without_last_.push_back(number);
    }
    nr_with_first_.push_back(0);
    for (size_t number = 0; number < patterns_.count(nr_rows); ++number)
        nr_with_first_.push_back(nr_with_first_.back() + (patterns_[number].stones & 1));

    // Each board column may waste 1 more. Right parts are never left out here
    for (auto const& group: groups)
        if (budget + nr_board_columns - group.waste < 0) throw std::logic_error("A right part wastes too much");
    nr_groups_ = groups.size();
    if (!nr_groups_) return;
    nr_lanes_ = (1 + nr_groups_ + LANES_AT_ONCE - 1) / LANES_AT_ONCE * LANES_AT_ONCE;
    // The contacts must connect the chains of both sides
    std::vector<int> still_needed;
    for (auto const& group: groups) {
        wastes_by_group_.push_back(group.waste);
        most_added_ = std::max(most_added_, budget + nr_board_columns - group.waste);
        still_needed.push_back(group.nr_chains - 1);
    }
    most_stored_ = most_added_ - LOWEST_WASTE;
    if (most_stored_ + height_ / 2 >= NEVER) throw std::out_of_range("The waste does not fit in 8 bits");

    std::vector<int> const bounds = strip_bounds(height_, nr_strips);
    for (int i = 0; i < nr_strips; ++i) {
        bool const overlaps = i > 0;
        Strip strip;
        strip.top_row = bounds[i] - overlaps;
        strip.nr_rows = bounds[i+1] - strip.top_row;
        strip.counted_rows = ((static_cast<Rows>(1) << strip.nr_rows) - 1) & ~static_cast<Rows>(overlaps);
        strip.at_start.resize(nr_board_columns + 1);
        strip.fronts_by_group.resize(nr_groups_);
        strip.needed_by_group.resize(nr_groups_);
        strips_.push_back(std::move(strip));
    }
    #pragma omp parallel for schedule(dynamic, 1)
    for (int group = 0; group < nr_groups_; ++group)
        for (int i = nr_strips - 1; i >= 0; --i) {
            Strip& strip = strips_[i];
            Rows const rows = (static_cast<Rows>(1) << strip.nr_rows) - 1;
            std::vector<std::pair<Rows, Rows>> fronts;
            for (Packed packed: groups[group].columns) {
                Column const column = format.unpack(packed);
                fronts.emplace_back(upside_down_rows(column.stones, height_) >> strip.top_row & rows,
                                    upside_down_rows(column.open,   height_) >> strip.top_row & rows);
            }
            std::sort(fronts.begin(), fronts.end());
            fronts.erase(std::unique(fronts.begin(), fronts.end()), fronts.end());
            // The number of series is the most this strip can be asked for. The top
            // strip gets the rest. This only divides the numbers equally, it
            // doesn't change the sum
            int needed = 0;
            std::vector<Patterns::Pattern> patterns;
            for (auto const& front: fronts) {
                patterns.push_back(Patterns::Pattern{static_cast<uint32_t>(front.first), static_cast<uint32_t>(front.second)});
                needed = std::max(needed, count_counted_runs(strip, front.first));
            }
            if (i == 0) needed = still_needed[group];
            still_needed[group] -= needed;
            strip.fronts_by_group[group] = std::move(patterns);
            strip.needed_by_group[group] = needed;
        }
    std::vector<RightGroup<Packed>>().swap(groups);

    for_each_strip([&](size_t i) {
        Table table = table_at_end(i);
        for (int board_column = nr_board_columns - 1; board_column >= 0; --board_column) {
            Table earlier = make_rows(strips_[i], table, false);
            // The last one is made again when it is needed
            if (board_column + 1 < nr_board_columns) strips_[i].at_start[board_column+1] = std::move(table);
            table = std::move(earlier);
        }
        strips_[i].at_start[0] = std::move(table);
    });
    remembered_.resize(omp_get_max_threads());
    for (auto& by_thread: remembered_) by_thread.resize(NR_REMEMBERED);
}

inline auto ContactLookAhead::table_at_end(size_t strip_number) const -> Table {
    Strip const& strip = strips_[strip_number];
    size_t const nr_patterns = patterns_.count(strip.nr_rows);
    int const most_needed = *std::max_element(strip.needed_by_group.begin(), strip.needed_by_group.end());
    int const least_needed = *std::min_element(strip.needed_by_group.begin(), strip.needed_by_group.end());
    Table table;
    table.lowest_room = -most_needed - (strip.nr_rows + 1) / 2;
    table.nr_rooms = strip.nr_rows - least_needed - table.lowest_room + 1;
    size_t const front_size = static_cast<size_t>(table.nr_rooms) * nr_lanes_;
    table.wastes = Wastes(nr_patterns * front_size);
    #pragma omp taskloop default(shared) num_tasks(nr_tasks(table.wastes.size()))
    for (size_t number = 0; number < nr_patterns; ++number) {
        uint8_t* const lowest = table.wastes.get() + number * front_size;
        memset(lowest, NEVER, front_size);
        Rows const stones = patterns_[number].stones, open = patterns_[number].open, counted = strip.counted_rows;
        int const nr_runs = count_counted_runs(strip, stones);
        for (int group = 0; group < nr_groups_; ++group) {
            // The difference between groups is counted once
            int const group_waste = strip_number ? 0 : most_added_ - (budget_ + nr_board_columns_ - wastes_by_group_[group]);
            for (Patterns::Pattern right: strip.fronts_by_group[group]) {
                int const waste = group_waste +
                    count_rows(stones & ~right.stones & ~right.open & counted) +
                    count_rows(right.stones & ~stones & ~open & counted) +
                    2 * count_rows(open & ~right.stones & counted) +
                    2 * count_rows(right.open & ~stones & counted);
                int const room = count_rows(stones & right.stones & counted) - strip.needed_by_group[group] - nr_runs;
                if (waste > most_stored_) continue;
                uint8_t& in_lane = lowest[(room - table.lowest_room) * nr_lanes_ + group + 1];
                in_lane = std::min<int>(in_lane, waste);
            }
        }
        // More room is also good
        for (int room = table.nr_rooms - 2; room >= 0; --room)
            lower(lowest + room * nr_lanes_, lowest + (room + 1) * nr_lanes_, 0);
        for (int room = 0; room < table.nr_rooms; ++room) {
            uint8_t* const lanes = lowest + room * nr_lanes_;
            lanes[0] = *std::min_element(lanes + 1, lanes + nr_groups_ + 1);
        }
    }
    return without_unused_rooms(table, nr_patterns);
}

inline auto ContactLookAhead::without_unused_rooms(Table const& table, size_t nr_fronts) const -> Table {
    // Is this room possible for any front, and does the next one cost more?
    std::vector<char> is_possible(table.nr_rooms, 0), next_differs(table.nr_rooms, 0);
    size_t const front_size = static_cast<size_t>(table.nr_rooms) * nr_lanes_;
    size_t const nr_parts = nr_tasks(table.wastes.size());
    #pragma omp taskloop default(shared) grainsize(1)
    for (size_t part = 0; part < nr_parts; ++part) {
        std::vector<char> possible(table.nr_rooms, 0), differs(table.nr_rooms, 0);
        for (size_t front = part * nr_fronts / nr_parts; front < (part + 1) * nr_fronts / nr_parts; ++front)
            for (int room = 0; room < table.nr_rooms; ++room) {
                uint8_t const* const lanes = table.wastes.get() + front * front_size + room * nr_lanes_;
                if (!possible[room]) possible[room] = lanes[0] != NEVER;
                if (!differs[room] && room + 1 < table.nr_rooms) differs[room] = memcmp(lanes, lanes + nr_lanes_, nr_lanes_) != 0;
            }
        #pragma omp critical
        for (int room = 0; room < table.nr_rooms; ++room) {
            is_possible[room]  |= possible[room];
            next_differs[room] |= differs[room];
        }
    }
    int first = 0, last = table.nr_rooms - 1;
    while (last > 0 && !is_possible[last]) --last;
    while (first < last && !next_differs[first]) ++first;
    Table result;
    result.lowest_room = table.lowest_room + first;
    result.nr_rooms = last - first + 1;
    size_t const result_size = static_cast<size_t>(result.nr_rooms) * nr_lanes_;
    result.wastes = Wastes(nr_fronts * result_size);
    #pragma omp taskloop default(shared) num_tasks(nr_tasks(result.wastes.size()))
    for (size_t front = 0; front < nr_fronts; ++front)
        memcpy(result.wastes.get() + front * result_size, table.wastes.get() + front * front_size + first * nr_lanes_, result_size);
    return result;
}

// The point below the strip can still make a liberty of an open point
inline auto ContactLookAhead::before_row_below(Strip const& strip, Table const& table) const -> Table {
    Table before;
    before.lowest_room = table.lowest_room;
    before.nr_rooms = table.nr_rooms;
    before.wastes = Wastes(table.wastes.size());
    memcpy(before.wastes.get(), table.wastes.get(), table.wastes.size());
    if (strip.top_row + strip.nr_rows == height_) return before;
    size_t const front_size = static_cast<size_t>(table.nr_rooms) * nr_lanes_;
    uint32_t const last_row = UINT32_C(1) << (strip.nr_rows - 1);
    #pragma omp taskloop default(shared) num_tasks(nr_tasks(before.wastes.size()))
    for (size_t number = 0; number < patterns_.count(strip.nr_rows); ++number) {
        Patterns::Pattern const pattern = patterns_[number];
        if (!(pattern.open & last_row)) continue;
        size_t const with_liberty = patterns_.number(pattern.stones, pattern.open & ~last_row);
        for (int room = 0; room < table.nr_rooms; ++room)
            lower(before.wastes.get() + number * front_size + room * nr_lanes_,
                  table.wastes.get() + with_liberty * front_size + room * nr_lanes_, 0);
    }
    return before;
}

inline auto ContactLookAhead::before_point(Strip const& strip, Table const& after, Table const& after_if_joined,
                                           int row, bool is_joined) const -> Table {
    size_t const nr_done = patterns_.count(row), nr_not_done = patterns_.count(strip.nr_rows - row);
    size_t const nr_next = patterns_.count(strip.nr_rows - row - 1);
    int const board_row = strip.top_row + row;
    uint32_t const here = UINT32_C(1) << row, above_row = here >> 1;
    bool const is_counted = strip.counted_rows & here;
    // Only fronts for which this is possible are in the table
    size_t const first_done = is_joined ? nr_without_last(row) : 0;
    size_t const not_done_in_table = is_joined ? nr_with_first(nr_not_done) : nr_not_done;
    size_t const nr_fronts = (nr_done - first_done) * not_done_in_table;
    // The same for the next table
    bool const may_join_next = row + 1 < strip.nr_rows;
    size_t const next_first_done = may_join_next ? nr_without_last(row + 1) : 0;
    size_t const next_joined_size = nr_with_first(nr_next);

    // A point changes the room, relative to the number of series, by at most 3
    int const MOST_CHANGE = 3;
    int lowest_room = after.lowest_room, end_room = after.lowest_room + after.nr_rooms;
    if (after_if_joined.nr_rooms) {
        lowest_room = std::min(lowest_room, after_if_joined.lowest_room);
        end_room    = std::max(end_room,    after_if_joined.lowest_room + after_if_joined.nr_rooms);
    }
    Table before;
    before.lowest_room = lowest_room - MOST_CHANGE;
    before.nr_rooms = end_room + MOST_CHANGE - before.lowest_room;
    size_t const front_size = static_cast<size_t>(before.nr_rooms) * nr_lanes_;
    before.wastes = Wastes(nr_fronts * front_size);

    #pragma omp taskloop default(shared) num_tasks(nr_tasks(before.wastes.size()))
    for (size_t done_number = first_done; done_number < nr_done; ++done_number) {
        Patterns::Pattern const done = patterns_[done_number];
        Point const above = row ? point(done, row - 1) : board_row ? UNKNOWN : OUTSIDE_BOARD;
        for (size_t number = 0; number < nr_not_done; ++number) {
            Patterns::Pattern const not_done = patterns_[number];
            Point const left = point(not_done, 0);
            if (is_joined && left != STONE) continue;
            size_t const front = (done_number - first_done) * not_done_in_table + (is_joined ? nr_with_first(number) : number);
            uint8_t* const lowest = before.wastes.get() + front * front_size;
            memset(lowest, NEVER, front_size);
            bool const has_stone_below_left = not_done.stones & 2;
            Rows const next_stones = not_done.stones >> 1;
            size_t const next_number = patterns_.number(next_stones, not_done.open >> 1);
            int const nr_runs = count_counted_runs(strip, done.stones) +
                count_counted_runs(strip, static_cast<Rows>(not_done.stones) << row);
            add_point_in_strip(height_, board_row, left, above, has_stone_below_left, is_joined,
                               [&](int waste, int new_chains, Point new_point) {
                uint32_t stones = done.stones, open = done.open;
                if (new_point == OPEN) open |= here;
                if (new_point == STONE) {
                    stones |= here;
                    open &= ~above_row;
                }
                if (!is_counted) waste = new_chains = 0;
                size_t const next_done = patterns_.number(stones, open);
                bool const joins_next = new_point == STONE && left == STONE && has_stone_below_left && may_join_next;
                Table const& next = joins_next ? after_if_joined : after;
                size_t const next_front = joins_next ?
                    (next_done - next_first_done) * next_joined_size + nr_with_first(next_number) :
                    next_done * nr_next + next_number;
                int const next_runs = count_counted_runs(strip, stones) + count_counted_runs(strip, next_stones << (row + 1));
                // room before = room after + change
                int const change = next_runs - nr_runs - new_chains;
                uint8_t const* const next_wastes = next.wastes.get() + next_front * next.nr_rooms * nr_lanes_;
                for (int room = 0; room < before.nr_rooms; ++room) {
                    int const next_room = room + before.lowest_room - change - next.lowest_room;
                    if (next_room >= next.nr_rooms) break;
                    lower(lowest + room * nr_lanes_, next_wastes + std::max(next_room, 0) * nr_lanes_, waste);
                }
            });
            uint8_t const most_stored = most_stored_;
            for (size_t i = 0; i < front_size; ++i) lowest[i] = lowest[i] > most_stored ? uint8_t{NEVER} : lowest[i];
        }
    }
    return without_unused_rooms(before, nr_fronts);
}

inline auto ContactLookAhead::make_rows(Strip& strip, Table const& at_end, bool keeps_rows) const -> Table {
    std::vector<Table> after_rows(strip.nr_rows + 1), after_joined(strip.nr_rows + 1);
    after_rows[strip.nr_rows] = before_row_below(strip, at_end);
    int const last_to_make = keeps_rows ? KEPT_ROWS : 0;
    for (int row = strip.nr_rows - 1; row >= last_to_make; --row) {
        after_rows[row] = before_point(strip, after_rows[row+1], after_joined[row+1], row, false);
        if (row) after_joined[row] = before_point(strip, after_rows[row+1], after_joined[row+1], row, true);
        if (!keeps_rows || (row + 1 < strip.nr_rows && (row + 1) % KEPT_ROWS)) {
            after_rows[row+1] = Table();
            after_joined[row+1] = Table();
        }
    }
    if (!keeps_rows) return std::move(after_rows[0]);
    strip.after_rows = std::move(after_rows);
    strip.after_joined = std::move(after_joined);
    return Table();
}

inline void ContactLookAhead::make_missing_rows(Strip& strip, int nr_done) const {
    int row = nr_done;
    while (!strip.after_rows[row].nr_rooms) ++row;
    while (row-- > nr_done) {
        strip.after_rows[row] = before_point(strip, strip.after_rows[row+1], strip.after_joined[row+1], row, false);
        if (row) strip.after_joined[row] = before_point(strip, strip.after_rows[row+1], strip.after_joined[row+1], row, true);
    }
}

inline void ContactLookAhead::go_to(int board_column) {
    board_column_ = board_column;
    for_each_strip([&](size_t i) {
        Strip& strip = strips_[i];
        strip.after_rows.clear();
        strip.after_joined.clear();
        for (int before = 0; before < board_column; ++before) strip.at_start[before] = Table();
        if (!strip.at_start[board_column+1].nr_rooms) strip.at_start[board_column+1] = table_at_end(i);
    });
}

inline int ContactLookAhead::end_of_block(int first_row) const {
    // The strip that has this row, and not as the one that belongs to the strip above
    size_t i = strips_.size() - 1;
    while (i && first_row <= strips_[i].top_row) --i;
    Strip const& strip = strips_[i];
    int const nr_kept_before = (first_row - strip.top_row) / KEPT_ROWS;
    int const end_row = strip.top_row + std::min((nr_kept_before + 1) * KEPT_ROWS, strip.nr_rows);
    // The last row belongs to the next strip too, and needs tables of both. To have few
    // tables of this strip at that moment that row is a block of its own
    bool const is_shared = end_row == strip.top_row + strip.nr_rows && end_row < height_;
    return is_shared && first_row < end_row - 1 ? end_row - 1 : end_row;
}

inline void ContactLookAhead::go_to_rows(int first_row, int end_row) {
    for (auto& by_thread: remembered_)
        for (auto& others: by_thread) others.made_from.clear();
    for_each_strip([&](size_t i) {
        Strip& strip = strips_[i];
        // After the last row of the board the table for the next board column is used.
        // At another last row the point below it is still to come
        bool const has_row_below = strip.top_row + strip.nr_rows < height_;
        int const last_in_middle = strip.nr_rows - !has_row_below;
        // The tables for columns with this many rows of the strip done are used. That is
        // for the strip with these rows, or for 2 strips at the row they share
        int const least_done = std::max(first_row + 1 - strip.top_row, 1);
        int const most_done  = std::min(end_row - strip.top_row, last_in_middle);
        if (least_done > most_done) return;
        if (strip.after_rows.empty()) make_rows(strip, strip.at_start[board_column_+1], true);
        make_missing_rows(strip, least_done);
        // The tables for the next blocks are made from the ones that are kept
        bool const has_more_blocks = most_done < last_in_middle;
        for (int nr_done = most_done + 1; nr_done <= strip.nr_rows; ++nr_done) {
            bool const is_kept = nr_done % KEPT_ROWS == 0 || nr_done == strip.nr_rows;
            if (!has_more_blocks || !is_kept) forget(strip, nr_done);
        }
    });
}

inline void ContactLookAhead::forget_rows(int end_row) {
    for (Strip& strip: strips_)
        if (!strip.after_rows.empty())
            for (int nr_done = 0; nr_done <= std::min(end_row - strip.top_row, strip.nr_rows); ++nr_done)
                forget(strip, nr_done);
}

inline auto ContactLookAhead::find(Strip const& strip, Column const& column, int row) const -> FromTable {
    Rows const rows = (static_cast<Rows>(1) << strip.nr_rows) - 1;
    Rows const stones = column.stones >> strip.top_row & rows, open = column.open >> strip.top_row & rows;
    int const nr_done = row + 1 - strip.top_row;
    Table const* table;
    size_t front;
    if (nr_done <= 0 || nr_done > strip.nr_rows ||
        (nr_done == strip.nr_rows && strip.top_row + strip.nr_rows == height_)) {
        table = &strip.at_start[board_column_ + (nr_done > 0)];
        front = patterns_.number(stones, open);
    } else {
        Rows const done = (static_cast<Rows>(1) << nr_done) - 1;
        size_t const done_number = patterns_.number(stones & done, open & done);
        size_t const not_done_number = patterns_.number(stones >> nr_done, open >> nr_done);
        size_t const nr_not_done = patterns_.count(strip.nr_rows - nr_done);
        if (column.is_joined && nr_done < strip.nr_rows) {
            table = &strip.after_joined[nr_done];
            front = (done_number - nr_without_last(nr_done)) * nr_with_first(nr_not_done) + nr_with_first(not_done_number);
        } else {
            table = &strip.after_rows[nr_done];
            front = done_number * nr_not_done + not_done_number;
        }
    }
    return FromTable{table->wastes.get() + front * table->nr_rooms * nr_lanes_, table->lowest_room, table->nr_rooms};
}

inline void ContactLookAhead::combine(OtherStrips& others, FromTable const* tables, int nr_tables) const {
    int most_rooms = 1;
    for (int i = 0; i < nr_tables; ++i) most_rooms += tables[i].nr_rooms - 1;
    size_t const needed = static_cast<size_t>(most_rooms) * nr_lanes_;
    if (others.wastes.size() < needed) others.wastes = Wastes(needed);
    // Each thread keeps this memory. Allocating large blocks many times is slow if
    // several threads do it at the same time
    static thread_local Wastes next;
    if (nr_tables > 1 && next.size() < needed) next = Wastes(needed);
    others.lowest_room = tables[0].lowest_room;
    others.nr_rooms = tables[0].nr_rooms;
    memcpy(others.wastes.get(), tables[0].wastes, static_cast<size_t>(others.nr_rooms) * nr_lanes_);
    for (int i = 1; i < nr_tables; ++i) {
        int const nr_rooms = others.nr_rooms + tables[i].nr_rooms - 1;
        memset(next.get(), NEVER, static_cast<size_t>(nr_rooms) * nr_lanes_);
        for (int room = 0; room < others.nr_rooms; ++room) {
            uint8_t const* const a = others.wastes.get() + room * nr_lanes_;
            // More room never costs less
            if (a[0] >= NEVER) break;
            for (int extra = 0; extra < tables[i].nr_rooms; ++extra) {
                uint8_t const* const b = tables[i].wastes + extra * nr_lanes_;
                if (b[0] >= NEVER) break;
                uint8_t* const lowest = next.get() + (room + extra) * nr_lanes_;
                for (int begin = 0; begin < nr_lanes_; begin += LANES_AT_ONCE)
                    for (int lane = begin; lane < begin + LANES_AT_ONCE; ++lane) {
                        uint8_t const waste = a[lane] + b[lane];
                        lowest[lane] = std::min(lowest[lane], waste);
                    }
            }
        }
        others.nr_rooms = nr_rooms;
        others.lowest_room += tables[i].lowest_room;
        std::swap(others.wastes, next);
    }
    while (others.nr_rooms > 1 && others.wastes.get()[static_cast<size_t>(others.nr_rooms - 1) * nr_lanes_] >= NEVER) --others.nr_rooms;
}

inline bool ContactLookAhead::can_finish(Column const& column, int row) const {
    int const most_waste = most_added_ - board_column_ - column.waste;
    if (most_waste < 0) return false;
    // Not in the tables. Keeping it is never wrong
    if (most_waste > most_stored_) return true;

    int const nr_strips = strips_.size();
    int newest = nr_strips - 1;
    while (newest && row < strips_[newest].top_row + 1) --newest;
    FromTable tables[sizeof(Rows) * CHAR_BIT];
    uint64_t hash = 0;
    int nr_others = 0;
    for (int i = 0; i < nr_strips; ++i) {
        if (i == newest) continue;
        tables[nr_others] = find(strips_[i], column, row);
        hash = (hash ^ reinterpret_cast<uintptr_t>(tables[nr_others].wastes)) * UINT64_C(0x9E3779B97F4A7C15);
        hash ^= hash >> 32;
        ++nr_others;
    }
    FromTable const own = find(strips_[newest], column, row);
    // The rooms in the tables are relative to the number of series in the front
    Rows const known_rows = (static_cast<Rows>(2) << row) - 1;
    int const needed = column.nr_chains - count_runs(column.stones & known_rows) - count_runs(column.stones & ~known_rows);

    OtherStrips& others = remembered_[omp_get_thread_num()][hash % NR_REMEMBERED];
    bool is_same = static_cast<int>(others.made_from.size()) == nr_others;
    for (int i = 0; is_same && i < nr_others; ++i) is_same = others.made_from[i] == tables[i].wastes;
    if (!is_same) {
        combine(others, tables, nr_others);
        others.made_from.clear();
        for (int i = 0; i < nr_others; ++i) others.made_from.push_back(tables[i].wastes);
    }
    // Divide the room. More than needed is also good
    int const highest_of_others = others.lowest_room + others.nr_rooms - 1;
    for (int i = std::max(needed - own.lowest_room - highest_of_others, 0); i < own.nr_rooms; ++i) {
        uint8_t const* const a = own.wastes + i * nr_lanes_;
        if (a[0] > most_waste) break;
        int const room = std::max(needed - own.lowest_room - i - others.lowest_room, 0);
        uint8_t const* const b = others.wastes.get() + static_cast<size_t>(room) * nr_lanes_;
        if (a[0] + b[0] <= most_waste && is_any_within(a, b, most_waste)) return true;
        // Any more only costs more
        if (!room) break;
    }
    return false;
}

#endif /* CONTACT_LOOK_AHEAD_HPP */
