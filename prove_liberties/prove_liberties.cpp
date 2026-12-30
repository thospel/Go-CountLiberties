// Proves that no group on a board has more liberties than the formula in the
// README, for one height that is a multiple of 3 and every width from about the
// height up. The method and its proof are in README.md, next to this file. Words like
// column, front, waste, limit and budget are explained there.

#include <algorithm>
#include <chrono>
#include <climits>
#include <cstdint>
#include <cstdio>
#include <cstdlib>
#include <functional>
#include <memory>
#include <mutex>
#include <new>
#include <stdexcept>
#include <string>
#include <utility>
#include <vector>

#include <getopt.h>
#include <omp.h>
#include <parallel/algorithm>
#include <sys/resource.h>
#include <unistd.h>

// One bit per row. Bit 0 is the top row
typedef uint64_t Rows;

static int const INFINITE = 10000;

static int count_rows(Rows rows) { return __builtin_popcountll(rows); }
// Number of series of stones directly below each other
static int count_runs(Rows stones) { return count_rows(stones & ~(stones << 1)); }
static int bits_needed(unsigned highest) { return 32 - __builtin_clz(highest); }

static double seconds() {
    return std::chrono::duration<double>
        (std::chrono::steady_clock::now().time_since_epoch()).count();
}

static double peak_megabytes() {
    rusage usage;
    getrusage(RUSAGE_SELF, &usage);
    return usage.ru_maxrss / 1024.;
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

Patterns::Patterns(int most_rows) : counts_(1, 1), patterns_(1, Pattern{0, 0}), powers_of_rows_(1, 0) {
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
    enum Point { LIBERTY, OPEN, STONE, OUTSIDE_BOARD, UNKNOWN };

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

    static Point point(Patterns::Pattern pattern, int row) {
        return pattern.stones >> row & 1 ? STONE : pattern.open >> row & 1 ? OPEN : LIBERTY;
    }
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
    // Calls f(waste, new chains, new point) for each possible new point
    template <class Function>
    void add_point(int board_row, Point left, Point above, bool has_stone_below_left,
                   bool is_joined, Function const& f) const;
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

LookAhead::LookAhead(int height, int nr_board_columns, bool starts_at_left_edge, Target target,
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

void LookAhead::go_to(int board_column) {
    board_column_ = board_column;
    for (auto& strip: strips_) {
        std::vector<Rooms>().swap(strip.after_rows);
        strip.after_rows = all_rows(strip, strip.at_start[board_column+1], starts_at_left_edge_ && board_column == 0);
    }
}

auto LookAhead::rooms_at_target(Strip const& strip, Target target) const -> Rooms {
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
auto LookAhead::before_row_below(Strip const& strip, Rooms const& rooms) const -> Rooms {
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

auto LookAhead::at_start(Strip const& strip, Rooms const& before_first_row) const -> Rooms {
    size_t const nr_patterns = patterns_.count(strip.nr_rows);
    Rooms rooms(nr_patterns * nr_wastes_);
    for (size_t number = 0; number < nr_patterns; ++number)
        std::copy_n(&before_first_row[front_number(strip, 0, 0, number, false) * nr_wastes_], nr_wastes_,
                    &rooms[number * nr_wastes_]);
    return rooms;
}

// The same rules as Prover::add_point(), but all stones between 2 stones may join
// unless the newest point is joined. The point above is unknown in the row that
// belongs to the strip above. Waste and chains are not counted there, so then it
// only matters which points are possible
template <class Function>
inline void LookAhead::add_point(int board_row, Point left, Point above, bool has_stone_below_left,
                                 bool is_joined, Function const& f) const {
    int const last_board_row = height_ - 1;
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

auto LookAhead::before_point(Strip const& strip, Rooms const& rooms, int row, bool is_first_board_column) const -> Rooms {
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
                add_point(board_row, left, above, has_stone_below_left, is_joined,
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

auto LookAhead::all_rows(Strip const& strip, Rooms const& at_end, bool is_first_board_column) const -> std::vector<Rooms> {
    std::vector<Rooms> after_rows(strip.nr_rows + 1);
    after_rows[strip.nr_rows] = before_row_below(strip, at_end);
    for (int row = strip.nr_rows - 1; row >= 0; --row)
        after_rows[row] = before_point(strip, after_rows[row+1], row, is_first_board_column);
    return after_rows;
}

inline bool LookAhead::can_finish(Column const& column, int row, int waste) const {
    int const most_added = waste - column.waste;
    if (most_added < 0) return false;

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
        std::fill_n(sum, most_added + 1, NO_TOTAL_ROOM);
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

/* ========================================================================= */

// Packed is an unsigned integer that is big enough for a Column
template <class Packed>
class Prover {
  public:
    // nr_bits_needed() must fit in Packed
    Prover(int height, bool finds_equal, bool is_quiet);
    // False if some combination of columns beats the formula
    bool run();

    static int nr_bits_needed(int height, bool finds_equal) {
        return 2 * height + bits_needed(most_chains(height)) + 1 +
            bits_needed(budget(height, finds_equal));
    }
    // A run ends at a row without stone, and once between the newest point and
    // the one below it
    static int most_chains(int height) { return (height + 3) / 2; }
    // The highest waste of the groups that are looked for
    static int budget(int height, bool finds_equal) {
        return finds_equal ? height + 2 : height - 1;
    }

    // Add the point in this row. Calls f(column) for each possible result
    template <class Function>
    void add_point(Column const& column, int row, bool is_first_board_column,
                   Function const& f) const;

    // Waste caused by putting the fronts of two parts of a board against each
    // other. The right part is turned by 180 degrees
    int contact_cost(Column const& left, Column const& turned_right) const;
    // The same for the edge of the board
    static int edge_cost(Column const& column) {
        return column.nr_chains == 1 ? count_rows(column.stones) + 2 * count_rows(column.open) : INFINITE;
    }

  private:
    friend struct HalfBoardTest;
    typedef std::vector<Packed> PackedColumns;
    // Hash set that only keeps the lowest waste of equal fronts. A free place is
    // 0. That is never a real column: without stones and open points all points
    // are liberties of a finished group, which has a chain
    class FrontSet {
      public:
        FrontSet(int waste_bits) : waste_bits_{waste_bits} {}
        void clear(size_t expected_columns) {
            size_t nr_places = 64;
            while (nr_places < 2 * expected_columns) nr_places *= 2;
            if (places_.size() < nr_places) {
                PackedColumns().swap(places_);
                places_.assign(nr_places, 0);
            } else
                std::fill(places_.begin(), places_.begin() + nr_places, 0);
            mask_ = nr_places - 1;
            nr_columns_ = 0;
        }
        void insert(Packed packed) {
            Packed front = packed >> waste_bits_;
            size_t place = hash(front) & mask_;
            for (; places_[place]; place = (place + 1) & mask_)
                if (places_[place] >> waste_bits_ == front) {
                    places_[place] = std::min(places_[place], packed);
                    return;
                }
            places_[place] = packed;
            if (++nr_columns_ > mask_ / 8 * 5) grow();
        }
        template <class Function>
        void for_each(Function const& f) const {
            for (size_t place = 0; place <= mask_; ++place)
                if (places_[place]) f(places_[place]);
        }

      private:
        void grow() {
            PackedColumns old(places_.begin(), places_.begin() + mask_ + 1);
            clear(old.size());
            for (Packed packed: old)
                if (packed) insert(packed);
        }

        int waste_bits_;
        PackedColumns places_;
        size_t mask_ = 0, nr_columns_ = 0;
    };
    // Part of the finished columns, selected by hash. Several threads add to it
    struct FinishedColumns {
        std::mutex mutex;
        PackedColumns columns;
        size_t capacity = 1024;
    };
    static int const NR_FINISHED_PARTS = 256;
    // What one thread is making
    struct ThreadResults {
        ThreadResults(int waste_bits) : fronts{waste_bits}, finished(NR_FINISHED_PARTS) {}
        FrontSet fronts;
        std::vector<PackedColumns> finished;
        size_t nr_added = 0;
    };

    static uint64_t hash(Packed front) {
        // Two shifts since shifting 64 bits by 64 is not allowed
        uint64_t high_bits = front >> 32 >> 32;
        uint64_t h = static_cast<uint64_t>(front) ^ high_bits * UINT64_C(0xD6E8FEB86659FD93);
        h ^= h >> 32;
        h *= UINT64_C(0x9E3779B97F4A7C15);
        return h ^ h >> 29;
    }

    Packed pack(Column const& column) const;
    Column unpack(Packed packed) const;
    Rows stones(Packed packed) const {
        return static_cast<Rows>(packed >> (open_shift_ + height_)) & all_rows_;
    }
    // Only for a complete board column
    Packed upside_down(Packed packed) const;
    Rows upside_down_rows(Rows rows) const;

    // Make the columns after one board column that is_kept(column, row) accepts
    // after each point
    template <class IsKept>
    void add_first_board_column(IsKept const& is_kept);
    // Add a board column to columns_. is_kept(column, row) decides which of the
    // new columns stay
    template <class IsKept>
    void add_board_column(IsKept const& is_kept);
    void erase_equal_fronts(PackedColumns& columns) const;
    void add_finished(FinishedColumns& finished, PackedColumns& columns) const;
    void print_progress(char const* part, int width) const;

    // Make the columns after half_width_ board columns with at most limit_ waste
    void make_first_half_board();
    void make_half_boards();
    // The place in half_boards_ for this number of board columns
    int half_board_index(int width) const;
    // Is this the waste of a group that is looked for?
    bool is_wanted(int waste) const { return finds_equal_ ? waste == budget_ : waste <= budget_; }
    // Is there a wanted board made of these columns and half_width_ more board
    // columns?
    bool has_narrow_right_side(PackedColumns const& left_columns, LookAhead& look_ahead);
    // The same for boards made of a left part, one more board column, and a right
    // part. Gives one answer for each of the right parts
    std::vector<bool> has_wide_right_sides(PackedColumns const& left_columns,
                                           std::vector<PackedColumns> const& right_parts);

    int const height_;
    bool const finds_equal_, is_quiet_;
    Rows const all_rows_;
    int const budget_, limit_;
    int const waste_bits_, chains_shift_, open_shift_;
    double const start_ = seconds();

    // Sorted. Of a column and its upside down version only the lowest is stored
    PackedColumns columns_;
    size_t nr_added_ = 0;

    // The number of board columns that is looked ahead
    int const half_width_;
    // Columns with at most limit_ waste after half_width_, half_width_ + 1, ...
    // board columns. After the last one everything repeats every period_
    std::vector<PackedColumns> half_boards_;
    int period_ = 0;
};

template <class Packed>
Prover<Packed>::Prover(int height, bool finds_equal, bool is_quiet) :
    height_{height},
    finds_equal_{finds_equal},
    is_quiet_{is_quiet},
    all_rows_{(static_cast<Rows>(1) << height) - 1},
    budget_{budget(height, finds_equal)},
    limit_{budget_ / 2},
    waste_bits_{bits_needed(budget_)},
    chains_shift_{waste_bits_ + 1},
    open_shift_{chains_shift_ + bits_needed(most_chains(height))},
    half_width_{(height - 1) / 2}
{
    if (nr_bits_needed(height, finds_equal) > int{sizeof(Packed) * CHAR_BIT})
        throw std::out_of_range("A column does not fit in the available bits");
}

// From high to low bits: stones, open, nr_chains, is_joined, waste
template <class Packed>
Packed Prover<Packed>::pack(Column const& column) const {
    if (column.nr_chains > most_chains(height_) || column.waste >> waste_bits_)
        throw std::overflow_error("Column with " + std::to_string(column.nr_chains) +
                                  " chains and waste " + std::to_string(column.waste) +
                                  " does not fit");
    return
        (static_cast<Packed>(column.stones) << height_ | column.open) << open_shift_ |
        static_cast<Packed>(column.nr_chains) << chains_shift_ |
        static_cast<Packed>(column.is_joined) << waste_bits_ |
        static_cast<Packed>(column.waste);
}

template <class Packed>
Column Prover<Packed>::unpack(Packed packed) const {
    int low = static_cast<int>(packed) & ((1 << open_shift_) - 1);
    return Column{
        stones(packed),
        static_cast<Rows>(packed >> open_shift_) & all_rows_,
        low >> chains_shift_,
        (low >> waste_bits_ & 1) != 0,
        low & ((1 << waste_bits_) - 1)
    };
}

template <class Packed>
Rows Prover<Packed>::upside_down_rows(Rows rows) const {
    rows = (rows >> 1 & UINT64_C(0x5555555555555555)) | (rows & UINT64_C(0x5555555555555555)) << 1;
    rows = (rows >> 2 & UINT64_C(0x3333333333333333)) | (rows & UINT64_C(0x3333333333333333)) << 2;
    rows = (rows >> 4 & UINT64_C(0x0f0f0f0f0f0f0f0f)) | (rows & UINT64_C(0x0f0f0f0f0f0f0f0f)) << 4;
    return __builtin_bswap64(rows) >> (64 - height_);
}

template <class Packed>
Packed Prover<Packed>::upside_down(Packed packed) const {
    Rows open = static_cast<Rows>(packed >> open_shift_) & all_rows_;
    Packed low_bits = packed & ((static_cast<Packed>(1) << open_shift_) - 1);
    return
        (static_cast<Packed>(upside_down_rows(stones(packed))) << height_ |
         upside_down_rows(open)) << open_shift_ | low_bits;
}

/* ========================================================================= */

template <class Packed>
template <class Function>
inline void Prover<Packed>::add_point(Column const& column, int row, bool is_first_board_column,
                                      Function const& f) const {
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
    int  const last_row = height_ - 1;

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

template <class Packed>
int Prover<Packed>::contact_cost(Column const& left, Column const& turned_right) const {
    Rows right_stones = upside_down_rows(turned_right.stones);
    Rows right_open   = upside_down_rows(turned_right.open);
    int nr_loops = count_rows(left.stones & right_stones) - (left.nr_chains + turned_right.nr_chains - 1);
    if (nr_loops < 0) return INFINITE;
    return 2 * nr_loops +
        count_rows(left.stones  & ~right_stones & ~right_open) +
        count_rows(right_stones & ~left.stones  & ~left.open) +
        2 * count_rows(left.open  & ~right_stones) +
        2 * count_rows(right_open & ~left.stones);
}

/* ========================================================================= */

// Keeps the lowest waste for each front. The columns must be sorted
template <class Packed>
void Prover<Packed>::erase_equal_fronts(PackedColumns& columns) const {
    columns.erase(std::unique(columns.begin(), columns.end(), [&](Packed a, Packed b) {
        return a >> waste_bits_ == b >> waste_bits_;
    }), columns.end());
}

template <class Packed>
void Prover<Packed>::add_finished(FinishedColumns& finished, PackedColumns& columns) const {
    std::lock_guard<std::mutex> lock{finished.mutex};
    if (finished.columns.size() + columns.size() > finished.capacity) {
        std::sort(finished.columns.begin(), finished.columns.end());
        erase_equal_fronts(finished.columns);
        while (finished.columns.size() + columns.size() > finished.capacity / 4 * 3)
            finished.capacity *= 2;
        finished.columns.reserve(finished.capacity);
    }
    finished.columns.insert(finished.columns.end(), columns.begin(), columns.end());
    columns.clear();
}

// Every stone pattern of the first board column gives exactly one column, so
// nothing has to be merged and only the complete ones have to be stored
template <class Packed>
template <class IsKept>
void Prover<Packed>::add_first_board_column(IsKept const& is_kept) {
    std::vector<PackedColumns> made(omp_get_max_threads());
    std::vector<size_t> nr_added(made.size(), 0);
    // Add the points from this row down
    std::function<void(Column, int)> add_points = [&](Column column, int row) {
        if (row == height_) {
            Packed packed = pack(column);
            if (packed <= upside_down(packed)) made[omp_get_thread_num()].push_back(packed);
            return;
        }
        add_point(column, row, true, [&](Column const& next) {
            if (!is_kept(next, row)) return;
            ++nr_added[omp_get_thread_num()];
            if (row < height_ / 2) {
                #pragma omp task firstprivate(next, row)
                add_points(next, row + 1);
            } else
                add_points(next, row + 1);
        });
    };
    #pragma omp parallel
    #pragma omp single
    add_points(Column{0, 0, 0, false, 0}, 0);

    nr_added_ = 0;
    size_t nr_columns = 0;
    for (auto const& columns: made)  nr_columns += columns.size();
    for (size_t nr_by_thread: nr_added) nr_added_ += nr_by_thread;
    columns_.clear();
    columns_.reserve(nr_columns);
    for (auto& columns: made) {
        columns_.insert(columns_.end(), columns.begin(), columns.end());
        PackedColumns().swap(columns);
    }
    __gnu_parallel::sort(columns_.begin(), columns_.end(), __gnu_parallel::balanced_quicksort_tag());
}

template <class Packed>
template <class IsKept>
void Prover<Packed>::add_board_column(IsKept const& is_kept) {
    // More columns than this are divided. The columns that need the same work get
    // split over several threads that way, and less memory is used
    size_t const MANY_COLUMNS = 200000;

    std::vector<ThreadResults> results(omp_get_max_threads(), ThreadResults(waste_bits_));
    size_t nr_stored = columns_.size();
    columns_.reserve(2 * nr_stored);
    for (size_t i = 0; i < nr_stored; ++i) {
        Packed turned = upside_down(columns_[i]);
        if (turned != columns_[i]) columns_.push_back(turned);
    }
    __gnu_parallel::sort(columns_.begin(), columns_.end(), __gnu_parallel::balanced_quicksort_tag());

    // Columns with different stones in the lower half stay different until
    // these rows are reached. So those with the same stones there are handled
    // together, separate from all others. They follow each other in columns_
    int const first_lower_row = height_ - height_ / 2;
    std::vector<std::pair<size_t, size_t>> same_lower_stones;	// begin, end
    for (size_t i = 0; i < columns_.size(); ++i) {
        if (!i || stones(columns_[i]) >> first_lower_row != stones(columns_[i-1]) >> first_lower_row)
            same_lower_stones.emplace_back(i, i);
        same_lower_stones.back().second = i + 1;
    }
    // Most work first
    std::sort(same_lower_stones.begin(), same_lower_stones.end(),
              [](std::pair<size_t, size_t> const& a, std::pair<size_t, size_t> const& b) {
                  return a.second - a.first > b.second - b.first;
              });

    std::vector<FinishedColumns> finished(NR_FINISHED_PARTS);
    // Add the points from this row down
    std::function<void(PackedColumns&, int)> add_points = [&](PackedColumns& columns, int row) {
        ThreadResults& result = results[omp_get_thread_num()];
        for (; row < height_; ++row) {
            if (columns.size() > MANY_COLUMNS && row > 1) {
                // Columns with different stones in the rows that are done
                // never become equal anymore, so they can be separated
                Rows done = (static_cast<Rows>(1) << row) - 1;
                std::sort(columns.begin(), columns.end(), [&](Packed a, Packed b) {
                    return (stones(a) & done) < (stones(b) & done);
                });
                size_t begin = 0;
                for (size_t end = 1; end <= columns.size(); ++end) {
                    bool is_last = end == columns.size();
                    if (!is_last && (end - begin < MANY_COLUMNS / 8 ||
                                     (stones(columns[end]) & done) == (stones(columns[end-1]) & done)))
                        continue;
                    // All of them have the same stones there
                    if (begin == 0 && is_last) break;
                    auto part = std::make_shared<PackedColumns>(columns.begin() + begin, columns.begin() + end);
                    begin = end;
                    #pragma omp task firstprivate(part, row)
                    add_points(*part, row);
                }
                if (begin) return;
            }
            result.fronts.clear(columns.size() * 3 / 2);
            for (Packed packed: columns)
                add_point(unpack(packed), row, false, [&](Column const& column) {
                    if (is_kept(column, row)) result.fronts.insert(pack(column));
                });
            columns.clear();
            result.fronts.for_each([&](Packed packed) { columns.push_back(packed); });
            result.nr_added += columns.size();
        }
        for (Packed packed: columns) {
            // Of a column and its upside down version the lowest one is enough
            if (packed > upside_down(packed)) continue;
            int part = hash(packed >> waste_bits_) >> 40 & (NR_FINISHED_PARTS - 1);
            result.finished[part].push_back(packed);
            if (result.finished[part].size() >= 512) add_finished(finished[part], result.finished[part]);
        }
    };
    #pragma omp parallel for schedule(dynamic)
    for (size_t i = 0; i < same_lower_stones.size(); ++i) {
        PackedColumns columns(columns_.begin() + same_lower_stones[i].first,
                              columns_.begin() + same_lower_stones[i].second);
        add_points(columns, 0);
    }
    PackedColumns().swap(columns_);

    size_t nr_finished = 0;
    #pragma omp parallel for schedule(dynamic) reduction(+:nr_finished)
    for (int part = 0; part < NR_FINISHED_PARTS; ++part) {
        for (auto& result: results) add_finished(finished[part], result.finished[part]);
        std::sort(finished[part].columns.begin(), finished[part].columns.end());
        erase_equal_fronts(finished[part].columns);
        finished[part].columns.shrink_to_fit();
        nr_finished += finished[part].columns.size();
    }
    columns_.reserve(nr_finished);
    for (auto& part: finished) {
        columns_.insert(columns_.end(), part.columns.begin(), part.columns.end());
        PackedColumns().swap(part.columns);
    }
    __gnu_parallel::sort(columns_.begin(), columns_.end(), __gnu_parallel::balanced_quicksort_tag());

    nr_added_ = 0;
    for (auto const& result: results) nr_added_ += result.nr_added;
}

/* ========================================================================= */

template <class Packed>
void Prover<Packed>::print_progress(char const* part, int width) const {
    if (is_quiet_) return;
    printf(" %s, width %2d: %11zu columns, %13zu added (%8.2f s, %6.0f MB)\n",
           part, width, columns_.size(), nr_added_, seconds() - start_, peak_megabytes());
    fflush(stdout);
}

template <class Packed>
void Prover<Packed>::make_first_half_board() {
    LookAhead look_ahead(height_, half_width_, true, LookAhead::BETWEEN_COLUMNS, limit_);
    auto is_kept = [&](Column const& column, int row) { return look_ahead.can_finish(column, row, limit_); };
    for (int width = 1; width <= half_width_; ++width) {
        look_ahead.go_to(width - 1);
        if (width == 1)
            add_first_board_column(is_kept);
        else
            add_board_column(is_kept);
        print_progress("left part", width);
    }
}

template <class Packed>
void Prover<Packed>::make_half_boards() {
    make_first_half_board();
    for (int width = half_width_; !period_; ++width) {
        if (width > half_width_) {
            add_board_column([&](Column const& column, int) { return column.waste <= limit_; });
            print_progress("left part", width);
        }
        for (size_t i = 0; i < half_boards_.size(); ++i)
            if (half_boards_[i] == columns_) period_ = half_boards_.size() - i;
        if (!period_) half_boards_.push_back(columns_);
    }
}

template <class Packed>
int Prover<Packed>::half_board_index(int width) const {
    int index = width - half_width_;
    int const nr_different = half_boards_.size();
    if (index >= nr_different) index -= (index - nr_different + period_) / period_ * period_;
    return index;
}

template <class Packed>
bool Prover<Packed>::has_narrow_right_side(PackedColumns const& left_columns, LookAhead& look_ahead) {
    columns_ = left_columns;
    for (int width = 1; width <= half_width_; ++width) {
        look_ahead.go_to(width - 1);
        add_board_column([&](Column const& column, int row) {
            return look_ahead.can_finish(column, row, budget_);
        });
        print_progress("right part", width);
    }
    return std::any_of(columns_.begin(), columns_.end(), [&](Packed packed) {
        Column column = unpack(packed);
        return is_wanted(column.waste + edge_cost(column));
    });
}

template <class Packed>
std::vector<bool> Prover<Packed>::has_wide_right_sides(PackedColumns const& left_columns,
                                                       std::vector<PackedColumns> const& right_parts) {
    std::vector<bool> is_found;
    int lowest_right_waste = budget_;
    for (auto const& right_columns: right_parts)
        for (Packed packed: right_columns)
            lowest_right_waste = std::min(lowest_right_waste, unpack(packed).waste);
    columns_ = left_columns;
    add_board_column([&](Column const& column, int) {
        return column.waste <= budget_ - lowest_right_waste;
    });
    print_progress("board column between two parts", 1);
    for (auto const& right_columns: right_parts) {
        std::vector<Column> rights;
        for (Packed packed: right_columns)
            if (unpack(packed).waste < budget_ - limit_) {
                rights.push_back(unpack(packed));
                rights.push_back(unpack(upside_down(packed)));
            }
        std::sort(rights.begin(), rights.end(), [](Column const& a, Column const& b) { return a.waste < b.waste; });
        bool is_any = false;
        #pragma omp parallel for schedule(static) reduction(||:is_any)
        for (size_t i = 0; i < columns_.size(); ++i) {
            Column left = unpack(columns_[i]);
            for (Column const& right: rights) {
                // The rest wastes at least as much
                if (left.waste + right.waste > budget_) break;
                if (is_wanted(left.waste + right.waste + contact_cost(left, right))) is_any = true;
            }
        }
        is_found.push_back(is_any);
    }
    return is_found;
}

template <class Packed>
bool Prover<Packed>::run() {
    make_half_boards();
    int const nr_different = half_boards_.size();

    // Index is a place in half_boards_
    std::vector<bool> has_narrow(nr_different, false);
    {
        LookAhead look_ahead(height_, half_width_, false, LookAhead::RIGHT_EDGE, budget_);
        for (int i = 0; i < nr_different; ++i)
            has_narrow[i] = has_narrow_right_side(half_boards_[i], look_ahead);
    }
    std::vector<std::vector<bool>> has_wide;
    for (auto const& left_columns: half_boards_)
        has_wide.push_back(has_wide_right_sides(left_columns, half_boards_));

    // Two halves without a board column between them
    int const first_width = 2 * half_width_;
    // For higher widths everything repeats
    int const last_width = height_ + 2 * (nr_different + period_);
    bool finds_any = false, finds_all = true;
    for (int width = first_width; width <= last_width; ++width) {
        bool is_found = has_narrow[half_board_index(width - half_width_)];
        for (int left = half_width_; left + 1 + half_width_ <= width; ++left)
            if (has_wide[half_board_index(left)][half_board_index(width - 1 - left)]) is_found = true;
        if (is_found && !finds_equal_)
            printf("A combination of columns beats the formula on %dx%d. It may be several groups that are counted as one\n",
                   width, height_);
        finds_any |= is_found;
        finds_all &= is_found;
    }
    if (finds_equal_)
        printf(finds_all ?
               "Height %d: finds the formula for every width from %d up" :
               "Height %d: PROGRAM ERROR, does not find the formula for every width from %d up",
               height_, first_width);
    else
        printf(finds_any ?
               "Height %d: NOT PROVEN for every width from %d up" :
               "Height %d: PROVEN, no group has more liberties than the formula for any width from %d up",
               height_, first_width);
    printf(" (%.2f s, %.0f MB)\n", seconds() - start_, peak_megabytes());
    return finds_equal_ ? finds_all : !finds_any;
}

/* ========================================================================= */

#ifndef NO_MAIN

// Only a warning: about 2 GB at height 42 and 3.3 times more for every next one
static void warn_if_low_memory(int height) {
    double needed = 2e9;
    for (int h = 42; h < height; h += 3) needed *= 3.3;
    double available = static_cast<double>(sysconf(_SC_PHYS_PAGES)) * sysconf(_SC_PAGE_SIZE);
    if (height > 42 && needed > available)
        fprintf(stderr, "WARNING: Height %d probably needs about %.0f GB, this computer has %.0f GB\n",
                height, needed / 1e9, available / 1e9);
}

static void stop_out_of_memory() {
    fprintf(stderr, "Out of memory. Nothing is proven\n");
    _exit(1);
}

static void usage(FILE* file) {
    fprintf(file,
            "Usage: prove_liberties [--threads <threads>] [--equal] [--quiet] <height> ...\n"
            "Proves for each height that no group has more liberties than the formula in the\n"
            "README, on any board that is at least as wide as it is high. Widths that are 1 (for\n"
            "an even height 1 or 2) less than the height are also included.\n"
            "The height must be a multiple of 3 and at least 6. It does not show boards.\n"
            "\n"
            "  --threads, -t  Number of threads. Default is the number of logical CPUs\n"
            "  --equal        Test of the program: check that it finds groups that have as many\n"
            "                 liberties as the formula. Needs more time and memory\n"
            "  --quiet        Only show the result\n"
            "  --help, -h     Show this text\n");
}

int main(int argc, char** argv) {
    int finds_equal = 0, is_quiet = 0;
    option const options[] = {
        { "threads", required_argument, nullptr, 't' },
        { "equal",   no_argument, &finds_equal, 1 },
        { "quiet",   no_argument, &is_quiet, 1 },
        { "help",    no_argument, nullptr, 'h' },
        { nullptr, 0, nullptr, 0 }
    };
    for (int letter; (letter = getopt_long(argc, argv, "t:h", options, nullptr)) != -1;) {
        if (letter == 'h') {
            usage(stdout);
            return 0;
        }
        if (letter == '?') {
            usage(stderr);
            return 2;
        }
        if (letter == 't') {
            int nr_threads = atoi(optarg);
            if (nr_threads < 1) {
                fprintf(stderr, "Need at least 1 thread\n");
                return 2;
            }
            omp_set_num_threads(nr_threads);
        }
    }
    if (optind == argc) {
        usage(stderr);
        return 2;
    }
    std::set_new_handler(stop_out_of_memory);
    bool is_proven = true;
    for (int i = optind; i < argc; ++i) {
        char* end;
        long height = strtol(argv[i], &end, 10);
        if (*end || height < 6) {
            fprintf(stderr, "Height '%s' is not a number from 6 up\n", argv[i]);
            return 2;
        }
        if (height % 3) {
            fprintf(stderr, "Height %ld is not a multiple of 3. For other heights use: count_liberties --count_chains %ld\n",
                    height, height);
            return 2;
        }
        // More rows do not fit in 128 bits
        if (height > 57 || Prover<unsigned __int128>::nr_bits_needed(height, finds_equal) > 128) {
            fprintf(stderr, "Height %ld is too high\n", height);
            return 2;
        }
        warn_if_low_memory(height);
        // Columns of 64 bits are faster and need half the memory
        is_proven &= Prover<uint64_t>::nr_bits_needed(height, finds_equal) <= 64 ?
            Prover<uint64_t>(height, finds_equal, is_quiet).run() :
            Prover<unsigned __int128>(height, finds_equal, is_quiet).run();
    }
    return is_proven ? 0 : 1;
}

#endif /* NO_MAIN */
