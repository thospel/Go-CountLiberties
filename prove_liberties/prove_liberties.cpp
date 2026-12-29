// Proves that no group on a board has more liberties than the formula in the
// README, for one height that is a multiple of 3 and every width from the height
// up. The method and its proof are in README.md, next to this file. Words like
// column, front, waste, limit and budget are explained there.

#include <algorithm>
#include <atomic>
#include <chrono>
#include <climits>
#include <cstdint>
#include <cstdio>
#include <cstdlib>
#include <functional>
#include <map>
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

    // Numbers of a front, as one index
    int numbers_index(Column const& column, int row) const;
    // The edge of the board as the other side of a cut
    int edge_index() const { return index(0, 0, 0, NO_NEWEST_POINT); }
    // Lowest waste caused by putting two fronts with these numbers against each
    // other
    int lowest_cost(int left_index, int right_index) const;

  private:
    typedef std::vector<Packed> PackedColumns;
    // The point that was added last, as far as it matters for the point below it
    enum NewestPoint { OPEN, LIBERTY, STONE, NO_NEWEST_POINT, NR_NEWEST_POINTS };
    struct LowestWaste {
        int numbers_index;
        int waste;
    };
    typedef std::vector<LowestWaste> LowestWastes;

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
        // For each row the lowest waste for each numbers_index
        std::vector<std::vector<int>> lowest_wastes;
        int board_waste = INFINITE;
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

    int index(int nr_stones, int nr_open, int nr_chains, NewestPoint newest) const {
        return ((nr_stones * (height_+1) + nr_open) * (most_chains(height_)+1) + nr_chains) *
            NR_NEWEST_POINTS + newest;
    }
    int nr_indices() const { return index(height_, height_, most_chains(height_), NO_NEWEST_POINT) + 1; }
    void make_contact_costs();

    // Add a board column to columns_. is_kept(packed, row) decides which of the
    // new columns stay
    template <class IsKept>
    void add_board_column(bool is_first, bool wants_lowest_wastes, IsKept const& is_kept);
    void add_first_board_column(std::vector<ThreadResults>& results,
                                std::function<void(ThreadResults&, Packed, int)> const& note);
    void erase_equal_fronts(PackedColumns& columns) const;
    void add_finished(FinishedColumns& finished, PackedColumns& columns) const;
    void print_progress(char const* pass, int width) const;

    void run_first_pass();
    bool run_second_pass();
    // For each row the lowest waste that must still be added to a front with
    // these numbers, for all widths together
    std::vector<LowestWastes> remaining_wastes(int width) const;

    int const height_;
    bool const finds_equal_, is_quiet_;
    Rows const all_rows_;
    int const budget_, limit_;
    int const waste_bits_, chains_shift_, open_shift_;
    double const start_ = seconds();

    // Lowest cost of the horizontal contacts for the numbers of stones and open
    // points of 2 fronts and the needed number of contacts between stones plus 2
    std::vector<int16_t> contact_costs_;

    // Sorted. Of a column and its upside down version only the lowest is stored
    PackedColumns columns_;
    size_t nr_added_ = 0;
    // Lowest waste of a board that ends after the last board column
    int board_waste_ = INFINITE;
    std::vector<LowestWastes> new_lowest_wastes_;

    // Results of the first pass. Board column b (from 0) has the wastes in
    // lowest_wastes_[b], and everything repeats every period_ board columns
    std::vector<std::vector<LowestWastes>> lowest_wastes_;
    int period_ = 0;
    // Columns after start_width_ board columns
    int const start_width_;
    PackedColumns start_columns_;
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
    start_width_{(height - 1) / 2}
{
    if (nr_bits_needed(height, finds_equal) > int{sizeof(Packed) * CHAR_BIT})
        throw std::out_of_range("A column does not fit in the available bits");
    make_contact_costs();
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
int Prover<Packed>::numbers_index(Column const& column, int row) const {
    Rows here = static_cast<Rows>(1) << row;
    return index(count_rows(column.stones), count_rows(column.open), column.nr_chains,
                 row == height_ - 1    ? NO_NEWEST_POINT :
                 column.stones & here ? STONE :
                 column.open   & here ? OPEN :
                 LIBERTY);
}

template <class Packed>
void Prover<Packed>::make_contact_costs() {
    int const h = height_;
    int const nr_fronts = (h+1) * (h+1);
    contact_costs_.assign(static_cast<size_t>(nr_fronts) * nr_fronts * (h+3), INFINITE);
    #pragma omp parallel for schedule(dynamic)
    for (int left = 0; left < nr_fronts; ++left) {
        int stones1 = left / (h+1), open1 = left % (h+1), liberties1 = h - stones1 - open1;
        if (liberties1 < 0) continue;
        for (int stones2 = 0; stones2 <= h; ++stones2)
            for (int open2 = 0; stones2 + open2 <= h; ++open2) {
                int liberties2 = h - stones2 - open2;
                int16_t* costs = &contact_costs_
                    [(static_cast<size_t>(left) * nr_fronts + stones2 * (h+1) + open2) * (h+3)];
                // Try all ways to line up stones with stones and with liberties.
                // The other stones are next to open points
                for (int stone_stone = 0; stone_stone <= std::min(stones1, stones2); ++stone_stone) {
                    int best = INFINITE;
                    for (int stone_liberty = 0; stone_liberty <= std::min(stones1 - stone_stone, liberties2); ++stone_liberty) {
                        // Open points that no stone touches
                        int left_over2 = open2 - (stones1 - stone_stone - stone_liberty);
                        if (left_over2 < 0) continue;
                        for (int liberty_stone = 0; liberty_stone <= std::min(stones2 - stone_stone, liberties1); ++liberty_stone) {
                            int left_over1 = open1 - (stones2 - stone_stone - liberty_stone);
                            if (left_over1 < 0) continue;
                            best = std::min(best, stone_liberty + liberty_stone + 2 * (left_over1 + left_over2));
                        }
                    }
                    if (best >= INFINITE) continue;
                    // Every contact between stones that is not needed is a loop
                    for (int needed = -2; needed <= stone_stone; ++needed)
                        costs[needed+2] = std::min<int>(costs[needed+2], best + 2 * (stone_stone - needed));
                }
            }
    }
}

template <class Packed>
int Prover<Packed>::lowest_cost(int left_index, int right_index) const {
    int const chain_numbers = most_chains(height_) + 1;
    int left_newest  = left_index  % NR_NEWEST_POINTS;
    int right_newest = right_index % NR_NEWEST_POINTS;
    left_index  /= NR_NEWEST_POINTS;
    right_index /= NR_NEWEST_POINTS;
    int needed = left_index % chain_numbers + right_index % chain_numbers - 1;

    // The vertical contact between the newest points if the cut has a step
    int vertical_cost = 0;
    if (left_newest == STONE && right_newest == STONE)
        --needed;
    else if (left_newest == STONE || right_newest == STONE) {
        int other = left_newest == STONE ? right_newest : left_newest;
        if (other == LIBERTY) vertical_cost = 1;
        // It was counted as a point that no stone touches
        if (other == OPEN)    vertical_cost = -2;
    }
    if (needed > height_) return INFINITE;
    size_t nr_fronts = (height_+1) * (height_+1);
    int cost = contact_costs_[(left_index / chain_numbers * nr_fronts + right_index / chain_numbers) *
                              (height_+3) + std::max(-2, needed) + 2];
    return cost >= INFINITE ? INFINITE : cost + vertical_cost;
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
// nothing has to be merged until the end
template <class Packed>
void Prover<Packed>::add_first_board_column(std::vector<ThreadResults>& results,
                                            std::function<void(ThreadResults&, Packed, int)> const& note) {
    columns_.assign(1, pack(Column{0, 0, 0, false, 0}));
    for (int row = 0; row < height_; ++row) {
        std::vector<PackedColumns> made(results.size());
        #pragma omp parallel
        {
            int thread_nr = omp_get_thread_num();
            #pragma omp for schedule(static)
            for (size_t i = 0; i < columns_.size(); ++i)
                add_point(unpack(columns_[i]), row, true, [&](Column const& column) {
                    if (column.waste > limit_) return;
                    Packed packed = pack(column);
                    note(results[thread_nr], packed, row);
                    made[thread_nr].push_back(packed);
                });
        }
        columns_.clear();
        for (auto& part: made) {
            columns_.insert(columns_.end(), part.begin(), part.end());
            PackedColumns().swap(part);
        }
        nr_added_ += columns_.size();
    }
    for (auto& packed: columns_) packed = std::min(packed, upside_down(packed));
}

template <class Packed>
template <class IsKept>
void Prover<Packed>::add_board_column(bool is_first, bool wants_lowest_wastes, IsKept const& is_kept) {
    // More columns than this are divided. The columns that need the same work get
    // split over several threads that way, and less memory is used
    size_t const MANY_COLUMNS = 200000;

    std::vector<ThreadResults> results(omp_get_max_threads(), ThreadResults(waste_bits_));
    if (wants_lowest_wastes)
        for (auto& result: results)
            result.lowest_wastes.assign(height_, std::vector<int>(nr_indices(), INFINITE));
    auto note = [&](ThreadResults& result, Packed packed, int row) {
        if (!wants_lowest_wastes) return;
        Column column = unpack(packed);
        int& lowest = result.lowest_wastes[row][numbers_index(column, row)];
        lowest = std::min(lowest, column.waste);
    };
    nr_added_ = 0;
    board_waste_ = INFINITE;

    if (is_first)
        add_first_board_column(results, note);
    else {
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
                result.fronts.for_each([&](Packed packed) {
                    columns.push_back(packed);
                    note(result, packed, row);
                });
                result.nr_added += columns.size();
            }
            for (Packed packed: columns) {
                Column column = unpack(packed);
                // The board can end here if there is one group. Its right edge
                // counts as a front without stones where all points are known
                if (column.nr_chains == 1)
                    result.board_waste = std::min
                        (result.board_waste, column.waste + count_rows(column.stones) + 2 * count_rows(column.open));
                Packed stored = std::min(packed, upside_down(packed));
                int part = hash(stored >> waste_bits_) >> 40 & (NR_FINISHED_PARTS - 1);
                result.finished[part].push_back(stored);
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
    }
    __gnu_parallel::sort(columns_.begin(), columns_.end(), __gnu_parallel::balanced_quicksort_tag());
    if (is_first) erase_equal_fronts(columns_);
    columns_.shrink_to_fit();

    for (auto const& result: results) {
        nr_added_ += result.nr_added;
        board_waste_ = std::min(board_waste_, result.board_waste);
    }
    if (wants_lowest_wastes) {
        new_lowest_wastes_.assign(height_, LowestWastes());
        for (int row = 0; row < height_; ++row)
            for (int i = 0; i < nr_indices(); ++i) {
                int lowest = INFINITE;
                for (auto const& result: results) lowest = std::min(lowest, result.lowest_wastes[row][i]);
                if (lowest < INFINITE) new_lowest_wastes_[row].push_back(LowestWaste{i, lowest});
            }
    }
}

/* ========================================================================= */

template <class Packed>
void Prover<Packed>::print_progress(char const* pass, int width) const {
    if (is_quiet_) return;
    printf(" %s pass, width %2d: %11zu columns, %13zu added (%8.2f s, %6.0f MB)\n",
           pass, width, columns_.size(), nr_added_, seconds() - start_, peak_megabytes());
    fflush(stdout);
}

template <class Packed>
void Prover<Packed>::run_first_pass() {
    // Big column sets are not saved. They get smaller before they repeat
    size_t const MOST_SAVED_COLUMNS = 5000000;
    std::vector<PackedColumns> saved;		// Index is the width - 1
    for (int width = 1; !period_; ++width) {
        add_board_column(width == 1, true, [&](Column const& column, int) {
            return column.waste <= limit_;
        });
        print_progress("first", width);
        lowest_wastes_.push_back(new_lowest_wastes_);
        if (width == start_width_) start_columns_ = columns_;
        if (width >= start_width_ && columns_.size() <= MOST_SAVED_COLUMNS)
            for (int earlier = 1; earlier < width; ++earlier)
                if (saved[earlier-1] == columns_) period_ = width - earlier;
        saved.push_back(columns_.size() <= MOST_SAVED_COLUMNS ? columns_ : PackedColumns(1, 0));
    }
}

template <class Packed>
auto Prover<Packed>::remaining_wastes(int width) const -> std::vector<LowestWastes> {
    std::vector<LowestWastes> remaining(height_);
    int const nr_calculated = lowest_wastes_.size();
    // How many complete board columns there can be at the right of the current
    // one. Only boards that are at least as wide as they are high are considered
    int const lowest_nr_right  = std::max(0, height_ - width - 1);
    int const highest_nr_right = std::max(lowest_nr_right, nr_calculated) + period_ - 1;
    for (int row = 0; row < height_; ++row) {
        std::map<int, int> lowest;
        for (int nr_right = lowest_nr_right; nr_right <= highest_nr_right; ++nr_right) {
            // The right part turned by 180 degrees ends at this point
            int nr_points = nr_right * height_ + height_ - 1 - row;
            if (nr_points == 0) {
                lowest[edge_index()] = 0;
                continue;
            }
            int board_column = (nr_points - 1) / height_;
            while (board_column >= nr_calculated) board_column -= period_;
            for (auto const& lowest_waste: lowest_wastes_[board_column][(nr_points - 1) % height_]) {
                auto place = lowest.emplace(lowest_waste.numbers_index, lowest_waste.waste).first;
                place->second = std::min(place->second, lowest_waste.waste);
            }
        }
        for (auto const& lowest_waste: lowest) remaining[row].push_back(LowestWaste{lowest_waste.first, lowest_waste.second});
    }
    return remaining;
}

template <class Packed>
bool Prover<Packed>::run_second_pass() {
    columns_.swap(start_columns_);
    std::vector<PackedColumns> saved;		// From width height_ on
    bool is_beaten = false, finds_all = true;
    for (int width = start_width_; ; ++width) {
        std::vector<LowestWastes> remaining = remaining_wastes(width);
        // Index is row * nr_indices() + numbers_index. Is -1 if not yet known
        std::vector<std::atomic<int>> lowest_remaining(height_ * nr_indices());
        for (auto& lowest: lowest_remaining) lowest.store(-1, std::memory_order_relaxed);

        add_board_column(false, false, [&](Column const& column, int row) {
            if (column.waste <= limit_) return true;
            if (column.waste >  budget_) return false;
            int const column_index = numbers_index(column, row);
            auto& known = lowest_remaining[row * nr_indices() + column_index];
            int lowest = known.load(std::memory_order_relaxed);
            if (lowest < 0) {
                lowest = INFINITE;
                for (auto const& lowest_waste: remaining[row])
                    lowest = std::min(lowest, lowest_waste.waste + lowest_cost(column_index, lowest_waste.numbers_index));
                // The real cost is never negative
                lowest = std::max(lowest, 0);
                known.store(lowest, std::memory_order_relaxed);
            }
            return column.waste + lowest <= budget_;
        });
        print_progress("second", width + 1);
        if (width + 1 < height_) continue;

        if (board_waste_ <= (finds_equal_ ? budget_ - 3 : budget_)) {
            is_beaten = true;
            printf("A combination of columns beats the formula on %dx%d. It may be several groups that are counted as one\n",
                   width + 1, height_);
        }
        finds_all &= board_waste_ <= budget_;
        // From here on the rule to keep a column is the same for every width
        for (auto const& columns: saved)
            if (columns == columns_) {
                if (finds_equal_)
                    printf(finds_all ?
                           "Height %d: finds the formula for every width from %d up" :
                           "Height %d: PROGRAM ERROR, does not find the formula for every width from %d up",
                           height_, height_);
                else
                    printf(is_beaten ?
                           "Height %d: NOT PROVEN for every width from %d up" :
                           "Height %d: PROVEN, no group has more liberties than the formula for any width from %d up",
                           height_, height_);
                printf(" (%.2f s, %.0f MB)\n", seconds() - start_, peak_megabytes());
                return !is_beaten && (!finds_equal_ || finds_all);
            }
        saved.push_back(columns_);
    }
}

template <class Packed>
bool Prover<Packed>::run() {
    run_first_pass();
    return run_second_pass();
}

/* ========================================================================= */

#ifndef NO_MAIN

// Only a warning: about 0.15 GB at height 24 and 8 times more for every next one
static void warn_if_low_memory(int height) {
    double needed = 0.15e9;
    for (int h = 24; h < height; h += 3) needed *= 8;
    double available = static_cast<double>(sysconf(_SC_PHYS_PAGES)) * sysconf(_SC_PAGE_SIZE);
    if (height > 24 && needed > available)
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
            "README, on any board that is at least as wide as it is high.\n"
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
