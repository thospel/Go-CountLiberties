// Proves that no group on a board has more liberties than the formula in the
// README, for one height and every width from about the height up. This file has the
// search for heights that are a multiple of 3, relative_prover.hpp the one for other
// heights. The program can also count the groups with the most liberties and show one,
// see count_groups.hpp. The methods and their proofs are in README.md, next to this
// file. Words like column, front, waste, limit and budget are explained there.

#include <algorithm>
#include <cctype>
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
#include <malloc.h>
#include <omp.h>
#include <parallel/algorithm>
#include <sys/resource.h>
#include <unistd.h>

#include "board_rules.hpp"
#include "count_groups.hpp"
#include "general_rule.hpp"
#include "go_back.hpp"
#include "look_ahead.hpp"
#include "relative_prover.hpp"

/* ========================================================================= */

// Packed is an unsigned integer that is big enough for a Column
template <class Packed>
class Prover {
  public:
    // nr_bits_needed() must fit in Packed. Tests can use a higher budget
    Prover(int height, bool finds_equal, bool is_quiet, int added_budget = 0);
    // False if some combination of columns beats the formula
    bool run();
    // Shows a group with as many liberties as the formula. Needs finds_equal
    bool show_equal(int width);
    // Use after run() found something that beats the formula: shows the best
    // group that really does, on the first width that has one. These widths are
    // tried first
    void show_better(WidthRange widths);

    // The narrowest board that is covered: two halves without a board column
    // between them
    static int first_width(int height) { return (height - 1) / 2 * 2; }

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

    // Waste caused by putting the fronts of two parts of a board against each
    // other. The right part is turned by 180 degrees
    int contact_cost(Column const& left, Column const& turned_right) const;
    // The same for the edge of the board
    static int edge_cost(Column const& column) {
        return column.nr_chains == 1 ? count_rows(column.stones) + 2 * count_rows(column.open) : INFINITE;
    }

  private:
    friend struct HalfBoardTest;
    friend struct GoBackTest;
    typedef std::vector<Packed> PackedColumns;
    // The columns after 1, 2, ... board columns
    class CompleteColumns {
      public:
        CompleteColumns(Prover const& prover, PackedColumns const& columns) : prover_{&prover}, columns_{&columns} {}
        PackedColumns const& columns() const { return *columns_; }
        size_t nr_parts() const { return (columns_->size() + COLUMNS_PER_PART - 1) / COLUMNS_PER_PART; }
        template <class Function>
        void read_part(size_t part, Function const& f) const {
            size_t const end = std::min(columns_->size(), (part + 1) * COLUMNS_PER_PART);
            for (size_t i = part * COLUMNS_PER_PART; i < end; ++i) f(prover_->unpack((*columns_)[i]));
        }

      private:
        static size_t const COLUMNS_PER_PART = 4096;
        Prover const* prover_;
        PackedColumns const* columns_;
    };
    typedef std::vector<CompleteColumns> ColumnsByWidth;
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
    // place says for which part of the board the present columns are
    void print_progress(std::string const& place) const;

    // Make the columns after half_width_ board columns with at most limit_ waste.
    // keeps_before_half also stores the columns after fewer board columns
    void make_first_half_board(bool keeps_before_half = false);
    void make_half_boards(bool keeps_before_half = false);
    // The place in half_boards_ for this number of board columns
    int half_board_index(int width) const;
    // The columns after 1, 2, ... width board columns
    ColumnsByWidth columns_until(int width) const;
    // Is this the waste of a group that is looked for?
    bool is_wanted(int waste) const { return finds_equal_ ? waste == budget_ : waste <= budget_; }
    // Is there a wanted board made of these columns and half_width_ more board
    // columns?
    bool has_narrow_right_side(PackedColumns const& left_columns, LookAhead& look_ahead);
    // Make the columns after one more board column that can be put against one of
    // these right parts
    void add_board_column_between(PackedColumns const& left_columns,
                                  std::vector<PackedColumns> const& right_parts);
    // Go back from everything that run() combines for this width
    void go_back_from_all(GoBack<CompleteColumns>& go_back, int width);
    // The same for boards made of a left part, one more board column, and a right
    // part. Gives one answer for each of the right parts
    std::vector<bool> has_wide_right_sides(PackedColumns const& left_columns,
                                           std::vector<PackedColumns> const& right_parts);

    int const height_;
    bool const finds_equal_, is_quiet_;
    Rows const all_rows_;
    int const budget_, limit_;
    int const waste_bits_, chains_shift_, open_shift_;
    double const start_ = seconds(), start_user_ = user_seconds();

    // Sorted. Of a column and its upside down version only the lowest is stored
    PackedColumns columns_;
    size_t nr_added_ = 0;

    // The number of board columns that is looked ahead
    int const half_width_;
    // Columns with at most limit_ waste after half_width_, half_width_ + 1, ...
    // board columns. After the last one everything repeats every period_
    std::vector<PackedColumns> half_boards_;
    int period_ = 0;
    // The same for 1, 2, ... half_width_ - 1 board columns
    std::vector<PackedColumns> before_half_;
    // The widths where some combination of columns beats the formula
    std::vector<int> better_widths_;
};

template <class Packed>
Prover<Packed>::Prover(int height, bool finds_equal, bool is_quiet, int added_budget) :
    height_{height},
    finds_equal_{finds_equal},
    is_quiet_{is_quiet},
    all_rows_{(static_cast<Rows>(1) << height) - 1},
    budget_{budget(height, finds_equal) + added_budget},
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
Packed Prover<Packed>::upside_down(Packed packed) const {
    Rows open = static_cast<Rows>(packed >> open_shift_) & all_rows_;
    Packed low_bits = packed & ((static_cast<Packed>(1) << open_shift_) - 1);
    return
        (static_cast<Packed>(upside_down_rows(stones(packed), height_)) << height_ |
         upside_down_rows(open, height_)) << open_shift_ | low_bits;
}

/* ========================================================================= */

/* ========================================================================= */

template <class Packed>
int Prover<Packed>::contact_cost(Column const& left, Column const& turned_right) const {
    Rows right_stones = upside_down_rows(turned_right.stones, height_);
    Rows right_open   = upside_down_rows(turned_right.open, height_);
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
        add_point(height_, column, row, true, [&](Column const& next) {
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
    __gnu_parallel::sort(columns_.begin(), columns_.end());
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
    __gnu_parallel::sort(columns_.begin(), columns_.end());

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
                add_point(height_, unpack(packed), row, false, [&](Column const& column) {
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
    __gnu_parallel::sort(columns_.begin(), columns_.end());

    nr_added_ = 0;
    for (auto const& result: results) nr_added_ += result.nr_added;
}

/* ========================================================================= */

template <class Packed>
void Prover<Packed>::print_progress(std::string const& place) const {
    if (is_quiet_) return;
    printf(" %-28s %11zu columns, %13zu made on the way %s\n",
           (place + ":").c_str(), columns_.size(), nr_added_, time_and_memory(start_).c_str());
    fflush(stdout);
}

template <class Packed>
void Prover<Packed>::make_first_half_board(bool keeps_before_half) {
    before_half_.clear();
    LookAhead look_ahead(height_, half_width_, true, LookAhead::BETWEEN_COLUMNS, limit_);
    auto is_kept = [&](Column const& column, int row) { return look_ahead.can_finish(column, row, limit_); };
    for (int width = 1; width <= half_width_; ++width) {
        look_ahead.go_to(width - 1);
        if (width == 1)
            add_first_board_column(is_kept);
        else
            add_board_column(is_kept);
        print_progress("left part, width " + aligned(width));
        if (keeps_before_half && width < half_width_) before_half_.push_back(columns_);
    }
}

template <class Packed>
void Prover<Packed>::make_half_boards(bool keeps_before_half) {
    half_boards_.clear();
    period_ = 0;
    make_first_half_board(keeps_before_half);
    for (int width = half_width_; !period_; ++width) {
        if (width > half_width_) {
            add_board_column([&](Column const& column, int) { return column.waste <= limit_; });
            print_progress("left part, width " + aligned(width));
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
auto Prover<Packed>::columns_until(int width) const -> ColumnsByWidth {
    ColumnsByWidth columns;
    for (int i = 1; i <= width; ++i)
        columns.emplace_back(*this, i < half_width_ ? before_half_[i-1] : half_boards_[half_board_index(i)]);
    return columns;
}

template <class Packed>
bool Prover<Packed>::has_narrow_right_side(PackedColumns const& left_columns, LookAhead& look_ahead) {
    columns_ = left_columns;
    for (int width = 1; width <= half_width_; ++width) {
        look_ahead.go_to(width - 1);
        add_board_column([&](Column const& column, int row) {
            return look_ahead.can_finish(column, row, budget_);
        });
        print_progress("right part, board column " + aligned(width));
    }
    return std::any_of(columns_.begin(), columns_.end(), [&](Packed packed) {
        Column column = unpack(packed);
        return is_wanted(column.waste + edge_cost(column));
    });
}

template <class Packed>
void Prover<Packed>::add_board_column_between(PackedColumns const& left_columns,
                                              std::vector<PackedColumns> const& right_parts) {
    int lowest_right_waste = budget_;
    for (auto const& right_columns: right_parts)
        for (Packed packed: right_columns)
            lowest_right_waste = std::min(lowest_right_waste, unpack(packed).waste);
    columns_ = left_columns;
    add_board_column([&](Column const& column, int) {
        return column.waste <= budget_ - lowest_right_waste;
    });
    print_progress("board column between parts");
}

template <class Packed>
std::vector<bool> Prover<Packed>::has_wide_right_sides(PackedColumns const& left_columns,
                                                       std::vector<PackedColumns> const& right_parts) {
    std::vector<bool> is_found;
    add_board_column_between(left_columns, right_parts);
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
    if (!is_quiet_) {
        int const nr_threads = omp_get_max_threads();
        printf("Height = %2d, every width from %d up, %d thread%s\n",
               height_, first_width(height_), nr_threads, nr_threads == 1 ? "" : "s");
        fflush(stdout);
    }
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

    // For higher widths everything repeats
    int const last_width = height_ + 2 * (nr_different + period_);
    bool finds_any = false, finds_all = true;
    for (int width = first_width(height_); width <= last_width; ++width) {
        bool is_found = has_narrow[half_board_index(width - half_width_)];
        for (int left = half_width_; left + 1 + half_width_ <= width; ++left)
            if (has_wide[half_board_index(left)][half_board_index(width - 1 - left)]) is_found = true;
        if (is_found && !finds_equal_) {
            better_widths_.push_back(width);
            printf("A left and a right part together beat the formula on %dx%d. They may be several groups that are counted as one group\n",
                   width, height_);
        }
        finds_any |= is_found;
        finds_all &= is_found;
    }
    if (finds_equal_)
        printf(finds_all ?
               "Height %2d: finds as many liberties as the formula for every width from %2d up" :
               "Height %2d: PROGRAM ERROR, does not find as many liberties as the formula for every width from %2d up",
               height_, first_width(height_));
    else
        printf(finds_any ?
               "Height %2d: NOT PROVEN for every width from %2d up" :
               "Height %2d: PROVEN, no group has more liberties than the formula for any width from %2d up",
               height_, first_width(height_));
    printf(" %s\n", time_and_memory(start_).c_str());
    if (!finds_equal_ && !finds_any)
        printf("  %s (%s)\n", GeneralRule::of_formula(height_, first_width(height_)).text().c_str(), used_time(start_, start_user_).c_str());
    return finds_equal_ ? finds_all : !finds_any;
}

/* ========================================================================= */

template <class Packed>
void Prover<Packed>::go_back_from_all(GoBack<CompleteColumns>& go_back, int width) {
    if (!is_quiet_) printf(" Looking for a group on %dx%d\n", width, height_);
    make_half_boards(true);
    {
        // The narrow right side
        int const left_width = width - half_width_;
        LookAhead look_ahead(height_, half_width_, false, LookAhead::RIGHT_EDGE, budget_);
        std::vector<PackedColumns> after_left(half_width_);
        ColumnsByWidth left = columns_until(left_width);
        columns_ = left.back().columns();
        for (int i = 0; i < half_width_; ++i) {
            look_ahead.go_to(i);
            add_board_column([&](Column const& column, int row) {
                return look_ahead.can_finish(column, row, budget_);
            });
            print_progress("right part, board column " + aligned(i + 1));
            after_left[i] = columns_;
            left.emplace_back(*this, after_left[i]);
        }
        if (!go_back.search(left, ColumnsByWidth())) return;
    }
    for (int left_width = half_width_; left_width + 1 + half_width_ <= width; ++left_width) {
        ColumnsByWidth left = columns_until(left_width);
        add_board_column_between(left.back().columns(), half_boards_);
        PackedColumns const between = columns_;
        left.emplace_back(*this, between);
        if (!go_back.search(left, columns_until(width - 1 - left_width))) return;
    }
}

template <class Packed>
bool Prover<Packed>::show_equal(int width) {
    Stones best;
    int waste = 0;
    GoBack<CompleteColumns> go_back(height_, budget_, [&](Stones const& stones, int found_waste) {
        best = stones;
        waste = found_waste;
        return -1;
    });
    go_back_from_all(go_back, width);
    if (best.empty()) {
        printf("Height %2d: PROGRAM ERROR, does not find a group with as many liberties as the formula for width %d\n",
               height_, width);
        return false;
    }
    show(best, height_, waste, start_);
    return true;
}

template <class Packed>
void Prover<Packed>::show_better(WidthRange widths) {
    std::stable_partition(better_widths_.begin(), better_widths_.end(), [&](int better) { return widths.has(better); });
    for (int better_width: better_widths_) {
        Stones best;
        int waste = 0;
        GoBack<CompleteColumns> go_back(height_, budget_, [&](Stones const& stones, int found_waste) {
            best = stones;
            waste = found_waste;
            // The next possible waste is 1 liberty less
            return waste - 3;
        });
        go_back_from_all(go_back, better_width);
        if (!best.empty()) {
            printf("The formula is WRONG for %dx%d. This group has more liberties:\n", better_width, height_);
            show(best, height_, waste, start_);
            return;
        }
        printf("No group beats the formula on %dx%d. Every combination of parts was several groups that are counted as one group\n",
               better_width, height_);
        fflush(stdout);
    }
    printf("So no group beats the formula up to width %d. For wider boards nothing is proven\n",
           *std::max_element(better_widths_.begin(), better_widths_.end()));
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
            "Usage: prove_liberties [--threads <threads>] [--solution [--width <widths>]] [--equal]\n"
            "                       [--only_multiples_of_3] [--less_memory]\n"
            "                       [--list_directory <directory>] [--quiet] <height> ...\n"
            "       prove_liberties --count [--cover] [--solution] [--recurrence]\n"
            "                       [--width <widths>] [--threads <threads>] [--quiet]\n"
            "                       <height> ...\n"
            "\n"
            "Without --count the program proves for each height that no group has more\n"
            "liberties than the formula in the main README.md, on any board that is at least as\n"
            "wide as it is high. The height must be at least 6.\n"
            "If the height is a multiple of 3, the width that is 1 less than the height is also\n"
            "included, and for an even height the width that is 2 less. These heights need much\n"
            "less time and memory than other heights.\n"
            "For other heights smaller widths that are a multiple of 3 are also included, from 6\n"
            "up. The program starts with all widths that are a multiple of 3, which is fast.\n"
            "\n"
            "  --solution     Also show a group with as many liberties as the formula, on a board\n"
            "                 that is as wide as it is high. If something seems to beat the\n"
            "                 formula: check if it really is one group, and show that instead.\n"
            "                 Needs more time and memory\n"
            "  --width <widths>\n"
            "                 With --solution: show a group for each of these widths. With --count:\n"
            "                 give the results up to these widths. Either a single width such as 20,\n"
            "                 or a range that you can write as 20..23, 20:23 or 20-23\n"
            "  --only_multiples_of_3\n"
            "                 For heights that are not a multiple of 3: only do widths that are a\n"
            "                 multiple of 3\n"
            "  --less_memory  For heights that are not a multiple of 3: use less memory, but\n"
            "                 take up to twice as long\n"
            "  --list_directory <directory>\n"
            "                 For heights that are not a multiple of 3: long intermediate results\n"
            "                 are stored in files in this directory. The files disappear when the\n"
            "                 program stops. Default is the current directory. With \"\" they stay\n"
            "                 in memory\n"
            "  --count        Find the highest number of liberties that a group can have, for each\n"
            "                 width from 1 up, and count the groups that have as many. Groups that\n"
            "                 are the same after turning or mirroring the board are counted\n"
            "                 separately. This does not assume that the formula is right. It\n"
            "                 continues until the board is square and there is a rule for the\n"
            "                 number of liberties on every wider board. The height must be from 1\n"
            "                 to 24. With --width it stops after the last of these widths. If that\n"
            "                 is far away it skips most widths before them, which is much faster.\n"
            "                 With --solution it also shows a random one of the groups with the\n"
            "                 most liberties, and skips nothing. Each of them has the same chance\n"
            "  --cover        With --count: only use groups that cover the board, so every empty\n"
            "                 point is a liberty\n"
            "  --recurrence   With --count: also show how the number of groups with the most\n"
            "                 liberties follows from the numbers for narrower boards, for every\n"
            "                 width. This needs a few more board columns than without the option,\n"
            "                 also if --width stops earlier\n"
            "  --threads, -t  Number of threads. Default is the number of logical CPUs\n"
            "  --equal        Test of the program: check that it finds groups that have as many\n"
            "                 liberties as the formula. Needs more time and memory\n"
            "  --quiet        Only show the result\n"
            "  --help, -h     Show this text\n");
}

// Shows a group for each width in solution_widths. False if something is not as expected
template <class Packed>
static bool prove(int height, bool finds_equal, bool is_quiet, WidthRange solution_widths) {
    {
        Prover<Packed> prover(height, finds_equal, is_quiet);
        bool const is_expected = prover.run();
        if (!solution_widths.is_given()) {
            if (!is_expected && !finds_equal)
                printf("To check if it really is one group use: prove_liberties --solution %d\n", height);
            return is_expected;
        }
        if (!is_expected) {
            prover.show_better(solution_widths);
            return false;
        }
    }
    // Free the memory of the proof first
    fflush(stdout);
    bool is_shown = true;
    for (int width = solution_widths.first; width <= solution_widths.last; ++width) {
        is_shown &= Prover<Packed>(height, true, is_quiet).show_equal(width);
        fflush(stdout);
    }
    return is_shown;
}

// For heights that are not a multiple of 3
struct OtherHeightsOptions {
    bool finds_equal, uses_less_memory, only_multiples_of_3, is_quiet;
    // Show a group for each of these widths
    WidthRange solution_widths;
    std::string list_directory;
};

// Looks for a real group on this board, first with a low limit since that is fast.
// The last one is the limit of the proof
template <class Packed>
static bool show_group(int height, int width, bool finds_equal, OtherHeightsOptions const& options) {
    typedef RelativeProver<Packed> Used;
    int const budget = Used::budget(height, width, finds_equal);
    for (int limit = budget - 3; limit <= budget + 2; ++limit)
        // It can stop after a portion of the right parts, so less memory is also faster
        if (Used(height, Used::cut_in_middle(width, finds_equal, limit),
                 true, options.is_quiet, options.list_directory).show_group()) return true;
    return false;
}

// False if something is not as expected
template <class Packed>
static bool prove_other_height(int height, OtherHeightsOptions const& options) {
    typedef RelativeProver<Packed> Used;
    std::vector<typename Used::Search> searches(1, Used::multiples_of_3(height, options.finds_equal));
    if (!options.only_multiples_of_3) searches.push_back(Used::all_widths(height, options.finds_equal));
    bool is_expected = true;
    for (auto const& search: searches) {
        is_expected &= Used(height, search, options.uses_less_memory, options.is_quiet, options.list_directory).run();
        fflush(stdout);
    }
    if (!options.solution_widths.is_given()) {
        if (!is_expected && !options.finds_equal)
            printf("To look for a real group on a board use: prove_liberties --solution --width <width> %d\n", height);
        return is_expected;
    }
    bool is_shown = true;
    for (int width = options.solution_widths.first; width <= options.solution_widths.last; ++width) {
        bool const finds_group = show_group<Packed>(height, width, is_expected, options);
        is_shown &= finds_group;
        if (is_expected) {
            if (!finds_group)
                printf("Height %2d: PROGRAM ERROR, does not find a group with as many liberties as the formula for width %d\n",
                       height, width);
        } else if (finds_group)
            printf("The formula is WRONG for %dx%d. The group above has more liberties\n", width, height);
        else
            printf("Did not find a real group that beats the formula on %dx%d. That does not prove that there is none\n",
                   width, height);
        fflush(stdout);
    }
    return is_expected && is_shown;
}

// Threads that wait for others normally keep a processor busy. If another program
// needs a processor too, that makes everything more than 10 times slower. OpenMP only
// looks at this variable when the program starts, so start again
static void let_waiting_threads_sleep(char** argv) {
    char const* const variable = "OMP_WAIT_POLICY";
    if (getenv(variable) || setenv(variable, "passive", 1) < 0) return;
    execv("/proc/self/exe", argv);
    // Only slower if this fails
}

// In revision.cpp, which the Makefile writes
extern char const current_revision[], parent_revision[];

// Runs --count for the heights in the arguments. Gives the exit code
static int count_groups(CountOptions const& options, char** first_height, char** end_heights) {
    bool is_formula_right = true;
    if (!options.is_quiet) printf("git revision %s, parent %s\n", current_revision, parent_revision);
    for (char** argument = first_height; argument != end_heights; ++argument) {
        char* end;
        long const height = strtol(*argument, &end, 10);
        if (*end || height < 1 || height > ChainColumn::MOST_ROWS) {
            fprintf(stderr, "Height '%s' is not a number from 1 to %d\n", *argument, int{ChainColumn::MOST_ROWS});
            return 2;
        }
        // Measured: 4.5 GB at height 22 and 2.4 times more for the next one
        double needed = 4.5e9;
        for (int h = 22; h < height; ++h) needed *= 2.4;
        double const available = static_cast<double>(sysconf(_SC_PHYS_PAGES)) * sysconf(_SC_PAGE_SIZE);
        if (height >= 22 && needed > available)
            fprintf(stderr, "WARNING: Height %ld probably needs about %.0f GB, this computer has %.0f GB\n",
                    height, needed / 1e9, available / 1e9);
        is_formula_right &= GroupCounter(height, options).run();
    }
    return is_formula_right ? 0 : 1;
}

// A single width, or a range such as 20..23, 20:23 or 20-23. False if the text is something else
static bool read_widths(char const* text, WidthRange& widths) {
    auto read_width = [&](int& width) {
        // strtol() also accepts spaces and a sign
        if (!isdigit(static_cast<unsigned char>(*text))) return false;
        char* end;
        long const number = strtol(text, &end, 10);
        text = end;
        width = static_cast<int>(std::min(number, 1000001L));
        return width >= 1 && width <= 1000000;
    };
    if (!read_width(widths.first)) return false;
    widths.last = widths.first;
    if (!*text) return true;
    if (text[0] == '.' && text[1] == '.') text += 2;
    else if (*text == ':' || *text == '-') ++text;
    else return false;
    return read_width(widths.last) && !*text && widths.first <= widths.last;
}

// Can the program without --count show a group for each of these widths? Explains it if not
static bool can_show_groups(int height, WidthRange widths, bool only_multiples_of_3) {
    for (int width = widths.first; width <= widths.last; ++width) {
        bool const is_multiple_of_3 = width % 3 == 0;
        if (height % 3 == 0) {
            int const first_width = Prover<uint64_t>::first_width(height);
            if (width >= first_width) continue;
            fprintf(stderr, "For height %d the width must be at least %d", height, first_width);
        } else {
            if (is_multiple_of_3 ? width >= 6 : width >= height && !only_multiples_of_3) continue;
            fprintf(stderr, "Width %d is not included for height %d", width, height);
        }
        if (width >= 6 && width < height && (height % 3 || is_multiple_of_3))
            fprintf(stderr, ". Turn the board: use --width %d %d", height, width);
        fprintf(stderr, "\n");
        return false;
    }
    return true;
}

// Can the program without --count do this height? Explains it if not
static bool is_possible_height(char const* text, bool needs_equal) {
    char* end;
    long const height = strtol(text, &end, 10);
    if (*end || height < 6) {
        fprintf(stderr, "Height '%s' is not a number from 6 up. With --count it can be from 1 to %d\n",
                text, int{ChainColumn::MOST_ROWS});
        return false;
    }
    if (height % 3 && height < RelativeProver<uint64_t>::first_height()) {
        fprintf(stderr, "Heights that are not a multiple of 3 must be at least %d\n", RelativeProver<uint64_t>::first_height());
        return false;
    }
    // More rows do not fit in 128 bits
    if (height > INT_MAX || (height % 3 ? ColumnFormat<unsigned __int128>::nr_bits_needed(height) > 128 :
                          height > 57 || Prover<unsigned __int128>::nr_bits_needed(height, needs_equal) > 128)) {
        fprintf(stderr, "Height %ld is too high\n", height);
        return false;
    }
    return true;
}

int main(int argc, char** argv) {
    let_waiting_threads_sleep(argv);
    int counts_groups = 0, must_cover = 0, shows_recurrence = 0, has_list_directory = 0;
    int finds_equal = 0, is_quiet = 0, shows_solution = 0, uses_less_memory = 0, only_multiples_of_3 = 0;
    WidthRange asked_widths;
    std::string list_directory = ".";
    option const options[] = {
        { "threads",  required_argument, nullptr, 't' },
        { "solution", no_argument, &shows_solution, 1 },
        { "width",    required_argument, nullptr, 'w' },
        { "only_multiples_of_3", no_argument, &only_multiples_of_3, 1 },
        { "less_memory", no_argument, &uses_less_memory, 1 },
        { "list_directory", required_argument, nullptr, 'd' },
        { "equal",    no_argument, &finds_equal, 1 },
        { "quiet",    no_argument, &is_quiet, 1 },
        { "count",    no_argument, &counts_groups, 1 },
        { "cover",    no_argument, &must_cover, 1 },
        { "recurrence", no_argument, &shows_recurrence, 1 },
        { "help",     no_argument, nullptr, 'h' },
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
        if (letter == 'd') {
            list_directory = optarg;
            has_list_directory = 1;
        }
        if (letter == 'w' && !read_widths(optarg, asked_widths)) {
            fprintf(stderr, "Width '%s' is not a number from 1 to 1000000 or a range such as 20..23, with the lowest width first\n", optarg);
            return 2;
        }
    }
    if (counts_groups && (only_multiples_of_3 || uses_less_memory || finds_equal || has_list_directory)) {
        fprintf(stderr, "--count does not work together with --only_multiples_of_3, --less_memory, --list_directory "
                "or --equal\n");
        return 2;
    }
    if (must_cover && !counts_groups) {
        fprintf(stderr, "--cover only works together with --count\n");
        return 2;
    }
    if (shows_recurrence && !counts_groups) {
        fprintf(stderr, "--recurrence only works together with --count\n");
        return 2;
    }
    if (!counts_groups && asked_widths.is_given() && !shows_solution) {
        fprintf(stderr, "--width only works together with --solution or --count\n");
        return 2;
    }
    if (finds_equal && shows_solution) {
        fprintf(stderr, "Use only one of --equal and --solution\n");
        return 2;
    }
    if (optind == argc) {
        usage(stderr);
        return 2;
    }
    std::set_new_handler(stop_out_of_memory);
    // Give the memory of large lists and tables back when they are freed
    mallopt(M_ARENA_MAX, 2);
    mallopt(M_MMAP_THRESHOLD, 256 << 10);
    mallopt(M_TRIM_THRESHOLD, 256 << 10);
    if (counts_groups)
        return count_groups(CountOptions{asked_widths, shows_solution != 0,
                                         must_cover != 0, is_quiet != 0, shows_recurrence != 0},
                            argv + optind, argv + argc);
    // Check everything before the first height starts
    std::vector<std::pair<int, WidthRange>> boards;
    for (int i = optind; i < argc; ++i) {
        if (!is_possible_height(argv[i], finds_equal || shows_solution)) return 2;
        int const height = atoi(argv[i]);
        WidthRange solution_widths;
        if (shows_solution) {
            int const width = only_multiples_of_3 ? (height + 2) / 3 * 3 : height;
            solution_widths = asked_widths.is_given() ? asked_widths : WidthRange{width, width};
            if (!can_show_groups(height, solution_widths, only_multiples_of_3)) return 2;
        }
        boards.emplace_back(height, solution_widths);
    }
    if (!is_quiet)
        printf("git revision %s, parent %s\n"
               "Looks for a left and a right part of a board that together %s the formula. "
               "A column is one way such a part can end:\n",
               current_revision, parent_revision, finds_equal ? "have as many liberties as" : "beat");
    bool is_proven = true;
    for (auto const& board: boards) {
        int const height = board.first;
        if (height % 3) {
            OtherHeightsOptions const other_options{
                finds_equal != 0, uses_less_memory != 0, only_multiples_of_3 != 0, is_quiet != 0, board.second, list_directory};
            is_proven &= ColumnFormat<uint64_t>::nr_bits_needed(height) <= 64 ?
                prove_other_height<uint64_t>(height, other_options) :
                prove_other_height<unsigned __int128>(height, other_options);
            fflush(stdout);
            continue;
        }
        warn_if_low_memory(height);
        // Columns of 64 bits are faster and need half the memory
        is_proven &= Prover<uint64_t>::nr_bits_needed(height, finds_equal || shows_solution) <= 64 ?
            prove<uint64_t>(height, finds_equal, is_quiet, board.second) :
            prove<unsigned __int128>(height, finds_equal, is_quiet, board.second);
    }
    return is_proven ? 0 : 1;
}

#endif /* NO_MAIN */
