// Finds the highest number of liberties of all groups on a board, how many groups
// have that many, and a random one of these. The section "Counting the best groups" in
// README.md explains the method.

#ifndef GROUP_SEARCH_HPP
#define GROUP_SEARCH_HPP

#include <algorithm>
#include <array>
#include <climits>
#include <cstddef>
#include <cstdint>
#include <functional>
#include <random>
#include <stdexcept>
#include <string>
#include <utility>
#include <vector>

#include <omp.h>

#include "board_rules.hpp"
#include "go_back.hpp"
#include "parallel_lists.hpp"
#include "waste_limits.hpp"

typedef unsigned __int128 GroupCount;

inline std::string to_string(GroupCount count) {
    std::string digits;
    do digits.insert(digits.begin(), '0' + static_cast<int>(count % 10)); while (count /= 10);
    return digits;
}

inline GroupCount add_counts(GroupCount a, GroupCount b) {
    if (a + b < a) throw std::overflow_error("There are more groups than fit in 128 bits");
    return a + b;
}

/* ========================================================================= */

// The last known point of every row, which of the stones are connected, and the waste
// up to there
class ChainColumn {
  public:
    static int const MOST_ROWS = 24;
    typedef unsigned __int128 Packed;

    // The column at the left of the board: only points that need no stone
    ChainColumn() : waste_{0}, is_finished_{false} { std::fill(points_, points_ + MOST_ROWS, LIBERTY_POINT); }
    explicit ChainColumn(Packed packed) :
        waste_{static_cast<int>(packed >> WASTE_SHIFT)}, is_finished_{(packed >> FINISHED_SHIFT & 1) != 0}
    {
        for (int first = 0; first < MOST_ROWS; first += 8) {
            uint64_t const bytes = half_bytes_to_bytes(static_cast<uint32_t>(packed >> 4 * first));
            for (int i = 0; i < 8; ++i) points_[first + i] = bytes >> 8 * i;
        }
    }
    // Equal for equal columns: the chains are numbered from the top row down
    Packed pack() const {
        uint8_t new_numbers[16] = { LIBERTY_POINT };
        new_numbers[OPEN_POINT] = OPEN_POINT;
        uint8_t nr_chains = 0, points[MOST_ROWS];
        Packed packed = static_cast<Packed>(waste_) << WASTE_SHIFT | static_cast<Packed>(is_finished_) << FINISHED_SHIFT;
        for (int row = 0; row < MOST_ROWS; ++row) {
            uint8_t const point = points_[row];
            // Without branches, because the processor can't predict them
            bool const is_new = (new_numbers[point] == 0) & (point != LIBERTY_POINT);
            nr_chains += is_new;
            new_numbers[point] = is_new ? nr_chains : new_numbers[point];
            points[row] = new_numbers[point];
        }
        for (int first = 0; first < MOST_ROWS; first += 8) {
            uint64_t bytes = 0;
            for (int i = 0; i < 8; ++i) bytes |= static_cast<uint64_t>(points[first + i]) << 8 * i;
            packed |= static_cast<Packed>(bytes_to_half_bytes(bytes)) << 4 * first;
        }
        return packed;
    }
    // The packed column with another waste
    static Packed with_added_waste(Packed packed, int added_waste) {
        return packed + (static_cast<Packed>(added_waste) << WASTE_SHIFT);
    }

    // The lowest of the 4 bits of each row with a stone
    static Packed stones(Packed packed) { return any_bit(packed) & ~all_bits(packed); }
    // The same for the open points
    static Packed open_points(Packed packed) { return all_bits(packed); }

    int waste() const { return waste_; }
    // Is there a complete group that can't get more stones?
    bool is_finished() const { return is_finished_; }
    bool has_stone(int row) const { return is_chain(points_[row]); }
    bool is_open(int row) const { return points_[row] == OPEN_POINT; }
    FrontPoint point(int row) const {
        static FrontPoint const points[16] = {
            FrontPoint::LIBERTY,
            FrontPoint::STONE, FrontPoint::STONE, FrontPoint::STONE, FrontPoint::STONE, FrontPoint::STONE, FrontPoint::STONE, FrontPoint::STONE,
            FrontPoint::STONE, FrontPoint::STONE, FrontPoint::STONE, FrontPoint::STONE, FrontPoint::STONE, FrontPoint::STONE, FrontPoint::STONE,
            FrontPoint::OPEN
        };
        return points[points_[row]];
    }
    int nr_chains(int height) const {
        if (is_finished_) return 1;
        unsigned found = 0;
        for (int row = 0; row < height; ++row) found |= 1U << points_[row];
        return __builtin_popcount(found & ~(1U << LIBERTY_POINT | 1U << OPEN_POINT));
    }
    ChainColumn upside_down(int height) const {
        ChainColumn result(*this);
        for (int row = 0; row < height; ++row) result.points_[row] = points_[height - 1 - row];
        return result;
    }

    // Add an empty point in this row of the next board column. False if the group can't
    // become one chain
    bool add_empty(int height, int row, bool must_cover) {
        bool const left_stone = has_stone(row), above_stone = row > 0 && has_stone(row - 1);
        if (is_open(row)) {
            if (must_cover) return false;
            waste_ += 2;
        }
        waste_ += left_stone && above_stone;
        uint8_t const chain = points_[row];
        points_[row] = left_stone || above_stone ? LIBERTY_POINT : OPEN_POINT;
        if (!left_stone) return true;
        // A chain without stones in the front must be the complete group
        bool has_other_stones = false;
        for (int i = 0; i < height; ++i) {
            if (points_[i] == chain) return true;
            has_other_stones |= has_stone(i);
        }
        is_finished_ = true;
        return !has_other_stones;
    }

    // Add a stone in this row of the next board column, to a group that is not finished
    void add_stone(int height, int row) {
        bool const left_stone = has_stone(row), above_stone = row > 0 && has_stone(row - 1);
        waste_ += (row == 0) + (row == height - 1) + (points_[row] == LIBERTY_POINT) +
            (row > 0 && points_[row - 1] == LIBERTY_POINT);
        if (row > 0 && is_open(row - 1)) points_[row - 1] = LIBERTY_POINT;
        if (left_stone && above_stone) {
            uint8_t const left_chain = points_[row], above_chain = points_[row - 1];
            if (left_chain == above_chain) waste_ += 2;
            else std::replace(points_, points_ + height, left_chain, above_chain);
        } else if (above_stone)
            points_[row] = points_[row - 1];
        else if (!left_stone)
            points_[row] = unused_number(height);
    }

  private:
    // The values from 1 to 14 are chain numbers. That is enough, because a front of 24
    // rows has at most 13 chains: 12 if it is a complete board column. Before that the
    // newest point and the front point below it are in different board columns, so they
    // can be stones of different chains. That makes 1 more chain possible
    static uint8_t const LIBERTY_POINT = 0, OPEN_POINT = 15;
    static int const FINISHED_SHIFT = 4 * MOST_ROWS, WASTE_SHIFT = FINISHED_SHIFT + 1;
    uint8_t unused_number(int height) const {
        unsigned used = 1U << LIBERTY_POINT;
        for (int row = 0; row < height; ++row) used |= 1U << points_[row];
        return __builtin_ctz(~used);
    }
    static bool is_chain(uint8_t point) { return point != LIBERTY_POINT && point != OPEN_POINT; }
    // The lowest of each 4 bits tells if any or all of them are set
    static Packed any_bit(Packed packed)  { return (packed | packed >> 1 | packed >> 2 | packed >> 3) & lowest_bits(); }
    static Packed all_bits(Packed packed) { return packed & packed >> 1 & packed >> 2 & packed >> 3 & lowest_bits(); }
    static Packed lowest_bits() {
        return static_cast<Packed>(UINT32_C(0x11111111)) << 64 | UINT64_C(0x1111111111111111);
    }
    // Each group of 4 bits gets its own byte, in the same order
    static uint64_t half_bytes_to_bytes(uint32_t packed) {
        uint64_t bits = packed;
        bits = (bits | bits << 16) & UINT64_C(0x0000FFFF0000FFFF);
        bits = (bits | bits <<  8) & UINT64_C(0x00FF00FF00FF00FF);
        return (bits | bits << 4) & UINT64_C(0x0F0F0F0F0F0F0F0F);
    }
    static uint32_t bytes_to_half_bytes(uint64_t bits) {
        bits = (bits | bits >> 4) & UINT64_C(0x00FF00FF00FF00FF);
        bits = (bits | bits >> 8) & UINT64_C(0x0000FFFF0000FFFF);
        return static_cast<uint32_t>(bits | bits >> 16);
    }

    uint8_t points_[MOST_ROWS];
    int waste_;
    bool is_finished_;
};

/* ========================================================================= */

// Everything the search does while it adds 3 board columns, point by point. After these the
// columns are the same as before them, except that each has the same added waste. So the
// same steps can be repeated without end
struct ColumnSteps {
    static uint32_t const NO_COLUMN = UINT32_MAX;
    // Adding an empty point and adding a stone each give a column. These are their places
    // in the list of columns after that point, or NO_COLUMN if the column is useless
    typedef std::array<uint32_t, 2> Next;

    int height;
    // The number of board columns before the first step
    int width;
    // For each of the 3 * height points, for each column before that point
    std::vector<LongList<Next>> next;
    // For a board that ends after width, width + 1 and width + 2 board columns: is the column
    // at the end of a best group?
    std::array<std::vector<char>, 3> is_best;
    // The number of ways to get each of the columns before the first point
    std::vector<GroupCount> counts;
};

/* ========================================================================= */

class GroupSearch {
  public:
    struct BestGroups {
        // The highest number of liberties that is at least the wanted number, or -1 if
        // there is no such group
        int liberties;
        GroupCount count;
    };

    // Only looks for groups with at least added_liberties more than the formula, on
    // boards of width first_width to last_width (or WasteLimits::EVERY_WIDTH). With
    // must_cover all empty points must be liberties. remembers_columns is needed to
    // find a group
    GroupSearch(int height, int first_width, int last_width, int added_liberties, bool must_cover,
                bool remembers_columns = false) :
        height_{height}, must_cover_{must_cover}, remembers_columns_{remembers_columns},
        limits_{height, first_width, last_width, added_liberties, must_cover},
        columns_{1, CountedColumn{ChainColumn().pack(), 1}} {}

    void add_board_column() { add_board_column(nullptr); }
    // The number of board columns so far
    int width() const { return width_; }
    size_t nr_columns() const { return columns_.size(); }
    // The best groups on a board of this width. That is the number of board columns so
    // far, or with remembers_columns any lower number
    BestGroups best_groups(int width) const;
    // The earlier width after which the columns were the same as after the present width,
    // so everything repeats from there. 0 if there is none. Call this after every board
    // column. Only for a search without last width
    int earlier_width_with_same_columns();
    // Adds 3 board columns and gives all steps. Only if the columns after the present width
    // are the same as after an earlier one. Calls after_board_column() after each of them
    ColumnSteps add_repeating_board_columns(std::function<void()> const& after_board_column = []() {});
    // A random one of these best groups. Each has the same chance
    template <class Random>
    Stones random_best_group(int width, Random& random) const;

  private:
    struct CountedColumn {
        ChainColumn::Packed column;
        // The number of ways to get this column. After a complete board column, a column
        // and its upside down version are counted together as the lowest one of them
        GroupCount count;
        bool operator<(CountedColumn const& other) const { return column < other.column; }
    };
    typedef LongList<CountedColumn> CountedColumns;
    typedef LongList<ChainColumn::Packed> PackedColumns;
    // Index is the thread, then the row
    typedef std::vector<std::vector<PackedColumns>> ColumnsByRow;

    CountedColumns const& columns_after(int width) const {
        return width == width_ ? columns_ : earlier_columns_.at(width);
    }
    ChainColumn::Packed lowest_version(ChainColumn::Packed packed) const {
        return std::min(packed, ChainColumn(packed).upside_down(height_).pack());
    }
    // Adding the points of a stretch of rows (see WasteLimits::Stretch) does not change
    // the surroundings of its window. So columns with different surroundings stay different
    // until all these points are added. This is the same number for columns with the same
    // surroundings, and only for these
    ChainColumn::Packed surroundings_number(ChainColumn::Packed packed, WasteLimits::Stretch const& stretch) const;
    // That allows to divide the columns into portions, where equal results can only be
    // found in the same portion. One thread adds all these points to the columns of a
    // portion, without waiting for other threads. This is the number of the portion of a
    // column
    size_t portion_of(ChainColumn::Packed packed, WasteLimits::Stretch const& stretch, size_t nr_portions) const;
    static size_t nr_portions_for(size_t nr_columns);
    // If before_points is not null, it gets all columns before the point in each row
    void add_board_column(ColumnsByRow* before_points);
    // The steps from the sorted columns "before" a point in this row to those after it
    LongList<ColumnSteps::Next> steps_between(PackedColumns const& before, PackedColumns const& after, int row) const;
    // Adds the points of a stretch to the columns of a portion
    class PortionWorker;
    // Calls f(column) for each result of adding a point that can still become a wanted
    // group. nr_known points of the stretch are already in this board column. "limits" is
    // the lane for the surroundings of this column, see WasteLimits::calculate()
    template <class Function>
    void add_point(ChainColumn const& column, WasteLimits::Stretch const& stretch, int nr_known, int8_t const* limits,
                   Function const& f) const;
    // Equal columns are merged and their counts are added. See join_equal()
    static bool add_if_equal(CountedColumn& a, CountedColumn const& b) {
        if (a.column != b.column) return false;
        a.count = add_counts(a.count, b.count);
        return true;
    }
    // The waste of a board that ends after this column, or INFINITE if it can't
    int waste_at_edge(ChainColumn const& column) const;

    // For fewer columns starting the threads takes longer than the work
    static size_t const MANY_COLUMNS = 10000;

    int const height_;
    bool const must_cover_, remembers_columns_;
    WasteLimits const limits_;
    int width_ = 0;
    // Sorted after each complete board column
    CountedColumns columns_;
    // The columns after 0, 1, ... width_ - 1 board columns
    std::vector<CountedColumns> earlier_columns_;
    // The columns without counts after the last few board columns, relative to the
    // reference waste
    std::vector<PackedColumns> last_fronts_;
};

template <class Function>
void GroupSearch::add_point(ChainColumn const& column, WasteLimits::Stretch const& stretch, int nr_known, int8_t const* limits,
                            Function const& f) const {
    // Most results are dropped. So first look up the limits and calculate the waste, and
    // only make a new column if that is needed
    int const row = stretch.first_row() + nr_known, first_window_row = stretch.first_window_row();
    bool const left_stone = column.has_stone(row), above_stone = row > 0 && column.has_stone(row - 1);
    // After the last point of the stretch the point below the one at the left is not in
    // the window. There the limits for a joined point are right for these surroundings,
    // also if the point is not joined
    bool const is_joined = left_stone && (nr_known + 1 == stretch.nr_rows() || column.has_stone(row + 1));
    TablePlaces const& for_empty = stretch.normal(nr_known + 1);
    TablePlaces const& for_stone = is_joined ? stretch.joined(nr_known + 1) : for_empty;
    // First the points that don't change
    size_t place_of_empty = for_empty.start(), place_of_stone = for_stone.start();
    for (int i = first_window_row; i < stretch.end_row(); ++i) {
        if (i == row - 1 || i == row) continue;
        place_of_empty += for_empty.term(i - first_window_row, column.point(i));
        place_of_stone += for_stone.term(i - first_window_row, column.point(i));
    }
    if (row > 0) {
        FrontPoint const above = column.point(row - 1);
        place_of_empty += for_empty.term(row - 1 - first_window_row, above);
        // A stone makes an open point above it a liberty
        place_of_stone += for_stone.term(row - 1 - first_window_row, above == FrontPoint::OPEN ? FrontPoint::LIBERTY : above);
    }
    FrontPoint const empty_point = left_stone || above_stone ? FrontPoint::LIBERTY : FrontPoint::OPEN;
    place_of_empty += for_empty.term(row - first_window_row, empty_point);
    place_of_stone += for_stone.term(row - first_window_row, FrontPoint::STONE);
    int const reference_waste = limits_.reference_waste(width_);
    auto limit = [&](size_t place) {
        return WasteLimits::real_limit(limits[place * WasteLimits::NR_LANES], reference_waste);
    };
    // What is compared with the limits
    int const waste_and_chains = column.waste() + column.nr_chains(height_) - 1;

    // An empty point does not change the number of chains
    int const waste_of_empty = 2 * column.is_open(row) + (left_stone && above_stone);
    if (!(must_cover_ && column.is_open(row)) && waste_and_chains + waste_of_empty <= limit(place_of_empty)) {
        ChainColumn with_empty(column);
        if (with_empty.add_empty(height_, row, must_cover_)) f(with_empty);
    }

    if (column.is_finished()) return;
    int const limit_of_stone = limit(place_of_stone);
    // Without the waste of a loop. The stone can make 1 chain less
    int const waste_of_stone = (row == 0) + (row == height_ - 1) + (column.point(row) == FrontPoint::LIBERTY) +
        (row > 0 && column.point(row - 1) == FrontPoint::LIBERTY);
    if (waste_and_chains + waste_of_stone - 1 > limit_of_stone) return;
    ChainColumn with_stone(column);
    with_stone.add_stone(height_, row);
    if (with_stone.waste() + with_stone.nr_chains(height_) - 1 <= limit_of_stone) f(with_stone);
}

inline ChainColumn::Packed GroupSearch::surroundings_number(ChainColumn::Packed packed, WasteLimits::Stretch const& stretch) const {
    typedef ChainColumn::Packed Packed;
    int const BITS_PER_ROW = 4;
    Packed const all_rows = ~static_cast<Packed>(0) >> (sizeof(Packed) * CHAR_BIT - BITS_PER_ROW * height_);
    Packed const above = (static_cast<Packed>(1) << BITS_PER_ROW * stretch.first_window_row()) - 1;
    Packed const below = all_rows & ~((static_cast<Packed>(1) << BITS_PER_ROW * stretch.end_row()) - 1);
    return (ChainColumn::stones(packed) | ChainColumn::open_points(packed) << 1) & (above | below);
}

inline size_t GroupSearch::portion_of(ChainColumn::Packed packed, WasteLimits::Stretch const& stretch, size_t nr_portions) const {
    ChainColumn::Packed const number = surroundings_number(packed, stretch);
    // Mix the bits
    uint64_t hash = static_cast<uint64_t>(number) * UINT64_C(0x9E3779B97F4A7C15) ^
        static_cast<uint64_t>(number >> 64) * UINT64_C(0xC2B2AE3D27D4EB4F);
    hash = (hash ^ hash >> 32) * UINT64_C(0x9E3779B97F4A7C15);
    return (hash >> 32) * nr_portions >> 32;
}

inline size_t GroupSearch::nr_portions_for(size_t nr_columns) {
    // Many more portions than threads, because some take more time than others
    size_t const PORTIONS_PER_THREAD = 64, LEAST_COLUMNS = 200;
    return std::max<size_t>(1, std::min(PORTIONS_PER_THREAD * omp_get_max_threads(), nr_columns / LEAST_COLUMNS));
}

class GroupSearch::PortionWorker {
  public:
    // See add_board_column(). before_points is for the thread of this worker
    PortionWorker(GroupSearch const& search, int stretch_number, std::vector<PackedColumns>* before_points) :
        search_(search), stretch_number_{stretch_number}, stretch_(search.limits_.stretch(stretch_number)),
        before_points_{before_points}, limits_(stretch_.size() * WasteLimits::NR_LANES) {}

    // Calls f(counted column) for each result. All are different
    template <class Function>
    void add_points(std::vector<CountedColumn> const& portion, Function const& f) {
        by_surroundings_.clear();
        for (CountedColumn const& counted: portion)
            by_surroundings_.emplace_back(search_.surroundings_number(counted.column, stretch_), &counted);
        std::sort(by_surroundings_.begin(), by_surroundings_.end());
        for (size_t next = 0; next < by_surroundings_.size(); ) {
            // The columns of lane i are those from begins_[i] to begins_[i+1]
            begins_.assign(1, next);
            lanes_.clear();
            while (lanes_.size() < WasteLimits::NR_LANES && next < by_surroundings_.size()) {
                ChainColumn const column(by_surroundings_[next].second->column);
                lanes_.push_back(search_.limits_.surroundings(stretch_number_, [&](int row) { return column.point(row); }));
                do ++next; while (next < by_surroundings_.size() && by_surroundings_[next].first == by_surroundings_[begins_.back()].first);
                begins_.push_back(next);
            }
            search_.limits_.calculate(search_.width_, stretch_number_, lanes_, limits_.data());
            for (size_t lane = 0; lane < lanes_.size(); ++lane) {
                add_points_in_lane(lane);
                for (CountedColumn const& counted: columns_) f(counted);
            }
        }
    }

  private:
    // The results are in columns_
    void add_points_in_lane(size_t lane) {
        columns_.clear();
        for (size_t i = begins_[lane]; i < begins_[lane + 1]; ++i) columns_.push_back(*by_surroundings_[i].second);
        for (int nr_known = 0; nr_known < stretch_.nr_rows(); ++nr_known) {
            int const row = stretch_.first_row() + nr_known;
            bool const is_last_row = row == search_.height_ - 1;
            if (before_points_)
                for (CountedColumn const& counted: columns_) (*before_points_)[row].push_back(counted.column);
            results_.clear();
            for (CountedColumn const& counted: columns_)
                search_.add_point(ChainColumn(counted.column), stretch_, nr_known, &limits_[lane], [&](ChainColumn const& column) {
                    ChainColumn::Packed const packed = column.pack();
                    results_.push_back(CountedColumn{is_last_row ? search_.lowest_version(packed) : packed, counted.count});
                });
            std::sort(results_.begin(), results_.end());
            results_.resize(join_equal(results_.data(), results_.data() + results_.size(), add_if_equal) - results_.data());
            columns_.swap(results_);
        }
    }

    GroupSearch const& search_;
    int const stretch_number_;
    WasteLimits::Stretch const& stretch_;
    std::vector<PackedColumns>* const before_points_;
    // See WasteLimits::calculate()
    std::vector<int8_t> limits_;
    std::vector<WasteLimits::Surroundings> lanes_;
    std::vector<size_t> begins_;
    std::vector<std::pair<ChainColumn::Packed, CountedColumn const*>> by_surroundings_;
    std::vector<CountedColumn> columns_, results_;
};

inline void GroupSearch::add_board_column(ColumnsByRow* before_points) {
    if (remembers_columns_) earlier_columns_.push_back(columns_);
    size_t const nr_threads = omp_get_max_threads();
    // Index is the thread that made the columns, then the portion
    typedef std::vector<std::vector<std::vector<CountedColumn>>> Portions;
    auto empty_portions = [&](size_t nr_portions) {
        return Portions(nr_threads, std::vector<std::vector<CountedColumn>>(nr_portions));
    };
    size_t nr_portions = nr_portions_for(columns_.size());
    Portions portions = empty_portions(nr_portions);
    #pragma omp parallel for schedule(static) if(nr_portions > 1)
    for (size_t i = 0; i < columns_.size(); ++i)
        portions[omp_get_thread_num()][portion_of(columns_[i].column, limits_.stretch(0), nr_portions)].push_back(columns_[i]);

    std::vector<CountedColumns> complete(nr_threads);
    for (int stretch_number = 0; stretch_number < limits_.nr_stretches(); ++stretch_number) {
        size_t nr_columns = 0;
        for (auto const& by_thread: portions)
            for (auto const& portion: by_thread) nr_columns += portion.size();
        WasteLimits::Stretch const* const next_stretch =
            stretch_number + 1 < limits_.nr_stretches() ? &limits_.stretch(stretch_number + 1) : nullptr;
        // The number of columns after this stretch is not known yet, but it is about the same
        size_t const nr_next_portions = next_stretch ? nr_portions_for(nr_columns) : 0;
        Portions next_portions = empty_portions(nr_next_portions);
        #pragma omp parallel if(nr_portions > 1)
        {
            size_t const thread = omp_get_thread_num();
            PortionWorker worker(*this, stretch_number, before_points ? &(*before_points)[thread] : nullptr);
            std::vector<CountedColumn> portion;
            #pragma omp for schedule(dynamic, 1)
            for (size_t i = 0; i < nr_portions; ++i) {
                portion.clear();
                for (auto& by_thread: portions) {
                    portion.insert(portion.end(), by_thread[i].begin(), by_thread[i].end());
                    std::vector<CountedColumn>().swap(by_thread[i]);
                }
                worker.add_points(portion, [&](CountedColumn const& counted) {
                    if (next_stretch)
                        next_portions[thread][portion_of(counted.column, *next_stretch, nr_next_portions)].push_back(counted);
                    else
                        complete[thread].push_back(counted);
                });
            }
        }
        portions.swap(next_portions);
        nr_portions = nr_next_portions;
    }
    // A column and the upside down version of an equal one can be in different portions
    columns_ = sorted_together(complete, [](CountedColumn const& counted) { return counted; }, add_if_equal);
    ++width_;
}

inline int GroupSearch::waste_at_edge(ChainColumn const& column) const {
    if (column.nr_chains(height_) != 1) return INFINITE;
    int waste = column.waste();
    for (int row = 0; row < height_; ++row) {
        if (column.is_open(row)) {
            if (must_cover_) return INFINITE;
            waste += 2;
        }
        waste += column.has_stone(row);
    }
    return waste;
}

inline GroupSearch::BestGroups GroupSearch::best_groups(int width) const {
    int lowest = INFINITE;
    GroupCount count = 0;
    auto add = [](int& lowest_waste, GroupCount& its_count, int waste, GroupCount added_count) {
        if (waste == INFINITE || waste > lowest_waste) return;
        its_count = waste < lowest_waste ? added_count : add_counts(its_count, added_count);
        lowest_waste = waste;
    };
    CountedColumns const& columns = columns_after(width);
    #pragma omp parallel if(columns.size() > MANY_COLUMNS)
    {
        int lowest_of_thread = INFINITE;
        GroupCount count_of_thread = 0;
        #pragma omp for schedule(static) nowait
        for (size_t i = 0; i < columns.size(); ++i)
            add(lowest_of_thread, count_of_thread, waste_at_edge(ChainColumn(columns[i].column)), columns[i].count);
        #pragma omp critical
        add(lowest, count, lowest_of_thread, count_of_thread);
    }
    // Lemma 1 in README.md
    int const liberties = lowest == INFINITE ? -1 : (2 * height_ * width + 2 - lowest) / 3;
    // Columns can be left that are only useful for wider boards
    if (liberties < limits_.wanted_liberties(width)) return BestGroups{-1, 0};
    return BestGroups{liberties, count};
}

inline int GroupSearch::earlier_width_with_same_columns() {
    // These stay sorted, because the waste is in the highest bits
    PackedColumns fronts(columns_.size());
    int const added_waste = limits_.reference_waste(3 * height_) - limits_.reference_waste(width_);
    #pragma omp parallel for schedule(static) if(fronts.size() > MANY_COLUMNS)
    for (size_t i = 0; i < fronts.size(); ++i) fronts[i] = ChainColumn::with_added_waste(columns_[i].column, added_waste);
    // The limits repeat every 3 board columns
    size_t const PERIOD = 3;
    bool const is_same = last_fronts_.size() == PERIOD && last_fronts_[0] == fronts;
    if (last_fronts_.size() == PERIOD) last_fronts_.erase(last_fronts_.begin());
    last_fronts_.push_back(std::move(fronts));
    return is_same ? width_ - static_cast<int>(PERIOD) : 0;
}

inline LongList<ColumnSteps::Next> GroupSearch::steps_between(PackedColumns const& before, PackedColumns const& after, int row) const {
    if (after.size() >= ColumnSteps::NO_COLUMN) throw std::overflow_error("Too many columns");
    // The search only keeps columns that are within the limits, so others are not in "after".
    // The limits don't matter here: what can still be added to a column and how much that
    // wastes only depends on the column itself
    auto place = [&](ChainColumn const& column) {
        ChainColumn::Packed const packed = row == height_ - 1 ? lowest_version(column.pack()) : column.pack();
        auto const found = std::lower_bound(after.begin(), after.end(), packed);
        return found != after.end() && *found == packed ? static_cast<uint32_t>(found - after.begin()) : uint32_t{ColumnSteps::NO_COLUMN};
    };
    LongList<ColumnSteps::Next> steps(before.size());
    #pragma omp parallel for schedule(static) if(before.size() > MANY_COLUMNS)
    for (size_t i = 0; i < before.size(); ++i) {
        ChainColumn const column(before[i]);
        ChainColumn with_empty(column), with_stone(column);
        steps[i][0] = with_empty.add_empty(height_, row, must_cover_) ? place(with_empty) : uint32_t{ColumnSteps::NO_COLUMN};
        steps[i][1] = ColumnSteps::NO_COLUMN;
        if (column.is_finished()) continue;
        with_stone.add_stone(height_, row);
        steps[i][1] = place(with_stone);
    }
    return steps;
}

inline ColumnSteps GroupSearch::add_repeating_board_columns(std::function<void()> const& after_board_column) {
    auto without_counts = [&]() {
        PackedColumns packed(columns_.size());
        for (size_t i = 0; i < packed.size(); ++i) packed[i] = columns_[i].column;
        return packed;
    };
    ColumnSteps steps;
    steps.height = height_;
    steps.width = width_;
    for (CountedColumn const& counted: columns_) steps.counts.push_back(counted.count);
    PackedColumns before = without_counts(), repeated = before;
    for (auto& is_best: steps.is_best) {
        int const lowest_waste = waste_of_liberties(height_, width_, best_groups(width_).liberties);
        for (ChainColumn::Packed packed: before) is_best.push_back(waste_at_edge(ChainColumn(packed)) == lowest_waste);
        ColumnsByRow before_points(omp_get_max_threads(), std::vector<PackedColumns>(height_));
        add_board_column(&before_points);
        for (int row = 0; row < height_; ++row) {
            PackedColumns after;
            if (row == height_ - 1) after = without_counts();
            else {
                std::vector<PackedColumns> parts;
                for (auto& by_row: before_points) parts.push_back(std::move(by_row[row + 1]));
                after = sorted_together(parts, [](ChainColumn::Packed packed) { return packed; },
                                        [](ChainColumn::Packed a, ChainColumn::Packed b) { return a == b; });
            }
            steps.next.push_back(steps_between(before, after, row));
            before.swap(after);
        }
        after_board_column();
    }
    int const added_waste = limits_.reference_waste(width_) - limits_.reference_waste(steps.width);
    for (ChainColumn::Packed& packed: repeated) packed = ChainColumn::with_added_waste(packed, added_waste);
    if (before != repeated) throw std::logic_error("The columns do not repeat");
    return steps;
}

/* ========================================================================= */

template <class Random>
Stones GroupSearch::random_best_group(int width, Random& random) const {
    // Something to choose from, and how many groups it stands for
    struct Choice { ChainColumn column; GroupCount count; };
    auto choose = [&](std::vector<Choice> const& choices) {
        GroupCount total = 0;
        for (auto const& choice: choices) total = add_counts(total, choice.count);
        if (!total) throw std::logic_error("There is no group to choose from");
        // The remainder of 128 random bits: the chances are only equal up to a part in
        // 2 to the power 128 divided by total
        GroupCount number = (static_cast<GroupCount>(random()) << 64 | random()) % total;
        for (auto const& choice: choices) {
            if (number < choice.count) return choice.column;
            number -= choice.count;
        }
        throw std::logic_error("Counting is wrong");
    };
    // Calls f(column, count) for this column and its upside down version if that is
    // different. Each has half of the groups then
    auto both_versions = [&](CountedColumn const& counted, std::function<void(ChainColumn const&, GroupCount)> const& f) {
        ChainColumn const column(counted.column), upside_down = column.upside_down(height_);
        bool const is_symmetric = upside_down.pack() == counted.column;
        GroupCount const count = is_symmetric ? counted.count : counted.count / 2;
        f(column, count);
        if (!is_symmetric) f(upside_down, count);
    };

    int const lowest_waste = waste_of_liberties(height_, width, best_groups(width).liberties);
    std::vector<Choice> choices;
    for (auto const& counted: columns_after(width))
        both_versions(counted, [&](ChainColumn const& column, GroupCount count) {
            if (waste_at_edge(column) == lowest_waste) choices.push_back(Choice{column, count});
        });
    ChainColumn column = choose(choices);
    Stones stones(width);
    for (int x = width - 1; x >= 0; --x) {
        for (int row = 0; row < height_; ++row)
            if (column.has_stone(row)) stones[x] |= static_cast<Rows>(1) << row;
        // Which columns become this one if these stones are added?
        ChainColumn::Packed const wanted = column.pack();
        choices.clear();
        for (auto const& counted: earlier_columns_[x])
            both_versions(counted, [&](ChainColumn const& earlier, GroupCount count) {
                ChainColumn result(earlier);
                for (int row = 0; row < height_; ++row) {
                    if (!is_stone(stones, x, row)) {
                        if (!result.add_empty(height_, row, must_cover_)) return;
                    } else {
                        if (result.is_finished()) return;
                        result.add_stone(height_, row);
                    }
                }
                if (result.pack() == wanted) choices.push_back(Choice{earlier, count});
            });
        column = choose(choices);
    }
    return stones;
}

#endif /* GROUP_SEARCH_HPP */
