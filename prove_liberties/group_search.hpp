// Finds the highest number of liberties of all groups on a board, how many groups
// have that many, and a random one of these. The section "Counting the best groups" in
// README.md explains the method.

#ifndef GROUP_SEARCH_HPP
#define GROUP_SEARCH_HPP

#include <algorithm>
#include <climits>
#include <cstddef>
#include <cstdint>
#include <functional>
#include <random>
#include <stdexcept>
#include <string>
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

    void add_board_column();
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

    CountedColumns const& columns_after(int width) const {
        return width == width_ ? columns_ : earlier_columns_.at(width);
    }
    ChainColumn::Packed lowest_version(ChainColumn::Packed packed) const {
        return std::min(packed, ChainColumn(packed).upside_down(height_).pack());
    }
    // Adding the points of some rows does not change the stones of the front in the other
    // rows, nor the open points below these rows. So columns that differ there stay
    // different until these points are added. That allows to divide the columns into
    // portions, where equal results can only be found in the same portion. One thread adds
    // all these points to the columns of a portion, without waiting for other threads.
    // This is the number of the portion of a column for the rows from first_row up to, but
    // not including, end_row
    size_t portion_of(ChainColumn::Packed packed, int first_row, int end_row, size_t nr_portions) const;
    static size_t nr_portions_for(size_t nr_columns);
    // Up to which row points are added to portions, from this row on
    int end_row_for(int first_row, size_t nr_columns) const;
    // Calls f(column) for each result of adding a point in this row that can still become
    // a wanted group
    template <class Function>
    void add_point(ChainColumn const& column, int row, Function const& f) const;
    template <class Function>
    void add_point_in_last_row(ChainColumn const& column, Function const& f) const;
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
    std::vector<LongList<ChainColumn::Packed>> last_fronts_;
};

template <class Function>
void GroupSearch::add_point(ChainColumn const& column, int row, Function const& f) const {
    if (row == height_ - 1) return add_point_in_last_row(column, f);
    // Most results are dropped. So first look up the limits and calculate the waste, and
    // only make a new column if that is needed
    PatternNumbers const& numbers = limits_.numbers();
    size_t below = 0;
    for (int i = height_ - 1; i > row; --i) below = numbers.add(height_ - i, column.point(i), below);
    // The rows above the new point. A stone makes an open point above it a liberty
    size_t known = 0, known_above_stone = 0;
    if (row) {
        for (int i = 0; i < row - 1; ++i) known = numbers.add(i + 1, column.point(i), known);
        known_above_stone = numbers.add(row, column.is_open(row - 1) ? FrontPoint::LIBERTY : column.point(row - 1), known);
        known = numbers.add(row, column.point(row - 1), known);
    }
    bool const left_stone = column.has_stone(row), above_stone = row > 0 && column.has_stone(row - 1);
    // What is compared with the limits
    int const waste_and_chains = column.waste() + column.nr_chains(height_) - 1;

    // An empty point does not change the number of chains
    FrontPoint const empty_point = left_stone || above_stone ? FrontPoint::LIBERTY : FrontPoint::OPEN;
    int const waste_of_empty = 2 * column.is_open(row) + (left_stone && above_stone);
    if (!(must_cover_ && column.is_open(row)) &&
        waste_and_chains + waste_of_empty <= limits_.limit(width_, row, numbers.add(row + 1, empty_point, known), below, false)) {
        ChainColumn with_empty(column);
        if (with_empty.add_empty(height_, row, must_cover_)) f(with_empty);
    }

    if (column.is_finished()) return;
    bool const is_joined = left_stone && column.has_stone(row + 1);
    int const limit = limits_.limit(width_, row, numbers.add(row + 1, FrontPoint::STONE, known_above_stone), below, is_joined);
    // Without the waste of a loop. The stone can make 1 chain less
    int const waste_of_stone = (row == 0) + (column.point(row) == FrontPoint::LIBERTY) +
        (row > 0 && column.point(row - 1) == FrontPoint::LIBERTY);
    if (waste_and_chains + waste_of_stone - 1 > limit) return;
    ChainColumn with_stone(column);
    with_stone.add_stone(height_, row);
    if (with_stone.waste() + with_stone.nr_chains(height_) - 1 <= limit) f(with_stone);
}

template <class Function>
void GroupSearch::add_point_in_last_row(ChainColumn const& column, Function const& f) const {
    int const row = height_ - 1;
    auto use_if_wanted = [&](ChainColumn const& result) {
        size_t number = 0;
        for (int i = 0; i < height_; ++i) number = limits_.numbers().add(i + 1, result.point(i), number);
        if (result.waste() + result.nr_chains(height_) - 1 <= limits_.limit_after_last_row(width_, number)) f(result);
    };
    ChainColumn with_empty(column);
    if (with_empty.add_empty(height_, row, must_cover_)) use_if_wanted(with_empty);
    if (column.is_finished()) return;
    ChainColumn with_stone(column);
    with_stone.add_stone(height_, row);
    use_if_wanted(with_stone);
}

inline size_t GroupSearch::portion_of(ChainColumn::Packed packed, int first_row, int end_row, size_t nr_portions) const {
    typedef ChainColumn::Packed Packed;
    Packed const all_rows = ~static_cast<Packed>(0) >> (sizeof(Packed) * CHAR_BIT - 4 * height_);
    Packed const above = (static_cast<Packed>(1) << 4 * first_row) - 1;
    Packed const below = all_rows & ~((static_cast<Packed>(1) << 4 * end_row) - 1);
    Packed const key = (ChainColumn::stones(packed) & (above | below)) | (ChainColumn::open_points(packed) & below) << 1;
    // Mix the bits
    uint64_t hash = static_cast<uint64_t>(key) * UINT64_C(0x9E3779B97F4A7C15) ^
        static_cast<uint64_t>(key >> 64) * UINT64_C(0xC2B2AE3D27D4EB4F);
    hash = (hash ^ hash >> 32) * UINT64_C(0x9E3779B97F4A7C15);
    return (hash >> 32) * nr_portions >> 32;
}

inline size_t GroupSearch::nr_portions_for(size_t nr_columns) {
    // Many more portions than threads, because some take more time than others
    size_t const PORTIONS_PER_THREAD = 64, LEAST_COLUMNS = 200;
    return std::max<size_t>(1, std::min(PORTIONS_PER_THREAD * omp_get_max_threads(), nr_columns / LEAST_COLUMNS));
}

inline int GroupSearch::end_row_for(int first_row, size_t nr_columns) const {
    // With more rows more columns have to be in the same portion. For few columns that
    // can be nearly all of them
    int const MOST_ROWS = 7;
    size_t const FEW_COLUMNS_PER_THREAD = 1600, nr_threads = omp_get_max_threads();
    if (nr_threads > 1 && nr_columns < FEW_COLUMNS_PER_THREAD * nr_threads) return first_row + 1;
    // Divide the rows that are left equally
    int const nr_rows = height_ - first_row, nr_times = (nr_rows + MOST_ROWS - 1) / MOST_ROWS;
    return first_row + (nr_rows + nr_times - 1) / nr_times;
}

inline void GroupSearch::add_board_column() {
    if (remembers_columns_) earlier_columns_.push_back(columns_);
    size_t const nr_threads = omp_get_max_threads();
    // Index is the thread that made the columns, then the portion
    typedef std::vector<std::vector<std::vector<CountedColumn>>> Portions;
    auto empty_portions = [&](size_t nr_portions) {
        return Portions(nr_threads, std::vector<std::vector<CountedColumn>>(nr_portions));
    };
    size_t nr_portions = nr_portions_for(columns_.size());
    int first_row = 0, end_row = end_row_for(0, columns_.size());
    Portions portions = empty_portions(nr_portions);
    #pragma omp parallel for schedule(static) if(nr_portions > 1)
    for (size_t i = 0; i < columns_.size(); ++i)
        portions[omp_get_thread_num()][portion_of(columns_[i].column, first_row, end_row, nr_portions)].push_back(columns_[i]);

    std::vector<CountedColumns> complete(nr_threads);
    while (first_row < height_) {
        size_t nr_columns = 0;
        for (auto const& by_thread: portions)
            for (auto const& portion: by_thread) nr_columns += portion.size();
        bool const is_last = end_row == height_;
        // The number of columns after these rows is not known yet, but it is about the same
        size_t const nr_next_portions = is_last ? 0 : nr_portions_for(nr_columns);
        int const next_end_row = is_last ? height_ : end_row_for(end_row, nr_columns);
        Portions next_portions = empty_portions(nr_next_portions);
        #pragma omp parallel if(nr_portions > 1)
        {
            size_t const thread = omp_get_thread_num();
            std::vector<CountedColumn> columns, results;
            #pragma omp for schedule(dynamic, 1)
            for (size_t i = 0; i < nr_portions; ++i) {
                columns.clear();
                for (auto& by_thread: portions) {
                    columns.insert(columns.end(), by_thread[i].begin(), by_thread[i].end());
                    std::vector<CountedColumn>().swap(by_thread[i]);
                }
                for (int row = first_row; row < end_row; ++row) {
                    results.clear();
                    for (CountedColumn const& counted: columns)
                        add_point(ChainColumn(counted.column), row, [&](ChainColumn const& column) {
                            ChainColumn::Packed const packed = column.pack();
                            results.push_back(CountedColumn{row == height_ - 1 ? lowest_version(packed) : packed, counted.count});
                        });
                    std::sort(results.begin(), results.end());
                    results.resize(join_equal(results.data(), results.data() + results.size(), add_if_equal) - results.data());
                    columns.swap(results);
                }
                if (is_last) complete[thread].insert(complete[thread].end(), columns.begin(), columns.end());
                else
                    for (CountedColumn const& counted: columns)
                        next_portions[thread][portion_of(counted.column, end_row, next_end_row, nr_next_portions)].push_back(counted);
            }
        }
        portions.swap(next_portions);
        nr_portions = nr_next_portions;
        first_row = end_row;
        end_row = next_end_row;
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
    LongList<ChainColumn::Packed> fronts(columns_.size());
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
