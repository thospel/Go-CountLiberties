// Finds the highest number of liberties of all groups on a board, how many groups
// have that many, and a random one of these. The section "Counting the best groups" in
// README.md explains the method.

#ifndef GROUP_SEARCH_HPP
#define GROUP_SEARCH_HPP

#include <algorithm>
#include <cstddef>
#include <cstdint>
#include <functional>
#include <parallel/algorithm>
#include <random>
#include <stdexcept>
#include <string>
#include <vector>

#include <omp.h>

#include "board_rules.hpp"
#include "go_back.hpp"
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
        for (int row = 0; row < MOST_ROWS; ++row) points_[row] = packed >> 4 * row & 15;
    }
    // Equal for equal columns: the chains are numbered from the top row down
    Packed pack() const {
        uint8_t new_numbers[16] = { LIBERTY_POINT };
        new_numbers[OPEN_POINT] = OPEN_POINT;
        uint8_t nr_chains = 0;
        Packed packed = static_cast<Packed>(waste_) << WASTE_SHIFT | static_cast<Packed>(is_finished_) << FINISHED_SHIFT;
        for (int row = 0; row < MOST_ROWS; ++row) {
            uint8_t const point = points_[row];
            if (is_chain(point) && !new_numbers[point]) new_numbers[point] = ++nr_chains;
            packed |= static_cast<Packed>(new_numbers[point]) << 4 * row;
        }
        return packed;
    }
    // The packed column with another waste
    static Packed with_added_waste(Packed packed, int added_waste) {
        return packed + (static_cast<Packed>(added_waste) << WASTE_SHIFT);
    }

    int waste() const { return waste_; }
    // Is there a complete group that can't get more stones?
    bool is_finished() const { return is_finished_; }
    bool has_stone(int row) const { return is_chain(points_[row]); }
    bool is_open(int row) const { return points_[row] == OPEN_POINT; }
    FrontPoint point(int row) const { return is_open(row) ? FrontPoint::OPEN : has_stone(row) ? FrontPoint::STONE : FrontPoint::LIBERTY; }
    int nr_chains(int height) const {
        if (is_finished_) return 1;
        unsigned found = 0;
        for (int row = 0; row < height; ++row) if (has_stone(row)) found |= 1U << points_[row];
        return __builtin_popcount(found);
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
    typedef std::vector<CountedColumn> CountedColumns;

    static void add_equal_columns(CountedColumns& columns);
    CountedColumns const& columns_after(int width) const {
        return width == width_ ? columns_ : earlier_columns_.at(width);
    }
    ChainColumn::Packed lowest_version(ChainColumn::Packed packed) const {
        return std::min(packed, ChainColumn(packed).upside_down(height_).pack());
    }
    bool can_become_wanted(ChainColumn const& column, int row, bool is_joined) const;
    // Calls f(column) for each result of adding a point in this row
    template <class Function>
    void add_point(ChainColumn const& column, int row, Function const& f) const;
    // The waste of a board that ends after this column, or INFINITE if it can't
    int waste_at_edge(ChainColumn const& column) const;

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
    std::vector<std::vector<ChainColumn::Packed>> last_fronts_;
};

// Equal columns are merged and their counts are added
inline void GroupSearch::add_equal_columns(CountedColumns& columns) {
    __gnu_parallel::sort(columns.begin(), columns.end());
    size_t nr_different = 0;
    for (auto const& counted: columns) {
        if (nr_different && columns[nr_different - 1].column == counted.column)
            columns[nr_different - 1].count = add_counts(columns[nr_different - 1].count, counted.count);
        else
            columns[nr_different++] = counted;
    }
    columns.resize(nr_different);
}

inline bool GroupSearch::can_become_wanted(ChainColumn const& column, int row, bool is_joined) const {
    FrontPoint front[ChainColumn::MOST_ROWS];
    for (int i = 0; i < height_; ++i) front[i] = column.point(i);
    return column.waste() + column.nr_chains(height_) - 1 <= limits_.limit(width_, row, front, is_joined);
}

template <class Function>
void GroupSearch::add_point(ChainColumn const& column, int row, Function const& f) const {
    ChainColumn with_empty(column);
    if (with_empty.add_empty(height_, row, must_cover_) && can_become_wanted(with_empty, row, false)) f(with_empty);
    if (column.is_finished()) return;
    ChainColumn with_stone(column);
    with_stone.add_stone(height_, row);
    bool const is_joined = column.has_stone(row) && row + 1 < height_ && column.has_stone(row + 1);
    if (can_become_wanted(with_stone, row, is_joined)) f(with_stone);
}

inline void GroupSearch::add_board_column() {
    if (remembers_columns_) earlier_columns_.push_back(columns_);
    for (int row = 0; row < height_; ++row) {
        std::vector<CountedColumns> results(omp_get_max_threads());
        #pragma omp parallel
        {
            CountedColumns& result = results[omp_get_thread_num()];
            #pragma omp for schedule(dynamic, 256)
            for (size_t i = 0; i < columns_.size(); ++i)
                add_point(ChainColumn(columns_[i].column), row, [&](ChainColumn const& column) {
                    ChainColumn::Packed const packed = column.pack();
                    result.push_back(CountedColumn{row == height_ - 1 ? lowest_version(packed) : packed, columns_[i].count});
                });
        }
        columns_.clear();
        for (auto& result: results) {
            columns_.insert(columns_.end(), result.begin(), result.end());
            CountedColumns().swap(result);
        }
        add_equal_columns(columns_);
    }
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
    for (auto const& counted: columns_after(width)) {
        int const waste = waste_at_edge(ChainColumn(counted.column));
        if (waste == INFINITE || waste > lowest) continue;
        if (waste < lowest) count = 0;
        lowest = waste;
        count = add_counts(count, counted.count);
    }
    // Lemma 1 in README.md
    int const liberties = lowest == INFINITE ? -1 : (2 * height_ * width + 2 - lowest) / 3;
    // Columns can be left that are only useful for wider boards
    if (liberties < limits_.wanted_liberties(width)) return BestGroups{-1, 0};
    return BestGroups{liberties, count};
}

inline int GroupSearch::earlier_width_with_same_columns() {
    std::vector<ChainColumn::Packed> fronts;
    for (auto const& counted: columns_)
        fronts.push_back(ChainColumn::with_added_waste(counted.column, limits_.reference_waste(3 * height_) - limits_.reference_waste(width_)));
    std::sort(fronts.begin(), fronts.end());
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
