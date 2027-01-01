// Finds columns that are not needed, because another column can do everything they
// can. See "Covered columns" in README.md

#ifndef COVERED_COLUMNS_HPP
#define COVERED_COLUMNS_HPP

#include <algorithm>
#include <climits>
#include <cstdint>
#include <cstring>
#include <stdexcept>
#include <vector>

#include <endian.h>
#include <omp.h>

#include "board_rules.hpp"
#include "packed_columns.hpp"

template <class Packed>
class CoveredColumns {
  public:
    typedef LongList<Packed> PackedColumns;

    explicit CoveredColumns(ColumnFormat<Packed> const& format) : format_{&format} {}

    // For sorted columns: which of them are covered by another one. That means that every
    // group that can be made with a column is also possible with the other one, with at
    // most the same waste. The newest point of all columns is in this row. After the last
    // row the upside down versions of the columns are also used. Only columns are
    // judged with stones that are_judged(stones) accepts
    template <class AreJudged>
    std::vector<char> find(PackedColumns const& columns, int row, AreJudged const& are_judged) const;
    void erase(PackedColumns& columns, int row) const;

  private:
    // The columns with the same stones, and the best that any of them has
    struct SameStones {
        Rows stones;
        uint32_t begin, end;
        int most_liberties, least_chains;
        // What is needed to cover any of them
        int least_liberties, most_chains;
    };
    // Compares the number of liberties of columns with the same number of points.
    // This is 3 times that number, plus a constant, and plus 1 if the newest point is a
    // stone that is not in the bottom row. That 1 doesn't matter: a column that covers
    // another one also has a stone there if the other one has. If only the covering one has
    // it, the comparison can be 1 too low, but the numbers themselves differ by multiples of 3
    static int liberties(Column const& column) {
        return 2 * column.nr_chains - count_rows(column.stones) - 2 * count_rows(column.open) - column.waste;
    }
    LongList<SameStones> find_same_stones(PackedColumns const& columns) const;
    // How many times series of stones of g grow together in f, which has the same stones
    // and perhaps more. The newest point is in this row, and the series end below it
    static int nr_joins(Rows f, Rows g, int row);
    // Rows where both columns must have the same stones
    Rows equal_rows(int row) const {
        int const last_row = format_->height() - 1;
        Rows rows = 1 | static_cast<Rows>(1) << last_row;
        // The next point is in the bottom row
        if (row == last_row - 1) rows |= static_cast<Rows>(1) << row;
        return rows;
    }

    ColumnFormat<Packed> const* format_;
};

template <class Packed>
inline int CoveredColumns<Packed>::nr_joins(Rows f, Rows g, int row) {
    Rows const known_rows = (static_cast<Rows>(2) << row) - 1;
    int nr_joins = 0;
    for (Rows rows: { known_rows, ~known_rows }) {
        nr_joins += count_runs(g & rows);
        for (Rows to_do = f & rows; to_do;) {
            Rows const rest = to_do & (to_do + (to_do & -to_do));
            nr_joins -= (to_do & ~rest & g) != 0;
            to_do = rest;
        }
    }
    return nr_joins;
}

template <class Packed>
auto CoveredColumns<Packed>::find_same_stones(PackedColumns const& columns) const -> LongList<SameStones> {
    size_t const nr_columns = columns.size();
    if (nr_columns > UINT32_MAX) throw std::length_error("Too many columns to compare at once");
    std::vector<LongList<SameStones>> found(omp_get_max_threads());
    #pragma omp parallel num_threads(static_cast<int>(found.size()))
    {
        size_t const thread = omp_get_thread_num(), nr_threads = omp_get_num_threads();
        auto first_from = [&](size_t i) {
            while (i && i < nr_columns && format_->stones(columns[i]) == format_->stones(columns[i-1])) ++i;
            return i;
        };
        size_t const end = first_from(nr_columns * (thread + 1) / nr_threads);
        for (size_t i = first_from(nr_columns * thread / nr_threads); i < end;) {
            SameStones same{format_->stones(columns[i]), static_cast<uint32_t>(i), 0, INT_MIN, INT_MAX, INT_MAX, INT_MIN};
            for (; i < nr_columns && format_->stones(columns[i]) == same.stones; ++i) {
                Column const column = format_->unpack(columns[i]);
                same.most_liberties  = std::max(same.most_liberties,  liberties(column));
                same.least_liberties = std::min(same.least_liberties, liberties(column));
                same.least_chains    = std::min(same.least_chains,    column.nr_chains);
                same.most_chains     = std::max(same.most_chains,     column.nr_chains);
            }
            same.end = i;
            found[thread].push_back(same);
        }
    }
    return joined(found);
}

template <class Packed>
template <class AreJudged>
std::vector<char> CoveredColumns<Packed>::find(PackedColumns const& columns, int row, AreJudged const& are_judged) const {
    std::vector<char> is_covered(columns.size(), 0);
    if (columns.empty()) return is_covered;
    int const height = format_->height();
    bool const is_complete = row == height - 1;
    LongList<SameStones> const same_stones = find_same_stones(columns);

    // Hash table with the place in same_stones, plus 1
    int bits = 1;
    while (static_cast<size_t>(1) << bits < 2 * same_stones.size()) ++bits;
    LongList<uint32_t> places(static_cast<size_t>(1) << bits);
    // Starting the threads takes longer than the work for few columns
    bool const has_many = same_stones.size() > 5000;
    #pragma omp parallel for schedule(static) if(has_many)
    for (size_t i = 0; i < places.size(); ++i) places[i] = 0;
    size_t const mask = places.size() - 1;
    auto hash = [&](Rows stones) { return static_cast<size_t>(stones * UINT64_C(0x9E3779B97F4A7C15) >> (64 - bits)); };
    #pragma omp parallel for schedule(static) if(has_many)
    for (size_t i = 0; i < same_stones.size(); ++i) {
        size_t place = hash(same_stones[i].stones);
        // Only stores the number if no other thread has taken this place
        while (!__sync_bool_compare_and_swap(&places[place], 0, i + 1)) place = (place + 1) & mask;
    }
    auto find_stones = [&](Rows stones) -> SameStones const* {
        for (size_t place = hash(stones); places[place]; place = (place + 1) & mask)
            if (same_stones[places[place]-1].stones == stones) return &same_stones[places[place]-1];
        return nullptr;
    };

    // What decides if a column covers another one, in separate lists of small numbers. So
    // the compiler can compare several columns at once. The lists end with a complete
    // block that matches nothing
    size_t const BLOCK_SIZE = 8;
    enum : int16_t { OPEN_AT_TOP = 1, OPEN_AT_BOTTOM = 2, IS_JOINED = 4 };
    auto open_at_edges = [&](Rows open_points) -> int16_t {
        return (open_points & 1 ? OPEN_AT_TOP : 0) | (open_points >> (height - 1) & 1 ? OPEN_AT_BOTTOM : 0);
    };
    // A column without chains covers no column, and is not covered
    int16_t const NO_CHAINS = INT16_MAX;
    size_t const nr_columns = columns.size();
    LongList<int16_t> nr_liberties(nr_columns + BLOCK_SIZE), nr_chains(nr_columns + BLOCK_SIZE), flags(nr_columns + BLOCK_SIZE);
    #pragma omp parallel for schedule(static)
    for (size_t i = 0; i < nr_columns; ++i) {
        Column const column = format_->unpack(columns[i]);
        nr_liberties[i] = liberties(column);
        nr_chains[i] = column.nr_chains ? column.nr_chains : NO_CHAINS;
        // It doesn't matter if the newest point is joined if there is only 1 chain
        flags[i] = open_at_edges(column.open) | (column.is_joined && column.nr_chains > 1 ? IS_JOINED : 0);
    }
    for (size_t i = nr_columns; i < nr_columns + BLOCK_SIZE; ++i) {
        nr_liberties[i] = INT16_MIN;
        nr_chains[i] = NO_CHAINS;
        flags[i] = 0;
    }

    struct Candidates {
        SameStones const* columns;
        bool are_upside_down, have_more_stones;
        int nr_joins;
    };
    #pragma omp parallel for schedule(dynamic, 64)
    for (size_t i = 0; i < same_stones.size(); ++i) {
        SameStones const& same = same_stones[i];
        if (!are_judged(same.stones)) continue;
        // With the same stones or 1 more
        Candidates candidates[2 * (sizeof(Rows) * CHAR_BIT + 1)];
        int nr_candidates = 0;
        auto add_if_found = [&](Rows stones, bool is_upside_down, bool have_more_stones) {
            SameStones const* const found = find_stones(stones);
            if (found && found->most_liberties >= same.least_liberties && found->least_chains <= same.most_chains)
                candidates[nr_candidates++] = Candidates{found, is_upside_down, have_more_stones,
                    nr_joins(is_upside_down ? upside_down_rows(stones, height) : stones, same.stones, row)};
        };
        auto add_candidates = [&](Rows stones, bool have_more_stones) {
            add_if_found(stones, false, have_more_stones);
            if (is_complete) add_if_found(upside_down_rows(stones, height), true, have_more_stones);
        };
        add_candidates(same.stones, false);
        for (Rows rows = format_->all_rows() & ~same.stones & ~equal_rows(row); rows; rows &= rows - 1)
            add_candidates(same.stones | (rows & -rows), true);

        for (uint32_t j = same.begin; j < same.end; ++j) {
            int16_t const liberties_j = nr_liberties[j], chains_j = nr_chains[j], joined_j = flags[j] & IS_JOINED;
            if (chains_j == NO_CHAINS) continue;
            auto is_covered_by = [&](Candidates const& candidate) {
                // Quickly skips many of them. 1 more stone joins at most 2 series,
                // and never helps if there are more chains
                if (candidate.columns->most_liberties < liberties_j ||
                    candidate.columns->least_chains > chains_j) return false;
                // Instead of turning all candidates upside down
                Rows const open_j = candidate.are_upside_down ? upside_down_rows(format_->open(columns[j]), height) : format_->open(columns[j]);
                int16_t const most_chains = std::max(chains_j - candidate.nr_joins, 1);
                // A column that is joined only covers joined ones
                int16_t const wanted_flags = open_at_edges(open_j) | joined_j;
                for (uint32_t begin = candidate.columns->begin, end = candidate.columns->end; begin < end; begin += BLOCK_SIZE) {
                    // First all conditions but the one about the open points. Each byte
                    // of "possible" is for one column
                    int16_t const* const block_liberties = &nr_liberties[begin];
                    int16_t const* const block_chains = &nr_chains[begin];
                    int16_t const* const block_flags = &flags[begin];
                    uint8_t is_possible[BLOCK_SIZE];
                    for (size_t i = 0; i < BLOCK_SIZE; ++i)
                        is_possible[i] = (block_liberties[i] >= liberties_j) & (block_chains[i] <= most_chains) &
                            ((block_flags[i] | joined_j) == wanted_flags);
                    uint64_t possible;
                    static_assert(sizeof(possible) == sizeof(is_possible), "A block must fit in the number");
                    memcpy(&possible, is_possible, sizeof(possible));
                    // The first column is in the lowest byte, on any computer
                    possible = le64toh(possible);
                    // The last block can have columns with other stones
                    if (end - begin < BLOCK_SIZE) possible &= (UINT64_C(1) << CHAR_BIT * (end - begin)) - 1;
                    for (; possible; possible &= possible - 1) {
                        uint32_t const k = begin + __builtin_ctzll(possible) / CHAR_BIT;
                        int const nr_more = nr_liberties[k] - liberties_j;
                        Rows const open_k = format_->open(columns[k]);
                        if (nr_more < 3 * count_rows(open_j & ~open_k) || k == j) continue;
                        // Of 2 that cover each other both stay. These have the same
                        // stones, and the other conditions are also true if they change
                        // places
                        bool const cover_each_other = !candidate.have_more_stones && !nr_more && !(open_k & ~open_j) &&
                            nr_chains[k] == chains_j && (flags[k] & IS_JOINED) == joined_j;
                        if (!cover_each_other) return true;
                    }
                }
                return false;
            };
            is_covered[j] = std::any_of(candidates, candidates + nr_candidates, is_covered_by);
        }
    }
    return is_covered;
}

template <class Packed>
void CoveredColumns<Packed>::erase(PackedColumns& columns, int row) const {
    std::vector<char> const is_covered = find(columns, row, [](Rows) { return true; });
    size_t const COLUMNS_PER_PART = 8192;
    std::vector<PackedColumns> kept((columns.size() + COLUMNS_PER_PART - 1) / COLUMNS_PER_PART);
    #pragma omp parallel for schedule(static) if(kept.size() > 2)
    for (size_t part = 0; part < kept.size(); ++part)
        for (size_t i = part * COLUMNS_PER_PART; i < std::min((part + 1) * COLUMNS_PER_PART, columns.size()); ++i)
            if (!is_covered[i]) kept[part].push_back(columns[i]);
    columns = joined(kept);
}

#endif /* COVERED_COLUMNS_HPP */
