// Puts many left parts against many right parts. See "Matching" in README.md

#ifndef PART_MATCHER_HPP
#define PART_MATCHER_HPP

#include <algorithm>
#include <cstdint>
#include <stdexcept>
#include <utility>
#include <vector>

#include <omp.h>
#include <parallel/algorithm>

#include "board_rules.hpp"
#include "look_ahead.hpp"
#include "packed_columns.hpp"

// Columns ordered by their rows from the top. A node has all columns that are the
// same in the upper rows
class RowTree {
  public:
    struct WasteAndChains {
        int8_t waste, nr_chains;
    };

    template <class Packed>
    RowTree(ColumnFormat<Packed> const& format, std::vector<Packed> const& columns, bool turns_upside_down);

    bool is_empty() const { return columns_.empty(); }
    // The node with the same upper rows and this one in the next row: LIBERTY, OPEN
    // or STONE. -1 if there is none. The one for all columns is 0. After the last
    // row it is a number for begin_columns()
    int64_t child(uint32_t node, int next_point) const {
        Node const& n = nodes_[node];
        if (!(n.has_child >> next_point & 1)) return -1;
        return static_cast<int64_t>(n.first_child) + count_rows(n.has_child & ((1U << next_point) - 1));
    }
    // The lowest of all its columns
    WasteAndChains lowest(uint32_t node) const { return nodes_[node].lowest; }
    // Columns with the same front, the lowest waste first
    WasteAndChains const* begin_columns(uint32_t front) const { return columns_.data() + begin_[front]; }
    WasteAndChains const* end_columns(uint32_t front) const { return columns_.data() + begin_[front + 1]; }

  private:
    // Number is an unsigned integer that is big enough for 3 to the power of the height
    template <class Number, class Packed>
    void add_columns(ColumnFormat<Packed> const& format, std::vector<Packed> const& columns, bool turns_upside_down);

    struct Node {
        // The children follow each other
        uint32_t first_child;
        WasteAndChains lowest;
        // Bit per possible next point
        uint8_t has_child;
    };
    std::vector<Node> nodes_;
    std::vector<uint32_t> begin_;
    std::vector<WasteAndChains> columns_;
};

template <class Packed>
RowTree::RowTree(ColumnFormat<Packed> const& format, std::vector<Packed> const& columns, bool turns_upside_down) {
    if (format.height() <= 40)
        add_columns<uint64_t>(format, columns, turns_upside_down);
    else if (format.height() <= 80)
        add_columns<unsigned __int128>(format, columns, turns_upside_down);
    else
        throw std::out_of_range("Too many rows for a base 3 number");
}

template <class Number, class Packed>
void RowTree::add_columns(ColumnFormat<Packed> const& format, std::vector<Packed> const& columns, bool turns_upside_down) {
    int const height = format.height();
    size_t const nr_columns = columns.size();
    if (nr_columns >= UINT32_MAX) throw std::length_error("Too many columns to match at once");
    // Base 3 number of the rows, the top row is the highest digit
    std::vector<std::pair<Number, WasteAndChains>> sorted(nr_columns);
    #pragma omp parallel for schedule(static)
    for (size_t i = 0; i < nr_columns; ++i) {
        Column column = format.unpack(columns[i]);
        if (turns_upside_down) {
            column.stones = upside_down_rows(column.stones, height);
            column.open   = upside_down_rows(column.open,   height);
        }
        Number rows = 0;
        for (int row = 0; row < height; ++row)
            rows = rows * 3 + (column.stones >> row & 1 ? STONE : column.open >> row & 1 ? OPEN : LIBERTY);
        sorted[i] = { rows, WasteAndChains{static_cast<int8_t>(column.waste), static_cast<int8_t>(column.nr_chains)} };
    }
    typedef std::pair<Number, WasteAndChains> Sorted;
    __gnu_parallel::sort(sorted.begin(), sorted.end(), [](Sorted const& a, Sorted const& b) {
        return a.first != b.first ? a.first < b.first : a.second.waste < b.second.waste;
    }, __gnu_parallel::balanced_quicksort_tag());

    // Where the columns begin of each node for the current number of rows
    std::vector<uint32_t> begin{0, static_cast<uint32_t>(nr_columns)}, next_begin;
    Number power = 1;
    for (int row = 1; row < height; ++row) power *= 3;
    for (int row = 0; row < height; ++row, power /= 3) {
        next_begin.clear();
        size_t const nr_nodes = begin.size() - 1;
        // The children of the last row are only numbers for begin_
        size_t const first_child = row == height - 1 ? 0 : nodes_.size() + nr_nodes;
        if (first_child + 3 * nr_nodes >= UINT32_MAX) throw std::length_error("Too many columns to match at once");
        for (size_t i = 0; i < nr_nodes; ++i) {
            Node node{static_cast<uint32_t>(first_child + next_begin.size()), WasteAndChains{INT8_MAX, INT8_MAX}, 0};
            int previous = -1;
            for (uint32_t j = begin[i]; j < begin[i+1]; ++j) {
                int const next_point = static_cast<int>(sorted[j].first / power % 3);
                if (next_point != previous) {
                    previous = next_point;
                    node.has_child |= 1 << next_point;
                    next_begin.push_back(j);
                }
                node.lowest.waste     = std::min(node.lowest.waste,     sorted[j].second.waste);
                node.lowest.nr_chains = std::min(node.lowest.nr_chains, sorted[j].second.nr_chains);
            }
            nodes_.push_back(node);
        }
        next_begin.push_back(nr_columns);
        begin.swap(next_begin);
    }
    nodes_.shrink_to_fit();
    begin_ = std::vector<uint32_t>(begin.begin(), begin.end());
    columns_.reserve(nr_columns);
    for (auto const& column: sorted) columns_.push_back(column.second);
}

/* ========================================================================= */

// Finds the lowest total waste of any left part with any right part, if that is
// at most the budget
class PartMatcher {
  public:
    PartMatcher(int height, RowTree const& left, RowTree const& right, int budget) :
        height_{height}, budget_{budget}, left_(left), right_(right) {}
    // INFINITE if nothing is within the budget
    int find_lowest_waste() {
        if (left_.is_empty() || right_.is_empty()) return INFINITE;
        by_thread_.assign(omp_get_max_threads(), LowestWaste());
        #pragma omp parallel
        #pragma omp single
        match(0, 0, 0, 0, 0, false);
        int lowest = INFINITE;
        for (auto const& found: by_thread_) lowest = std::min(lowest, found.waste);
        return lowest;
    }

  private:
    struct LowestWaste {
        int waste = INFINITE;
        // Threads that write to the same cache line would slow each other down
        char cache_line[60];
    };
    // cost: of the rows above this one. nr_stretches: series of rows there where
    // both parts have a stone. in_stretch: the row above is in one
    void match(uint32_t left, uint32_t right, int row, int cost, int nr_stretches, bool in_stretch);

    int const height_, budget_;
    RowTree const& left_;
    RowTree const& right_;
    std::vector<LowestWaste> by_thread_;
};

inline void PartMatcher::match(uint32_t left, uint32_t right, int row, int cost, int nr_stretches, bool in_stretch) {
    // Rows where every pair of nodes is a task
    int const NR_TASK_ROWS = 5;
    for (int left_point: { LIBERTY, OPEN, STONE }) {
        int64_t const next_left = left_.child(left, left_point);
        if (next_left < 0) continue;
        for (int right_point: { LIBERTY, OPEN, STONE }) {
            int64_t const next_right = right_.child(right, right_point);
            if (next_right < 0) continue;
            bool const is_contact = left_point == STONE && right_point == STONE;
            int next_cost = cost;
            if (is_contact)                next_cost += 2 * in_stretch;
            else if (left_point == STONE)  next_cost += right_point == LIBERTY;
            else if (right_point == STONE) next_cost += left_point == LIBERTY;
            else                           next_cost += 2 * ((left_point == OPEN) + (right_point == OPEN));
            int const next_stretches = nr_stretches + (is_contact && !in_stretch);
            if (row == height_ - 1) {
                for (auto a = left_.begin_columns(next_left); a != left_.end_columns(next_left); ++a)
                    for (auto b = right_.begin_columns(next_right); b != right_.end_columns(next_right); ++b) {
                        if (a->waste + b->waste + next_cost > budget_) break;
                        // The other stretches make loops
                        int const nr_loops = next_stretches - (a->nr_chains + b->nr_chains - 1);
                        int const waste = a->waste + b->waste + next_cost + 2 * nr_loops;
                        if (nr_loops < 0 || waste > budget_) continue;
                        int& lowest = by_thread_[omp_get_thread_num()].waste;
                        lowest = std::min(lowest, waste);
                    }
                continue;
            }
            auto const lowest_left = left_.lowest(next_left), lowest_right = right_.lowest(next_right);
            if (next_cost + lowest_left.waste + lowest_right.waste > budget_) continue;
            int const nr_rows = height_ - 1 - row, most_more = is_contact ? nr_rows / 2 : (nr_rows + 1) / 2;
            if (next_stretches + most_more < lowest_left.nr_chains + lowest_right.nr_chains - 1) continue;
            if (row < NR_TASK_ROWS) {
                #pragma omp task
                match(next_left, next_right, row + 1, next_cost, next_stretches, is_contact);
            } else
                match(next_left, next_right, row + 1, next_cost, next_stretches, is_contact);
        }
    }
}

#endif /* PART_MATCHER_HPP */
