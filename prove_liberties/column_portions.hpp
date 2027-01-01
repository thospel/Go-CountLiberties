// Divides columns over the threads, in such a way that a thread can add points to its
// columns without waiting for other threads. See "Dividing the work over the threads"
// in README.md

#ifndef COLUMN_PORTIONS_HPP
#define COLUMN_PORTIONS_HPP

#include <algorithm>
#include <cstddef>
#include <cstdint>
#include <vector>

#include <omp.h>
#include <parallel/algorithm>

#include "board_rules.hpp"
#include "packed_columns.hpp"
#include "parallel_lists.hpp"

// Adding points in some rows only changes the front in these rows and in the row above
// them. These are the window. The stones and open points in the other rows are the
// surroundings. Columns with different surroundings stay different. So columns with the
// same surroundings are put in the same portion, and equal columns can only be made in
// the same portion
template <class Packed>
class ColumnPortions {
  public:
    typedef LongList<Packed> PackedColumns;

    // Divides the columns for adding the points in the rows from first_row until end_row.
    // Each portion is sorted by surroundings. The list of columns becomes empty
    ColumnPortions(ColumnFormat<Packed> const& format, PackedColumns& columns, int first_row, int end_row) :
        surroundings_{bits_of_surroundings(format, first_row, end_row)}
    {
        size_t const nr_columns = columns.size();
        __gnu_parallel::sort(columns.begin(), columns.end(), order());
        // Columns with the same surroundings stay together
        size_t const nr_portions = nr_portions_for(nr_columns);
        std::vector<size_t> begins(1, 0);
        for (size_t i = 1; i <= nr_portions; ++i) {
            size_t begin = std::max(begins.back(), i * nr_columns / nr_portions);
            while (begin > 0 && begin < nr_columns && have_same_surroundings(columns[begin-1], columns[begin])) ++begin;
            begins.push_back(begin);
        }
        portions_.resize(nr_portions);
        #pragma omp parallel for schedule(dynamic, 1)
        for (size_t i = 0; i < nr_portions; ++i)
            portions_[i].assign(columns.begin() + begins[i], columns.begin() + begins[i+1]);
        PackedColumns().swap(columns);
    }
    size_t size() const { return portions_.size(); }
    PackedColumns& operator[](size_t i) { return portions_[i]; }

    // The columns of the portions from begin until end in one sorted list. These portions
    // become empty
    PackedColumns take_sorted(size_t begin, size_t end) {
        std::vector<PackedColumns> taken(end - begin);
        for (size_t i = begin; i < end; ++i) taken[i - begin].swap(portions_[i]);
        PackedColumns columns = joined(taken);
        __gnu_parallel::sort(columns.begin(), columns.end());
        return columns;
    }

    bool have_same_surroundings(Packed a, Packed b) const { return !((a ^ b) & surroundings_); }
    // Columns with the same surroundings are next to each other, from low to high
    void sort_by_surroundings(PackedColumns& columns) const { std::sort(columns.begin(), columns.end(), order()); }

  private:
    struct Order {
        Packed surroundings;
        bool operator()(Packed a, Packed b) const {
            Packed const surroundings_a = a & surroundings, surroundings_b = b & surroundings;
            return surroundings_a != surroundings_b ? surroundings_a < surroundings_b : a < b;
        }
    };
    Order order() const { return Order{surroundings_}; }
    static Packed bits_of_surroundings(ColumnFormat<Packed> const& format, int first_row, int end_row) {
        Rows const until_end = (static_cast<Rows>(1) << end_row) - 1;
        Rows const above_window = (static_cast<Rows>(1) << std::max(first_row - 1, 0)) - 1;
        Rows const other_rows = format.all_rows() & ~(until_end & ~above_window);
        return static_cast<Packed>(other_rows) << format.stones_shift() |
               static_cast<Packed>(other_rows) << format.open_shift();
    }
    static size_t nr_portions_for(size_t nr_columns) {
        // Many more portions than threads, because some take more time than others
        size_t const MOST_PORTIONS = 256, LEAST_COLUMNS = 100;
        return std::max<size_t>(std::min(MOST_PORTIONS, nr_columns / LEAST_COLUMNS), 1);
    }

    Packed const surroundings_;
    std::vector<PackedColumns> portions_;
};

#endif /* COLUMN_PORTIONS_HPP */
