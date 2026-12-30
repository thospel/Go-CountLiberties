// The search for heights that are not a multiple of 3. See "Other heights" in
// README.md. The waste of a column is relative here: minus the number of complete
// board columns

#ifndef RELATIVE_PROVER_HPP
#define RELATIVE_PROVER_HPP

#include <algorithm>
#include <climits>
#include <cstdint>
#include <cstdio>
#include <map>
#include <memory>
#include <stdexcept>
#include <string>
#include <utility>
#include <vector>

#include <omp.h>
#include <parallel/algorithm>

#include "board_rules.hpp"
#include "contact_look_ahead.hpp"
#include "covered_columns.hpp"
#include "look_ahead.hpp"
#include "lowest_sum.hpp"
#include "most_drop.hpp"
#include "packed_columns.hpp"
#include "part_matcher.hpp"

// Packed is an unsigned integer that is big enough for a column
template <class Packed>
class RelativeProver {
  public:
    // finds_equal: look for groups with as many liberties as the formula
    // uses_less_memory: takes more time
    RelativeProver(int height, bool finds_equal, bool uses_less_memory, bool is_quiet, std::string const& list_directory);
    // False if some combination of columns beats the formula
    bool run();

    static int first_height() { return 7; }

  private:
    friend struct RelativeProverTest;
    typedef std::vector<Packed> PackedColumns;
    typedef ColumnList<Packed> List;

    // Two parts of a board are joined after adding this number of board columns to
    // the left one. The right parts are also made by looking ahead this far
    static int const NR_AHEAD = 2;
    // Strips for the lowest sum. These tables are always small
    static int const NR_SUM_STRIPS = 3;
    // Covered columns are dropped after every third row, and always after the last
    static int const ROWS_BETWEEN_DROPS = 3;

    // Sorted lists after each other
    struct SortedLists {
        List all;
        // The first slice of each list, and the end
        std::vector<size_t> begin_slices;
    };

    // Which new columns stay, for each of the lists that are made
    class LeftFilter;
    class RightFilter;
    class JoiningFilter;

    // For a group that beats the formula, or has equally many liberties: the highest
    // relative waste on a board of this width
    int budget(int width) const {
        int const residue = width % 3;
        return (residue == 0 ? -1 : residue == 1 && height_ % 3 == 1 ? height_ - 4 : height_ - 3) + 3 * finds_equal_;
    }
    // Can the relative waste plus the number of chains still be within the limit
    // after nr_more board columns more than this one?
    bool can_stay_within_limit(Column const& column, int row, int nr_more) const {
        return lowest_sum(ahead_, column, row, nr_more) <= limit_ || has_many_runs(column, row, nr_more);
    }
    // The limit is higher for fronts with many series of stones
    bool has_many_runs(Column const& column, int row, int nr_more) const {
        return lowest_sum(ahead_minus_runs_, column, row, nr_more) + many_runs_ <= limit_;
    }
    static int lowest_sum(LowestSum const& ahead, Column const& column, int row, int nr_more) {
        return column.waste + column.nr_chains - (nr_more + 1) +
            ahead.until_end(column.stones, column.open, column.is_joined, row, nr_more);
    }

    List empty_list() const { return List(format_, directory_); }
    List empty_board() const {
        List list = empty_list();
        list.append(PackedColumns(1, format_.pack(Column{0, 0, 0, false, 0})));
        return list;
    }

    // Add a board column to the columns in the list, and to their upside down
    // versions. Calls use(columns) for sorted parts of the result. Between these
    // parts there may be equal and covered columns
    template <class Filter, class Use>
    void add_board_column(List const& list, bool is_first_board_column, Filter& filter, Use const& use);
    // The complete result as one list
    template <class Filter>
    List add_board_column(List const& list, bool is_first_board_column, Filter& filter);
    // All columns with stones in the bottom rows from begin until end, that are used
    // as a number, see ColumnList::nr_by_low_stones()
    PackedColumns columns_with_low_stones(List const& list, SortedLists const& upside_down, size_t begin, size_t end) const;
    SortedLists make_upside_down(List const& list) const;
    // One list with the columns of all of them, without covered columns
    List merge(SortedLists lists) const;
    // Without the covered columns
    List without_covered(List const& list) const;

    void make_left_parts();
    void make_right_parts();
    // All right parts that can be put against a left part from one list, with their
    // waste relative to budget_
    PackedColumns gather_right_parts(std::map<int, int> const& budgets_by_right_index) const;
    std::vector<RightGroup<Packed>> group_right_parts(PackedColumns const& right_parts) const;
    // The lowest total waste. INFINITE if that is more than budget_
    int join(List const& left, PackedColumns&& right_parts, std::string const& name);
    // Where the list for this number of board columns is
    int left_index(int nr_board_columns) const;
    int right_index(int nr_board_columns) const;
    // width_residue: only widths with this rest after division by 3. -1 for all
    int find_lowest_waste(int width_residue);
    void print_progress(std::string const& what, size_t nr_columns) const;

    int const height_;
    bool const finds_equal_, is_quiet_;
    // Strips for looking ahead at the waste and at right parts
    int const nr_strips_;
    // Of a longer list this many columns are used at once
    size_t const columns_at_once_;
    double const start_ = seconds();
    ColumnFormat<Packed> const format_;
    ListDirectory const directory_;
    CoveredColumns<Packed> const covered_columns_;
    int const budget_;
    // The constant C
    int const most_drop_;
    // Limits: for the relative waste of left parts, for the relative waste plus the
    // number of chains, and for right parts for that minus the series of stones
    int const waste_limit_, limit_, right_limit_;
    // The second limit is raised by the number of series above this one
    int const many_runs_;
    LowestSum const ahead_, ahead_minus_runs_;

    // Index is the number of board columns. After the last one they repeat every
    // period_. Lists that are not needed anymore are empty
    std::vector<List> left_parts_;
    int period_ = 0;
    // The columns of these that right parts can start from
    std::vector<List> right_starts_;
    std::vector<List> right_parts_;
    std::string doing_;
};

template <class Packed>
int const RelativeProver<Packed>::NR_AHEAD;

template <class Packed>
RelativeProver<Packed>::RelativeProver(int height, bool finds_equal, bool uses_less_memory, bool is_quiet,
                                       std::string const& list_directory) :
    height_{height},
    finds_equal_{finds_equal},
    is_quiet_{is_quiet},
    nr_strips_{uses_less_memory ? 4 : 3},
    columns_at_once_{uses_less_memory ? 1000000U : 1500000U},
    format_{height},
    directory_{list_directory},
    covered_columns_{format_},
    budget_{height - 3 + 3 * finds_equal},
    most_drop_{find_most_drop(height, is_quiet)},
    // A higher limit makes the lists of left parts longer, but there are far less
    // right parts and tables for these
    waste_limit_{(budget_ + most_drop_) / 2 + uses_less_memory},
    limit_{waste_limit_ + 1},
    right_limit_{budget_ - limit_},
    many_runs_{2 * limit_ - budget_},
    ahead_{height, NR_AHEAD, NR_SUM_STRIPS, false},
    ahead_minus_runs_{height, NR_AHEAD, NR_SUM_STRIPS, true}
{
}

/* ========================================================================= */

// Looks ahead to the end of this board column and of the next one
template <class Packed>
class RelativeProver<Packed>::LeftFilter {
  public:
    LeftFilter(RelativeProver const& prover, bool is_first_board_column) : prover_(prover) {
        for (int nr_board_columns = NR_AHEAD; nr_board_columns > 0; --nr_board_columns) {
            // Negative relative waste leaves a bit more
            look_aheads_.emplace_back(prover.height_, nr_board_columns, is_first_board_column, LookAhead::BETWEEN_COLUMNS,
                                      prover.waste_limit_ + nr_board_columns + 2, prover.nr_strips_);
            look_aheads_.back().go_to(0);
        }
    }
    void start_row(int) {}
    Rows rows_to_sort_last(int) const { return 0; }
    bool is_kept(Column const& column, int row) const {
        for (int i = 0; i < NR_AHEAD; ++i) {
            int const nr_more = NR_AHEAD - 1 - i;
            if (!prover_.can_stay_within_limit(column, row, nr_more)) return false;
            if (!look_aheads_[i].can_finish(column, row, prover_.waste_limit_ + nr_more + 1) &&
                !prover_.has_many_runs(column, row, nr_more)) return false;
        }
        return true;
    }

  private:
    RelativeProver const& prover_;
    std::vector<LookAhead> look_aheads_;
};

// For the last board columns of a right part, nr_more is the number after this one
template <class Packed>
class RelativeProver<Packed>::RightFilter {
  public:
    RightFilter(RelativeProver const& prover, int nr_more) : prover_(prover), nr_more_{nr_more} {}
    void start_row(int) {}
    Rows rows_to_sort_last(int) const { return 0; }
    bool is_kept(Column const& column, int row) const {
        return lowest_sum(prover_.ahead_minus_runs_, column, row, nr_more_) <= prover_.right_limit_ &&
            (!nr_more_ || prover_.can_stay_within_limit(column, row, 0));
    }

  private:
    RelativeProver const& prover_;
    int const nr_more_;
};

// For the board columns between a left part and the right parts
template <class Packed>
class RelativeProver<Packed>::JoiningFilter {
  public:
    JoiningFilter(RelativeProver const& prover, ContactLookAhead& look_ahead, int nr_more) :
        prover_(prover), look_ahead_(look_ahead), nr_more_{nr_more} {}
    // A list can be used in parts, so row 0 can come again
    void start_row(int row) {
        if (row == 0) look_ahead_.go_to(NR_AHEAD - 1 - nr_more_);
        look_ahead_.go_to_row(row);
    }
    Rows rows_to_sort_last(int row) const { return look_ahead_.rows_of_strip(row); }
    bool is_kept(Column const& column, int row) const {
        // Only the last board column goes above the limit
        return (nr_more_ != 1 || prover_.can_stay_within_limit(column, row, 0)) && look_ahead_.can_finish(column, row);
    }

  private:
    RelativeProver const& prover_;
    ContactLookAhead& look_ahead_;
    int const nr_more_;
};

/* ========================================================================= */

template <class Packed>
auto RelativeProver<Packed>::make_upside_down(List const& list) const -> SortedLists {
    SortedLists result{empty_list(), std::vector<size_t>(1, 0)};
    // As many slices as fit in columns_at_once_
    for (size_t begin = 0; begin < list.nr_slices();) {
        size_t end = begin, nr_columns = 0;
        do nr_columns += list.slice_size(end++);
        while (end < list.nr_slices() && nr_columns + list.slice_size(end) <= columns_at_once_);
        PackedColumns turned;
        turned.reserve(nr_columns);
        #pragma omp parallel
        {
            PackedColumns by_thread;
            #pragma omp for schedule(dynamic, 4)
            for (size_t slice = begin; slice < end; ++slice)
                list.read_slice(slice, [&](Packed packed) {
                    Packed const upside_down = format_.upside_down(packed);
                    if (upside_down != packed) by_thread.push_back(upside_down);
                });
            #pragma omp critical
            turned.insert(turned.end(), by_thread.begin(), by_thread.end());
        }
        format_.sort_and_merge(turned);
        result.all.append(turned);
        result.begin_slices.push_back(result.all.nr_slices());
        begin = end;
    }
    return result;
}

template <class Packed>
auto RelativeProver<Packed>::columns_with_low_stones(List const& list, SortedLists const& upside_down,
                                                     size_t begin, size_t end) const -> PackedColumns {
    int const shift = format_.stones_shift() + list.high_rows();
    bool const is_last = end >= list.nr_by_low_stones().size();
    size_t nr_columns = 0;
    for (size_t i = begin; i < end; ++i) nr_columns += list.nr_by_low_stones()[i];

    std::vector<std::pair<List const*, size_t>> slices;
    auto add_slices = [&](List const& sorted, size_t first_slice, size_t end_slice) {
        for (size_t slice = first_slice; slice < end_slice; ++slice)
            if ((is_last || static_cast<size_t>(sorted.first_of_slice(slice) >> shift) < end) &&
                (slice + 1 == end_slice || static_cast<size_t>(sorted.first_of_slice(slice + 1) >> shift) >= begin))
                slices.emplace_back(&sorted, slice);
    };
    add_slices(list, 0, list.nr_slices());
    for (size_t i = 0; i + 1 < upside_down.begin_slices.size(); ++i)
        add_slices(upside_down.all, upside_down.begin_slices[i], upside_down.begin_slices[i+1]);

    PackedColumns columns;
    columns.reserve(nr_columns);
    #pragma omp parallel
    {
        PackedColumns selected;
        #pragma omp for schedule(dynamic, 4)
        for (size_t i = 0; i < slices.size(); ++i) {
            selected.clear();
            slices[i].first->read_slice(slices[i].second, [&](Packed packed) {
                size_t const low_stones = static_cast<size_t>(packed >> shift);
                if (low_stones >= begin && low_stones < end) selected.push_back(packed);
            });
            #pragma omp critical
            columns.insert(columns.end(), selected.begin(), selected.end());
        }
    }
    if (columns.size() != nr_columns) throw std::logic_error("A list has another number of columns than was counted");
    return columns;
}

template <class Packed>
template <class Filter, class Use>
void RelativeProver<Packed>::add_board_column(List const& list, bool is_first_board_column, Filter& filter, Use const& use) {
    SortedLists const upside_down = make_upside_down(list);
    std::vector<size_t> const& nr_by_low_stones = list.nr_by_low_stones();
    size_t nr_total = 0, nr_done = 0;
    for (size_t nr_columns: nr_by_low_stones) nr_total += nr_columns;
    double next_message = seconds() + 60;

    // Columns with different stones in the bottom rows stay different until these
    // rows are reached. So nearly no work is done twice
    for (size_t begin = 0; begin < nr_by_low_stones.size();) {
        size_t end = begin, nr_columns = 0;
        while (end < nr_by_low_stones.size() && (!nr_columns || nr_columns + nr_by_low_stones[end] <= columns_at_once_))
            nr_columns += nr_by_low_stones[end++];
        if (!nr_columns) break;
        PackedColumns columns = columns_with_low_stones(list, upside_down, begin, end);
        for (int row = 0; row < height_; ++row) {
            filter.start_row(row);
            if (Rows const last_rows = filter.rows_to_sort_last(row)) {
                Packed const ignored = (static_cast<Packed>(last_rows) << height_ | last_rows) << format_.open_shift() |
                    ((static_cast<Packed>(1) << format_.open_shift()) - 1);
                __gnu_parallel::sort(columns.begin(), columns.end(), [&](Packed a, Packed b) {
                    Packed const first_a = a & ~ignored, first_b = b & ~ignored;
                    return first_a != first_b ? first_a < first_b : a < b;
                }, __gnu_parallel::balanced_quicksort_tag());
            }
            std::vector<PackedColumns> made(omp_get_max_threads());
            #pragma omp parallel
            {
                PackedColumns by_thread;
                #pragma omp for schedule(dynamic, 512) nowait
                for (size_t i = 0; i < columns.size(); ++i)
                    add_point(height_, format_.unpack(columns[i]), row, is_first_board_column, [&](Column const& column) {
                        if (filter.is_kept(column, row)) by_thread.push_back(format_.pack(column));
                    });
                made[omp_get_thread_num()].swap(by_thread);
            }
            PackedColumns().swap(columns);
            size_t nr_made = 0;
            for (auto const& by_thread: made) nr_made += by_thread.size();
            columns.reserve(nr_made);
            for (auto& by_thread: made) {
                columns.insert(columns.end(), by_thread.begin(), by_thread.end());
                PackedColumns().swap(by_thread);
            }
            format_.sort_and_merge(columns);
            if ((height_ - 1 - row) % ROWS_BETWEEN_DROPS == 0) covered_columns_.erase(columns, row);
        }
        // Of a column and its upside down version one is stored
        #pragma omp parallel for schedule(static)
        for (size_t i = 0; i < columns.size(); ++i) {
            Column column = format_.unpack(columns[i]);
            --column.waste;
            Packed const finished = format_.pack(column);
            columns[i] = std::min(finished, format_.upside_down(finished));
        }
        format_.sort_and_merge(columns);
        use(columns);
        begin = end;
        nr_done += nr_columns;
        if (!is_quiet_ && seconds() > next_message) {
            printf(" %s: %.0f%% done (%.0f s, %.0f MB)\n", doing_.c_str(), 100. * nr_done / nr_total,
                   seconds() - start_, peak_megabytes());
            fflush(stdout);
            next_message = seconds() + 60;
        }
    }
}

template <class Packed>
template <class Filter>
auto RelativeProver<Packed>::add_board_column(List const& list, bool is_first_board_column, Filter& filter) -> List {
    SortedLists made{empty_list(), std::vector<size_t>(1, 0)};
    add_board_column(list, is_first_board_column, filter, [&](PackedColumns const& columns) {
        made.all.append(columns);
        made.begin_slices.push_back(made.all.nr_slices());
    });
    return merge(std::move(made));
}

template <class Packed>
auto RelativeProver<Packed>::merge(SortedLists lists) const -> List {
    size_t const nr_lists = lists.begin_slices.size() - 1;
    // With one list there is nothing to merge, and the columns that were made
    // together are already compared, except for upside down versions
    if (nr_lists <= 1) return without_covered(lists.all);
    List merged = empty_list();
    PackedColumns first_columns;
    for (size_t slice = 0; slice < lists.all.nr_slices(); ++slice) first_columns.push_back(lists.all.first_of_slice(slice));
    std::sort(first_columns.begin(), first_columns.end());
    size_t const slices_at_once = std::max<size_t>(1, columns_at_once_ / List::COLUMNS_PER_SLICE);

    // Columns that were read, but are for a later step
    std::vector<PackedColumns> left_over(nr_lists);
    std::vector<size_t> next_slice(lists.begin_slices.begin(), lists.begin_slices.end() - 1);
    PackedColumns columns;
    for (size_t i = 0; i < first_columns.size(); i += slices_at_once) {
        bool const is_last = i + slices_at_once >= first_columns.size();
        // Equal columns with different waste must be in the same step
        Packed const end = is_last ? Packed{0} : format_.with_lowest_waste(first_columns[i + slices_at_once]);
        columns.clear();
        #pragma omp parallel for schedule(dynamic, 1)
        for (size_t j = 0; j < nr_lists; ++j) {
            PackedColumns& from_list = left_over[j];
            size_t& slice = next_slice[j];
            for (; slice < lists.begin_slices[j+1] && (is_last || lists.all.first_of_slice(slice) < end); ++slice) {
                lists.all.read_slice(slice, [&](Packed packed) { from_list.push_back(packed); });
                lists.all.forget_slice(slice);
            }
            auto const last = is_last ? from_list.end() : std::lower_bound(from_list.begin(), from_list.end(), end);
            #pragma omp critical
            columns.insert(columns.end(), from_list.begin(), last);
            from_list = PackedColumns(last, from_list.end());
        }
        format_.sort_and_merge(columns);
        merged.append(columns);
    }
    lists = SortedLists{empty_list(), {}};
    return without_covered(merged);
}

// A column that covers another one has the same stones or one more, or that is true
// for its upside down version. So only columns with about the same number of stones
// in each set of rows have to be in memory together
template <class Packed>
auto RelativeProver<Packed>::without_covered(List const& list) const -> List {
    int const NR_ROW_SETS = 5, MOST_STONES = 17;
    std::vector<Rows> row_sets(NR_ROW_SETS, 0);
    // The same after turning upside down
    for (int row = 0; row < height_; ++row)
        row_sets[std::min(row, height_ - 1 - row) % NR_ROW_SETS] |= static_cast<Rows>(1) << row;
    for (Rows rows: row_sets)
        if (count_rows(rows) >= MOST_STONES) throw std::out_of_range("Too many rows");
    // The numbers of stones in the sets together as one number
    std::vector<int> units(NR_ROW_SETS, 1);
    for (int i = NR_ROW_SETS - 1; i > 0; --i) units[i-1] = units[i] * MOST_STONES;
    int const nr_counts = units[0] * MOST_STONES;
    auto stone_counts = [&](Rows stones) {
        int number = 0;
        for (int i = 0; i < NR_ROW_SETS; ++i) number += units[i] * count_rows(stones & row_sets[i]);
        return number;
    };

    std::vector<size_t> begin(list.nr_slices() + 1, 0);
    for (size_t slice = 0; slice < list.nr_slices(); ++slice) begin[slice+1] = begin[slice] + list.slice_size(slice);
    std::vector<bool> is_covered(list.size(), false);
    // Compare the columns with is_used, and judge those with is_judged. The index is
    // stone_counts()
    std::vector<char> is_used(nr_counts, 0), is_judged(nr_counts, 0);
    auto compare = [&]() {
        std::vector<PackedColumns> used(list.nr_slices());
        std::vector<std::vector<uint16_t>> places(list.nr_slices());
        #pragma omp parallel for schedule(dynamic, 4)
        for (size_t slice = 0; slice < list.nr_slices(); ++slice) {
            uint16_t place = 0;
            list.read_slice(slice, [&](Packed packed) {
                if (is_used[stone_counts(format_.stones(packed))]) {
                    used[slice].push_back(packed);
                    places[slice].push_back(place);
                }
                ++place;
            });
            used[slice].shrink_to_fit();
            places[slice].shrink_to_fit();
        }
        size_t nr_columns = 0;
        for (auto const& from_slice: used) nr_columns += from_slice.size();
        PackedColumns columns;
        columns.reserve(nr_columns);
        for (auto& from_slice: used) {
            columns.insert(columns.end(), from_slice.begin(), from_slice.end());
            PackedColumns().swap(from_slice);
        }
        std::vector<char> const covered = covered_columns_.find(columns, height_ - 1, [&](Rows stones) {
            return is_judged[stone_counts(stones)] != 0;
        });
        size_t i = 0;
        for (size_t slice = 0; slice < list.nr_slices(); ++slice)
            for (uint16_t place: places[slice])
                if (covered[i++]) is_covered[begin[slice] + place] = true;
    };

    if (list.size() <= columns_at_once_) {
        std::fill(is_used.begin(), is_used.end(), 1);
        std::fill(is_judged.begin(), is_judged.end(), 1);
        compare();
    } else {
        std::vector<size_t> nr_by_counts(nr_counts, 0);
        #pragma omp parallel
        {
            std::vector<size_t> by_thread(nr_counts, 0);
            #pragma omp for schedule(dynamic, 4)
            for (size_t slice = 0; slice < list.nr_slices(); ++slice)
                list.read_slice(slice, [&](Packed packed) { ++by_thread[stone_counts(format_.stones(packed))]; });
            #pragma omp critical
            for (int i = 0; i < nr_counts; ++i) nr_by_counts[i] += by_thread[i];
        }
        size_t nr_used = 0;
        for (int i = 0; i < nr_counts; ++i) {
            if (!nr_by_counts[i]) continue;
            // The same stones, or one more in some set of rows
            std::vector<int> needed(1, i);
            for (int unit: units) if (i + unit < nr_counts) needed.push_back(i + unit);
            auto count_new = [&]() {
                size_t nr_new = 0;
                for (int counts: needed) if (!is_used[counts]) nr_new += nr_by_counts[counts];
                return nr_new;
            };
            if (nr_used && nr_used + count_new() > columns_at_once_) {
                compare();
                std::fill(is_used.begin(), is_used.end(), 0);
                std::fill(is_judged.begin(), is_judged.end(), 0);
                nr_used = 0;
            }
            nr_used += count_new();
            is_judged[i] = 1;
            for (int counts: needed) is_used[counts] = 1;
        }
        if (nr_used) compare();
    }

    List result = empty_list();
    size_t const slices_at_once = std::max<size_t>(1, columns_at_once_ / List::COLUMNS_PER_SLICE);
    for (size_t first = 0; first < list.nr_slices(); first += slices_at_once) {
        size_t const end = std::min(first + slices_at_once, list.nr_slices());
        std::vector<PackedColumns> kept(end - first);
        #pragma omp parallel for schedule(dynamic, 4)
        for (size_t slice = first; slice < end; ++slice) {
            size_t i = begin[slice];
            list.read_slice(slice, [&](Packed packed) { if (!is_covered[i++]) kept[slice - first].push_back(packed); });
        }
        PackedColumns columns;
        for (auto& from_slice: kept) {
            columns.insert(columns.end(), from_slice.begin(), from_slice.end());
            PackedColumns().swap(from_slice);
        }
        result.append(columns);
    }
    return result;
}

/* ========================================================================= */

template <class Packed>
void RelativeProver<Packed>::print_progress(std::string const& what, size_t nr_columns) const {
    if (is_quiet_) return;
    printf(" %s: %zu columns (%.2f s, %.0f MB)\n", what.c_str(), nr_columns, seconds() - start_, peak_megabytes());
    fflush(stdout);
}

template <class Packed>
void RelativeProver<Packed>::make_left_parts() {
    // Joining starts with at least this number of board columns
    int const first_needed = (height_ + 1) / 2 - NR_AHEAD;
    left_parts_.push_back(empty_board());
    right_starts_.push_back(empty_board());
    std::unique_ptr<LeftFilter> filter;
    while (!period_) {
        int const width = left_parts_.size();
        doing_ = "left part, width " + std::to_string(width);
        // Only the first board column has the edge at its left
        if (width <= 2) filter.reset(new LeftFilter(*this, width == 1));
        List list = add_board_column(left_parts_.back(), width == 1, *filter);
        print_progress(doing_, list.size());
        for (int earlier = 1; earlier < width; ++earlier)
            if (left_parts_[earlier].is_equal(list)) period_ = width - earlier;

        List starts = empty_list();
        for (size_t slice = 0; slice < list.nr_slices(); ++slice) {
            PackedColumns columns;
            list.read_slice(slice, [&](Packed packed) {
                Column const column = format_.unpack(packed);
                if (column.waste + column.nr_chains - NR_AHEAD +
                    ahead_minus_runs_.from_complete(column.stones, column.open, NR_AHEAD) <= right_limit_)
                    columns.push_back(packed);
            });
            if (!columns.empty()) starts.append(columns);
        }
        right_starts_.push_back(std::move(starts));
        left_parts_.push_back(std::move(list));
        int const not_needed = width - 2;
        if (not_needed > 0 && not_needed < first_needed) left_parts_[not_needed] = empty_list();
    }
    if (period_ % 3) throw std::logic_error("The left parts don't repeat after a multiple of 3 board columns");
}

template <class Packed>
int RelativeProver<Packed>::left_index(int nr_board_columns) const {
    int const last = left_parts_.size() - 1;
    while (nr_board_columns >= last) nr_board_columns -= period_;
    return nr_board_columns;
}

template <class Packed>
int RelativeProver<Packed>::right_index(int nr_board_columns) const {
    return nr_board_columns <= NR_AHEAD ? nr_board_columns : left_index(nr_board_columns - NR_AHEAD) + NR_AHEAD;
}

template <class Packed>
void RelativeProver<Packed>::make_right_parts() {
    right_parts_.push_back(empty_list());
    size_t nr_columns = 0;
    int const last = left_parts_.size() - 1;
    for (int width = 1; width < last + NR_AHEAD; ++width) {
        int const nr_added = std::min(width, NR_AHEAD);
        List list = empty_list();
        for (int i = 0; i < nr_added; ++i) {
            RightFilter filter(*this, nr_added - 1 - i);
            list = add_board_column(i ? list : right_starts_[width - nr_added], width - nr_added + i == 0, filter);
        }
        nr_columns += list.size();
        right_parts_.push_back(std::move(list));
    }
    print_progress("right parts, all widths", nr_columns);
}

template <class Packed>
auto RelativeProver<Packed>::gather_right_parts(std::map<int, int> const& budgets_by_right_index) const -> PackedColumns {
    PackedColumns columns;
    for (auto const& index_and_budget: budgets_by_right_index) {
        // So budget_ is the budget for all widths
        int const added_waste = budget_ - index_and_budget.second;
        // The edge of the board
        if (index_and_budget.first == 0 && added_waste <= budget_)
            columns.push_back(format_.pack(Column{0, 0, 0, false, added_waste}));
        auto add = [&](Column column) {
            column.waste += added_waste;
            // The limit when they were made was for the highest budget
            if (column.waste + column.nr_chains - count_runs(column.stones) <= right_limit_) columns.push_back(format_.pack(column));
        };
        for (Packed packed: right_parts_[index_and_budget.first].read_all()) {
            add(format_.unpack(packed));
            add(format_.unpack(format_.upside_down(packed)));
        }
        format_.sort_and_merge(columns);
    }
    columns.shrink_to_fit();
    return columns;
}

// Right parts that are treated as one have the same waste and the same number of
// stones in each strip
template <class Packed>
auto RelativeProver<Packed>::group_right_parts(PackedColumns const& right_parts) const -> std::vector<RightGroup<Packed>> {
    std::map<std::vector<int>, RightGroup<Packed>> groups_by_key;
    std::vector<Rows> strips;
    for (int i = 0, first_row = 0; i < nr_strips_; ++i) {
        int const nr_rows = (height_ - first_row + nr_strips_ - i - 1) / (nr_strips_ - i);
        strips.push_back(((static_cast<Rows>(1) << nr_rows) - 1) << first_row);
        first_row += nr_rows;
    }
    for (Packed packed: right_parts) {
        Column const column = format_.unpack(packed);
        Rows const stones = upside_down_rows(column.stones, height_);
        std::vector<int> key{ column.waste, column.nr_chains > 0 };
        for (int i = 0; i + 1 < nr_strips_; ++i) key.push_back(count_rows(stones & strips[i]));
        auto const inserted = groups_by_key.emplace(key, RightGroup<Packed>{{}, column.waste, column.nr_chains});
        RightGroup<Packed>& group = inserted.first->second;
        group.columns.push_back(packed);
        group.nr_chains = std::min(group.nr_chains, column.nr_chains);
    }
    std::vector<RightGroup<Packed>> groups;
    for (auto& key_and_group: groups_by_key) groups.push_back(std::move(key_and_group.second));
    return groups;
}

template <class Packed>
int RelativeProver<Packed>::join(List const& left, PackedColumns&& right_parts, std::string const& name) {
    ContactLookAhead look_ahead(format_, NR_AHEAD, nr_strips_, budget_, group_right_parts(right_parts));
    if (!look_ahead.has_groups()) return INFINITE;
    RowTree const right_tree(format_, right_parts, true);
    PackedColumns().swap(right_parts);

    doing_ = name + ", board column 1 of 2";
    JoiningFilter first_filter(*this, look_ahead, 1);
    List const between = add_board_column(left, false, first_filter);
    print_progress(doing_, between.size());
    doing_ = name + ", board column 2 of 2";
    JoiningFilter last_filter(*this, look_ahead, 0);
    int lowest = INFINITE;
    size_t nr_joined = 0;
    add_board_column(between, false, last_filter, [&](PackedColumns const& columns) {
        RowTree const left_tree(format_, columns, false);
        lowest = std::min(lowest, PartMatcher(height_, left_tree, right_tree, budget_).find_lowest_waste());
        nr_joined += columns.size();
    });
    print_progress(doing_, nr_joined);
    return lowest;
}

template <class Packed>
int RelativeProver<Packed>::find_lowest_waste(int width_residue) {
    // From here on all combinations of lists repeat
    int const last = left_parts_.size() - 1, most_width = height_ + last + 2 * period_ + NR_AHEAD;
    // Index is the place of the left list, then of the right list
    std::map<int, std::map<int, int>> budgets;
    for (int left_width = (height_ + 1) / 2; left_width <= most_width; ++left_width)
        for (int right_width = std::max(0, height_ - left_width); right_width < left_width; ++right_width) {
            int const width = left_width + right_width;
            if (width_residue >= 0 && width % 3 != width_residue) continue;
            auto const inserted = budgets[left_index(left_width - NR_AHEAD)].emplace(right_index(right_width), budget(width));
            if (inserted.first->second != budget(width))
                throw std::logic_error("The same lists are used for widths with a different budget");
        }
    int lowest = INFINITE;
    for (auto const& left: budgets)
        lowest = std::min(lowest, join(left_parts_[left.first], gather_right_parts(left.second),
                                       "joining after width " + std::to_string(left.first)));
    return lowest;
}

template <class Packed>
bool RelativeProver<Packed>::run() {
    if (!is_quiet_) {
        printf(" The relative waste never drops more than %d. Limit for left parts: %d (%.2f s, %.0f MB)\n",
               most_drop_, limit_, seconds() - start_, peak_megabytes());
        fflush(stdout);
    }
    make_left_parts();
    make_right_parts();
    bool is_expected = true;
    if (finds_equal_) {
        for (int residue = 0; residue < 3; ++residue) is_expected &= find_lowest_waste(residue) == budget_;
        printf(is_expected ?
               "Height %d: finds the formula for every width from %d up" :
               "Height %d: PROGRAM ERROR, does not find the formula for every width from %d up",
               height_, height_);
    } else {
        is_expected = find_lowest_waste(-1) == INFINITE;
        printf(is_expected ?
               "Height %d: PROVEN, no group has more liberties than the formula for any width from %d up" :
               "Height %d: NOT PROVEN for every width from %d up. A combination of columns beats the formula. "
               "It may be several groups that are counted as one",
               height_, height_);
    }
    printf(" (%.2f s, %.0f MB)\n", seconds() - start_, peak_megabytes());
    return is_expected;
}

#endif /* RELATIVE_PROVER_HPP */
