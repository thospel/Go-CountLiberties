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
#include <stdexcept>
#include <string>
#include <utility>
#include <vector>

#include <omp.h>
#include <parallel/algorithm>

#include "board_rules.hpp"
#include "column_portions.hpp"
#include "contact_look_ahead.hpp"
#include "covered_columns.hpp"
#include "general_rule.hpp"
#include "go_back.hpp"
#include "lowest_sum.hpp"
#include "packed_columns.hpp"
#include "part_matcher.hpp"

// Packed is an unsigned integer that is big enough for a column
template <class Packed>
class RelativeProver {
  public:
    // Which groups are looked for
    struct Search {
        int first_width;
        bool only_multiples_of_3;
        // As many liberties as the formula, instead of more
        bool finds_equal;
        // For lowest_sum() of left parts. The limit for right parts follows from it,
        // or is the same for groups that are cut in the middle
        int limit;
        bool cuts_in_middle;
    };
    // Every width from the height up
    static Search all_widths(int height, bool finds_equal) {
        return Search{height, false, finds_equal, highest_budget(height, false, finds_equal) + 2, false};
    }
    // Every width from 6 up that is a multiple of 3
    static Search multiples_of_3(int height, bool finds_equal) {
        return Search{6, true, finds_equal, highest_budget(height, true, finds_equal) + 2, false};
    }
    // Only for show_group(). With a low limit it is fast, but it can miss groups
    static Search cut_in_middle(int width, bool finds_equal, int limit) {
        return Search{width, width % 3 == 0, finds_equal, limit, true};
    }

    // uses_less_memory: takes more time
    RelativeProver(int height, Search const& search, bool uses_less_memory, bool is_quiet, std::string const& list_directory);
    // False if some combination of columns beats the formula
    bool run();
    // Shows a real group with the first width of the search. False if it finds none
    bool show_group();

    static int first_height() { return 7; }
    // For a group that beats the formula, or has equally many liberties: the highest
    // relative waste on a board of this width
    static int budget(int height, int width, bool finds_equal) {
        int const residue = width % 3;
        return (residue == 0 ? -1 : residue == 1 && height % 3 == 1 ? height - 4 : height - 3) + 3 * finds_equal;
    }

  private:
    friend struct RelativeProverTest;
    typedef LongList<Packed> PackedColumns;
    typedef ColumnList<Packed> List;

    // Two parts of a board are joined after adding this number of board columns to
    // the left one. The right parts are also made by looking ahead this far
    static int const NR_AHEAD = 2;
    // Strips of rows for the tables for looking ahead, and for dividing the work over
    // the threads
    static int const NR_STRIPS = 3;
    // After the last row of a board column not many more columns than this are in memory
    // at once
    static size_t const MOST_MADE_AT_ONCE = 2000000;
    // To use less memory the program looks ahead to only this many groups of right
    // parts at once. This and the lane for the lowest of all fill the lanes
    static int const NR_GROUPS_IN_PORTION = 3 * ContactLookAhead::LANES_AT_ONCE - 1;
    // The numbers in the progress lines start after this many characters. That is enough for
    // "joining parts, left width 10, 2 more board columns:"
    static int const LABEL_LENGTH = 51;

    // Sorted lists after each other
    struct SortedLists {
        List all;
        // The first slice of each list, and the end
        std::vector<size_t> begin_slices;
    };

    // A list for GoBack, with the total waste
    class CompleteColumns {
      public:
        CompleteColumns(ColumnFormat<Packed> const& format, List const& list, int nr_board_columns) :
            format_{&format}, list_{&list}, nr_board_columns_{nr_board_columns} {}
        size_t nr_parts() const { return list_->nr_slices(); }
        template <class Function>
        void read_part(size_t part, Function const& f) const {
            list_->read_slice(part, [&](Packed packed) {
                Column column = format_->unpack(packed);
                column.waste += nr_board_columns_;
                f(column);
            });
        }

      private:
        ColumnFormat<Packed> const* format_;
        List const* list_;
        int nr_board_columns_;
    };

    // Which new columns stay, for each of the lists that are made. A board column is added
    // in blocks of rows, see NothingToPrepare
    class NothingToPrepare;
    class WithinLimitFilter;
    class LeftFilter;
    class RightFilter;
    class JoiningFilter;

    static int highest_budget(int height, bool only_multiples_of_3, bool finds_equal) {
        return only_multiples_of_3 ? budget(height, 3, finds_equal) : budget(height, 2, finds_equal);
    }
    int budget(int width) const { return budget(height_, width, search_.finds_equal); }
    // The number the limits are for: 2 times the relative waste plus 2 times the
    // number of chains minus the number of series of stones. This is the lowest that
    // is still possible after nr_more board columns more than this one
    int lowest_sum(Column const& column, int row, int nr_more) const {
        return 2 * (column.waste + column.nr_chains - (nr_more + 1)) +
            ahead_.until_end(column.stones, column.open, column.is_joined, row, nr_more);
    }
    // The same, as if there is only 1 chain. See "Limits" in README.md
    int lowest_sum_with_1_chain(Column const& column, int row, int nr_more) const {
        return 2 * (column.waste + 1 - (nr_more + 1)) +
            ahead_without_chains_.until_end(column.stones, column.open, column.is_joined, row, nr_more);
    }
    bool can_stay_within_limit(Column const& column, int row, int nr_more) const {
        return lowest_sum(column, row, nr_more) <= limit_ && lowest_sum_with_1_chain(column, row, nr_more) <= limit_;
    }

    List empty_list() const { return List(format_, directory_); }
    List empty_board() const {
        List list = empty_list();
        list.append(PackedColumns(1, format_.pack(Column{0, 0, 0, false, 0})));
        return list;
    }

    // Add a board column to the columns in the list, and to their upside down
    // versions. Calls use(columns) for sorted parts of the result, until that returns
    // false. Between these parts there may be equal and covered columns
    template <class Filter, class Use>
    void add_board_column(List const& list, bool is_first_board_column, Filter& filter, Use const& use);
    // The complete result as one list
    template <class Filter>
    List add_board_column(List const& list, bool is_first_board_column, Filter& filter);
    // Adds the points in the rows from first_row until end_row, which are one strip, to
    // all columns. Calls use(columns) for sorted pieces of the result without covered
    // columns, until that returns false. Then the result is false. Only the last strip
    // of the board has more than one piece
    template <class Filter, class Use>
    bool add_strip(PackedColumns columns, int first_row, int end_row, bool is_first_board_column,
                   Filter& filter, Use const& use) const;
    // Adds points in some rows of a strip to one of the portions
    template <class Filter>
    PackedColumns add_rows(ColumnPortions<Packed> const& portions, PackedColumns const& portion, int first_row, int end_row,
                           bool is_first_board_column, Filter const& filter) const;
    // All columns with stones in the bottom rows from begin until end, that are used
    // as a number, see ColumnList::nr_by_low_stones()
    PackedColumns columns_with_low_stones(List const& list, SortedLists const& upside_down, size_t begin, size_t end) const;
    SortedLists make_upside_down(List const& list) const;
    // One list with the columns of all of them, without covered columns
    List merge(SortedLists lists) const;
    // Without the covered columns
    List without_covered(List const& list) const;

    // Until they repeat, or there are more than most_width board columns. Lists that
    // are only needed for the next one are emptied if keeps_all is false
    void make_left_parts(int most_width, bool keeps_all);
    void make_right_parts();
    // The lists after each of the last board columns of this right part
    std::vector<List> add_last_board_columns(int width);
    // All right parts that can be put against a left part from one list, with their
    // waste relative to budget_
    PackedColumns gather_right_parts(std::map<int, int> const& budgets_by_right_index) const;
    // Groups that can use the same left columns are close to each other
    std::vector<RightGroup<Packed>> group_right_parts(PackedColumns const& right_parts) const;
    // Adds the board columns between the list and the right parts. Calls
    // use(between, columns, right_tree) for parts of the result, until that returns
    // false. between is the list before the last board column
    template <class Use>
    void join(List const& left, PackedColumns&& right_parts, std::string const& name, Use const& use);
    // Calls use(packed) for each of the sorted columns that fits against some right
    // part, until that returns false. The result is false if it was stopped
    template <class Use>
    bool find_fitting(PackedColumns const& columns, RowTree const& right_tree, Use const& use) const;
    // Where the list for this number of board columns is
    int left_index(int nr_board_columns) const;
    int right_index(int nr_board_columns) const;
    // width_residue: only widths with this rest after division by 3. -1 for all
    int find_lowest_waste(int width_residue);
    void print_progress(std::string const& what, size_t nr_columns, std::string const& remark = "") const;

    int const height_;
    Search const search_;
    bool const uses_less_memory_, is_quiet_;
    // Of a longer list this many columns are used at once
    size_t const columns_at_once_;
    double const start_ = seconds(), start_user_ = user_seconds();
    ColumnFormat<Packed> const format_;
    ListDirectory const directory_;
    CoveredColumns<Packed> const covered_columns_;
    int const budget_;
    // Limits for lowest_sum(), for left parts and for right parts
    int const limit_, right_limit_;
    LowestSum const ahead_, ahead_without_chains_;

    // Index is the number of board columns. After the last one they repeat every
    // period_. Lists that are not needed anymore are empty
    std::vector<List> left_parts_;
    int period_ = 0;
    // The columns of these that right parts can start from
    std::vector<List> right_starts_;
    std::vector<List> right_parts_;
    // What the progress lines say about the board column that is being added
    std::string doing_;
    // Which portion of the right parts is being joined, for the end of the progress lines
    std::string portion_;
};

template <class Packed>
int const RelativeProver<Packed>::NR_AHEAD;

template <class Packed>
RelativeProver<Packed>::RelativeProver(int height, Search const& search, bool uses_less_memory, bool is_quiet,
                                       std::string const& list_directory) :
    height_{height},
    search_(search),
    uses_less_memory_{uses_less_memory},
    is_quiet_{is_quiet},
    columns_at_once_{uses_less_memory ? 250000U : 500000U},
    format_{height},
    directory_{list_directory},
    covered_columns_{format_},
    budget_{search.cuts_in_middle ? budget(search.first_width) :
            highest_budget(height, search.only_multiples_of_3, search.finds_equal)},
    limit_{search.limit},
    right_limit_{search.cuts_in_middle ? limit_ : 2 * budget_ + 1 - limit_},
    ahead_{height, NR_AHEAD, NR_STRIPS, true},
    ahead_without_chains_{height, NR_AHEAD, NR_STRIPS, false}
{
}

/* ========================================================================= */

// What a filter has to do before points are added, here for filters without tables that
// depend on the row
template <class Packed>
class RelativeProver<Packed>::NothingToPrepare {
  public:
    void start_board_column() {}
    // The end of the block of rows that starts at this row, if that is before the end of
    // the strip
    int end_of_block(int) const { return INT_MAX; }
    // The next points are in the rows from the first one until the second one
    void start_block(int, int) {}
    // The points in all rows before this one are added
    void end_block(int) {}
};

// Looks ahead to the end of this board column
template <class Packed>
class RelativeProver<Packed>::WithinLimitFilter : public NothingToPrepare {
  public:
    explicit WithinLimitFilter(RelativeProver const& prover) : prover_(prover) {}
    bool is_kept(Column const& column, int row) const { return prover_.can_stay_within_limit(column, row, 0); }

  private:
    RelativeProver const& prover_;
};

// Looks ahead to the end of this board column and of the next one
template <class Packed>
class RelativeProver<Packed>::LeftFilter : public NothingToPrepare {
  public:
    LeftFilter(RelativeProver const& prover) : prover_(prover) {}
    bool is_kept(Column const& column, int row) const {
        for (int nr_more = NR_AHEAD - 1; nr_more >= 0; --nr_more)
            if (!prover_.can_stay_within_limit(column, row, nr_more)) return false;
        return true;
    }

  private:
    RelativeProver const& prover_;
};

// For the last board columns of a right part, nr_more is the number after this one
template <class Packed>
class RelativeProver<Packed>::RightFilter : public NothingToPrepare {
  public:
    RightFilter(RelativeProver const& prover, int nr_more) : prover_(prover), nr_more_{nr_more} {}
    bool is_kept(Column const& column, int row) const {
        return prover_.lowest_sum(column, row, nr_more_) <= prover_.right_limit_ &&
            (!nr_more_ || prover_.can_stay_within_limit(column, row, 0));
    }

  private:
    RelativeProver const& prover_;
    int const nr_more_;
};

// For the last board column between a left part and the right parts
template <class Packed>
class RelativeProver<Packed>::JoiningFilter {
  public:
    explicit JoiningFilter(ContactLookAhead& look_ahead) : look_ahead_(look_ahead) {}
    void start_board_column() { look_ahead_.go_to(0); }
    int end_of_block(int first_row) const { return look_ahead_.end_of_block(first_row); }
    void start_block(int first_row, int end_row) { look_ahead_.go_to_rows(first_row, end_row); }
    void end_block(int end_row) { look_ahead_.forget_rows(end_row); }
    bool is_kept(Column const& column, int row) const { return look_ahead_.can_finish(column, row); }

  private:
    ContactLookAhead& look_ahead_;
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
        std::vector<PackedColumns> made(omp_get_max_threads());
        #pragma omp parallel
        {
            PackedColumns by_thread;
            #pragma omp for schedule(dynamic, 4) nowait
            for (size_t slice = begin; slice < end; ++slice)
                list.read_slice(slice, [&](Packed packed) {
                    Packed const upside_down = format_.upside_down(packed);
                    if (upside_down != packed) by_thread.push_back(upside_down);
                });
            made[omp_get_thread_num()].swap(by_thread);
        }
        result.all.append(format_.sorted_and_merged(made));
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
template <class Filter>
auto RelativeProver<Packed>::add_rows(ColumnPortions<Packed> const& portions, PackedColumns const& portion, int first_row, int end_row,
                                      bool is_first_board_column, Filter const& filter) const -> PackedColumns {
    PackedColumns result, columns, next;
    for (size_t begin = 0; begin < portion.size();) {
        // Equal columns are only made from columns with the same surroundings. These are so
        // few that all points are added before going on with the next ones
        size_t end = begin + 1;
        while (end < portion.size() && portions.have_same_surroundings(portion[begin], portion[end])) ++end;
        columns.assign(portion.begin() + begin, portion.begin() + end);
        begin = end;
        for (int row = first_row; row < end_row; ++row) {
            next.clear();
            for (Packed packed: columns)
                add_point(height_, format_.unpack(packed), row, is_first_board_column, [&](Column const& column) {
                    if (filter.is_kept(column, row)) next.push_back(format_.pack(column));
                });
            // The first of equal fronts has the lowest waste
            std::sort(next.begin(), next.end());
            next.erase(std::unique(next.begin(), next.end(), [&](Packed a, Packed b) {
                return format_.front(a) == format_.front(b);
            }), next.end());
            columns.swap(next);
        }
        result.insert(result.end(), columns.begin(), columns.end());
    }
    return result;
}

template <class Packed>
template <class Filter, class Use>
bool RelativeProver<Packed>::add_strip(PackedColumns columns, int first_row, int end_row, bool is_first_board_column,
                                       Filter& filter, Use const& use) const {
    ColumnPortions<Packed> portions(format_, columns, first_row, end_row);
    int row = first_row, block_end;
    for (; (block_end = filter.end_of_block(row)) < end_row; row = block_end) {
        filter.start_block(row, block_end);
        #pragma omp parallel for schedule(dynamic, 1)
        for (size_t i = 0; i < portions.size(); ++i) {
            PackedColumns portion = add_rows(portions, portions[i], row, block_end, is_first_board_column, filter);
            // Dropping covered columns leaves less work for the next block
            std::sort(portion.begin(), portion.end());
            covered_columns_.erase(portion, block_end - 1);
            portions.sort_by_surroundings(portion);
            // Without the space that is not used
            portions[i] = PackedColumns(portion);
        }
        filter.end_block(block_end);
    }

    // The last block. The rows above the last strip of the board never change again, so
    // columns from different portions stay different. Then the result is passed on in
    // pieces, to never have a list of all of them in memory
    size_t const most_at_once = end_row == height_ ? MOST_MADE_AT_ONCE : SIZE_MAX;
    filter.start_block(row, end_row);
    for (size_t begin = 0, end = 0; begin < portions.size(); begin = end) {
        size_t nr_made = 0;
        #pragma omp parallel
        for (;;) {
            size_t i;
            #pragma omp critical
            i = nr_made < most_at_once && end < portions.size() ? end++ : portions.size();
            if (i == portions.size()) break;
            portions[i] = PackedColumns(add_rows(portions, portions[i], row, end_row, is_first_board_column, filter));
            #pragma omp critical
            nr_made += portions[i].size();
        }
        if (end == portions.size()) filter.end_block(end_row);
        PackedColumns made = portions.take_sorted(begin, end);
        covered_columns_.erase(made, end_row - 1);
        if (!use(made)) return false;
    }
    return true;
}

template <class Packed>
template <class Filter, class Use>
void RelativeProver<Packed>::add_board_column(List const& list, bool is_first_board_column, Filter& filter, Use const& use) {
    SortedLists const upside_down = make_upside_down(list);
    std::vector<size_t> const& nr_by_low_stones = list.nr_by_low_stones();
    size_t nr_total = 0, nr_done = 0;
    for (size_t nr_columns: nr_by_low_stones) nr_total += nr_columns;
    double next_message = seconds() + 60;
    std::vector<int> const bounds = strip_bounds(height_, NR_STRIPS);

    // Columns with different stones in the bottom rows stay different until these
    // rows are reached. So nearly no work is done twice
    for (size_t begin = 0; begin < nr_by_low_stones.size();) {
        size_t end = begin, nr_columns = 0;
        while (end < nr_by_low_stones.size() && (!nr_columns || nr_columns + nr_by_low_stones[end] <= columns_at_once_))
            nr_columns += nr_by_low_stones[end++];
        if (!nr_columns) break;
        PackedColumns columns = columns_with_low_stones(list, upside_down, begin, end);
        // A list can be used in parts, so the board column can start again
        filter.start_board_column();
        for (int i = 0; i < NR_STRIPS - 1; ++i)
            add_strip(std::move(columns), bounds[i], bounds[i+1], is_first_board_column, filter, [&](PackedColumns& made) {
                columns.swap(made);
                return true;
            });
        bool const goes_on = add_strip(std::move(columns), bounds[NR_STRIPS-1], height_, is_first_board_column, filter,
                                       [&](PackedColumns& made) {
            // Of a column and its upside down version one is stored
            #pragma omp parallel for schedule(static)
            for (size_t i = 0; i < made.size(); ++i) {
                Column column = format_.unpack(made[i]);
                --column.waste;
                Packed const finished = format_.pack(column);
                made[i] = std::min(finished, format_.upside_down(finished));
            }
            format_.sort_and_merge(made);
            return use(made);
        });
        if (!goes_on) return;
        begin = end;
        nr_done += nr_columns;
        if (!is_quiet_ && seconds() > next_message) {
            // "done" is followed by spaces to be as long as "columns"
            printf(" %-*s %10.0f%% done    %s%s\n", LABEL_LENGTH, (doing_ + ":").c_str(), 100. * nr_done / nr_total,
                   time_and_memory(start_).c_str(), portion_.c_str());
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
        return true;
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
        PackedColumns const columns = joined(used);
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
        result.append(joined(kept));
    }
    return result;
}

/* ========================================================================= */

template <class Packed>
void RelativeProver<Packed>::print_progress(std::string const& what, size_t nr_columns, std::string const& remark) const {
    if (is_quiet_) return;
    printf(" %-*s %11zu columns %s%s\n", LABEL_LENGTH, (what + ":").c_str(), nr_columns,
           time_and_memory(start_).c_str(), remark.c_str());
    fflush(stdout);
}

template <class Packed>
void RelativeProver<Packed>::make_left_parts(int most_width, bool keeps_all) {
    // Joining starts with at least this number of board columns
    int const first_needed = (search_.first_width + 1) / 2 - NR_AHEAD;
    left_parts_.push_back(empty_board());
    right_starts_.push_back(empty_board());
    LeftFilter filter(*this);
    int first_kept = 1;
    while (!period_ && static_cast<int>(left_parts_.size()) <= most_width) {
        int const width = left_parts_.size();
        doing_ = "left part, width " + aligned(width);
        List list = add_board_column(left_parts_.back(), width == 1, filter);
        print_progress(doing_, list.size());
        for (int earlier = first_kept; earlier < width; ++earlier)
            if (left_parts_[earlier].is_equal(list)) period_ = width - earlier;

        List starts = empty_list();
        for (size_t slice = 0; slice < list.nr_slices(); ++slice) {
            PackedColumns columns;
            list.read_slice(slice, [&](Packed packed) {
                Column const column = format_.unpack(packed);
                if (2 * (column.waste + column.nr_chains - NR_AHEAD) +
                    ahead_.from_complete(column.stones, column.open, NR_AHEAD) <= right_limit_)
                    columns.push_back(packed);
            });
            if (!columns.empty()) starts.append(columns);
        }
        right_starts_.push_back(std::move(starts));
        left_parts_.push_back(std::move(list));
        int const not_needed = width - 2;
        if (!keeps_all && not_needed > 0 && not_needed < first_needed) {
            left_parts_[not_needed] = empty_list();
            first_kept = not_needed + 1;
        }
    }
}

template <class Packed>
int RelativeProver<Packed>::left_index(int nr_board_columns) const {
    int const last = left_parts_.size() - 1;
    while (period_ && nr_board_columns >= last) nr_board_columns -= period_;
    return nr_board_columns;
}

template <class Packed>
int RelativeProver<Packed>::right_index(int nr_board_columns) const {
    return nr_board_columns <= NR_AHEAD ? nr_board_columns : left_index(nr_board_columns - NR_AHEAD) + NR_AHEAD;
}

template <class Packed>
auto RelativeProver<Packed>::add_last_board_columns(int width) -> std::vector<List> {
    int const nr_added = std::min(width, NR_AHEAD);
    std::vector<List> lists;
    for (int i = 0; i < nr_added; ++i) {
        RightFilter filter(*this, nr_added - 1 - i);
        lists.push_back(add_board_column(i ? lists.back() : right_starts_[left_index(width - nr_added)],
                                         width - nr_added + i == 0, filter));
    }
    return lists;
}

template <class Packed>
void RelativeProver<Packed>::make_right_parts() {
    right_parts_.push_back(empty_list());
    size_t nr_columns = 0;
    int const last = left_parts_.size() - 1;
    for (int width = 1; width < last + NR_AHEAD; ++width) {
        List list = std::move(add_last_board_columns(width).back());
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
        // The edge of the board. A left part can have negative relative waste, so this
        // is needed even if added_waste is more than budget_
        if (index_and_budget.first == 0)
            columns.push_back(format_.pack(Column{0, 0, 0, false, added_waste}));
        auto add = [&](Column column) {
            column.waste += added_waste;
            // The limit when they were made was for the highest budget
            if (2 * (column.waste + column.nr_chains) - count_runs(column.stones) <= right_limit_) columns.push_back(format_.pack(column));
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

// Right parts that are treated as one have the same waste and about the same number of
// stones in each strip. More groups drop more columns, but need bigger tables. In
// portions there is always room for more groups
template <class Packed>
auto RelativeProver<Packed>::group_right_parts(PackedColumns const& right_parts) const -> std::vector<RightGroup<Packed>> {
    std::map<std::vector<int>, RightGroup<Packed>> groups_by_key;
    std::vector<Rows> strips;
    std::vector<int> const bounds = strip_bounds(height_, NR_STRIPS);
    for (int i = 0; i < NR_STRIPS; ++i)
        strips.push_back((static_cast<Rows>(1) << bounds[i+1]) - (static_cast<Rows>(1) << bounds[i]));
    for (Packed packed: right_parts) {
        Column const column = format_.unpack(packed);
        Rows const stones = upside_down_rows(column.stones, height_);
        std::vector<int> key(1, column.nr_chains > 0);
        for (int i = 0; i + 1 < NR_STRIPS; ++i) key.push_back(count_rows(stones & strips[i]) / (uses_less_memory_ ? 1 : 2));
        key.push_back(column.waste);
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
template <class Use>
void RelativeProver<Packed>::join(List const& left, PackedColumns&& right_parts, std::string const& name, Use const& use) {
    std::vector<RightGroup<Packed>> groups = group_right_parts(right_parts);
    PackedColumns().swap(right_parts);
    if (groups.empty() || !left.size()) return;

    doing_ = name + ", 1 more board column";
    WithinLimitFilter first_filter(*this);
    List const between = add_board_column(left, false, first_filter);
    print_progress(doing_, between.size());
    if (!between.size()) return;

    size_t const nr_at_once = uses_less_memory_ ? NR_GROUPS_IN_PORTION : groups.size();
    size_t const nr_portions = (groups.size() + nr_at_once - 1) / nr_at_once;
    bool is_stopped = false;
    size_t nr_joined = 0;
    for (size_t portion = 0; portion < nr_portions && !is_stopped; ++portion) {
        doing_ = name + ", 2 more board columns";
        if (nr_portions > 1)
            portion_ = ", portion " + aligned(portion + 1, std::to_string(nr_portions).size()) + " of " + std::to_string(nr_portions);
        std::vector<RightGroup<Packed>> together;
        PackedColumns right_columns;
        for (size_t i = portion * nr_at_once; i < std::min(groups.size(), (portion + 1) * nr_at_once); ++i) {
            right_columns.insert(right_columns.end(), groups[i].columns.begin(), groups[i].columns.end());
            together.push_back(std::move(groups[i]));
        }
        ContactLookAhead look_ahead(format_, 1, NR_STRIPS, budget_, std::move(together));
        RowTree const right_tree(format_, right_columns, true);
        PackedColumns().swap(right_columns);
        JoiningFilter last_filter(look_ahead);
        add_board_column(between, false, last_filter, [&](PackedColumns const& columns) {
            nr_joined += columns.size();
            MemoryBlocks::get().give_pages_back();
            is_stopped = !use(between, columns, right_tree);
            return !is_stopped;
        });
    }
    portion_.clear();
    print_progress(name + ", 2 more board columns", nr_joined,
                   nr_portions > 1 ? ", " + std::to_string(nr_portions) + " portions" : "");
}

template <class Packed>
template <class Use>
bool RelativeProver<Packed>::find_fitting(PackedColumns const& columns, RowTree const& right_tree, Use const& use) const {
    if (PartMatcher(height_, RowTree(format_, columns, false), right_tree, budget_).find_lowest_waste() == INFINITE) return true;
    if (columns.size() == 1) return use(columns[0]);
    auto const middle = columns.begin() + columns.size() / 2;
    return find_fitting(PackedColumns(columns.begin(), middle), right_tree, use) &&
        find_fitting(PackedColumns(middle, columns.end()), right_tree, use);
}

template <class Packed>
int RelativeProver<Packed>::find_lowest_waste(int width_residue) {
    // From here on all combinations of lists repeat
    int const first_width = search_.first_width;
    int const last = left_parts_.size() - 1, most_width = first_width + last + 2 * period_ + NR_AHEAD;
    // Index is the place of the left list, then of the right list
    std::map<int, std::map<int, int>> budgets;
    for (int left_width = (first_width + 1) / 2; left_width <= most_width; ++left_width)
        for (int right_width = std::max(0, first_width - left_width); right_width < left_width; ++right_width) {
            int const width = left_width + right_width;
            if (width_residue >= 0 && width % 3 != width_residue) continue;
            int const left = left_index(left_width - NR_AHEAD), right = right_index(right_width);
            // Without a right part the edge of the board takes its place
            if (!left_parts_[left].size() || (right > 0 && !right_parts_[right].size())) continue;
            auto const inserted = budgets[left].emplace(right, budget(width));
            if (inserted.first->second != budget(width))
                throw std::logic_error("The same lists are used for widths with a different budget");
        }
    int lowest = INFINITE;
    for (auto const& left: budgets) {
        PackedColumns right_parts = gather_right_parts(left.second);
        // Without the edge of the board some widths would not be searched
        auto const edge = left.second.find(0);
        if (edge != left.second.end() &&
            !std::binary_search(right_parts.begin(), right_parts.end(), format_.pack(Column{0, 0, 0, false, budget_ - edge->second})))
            throw std::logic_error("The right edge of the board is missing");
        join(left_parts_[left.first], std::move(right_parts), "joining parts, left width " + aligned(left.first),
             [&](List const&, PackedColumns const& columns, RowTree const& right_tree) {
                 RowTree const left_tree(format_, columns, false);
                 lowest = std::min(lowest, PartMatcher(height_, left_tree, right_tree, budget_).find_lowest_waste());
                 return true;
             });
    }
    return lowest;
}

template <class Packed>
bool RelativeProver<Packed>::run() {
    char const* const which_widths = search_.only_multiples_of_3 ? " that is a multiple of 3" : "";
    if (!is_quiet_) {
        int const nr_threads = omp_get_max_threads();
        printf("Height = %2d, every width from %d up%s, %d thread%s\n",
               height_, search_.first_width, which_widths, nr_threads, nr_threads == 1 ? "" : "s");
        fflush(stdout);
    }
    make_left_parts(INT_MAX, false);
    // If nothing is left it stays that way
    if (period_ % 3 && left_parts_.back().size()) throw std::logic_error("The left parts don't repeat after a multiple of 3 board columns");
    make_right_parts();
    bool is_expected = true;
    if (search_.finds_equal) {
        for (int residue = 0; residue < (search_.only_multiples_of_3 ? 1 : 3); ++residue)
            is_expected &= find_lowest_waste(residue) == budget_;
        printf(is_expected ?
               "Height %2d: finds as many liberties as the formula for every width from %2d up%s" :
               "Height %2d: PROGRAM ERROR, does not find as many liberties as the formula for every width from %2d up%s",
               height_, search_.first_width, which_widths);
    } else {
        is_expected = find_lowest_waste(search_.only_multiples_of_3 ? 0 : -1) == INFINITE;
        printf(is_expected ?
               "Height %2d: PROVEN, no group has more liberties than the formula for any width from %2d up%s" :
               "Height %2d: NOT PROVEN for every width from %2d up%s. A left and a right part together beat the formula. "
               "They may be several groups that are counted as one group",
               height_, search_.first_width, which_widths);
    }
    printf(" %s\n", time_and_memory(start_).c_str());
    if (is_expected && !search_.finds_equal && !search_.only_multiples_of_3)
        printf("  %s (%s)\n", GeneralRule::of_formula(height_, search_.first_width).text().c_str(), used_time(start_, start_user_).c_str());
    return is_expected;
}

// See "Going back" and "Showing a group" in README.md
template <class Packed>
bool RelativeProver<Packed>::show_group() {
    int const width = search_.first_width, right_width = width / 2, left_width = width - right_width;
    if (!is_quiet_) {
        printf(" Looking for a group on %dx%d, limit %d (see \"Showing a group\" in README.md)\n", width, height_, limit_);
        fflush(stdout);
    }
    make_left_parts(left_width - NR_AHEAD, true);
    std::vector<List> last_right = add_last_board_columns(right_width);
    std::vector<CompleteColumns> left, turned_right;
    for (int i = 1; i <= left_width - NR_AHEAD; ++i) left.emplace_back(format_, left_parts_[left_index(i)], i);
    for (int i = 1; i <= right_width - NR_AHEAD; ++i) turned_right.emplace_back(format_, left_parts_[left_index(i)], i);
    for (List const& list: last_right) turned_right.emplace_back(format_, list, turned_right.size() + 1);

    PackedColumns right_parts;
    for (Packed packed: last_right.back().read_all()) {
        right_parts.push_back(packed);
        right_parts.push_back(format_.upside_down(packed));
    }
    format_.sort_and_merge(right_parts);

    Stones group;
    int waste = 0;
    GoBack<CompleteColumns> go_back(height_, budget_ + width, [&](Stones const& stones, int found_waste) {
        group = stones;
        waste = found_waste;
        return -1;
    });
    join(left_parts_[left_index(left_width - NR_AHEAD)], std::move(right_parts), "joining parts",
         [&](List const& between, PackedColumns const& columns, RowTree const& right_tree) {
             return find_fitting(columns, right_tree, [&](Packed packed) {
                 List fitting = empty_list();
                 fitting.append(PackedColumns(1, packed));
                 std::vector<CompleteColumns> complete_left = left;
                 complete_left.emplace_back(format_, between, left_width - 1);
                 complete_left.emplace_back(format_, fitting, left_width);
                 return go_back.search(complete_left, turned_right);
             });
         });
    if (group.empty()) return false;
    if (search_.finds_equal && waste < budget_ + width) throw std::logic_error("A group beats the formula, but the proof did not find it");
    show(group, height_, waste, start_);
    return true;
}

#endif /* RELATIVE_PROVER_HPP */
