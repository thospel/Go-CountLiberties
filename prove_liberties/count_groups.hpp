// The option --count of the program: for each width, prints the highest number of
// liberties and how many groups have that many. Can also show one of these groups, and a
// recurrence for the number of groups

#ifndef COUNT_GROUPS_HPP
#define COUNT_GROUPS_HPP

#include <algorithm>
#include <cstdio>
#include <memory>
#include <random>
#include <stdexcept>
#include <string>
#include <vector>

#include <omp.h>

#include "big_number.hpp"
#include "board_rules.hpp"
#include "count_recurrence.hpp"
#include "general_rule.hpp"
#include "group_search.hpp"

struct CountOptions {
    // The wanted results. If not given: every width, and show a group on the square board
    WidthRange widths;
    bool shows_group, must_cover, is_quiet, shows_recurrence;
};

class GroupCounter {
  public:
    GroupCounter(int height, CountOptions const& options) : height_{height}, options_(options) {}
    // False if a group has more liberties than the formula
    bool run();

  private:
    // Up to this width the formula is different, so these boards need their own limits
    static int const LAST_NARROW_WIDTH = 3;
    // When the columns repeat, there are 3 ways to do the rest of the board columns. Up to
    // this number it is fastest to search on
    static int const MOST_TO_SEARCH = 10;
    // Up to this number it is fastest to add counts, and for more to use a recurrence. At
    // heights 14 to 20 both took as long for 330 to 950 board columns
    static int const MOST_TO_ADD = 500;

    void print_header() const;
    // For boards without a search, search is null
    void print_width(int width, int liberties, BigNumber const& count, GroupSearch const* search) const;
    void print_general_rule() const;
    void print_done(int last_width) const;
    // Handles the result for the present width of the search
    void add_result(GroupSearch const& search);
    // Adds board columns and prints the result for each width, until last_width or until
    // the columns repeat and the rest is faster without search. If last_width is 0 it stops
    // when the square board is done and the general rule is known. True if it stopped at
    // columns that repeat
    bool search_widths(GroupSearch& search, int last_width);
    // For a search that stopped at columns that repeat: stores the steps of 3 more board
    // columns. Uses these for the recurrence, if that is asked, and for the widths that are
    // still wanted
    void finish_without_search(std::unique_ptr<GroupSearch> search);
    // Chooses a best group for each of these widths
    void choose_groups(GroupSearch const& search, WidthRange widths);
    // Does everything for the boards of at most LAST_NARROW_WIDTH, or for wider boards
    void search_narrow_boards();
    void search_wide_boards();
    WidthRange solution_widths() const { return options_.widths.is_given() ? options_.widths : WidthRange{height_, height_}; }

    int const height_;
    CountOptions const options_;
    double const start_ = seconds(), start_user_ = user_seconds();
    // The highest number of liberties for width 1, 2, ..., for all boards that were searched
    std::vector<int> most_liberties_;
    // The number of best groups for these widths
    std::vector<BigNumber> counts_;
    // Known if the columns repeat
    std::unique_ptr<GeneralRule> general_rule_;
    bool is_formula_right_ = true;
    // The groups to show
    struct Solution { Stones stones; int waste; };
    std::vector<Solution> solutions_;
};

inline void GroupCounter::print_header() const {
    int const nr_threads = omp_get_max_threads();
    int const width = solution_widths().last;
    // S stones have at most 2S + 2 liberties
    printf("Height = %2d, %dx%d will be in [%d, %d], %d thread%s\n",
           height_, width, height_, formula_liberties(height_, width),
           std::min(2 * (height_ * width + 1) / 3, height_ * width - 1), nr_threads, nr_threads == 1 ? "" : "s");
}

inline void GroupCounter::print_width(int width, int liberties, BigNumber const& count, GroupSearch const* search) const {
    // Without --width the search stops long before width 100
    int const nr_width_digits = std::max<int>(2, std::to_string(options_.widths.last).size());
    int const nr_liberties_digits = std::max<int>(3, std::to_string(formula_liberties(height_, solution_widths().last)).size());
    // On wide boards the number of groups can have many digits
    int const nr_count_digits = options_.widths.last > 30 ? 39 : 20;
    printf(" width %*d: %*d, %*s group%s", nr_width_digits, width, nr_liberties_digits, liberties, nr_count_digits,
           count.to_string().c_str(), count == 1 ? " " : "s");
    if (search)
        printf(" (%6.1f s,%10zu columns,%9.0f KiB)", seconds() - start_, search->nr_columns(), peak_megabytes() * 1024);
    printf("\n");
    fflush(stdout);
}

inline void GroupCounter::print_general_rule() const {
    printf("  %s (%s)\n", general_rule_->text().c_str(), used_time(start_, start_user_).c_str());
}

inline void GroupCounter::print_done(int last_width) const {
    if (!options_.is_quiet) printf("  Widths 1 to %d are done (%s)\n", last_width, used_time(start_, start_user_).c_str());
}

inline void GroupCounter::add_result(GroupSearch const& search) {
    int const width = search.width(), formula = formula_liberties(height_, width);
    GroupSearch::BestGroups const best = search.best_groups(width);
    if (best.liberties < 0)
        throw std::logic_error("Did not find a group with as many liberties as the formula");
    bool const beats_formula = best.liberties > formula;
    if (beats_formula) is_formula_right_ = false;
    most_liberties_.push_back(best.liberties);
    counts_.push_back(to_big_number(best.count));
    if (!options_.is_quiet || options_.widths.has(width) || beats_formula)
        print_width(width, best.liberties, counts_.back(), &search);
}

inline bool GroupCounter::search_widths(GroupSearch& search, int last_width) {
    while (!last_width || search.width() < last_width || options_.shows_recurrence) {
        search.add_board_column();
        int const width = search.width();
        int const earlier_width = search.earlier_width_with_same_columns();
        // The narrow boards have their own search
        if (width <= LAST_NARROW_WIDTH) continue;
        add_result(search);
        if (earlier_width <= LAST_NARROW_WIDTH) continue;
        if (!general_rule_) general_rule_.reset(new GeneralRule(most_liberties_, earlier_width));
        if (!last_width) {
            if (width >= height_) return true;
            continue;
        }
        // Choosing a group needs the columns of every width
        if (options_.shows_group && width < last_width) continue;
        if (options_.shows_recurrence || last_width - width > MOST_TO_SEARCH) return true;
    }
    return false;
}

inline void GroupCounter::finish_without_search(std::unique_ptr<GroupSearch> search) {
    ColumnSteps const steps = search->add_repeating_board_columns([&]() { add_result(*search); });
    // The limits use much memory
    search.reset();
    print_general_rule();
    int const first_width = std::max<int>(options_.widths.first, most_liberties_.size() + 1), last_width = options_.widths.last;
    bool const wants_more = first_width <= last_width;
    std::vector<BigNumber> counts;
    std::string method;
    if (options_.shows_recurrence || last_width - steps.width > MOST_TO_ADD) {
        CountRecurrences const recurrences(steps, counts_);
        if (options_.shows_recurrence) recurrences.print();
        if (wants_more) counts = recurrences.counts(first_width, last_width);
        method = options_.shows_recurrence ? "Calculated with the recurrence" :
            "The columns repeat every 3 board columns. Wider boards are calculated with a recurrence";
    } else if (wants_more) {
        counts = counts_by_adding(steps, first_width, last_width);
        method = "The columns repeat every 3 board columns. For wider boards only the counts are added";
    }
    if (!wants_more) return;
    printf("  %s (%s):\n", method.c_str(), used_time(start_, start_user_).c_str());
    for (int width = first_width; width <= last_width; ++width)
        print_width(width, general_rule_->liberties(width), counts[width - first_width], nullptr);
}

inline void GroupCounter::choose_groups(GroupSearch const& search, WidthRange widths) {
    std::random_device device;
    std::mt19937_64 random((static_cast<uint64_t>(device()) << 32) | device());
    for (int width = widths.first; width <= widths.last; ++width)
        solutions_.push_back(Solution{search.random_best_group(width, random),
                                      waste_of_liberties(height_, width, search.best_groups(width).liberties)});
}

inline void GroupCounter::search_narrow_boards() {
    int const last_width = options_.widths.is_given() && !options_.shows_recurrence ?
        std::min(options_.widths.last, int{LAST_NARROW_WIDTH}) : LAST_NARROW_WIDTH;
    WidthRange const chosen(solution_widths().first, std::min(solution_widths().last, last_width));
    bool const chooses_group = options_.shows_group && chosen.first <= chosen.last;
    GroupSearch search(height_, 1, last_width, 0, options_.must_cover, chooses_group);
    while (search.width() < last_width) {
        search.add_board_column();
        add_result(search);
    }
    if (chooses_group) choose_groups(search, chosen);
}

inline void GroupCounter::search_wide_boards() {
    WidthRange const chosen(std::max(solution_widths().first, LAST_NARROW_WIDTH + 1), solution_widths().last);
    bool const chooses_group = options_.shows_group && chosen.first <= chosen.last;
    std::unique_ptr<GroupSearch> search(
        new GroupSearch(height_, LAST_NARROW_WIDTH + 1, WasteLimits::EVERY_WIDTH, 0, options_.must_cover, chooses_group));
    bool const is_repeating = search_widths(*search, options_.widths.last);
    if (chooses_group) choose_groups(*search, chosen);
    if (!is_repeating) print_done(options_.widths.last);
    else if (options_.widths.is_given() || options_.shows_recurrence) finish_without_search(std::move(search));
    else print_general_rule();
}

inline bool GroupCounter::run() {
    if (!options_.is_quiet) print_header();
    search_narrow_boards();
    if (!options_.widths.is_given() || options_.widths.last > LAST_NARROW_WIDTH || options_.shows_recurrence)
        search_wide_boards();
    else
        print_done(options_.widths.last);
    for (Solution const& solution: solutions_) show(solution.stones, height_, solution.waste, start_);
    if (!is_formula_right_)
        printf("The formula is WRONG: a group has more liberties\n");
    fflush(stdout);
    return is_formula_right_;
}

#endif /* COUNT_GROUPS_HPP */
