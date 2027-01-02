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

    void print_header() const;
    void print_width(GroupSearch const& search, GroupSearch::BestGroups const& best) const;
    void print_general_rule(GeneralRule const& rule) const;
    // Adds board columns and prints the result for each width from first_width on.
    // Stops after last_width, or if that is 0 as soon as the square board is done
    // and the general rule is known. True if the columns are known to repeat after the
    // last board column
    bool search_widths(GroupSearch& search, int first_width, int last_width);
    // Adds board columns until the columns repeat, if they don't already. Then prints the
    // recurrence for the number of best groups
    void find_recurrence(std::unique_ptr<GroupSearch> search, bool is_repeating);
    // Does search_widths() for the boards from first_width on, with their own limits. Then
    // chooses a group for each of these widths that is in solution_widths(), and does
    // find_recurrence() if that is asked and these are not the narrow boards
    void search_and_choose(int first_width, int last_width);
    WidthRange solution_widths() const { return options_.widths.is_given() ? options_.widths : WidthRange{height_, height_}; }

    int const height_;
    CountOptions const options_;
    double const start_ = seconds(), start_user_ = user_seconds();
    // The highest number of liberties for width 1, 2, ...
    std::vector<int> most_liberties_;
    // The number of best groups for these widths, and for a recurrence also for some more
    std::vector<BigNumber> counts_;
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

inline void GroupCounter::print_width(GroupSearch const& search, GroupSearch::BestGroups const& best) const {
    // Without --width the search stops long before width 100
    int const nr_width_digits = std::max<int>(2, std::to_string(options_.widths.last).size());
    int const nr_liberties_digits = std::max<int>(3, std::to_string(formula_liberties(height_, solution_widths().last)).size());
    // On wide boards the number of groups can have as many digits as the highest 128 bits number
    int const nr_count_digits = options_.widths.last > 30 ? 39 : 20;
    printf(" width %*d: %*d, %*s group%s (%6.1f s,%10zu columns,%9.0f KiB)\n",
           nr_width_digits, search.width(), nr_liberties_digits, best.liberties,
           nr_count_digits, to_string(best.count).c_str(), best.count == 1 ? " " : "s",
           seconds() - start_, search.nr_columns(), peak_megabytes() * 1024);
    fflush(stdout);
}

inline void GroupCounter::print_general_rule(GeneralRule const& rule) const {
    printf("  %s (%s)\n", rule.text().c_str(), used_time(start_, start_user_).c_str());
}

inline bool GroupCounter::search_widths(GroupSearch& search, int first_width, int last_width) {
    while (!last_width || search.width() < last_width) {
        search.add_board_column();
        int const width = search.width();
        int const earlier_width = last_width ? 0 : search.earlier_width_with_same_columns();
        if (width < first_width) continue;
        GroupSearch::BestGroups const best = search.best_groups(width);
        int const formula = formula_liberties(height_, width);
        if (best.liberties < 0)
            throw std::logic_error("Did not find a group with as many liberties as the formula");
        if (best.liberties > formula) is_formula_right_ = false;
        most_liberties_.push_back(best.liberties);
        counts_.push_back(to_big_number(best.count));
        bool const is_wanted = options_.widths.is_given() && width >= options_.widths.first;
        if (!options_.is_quiet || is_wanted || best.liberties > formula) print_width(search, best);
        if (last_width) continue;
        if (earlier_width >= first_width && width >= height_) {
            print_general_rule(GeneralRule(most_liberties_, earlier_width));
            return true;
        }
    }
    if (last_width == options_.widths.last && last_width >= first_width && !options_.is_quiet)
        printf("  Widths 1 to %d are done (%s)\n", last_width, used_time(start_, start_user_).c_str());
    return false;
}

inline void GroupCounter::find_recurrence(std::unique_ptr<GroupSearch> search, bool is_repeating) {
    while (!is_repeating) {
        search->add_board_column();
        int const width = search->width();
        // The narrow boards have their own search
        if (width > LAST_NARROW_WIDTH) counts_.push_back(to_big_number(search->best_groups(width).count));
        is_repeating = search->earlier_width_with_same_columns() > LAST_NARROW_WIDTH;
    }
    ColumnSteps const steps = search->add_repeating_board_columns();
    // The limits use much memory
    search.reset();
    CountRecurrences(steps, counts_).print();
}

inline void GroupCounter::search_and_choose(int first_width, int last_width) {
    bool const is_narrow = first_width <= LAST_NARROW_WIDTH;
    WidthRange chosen = solution_widths();
    chosen.first = std::max(chosen.first, first_width);
    if (is_narrow) chosen.last = std::min(chosen.last, int{LAST_NARROW_WIDTH});
    bool const chooses_group = options_.shows_group && chosen.first <= chosen.last;
    std::unique_ptr<GroupSearch> search(
        new GroupSearch(height_, first_width, is_narrow ? last_width : WasteLimits::EVERY_WIDTH,
                        0, options_.must_cover, chooses_group));
    bool const is_repeating = search_widths(*search, first_width, last_width);
    if (chooses_group) {
        std::random_device device;
        std::mt19937_64 random((static_cast<uint64_t>(device()) << 32) | device());
        for (int width = chosen.first; width <= chosen.last; ++width)
            solutions_.push_back(Solution{search->random_best_group(width, random),
                                          waste_of_liberties(height_, width, search->best_groups(width).liberties)});
    }
    if (options_.shows_recurrence && !is_narrow) find_recurrence(std::move(search), is_repeating);
}

inline bool GroupCounter::run() {
    if (!options_.is_quiet) print_header();
    search_and_choose(1, options_.widths.is_given() ? std::min(options_.widths.last, int{LAST_NARROW_WIDTH}) : LAST_NARROW_WIDTH);
    if (!options_.widths.is_given() || options_.widths.last > LAST_NARROW_WIDTH || options_.shows_recurrence)
        search_and_choose(LAST_NARROW_WIDTH + 1, options_.widths.last);
    for (Solution const& solution: solutions_) show(solution.stones, height_, solution.waste, start_);
    if (!is_formula_right_)
        printf("The formula is WRONG: a group has more liberties\n");
    fflush(stdout);
    return is_formula_right_;
}

#endif /* COUNT_GROUPS_HPP */
