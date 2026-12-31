// The actions look, show and count of the program, and what they print

#ifndef GROUP_ACTIONS_HPP
#define GROUP_ACTIONS_HPP

#include <algorithm>
#include <cstdio>
#include <random>
#include <stdexcept>
#include <string>
#include <vector>

#include <omp.h>
#include <sys/resource.h>

#include "board_rules.hpp"
#include "group_search.hpp"

enum class Action { CONFIRM, LOOK, SHOW, COUNT };

struct GroupOptions {
    Action action;
    // 0: every width for look and count, and the square board for show
    int width;
    bool must_cover, is_quiet;
};

class GroupActions {
  public:
    GroupActions(int height, GroupOptions const& options) : height_{height}, options_(options) {}
    // False if a group has more liberties than the formula
    bool run();

  private:
    // Up to this width the formula is different, so these boards need their own limits
    static int const MOST_NARROW = 3;

    void print_header() const;
    void print_width(GroupSearch const& search, GroupSearch::BestGroups const& best) const;
    // The columns after x board columns are the same as after same_as board columns
    void print_general_rule(int x, int same_as) const;
    std::string used_time() const;
    // Adds board columns and prints the result for each width from first_width on.
    // Stops after last_width, or if that is 0 as soon as everything is known
    void search_widths(GroupSearch& search, int first_width, int last_width);
    void show_group();

    int const height_;
    GroupOptions const options_;
    double const start_ = seconds(), start_user_ = user_seconds();
    // The highest number of liberties for width 1, 2, ...
    std::vector<int> most_liberties_;
    bool is_formula_right_ = true;

    static double user_seconds() {
        rusage usage;
        getrusage(RUSAGE_SELF, &usage);
        return usage.ru_utime.tv_sec + usage.ru_utime.tv_usec / 1e6;
    }
};

inline void GroupActions::print_header() const {
    int const nr_threads = omp_get_max_threads();
    int const width = options_.width ? options_.width : height_;
    // S stones have at most 2S + 2 liberties
    printf("Height = %2d, %dx%d will be in [%d, %d], %d thread%s\n",
           height_, width, height_, formula_liberties(height_, width),
           std::min(2 * (height_ * width + 1) / 3, height_ * width - 1), nr_threads, nr_threads == 1 ? "" : "s");
}

inline void GroupActions::print_width(GroupSearch const& search, GroupSearch::BestGroups const& best) const {
    if (best.liberties < 0)
        printf(" width %2d: none above%4d", search.width(), formula_liberties(height_, search.width()));
    else
        printf(" width %2d:%4d", search.width(), best.liberties);
    if (options_.action == Action::COUNT || best.liberties > formula_liberties(height_, search.width()))
        printf(", %20s group%s", to_string(best.count).c_str(), best.count == 1 ? " " : "s");
    printf(" (%6.1f s,%10zu columns,%9.0f KiB)\n", seconds() - start_, search.nr_columns(), peak_megabytes() * 1024);
    fflush(stdout);
}

inline std::string GroupActions::used_time() const {
    char text[100];
    int const nr_threads = omp_get_max_threads();
    snprintf(text, sizeof text, "%d * %.1fs user, %.1fs real",
             nr_threads, (user_seconds() - start_user_) / nr_threads, seconds() - start_);
    return text;
}

inline void GroupActions::print_general_rule(int x, int same_as) const {
    // The steps from width first to first + 1, and so on
    int first = same_as;
    std::vector<int> steps;
    auto step = [&](int width) { return most_liberties_[width] - most_liberties_[width - 1]; };
    for (int width = same_as; width < x; ++width) steps.push_back(step(width));
    // The rule can start earlier than the columns repeat
    for (; first > 1 && step(first - 1) == steps.back(); --first) std::rotate(steps.begin(), steps.end() - 1, steps.end());
    printf("  General rule for width >= %d: %d [", first, most_liberties_[first - 1]);
    for (size_t i = 0; i < steps.size(); ++i) printf("%s+%d", i ? " " : "", steps[i]);
    printf("] (%s)\n", used_time().c_str());
}

inline void GroupActions::search_widths(GroupSearch& search, int first_width, int last_width) {
    bool const looks = options_.action == Action::LOOK;
    while (!last_width || search.width() < last_width) {
        search.add_board_column();
        int const width = search.width();
        int const same_as = last_width ? 0 : search.same_as_width();
        if (width < first_width) continue;
        GroupSearch::BestGroups const best = search.best_groups();
        int const formula = formula_liberties(height_, width);
        if (best.liberties < 0 && !looks)
            throw std::logic_error("Did not find a group with as many liberties as the formula");
        if (best.liberties > formula) is_formula_right_ = false;
        most_liberties_.push_back(best.liberties);
        if (!options_.is_quiet || best.liberties > formula) print_width(search, best);
        if (last_width) continue;
        if (looks && !search.nr_columns()) return;
        if (same_as >= first_width && width >= height_) {
            if (!looks) print_general_rule(width, same_as);
            return;
        }
    }
}

inline void GroupActions::show_group() {
    int const width = options_.width ? options_.width : height_;
    bool const is_narrow = width <= MOST_NARROW;
    GroupSearch search(height_, is_narrow ? 1 : MOST_NARROW + 1, is_narrow ? width : WasteLimits::EVERY_WIDTH,
                       0, options_.must_cover, true);
    while (search.width() < width) search.add_board_column();
    GroupSearch::BestGroups const best = search.best_groups();
    if (best.liberties > formula_liberties(height_, width)) is_formula_right_ = false;
    std::random_device device;
    std::mt19937_64 random((static_cast<uint64_t>(device()) << 32) | device());
    Stones const stones = search.random_best_group(random);
    printf("A random one of the %s group%s that %s:\n", to_string(best.count).c_str(), best.count == 1 ? "" : "s",
           options_.must_cover ? "cover the board and have the most liberties" : "have the most liberties");
    show(stones, height_, waste_of_liberties(height_, width, best.liberties), start_);
}

inline bool GroupActions::run() {
    if (!options_.is_quiet) print_header();
    if (options_.action == Action::SHOW) show_group();
    else {
        int const added_liberties = options_.action == Action::LOOK ? 1 : 0;
        int const last_narrow = options_.width ? std::min(options_.width, int{MOST_NARROW}) : MOST_NARROW;
        {
            GroupSearch narrow(height_, 1, last_narrow, added_liberties, options_.must_cover);
            search_widths(narrow, 1, last_narrow);
        }
        if (!options_.width || options_.width > MOST_NARROW) {
            GroupSearch search(height_, MOST_NARROW + 1, WasteLimits::EVERY_WIDTH, added_liberties, options_.must_cover);
            search_widths(search, MOST_NARROW + 1, options_.width);
        }
        if (options_.action == Action::LOOK && is_formula_right_)
            printf("  No group has more liberties than the formula on boards of height %d and %s (%s)\n", height_,
                   options_.width ? ("width 1 to " + std::to_string(options_.width)).c_str() : "every width",
                   used_time().c_str());
        else if (options_.width) printf("  Widths 1 to %d are done (%s)\n", options_.width, used_time().c_str());
    }
    if (!is_formula_right_)
        printf("The formula is WRONG: a group has more liberties\n");
    fflush(stdout);
    return is_formula_right_;
}

#endif /* GROUP_ACTIONS_HPP */
