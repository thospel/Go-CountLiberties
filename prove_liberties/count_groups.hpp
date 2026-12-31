// The option --count of the program: for each width, prints the highest number of
// liberties and how many groups have that many. Can also show one of these groups

#ifndef COUNT_GROUPS_HPP
#define COUNT_GROUPS_HPP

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

struct CountOptions {
    // The last width, and also the width of the group that is shown. 0: every width, and
    // show a group on the square board
    int width;
    bool shows_group, must_cover, is_quiet;
};

// Gives the highest number of liberties for every width from first_width() on. The steps
// from each width to the next one repeat
class GeneralRule {
  public:
    // most_liberties has the highest number of liberties for width 1, 2, ... The search
    // had the same columns after the last one of these widths as after earlier_width
    GeneralRule(std::vector<int> const& most_liberties, int earlier_width) : first_width_{earlier_width} {
        auto step = [&](int width) { return most_liberties[width] - most_liberties[width - 1]; };
        int const last_width = most_liberties.size();
        for (int width = earlier_width; width < last_width; ++width) steps_.push_back(step(width));
        // The steps can already repeat before the columns do
        for (; first_width_ > 1 && step(first_width_ - 1) == steps_.back(); --first_width_)
            std::rotate(steps_.begin(), steps_.end() - 1, steps_.end());
        first_liberties_ = most_liberties[first_width_ - 1];
    }

    int first_width() const { return first_width_; }
    int liberties(int width) const {
        int liberties = first_liberties_;
        for (int i = 0; i < width - first_width_; ++i) liberties += steps_[i % steps_.size()];
        return liberties;
    }
    // The number of liberties for the first width and the steps after it, for example
    // 16 [+4 +6 +3]
    std::string text() const {
        std::string text = std::to_string(first_liberties_) + " [";
        for (size_t i = 0; i < steps_.size(); ++i) text += (i ? " +" : "+") + std::to_string(steps_[i]);
        return text + "]";
    }

  private:
    int first_width_, first_liberties_;
    // How many liberties the width after the first one adds, the width after that, and so
    // on. After the last step the first one follows again
    std::vector<int> steps_;
};

/* ========================================================================= */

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
    std::string used_time() const;
    // Adds board columns and prints the result for each width from first_width on.
    // Stops after last_width, or if that is 0 as soon as the square board is done
    // and the general rule is known
    void search_widths(GroupSearch& search, int first_width, int last_width);
    // Does search_widths() for the boards from first_width on, with their own limits, and
    // chooses a group if solution_width() is one of these widths
    void search_and_choose(int first_width, int last_width);
    int solution_width() const { return options_.width ? options_.width : height_; }

    int const height_;
    CountOptions const options_;
    double const start_ = seconds(), start_user_ = user_seconds();
    // The highest number of liberties for width 1, 2, ...
    std::vector<int> most_liberties_;
    bool is_formula_right_ = true;
    // The group to show
    Stones solution_;
    int solution_waste_ = 0;

    static double user_seconds() {
        rusage usage;
        getrusage(RUSAGE_SELF, &usage);
        return usage.ru_utime.tv_sec + usage.ru_utime.tv_usec / 1e6;
    }
};

inline void GroupCounter::print_header() const {
    int const nr_threads = omp_get_max_threads();
    int const width = solution_width();
    // S stones have at most 2S + 2 liberties
    printf("Height = %2d, %dx%d will be in [%d, %d], %d thread%s\n",
           height_, width, height_, formula_liberties(height_, width),
           std::min(2 * (height_ * width + 1) / 3, height_ * width - 1), nr_threads, nr_threads == 1 ? "" : "s");
}

inline void GroupCounter::print_width(GroupSearch const& search, GroupSearch::BestGroups const& best) const {
    printf(" width %2d:%4d, %20s group%s (%6.1f s,%10zu columns,%9.0f KiB)\n",
           search.width(), best.liberties, to_string(best.count).c_str(), best.count == 1 ? " " : "s",
           seconds() - start_, search.nr_columns(), peak_megabytes() * 1024);
    fflush(stdout);
}

inline std::string GroupCounter::used_time() const {
    char text[100];
    int const nr_threads = omp_get_max_threads();
    snprintf(text, sizeof text, "%d * %.1fs user, %.1fs real",
             nr_threads, (user_seconds() - start_user_) / nr_threads, seconds() - start_);
    return text;
}

inline void GroupCounter::print_general_rule(GeneralRule const& rule) const {
    printf("  General rule for width >= %d: %s (%s)\n", rule.first_width(), rule.text().c_str(), used_time().c_str());
}

inline void GroupCounter::search_widths(GroupSearch& search, int first_width, int last_width) {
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
        if (!options_.is_quiet || best.liberties > formula) print_width(search, best);
        if (last_width) continue;
        if (earlier_width >= first_width && width >= height_) {
            print_general_rule(GeneralRule(most_liberties_, earlier_width));
            return;
        }
    }
}

inline void GroupCounter::search_and_choose(int first_width, int last_width) {
    bool const is_narrow = first_width <= LAST_NARROW_WIDTH;
    bool const chooses_group = options_.shows_group && solution_width() >= first_width &&
        (!is_narrow || solution_width() <= LAST_NARROW_WIDTH);
    GroupSearch search(height_, first_width, is_narrow ? last_width : WasteLimits::EVERY_WIDTH,
                       0, options_.must_cover, chooses_group);
    search_widths(search, first_width, last_width);
    if (!chooses_group) return;

    int const width = solution_width();
    solution_waste_ = waste_of_liberties(height_, width, search.best_groups(width).liberties);
    std::random_device device;
    std::mt19937_64 random((static_cast<uint64_t>(device()) << 32) | device());
    solution_ = search.random_best_group(width, random);
}

inline bool GroupCounter::run() {
    if (!options_.is_quiet) print_header();
    search_and_choose(1, options_.width ? std::min(options_.width, int{LAST_NARROW_WIDTH}) : LAST_NARROW_WIDTH);
    if (!options_.width || options_.width > LAST_NARROW_WIDTH) search_and_choose(LAST_NARROW_WIDTH + 1, options_.width);
    if (options_.width && !options_.is_quiet)
        printf("  Widths 1 to %d are done (%s)\n", options_.width, used_time().c_str());
    if (options_.shows_group) show(solution_, height_, solution_waste_, start_);
    if (!is_formula_right_)
        printf("The formula is WRONG: a group has more liberties\n");
    fflush(stdout);
    return is_formula_right_;
}

#endif /* COUNT_GROUPS_HPP */
