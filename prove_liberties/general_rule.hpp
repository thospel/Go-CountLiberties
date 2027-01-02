// The rule for the number of liberties on every wider board of the same height

#ifndef GENERAL_RULE_HPP
#define GENERAL_RULE_HPP

#include <algorithm>
#include <cstddef>
#include <numeric>
#include <string>
#include <vector>

#include "waste_limits.hpp"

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
        // Equal steps are the same as a single one
        if (std::count(steps_.begin(), steps_.end(), steps_[0]) == static_cast<std::ptrdiff_t>(steps_.size())) steps_.resize(1);
    }
    // The rule that gives the numbers of the formula from first_width up. first_width must
    // be at least 4, and for a height that is a multiple of 3 also at least height - 2.
    // From there on the steps of the formula repeat after 3 widths
    static GeneralRule of_formula(int height, int first_width) {
        std::vector<int> liberties;
        for (int width = first_width; width <= first_width + 3; ++width) liberties.push_back(formula_liberties(height, width));
        GeneralRule rule(liberties, 1);
        rule.first_width_ = first_width;
        return rule;
    }

    int first_width() const { return first_width_; }
    int liberties(int width) const {
        int const nr_steps = steps_.size(), nr_widths = width - first_width_;
        auto const end_rest = steps_.begin() + nr_widths % nr_steps;
        return first_liberties_ + nr_widths / nr_steps * std::accumulate(steps_.begin(), steps_.end(), 0) +
            std::accumulate(steps_.begin(), end_rest, 0);
    }
    // For example: General rule for width >= 4: 16 [+4 +6 +3]
    // These are the first width, its number of liberties and the steps after it
    std::string text() const {
        std::string text = "General rule for width >= " + std::to_string(first_width_) + ": " +
            std::to_string(first_liberties_) + " [";
        for (size_t i = 0; i < steps_.size(); ++i) text += (i ? " +" : "+") + std::to_string(steps_[i]);
        return text + "]";
    }

  private:
    int first_width_, first_liberties_;
    // How many liberties the width after the first one adds, the width after that, and so
    // on. After the last step the first one follows again
    std::vector<int> steps_;
};

#endif /* GENERAL_RULE_HPP */
