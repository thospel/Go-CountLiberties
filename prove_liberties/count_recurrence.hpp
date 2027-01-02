// The number of best groups on wide boards, calculated from the repeating steps of the
// search. Either by adding counts for every 3 board columns, or with a recurrence that is
// found and proven for every wider board of the same height. The section "Recurrences for
// the number of best groups" in README.md explains the method

#ifndef COUNT_RECURRENCE_HPP
#define COUNT_RECURRENCE_HPP

#include <algorithm>
#include <array>
#include <cstddef>
#include <cstdint>
#include <cstdio>
#include <functional>
#include <random>
#include <stdexcept>
#include <string>
#include <unordered_map>
#include <utility>
#include <vector>

#include <omp.h>

#include "big_number.hpp"
#include "board_rules.hpp"
#include "group_search.hpp"
#include "recurrence.hpp"

inline BigNumber to_big_number(GroupCount count) {
    return BigNumber(std::vector<uint64_t>{static_cast<uint64_t>(count), static_cast<uint64_t>(count >> 64), 0});
}

/* ========================================================================= */

// A list of numbers that all have the same number of words. They are like those of
// BigNumber, but what doesn't fit is dropped
class NumberList {
  public:
    NumberList(size_t size, size_t nr_words) : nr_words_{nr_words}, words_(size * nr_words, 0) {}

    size_t size() const { return words_.size() / nr_words_; }
    size_t nr_words() const { return nr_words_; }
    // The words of a number, the lowest one first
    uint64_t* words(size_t i) { return &words_[i * nr_words_]; }
    uint64_t const* words(size_t i) const { return &words_[i * nr_words_]; }
    BigNumber number(size_t i) const { return BigNumber(std::vector<uint64_t>(words(i), words(i) + nr_words_)); }
    // Adds factor * number, where the number has as many words as those in this list
    void add(size_t i, uint64_t const* number, BigNumber const& factor) {
        for (size_t shift = 0; shift < nr_words_; ++shift) {
            uint64_t const factor_word = factor.word(shift);
            uint64_t carry = 0;
            for (size_t j = shift; j < nr_words_; ++j) {
                unsigned __int128 const sum = static_cast<unsigned __int128>(number[j - shift]) * factor_word + words(i)[j] + carry;
                words(i)[j] = static_cast<uint64_t>(sum);
                carry = sum >> 64;
            }
        }
    }
    // Adds 1 * number
    void add(size_t i, uint64_t const* number) {
        uint64_t* const sum = words(i);
        uint64_t carry = 0;
        for (size_t j = 0; j < nr_words_; ++j) {
            unsigned __int128 const added = static_cast<unsigned __int128>(sum[j]) + number[j] + carry;
            sum[j] = static_cast<uint64_t>(added);
            carry = added >> 64;
        }
    }
    bool is_zero() const { return std::all_of(words_.begin(), words_.end(), [](uint64_t word) { return word == 0; }); }
    // The number of bits of the highest number. None can be negative
    int nr_bits() const {
        for (size_t j = nr_words_; j-- > 0; ) {
            uint64_t all = 0;
            for (size_t i = 0; i < size(); ++i) all |= words(i)[j];
            if (all) return 64 * j + 64 - __builtin_clzll(all);
        }
        return 0;
    }
    // The same numbers with more words. None can be negative
    NumberList with_words(size_t nr_words) const {
        NumberList wider(size(), nr_words);
        for (size_t i = 0; i < size(); ++i) std::copy(words(i), words(i) + nr_words_, wider.words(i));
        return wider;
    }

  private:
    size_t nr_words_;
    std::vector<uint64_t> words_;
};

/* ========================================================================= */

// The steps of 3 board columns, for boards whose width has one of the 3 remainders after
// division by 3. Useless columns are left out, and columns that can be completed in the same
// ways are merged
class MergedColumns {
  public:
    // The boards end 0, 1 or 2 board columns after those before the first step, and then any
    // number of times 3 board columns later
    MergedColumns(ColumnSteps const& steps, int nr_columns_until_end);

    // The number of ways to get each merged column before the first step
    NumberList const& start_counts() const { return start_counts_; }
    // Adds 3 board columns. Gives the number of best groups on the board that ends on the
    // way, or before the first step
    BigNumber add_board_columns(NumberList& counts) const;
    // Gives these counts enough words for add_board_columns(). Returns the number of bits of
    // the highest count
    int make_room(NumberList& counts) const {
        int const nr_bits = counts.nr_bits();
        size_t const nr_words = nr_bits_needed(nr_bits) / 64 + 1;
        if (nr_words > counts.nr_words()) counts = counts.with_words(nr_words);
        return nr_bits;
    }

  private:
    // How many bits the numbers can get on the way, if they have at most this many
    int nr_bits_needed(int nr_bits) const {
        // Each point at most doubles the sum of all numbers
        return nr_bits + bits_needed(start_counts_.size() + 1) + static_cast<int>(steps_.size());
    }

    // For fewer columns starting the threads takes longer than the work
    static size_t const MANY_COLUMNS = 2000;

    // One point. Merged column i after it gets the numbers of the columns sources[j]
    // before it, for j from begins[i] to begins[i+1]
    struct Step { std::vector<size_t> begins; std::vector<uint32_t> sources; };

    std::vector<Step> steps_;
    // The step before which the boards end
    size_t end_step_;
    // For each merged column before that step
    std::vector<char> is_best_;
    NumberList start_counts_;
};

inline MergedColumns::MergedColumns(ColumnSteps const& steps, int nr_columns_until_end) :
    end_step_(nr_columns_until_end * steps.height), start_counts_(0, 1)
{
    std::vector<char> const& is_best = steps.is_best[nr_columns_until_end];
    size_t const nr_steps = steps.next.size();
    // For each step and each column before it the number of the merged column. 0 means that
    // the column is useless
    std::vector<std::vector<uint32_t>> merged(nr_steps);
    // For each step the next merged columns of each merged column before it
    std::vector<std::vector<ColumnSteps::Next>> next(nr_steps);
    // Start with only 2 merged columns where the boards end: best or not. Go back from there
    // until all 3 * height steps are done, and repeat that as long as it finds differences
    std::vector<uint32_t> at_end(is_best.begin(), is_best.end());
    for (size_t nr_merged = 2, nr_before = 0; nr_merged != nr_before; ) {
        nr_before = nr_merged;
        for (size_t i = 1; i <= nr_steps; ++i) {
            size_t const step = (end_step_ + nr_steps - i) % nr_steps;
            std::vector<uint32_t> const& after = i == 1 ? at_end : merged[(step + 1) % nr_steps];
            auto const& all_next = steps.next[step];
            std::vector<uint32_t> numbers(all_next.size());
            std::unordered_map<uint64_t, uint32_t> number_of;
            next[step].assign(1, ColumnSteps::Next{{0, 0}});
            for (size_t j = 0; j < all_next.size(); ++j) {
                uint32_t a = all_next[j][0] == ColumnSteps::NO_COLUMN ? 0 : after[all_next[j][0]];
                uint32_t b = all_next[j][1] == ColumnSteps::NO_COLUMN ? 0 : after[all_next[j][1]];
                if (a > b) std::swap(a, b);
                // The numbers are below 2 to the power 31, so the highest bit is free
                bool const ends = step == end_step_ && is_best[j];
                uint64_t const key = static_cast<uint64_t>(ends) << 63 | static_cast<uint64_t>(a) << 32 | b;
                if (!key) continue;
                auto const found = number_of.emplace(key, next[step].size());
                if (found.second) next[step].push_back(ColumnSteps::Next{{a, b}});
                numbers[j] = found.first->second;
            }
            if (next[step].size() >> 31) throw std::overflow_error("Too many columns");
            merged[step].swap(numbers);
        }
        at_end = merged[end_step_];
        nr_merged = next[end_step_].size();
    }

    // Number 0 is not needed anymore
    for (size_t step = 0; step < nr_steps; ++step) {
        size_t const nr_after = next[(step + 1) % nr_steps].size() - 1;
        Step sources{std::vector<size_t>(nr_after + 1, 0), {}};
        for (auto const& both: next[step])
            for (uint32_t number: both)
                if (number) ++sources.begins[number];
        for (size_t i = 0; i < nr_after; ++i) sources.begins[i + 1] += sources.begins[i];
        sources.sources.resize(sources.begins.back());
        std::vector<size_t> places(sources.begins);
        for (size_t i = 1; i < next[step].size(); ++i)
            for (uint32_t number: next[step][i])
                if (number) sources.sources[places[number - 1]++] = i - 1;
        steps_.push_back(std::move(sources));
    }
    is_best_.resize(next[end_step_].size() - 1);
    for (size_t i = 0; i < is_best.size(); ++i)
        if (is_best[i]) is_best_[merged[end_step_][i] - 1] = true;
    // The sum of all numbers fits, because there are less than 2 to the power 63 columns
    start_counts_ = NumberList(next[0].size() - 1, 3);
    for (size_t i = 0; i < steps.counts.size(); ++i) {
        uint64_t const words[] = {static_cast<uint64_t>(steps.counts[i]), static_cast<uint64_t>(steps.counts[i] >> 64), 0};
        if (merged[0][i]) start_counts_.add(merged[0][i] - 1, words);
    }
}

inline BigNumber MergedColumns::add_board_columns(NumberList& counts) const {
    BigNumber nr_best;
    for (size_t step = 0; step < steps_.size(); ++step) {
        if (step == end_step_) {
            NumberList sum(1, counts.nr_words());
            for (size_t i = 0; i < is_best_.size(); ++i)
                if (is_best_[i]) sum.add(0, counts.words(i));
            nr_best = sum.number(0);
        }
        Step const& sources = steps_[step];
        size_t const nr_after = sources.begins.size() - 1;
        NumberList after(nr_after, counts.nr_words());
        #pragma omp parallel for schedule(static) if(nr_after > MANY_COLUMNS)
        for (size_t i = 0; i < nr_after; ++i)
            for (size_t j = sources.begins[i]; j < sources.begins[i + 1]; ++j) after.add(i, counts.words(sources.sources[j]));
        std::swap(counts, after);
    }
    return nr_best;
}

/* ========================================================================= */

// The number of best groups for the widths first_width to last_width, which must be at
// least steps.width. Adds counts for every 3 board columns until the last width
inline std::vector<BigNumber> counts_by_adding(ColumnSteps const& steps, int first_width, int last_width) {
    std::vector<BigNumber> result(last_width - first_width + 1);
    for (int end = 0; end < 3; ++end) {
        int const nr_until_first = (((steps.width + end - first_width) % 3) + 3) % 3;
        if (first_width + nr_until_first > last_width) continue;
        MergedColumns const merged(steps, end);
        NumberList counts(merged.start_counts());
        for (int width = steps.width + end; width <= last_width; width += 3) {
            merged.make_room(counts);
            BigNumber const nr_best = merged.add_board_columns(counts);
            if (width >= first_width) result[width - first_width] = nr_best;
        }
    }
    return result;
}

/* ========================================================================= */

// The number of best groups for first_width and every step board columns wider
struct CountRule {
    int first_width, step;
    Polynomial polynomial;
    // The numbers that the recurrence needs to start
    std::vector<BigNumber> start;

    bool is_constant() const { return polynomial == Polynomial{1, -1}; }
};

class CountRecurrences {
  public:
    // counts has the number of best groups for width 1, 2, ..., at least up to the width
    // before the first step
    CountRecurrences(ColumnSteps const& steps, std::vector<BigNumber> const& counts);
    // Either 1 rule for all widths, or one for each remainder after division of the width by 3
    std::vector<CountRule> const& rules() const { return rules_; }
    // The number of best groups for the widths first_width to last_width
    std::vector<BigNumber> counts(int first_width, int last_width) const;
    void print() const;

  private:
    // The rule for widths that are end board columns more than before the first step, and
    // then 3, 6, ... wider. Adds the numbers it uses to known_counts_
    CountRule prove_rule(ColumnSteps const& steps, int end);
    // Lets the rule begin as early as possible. series has the numbers for first_width and
    // every step board columns wider. nr_needed is how many errors of 0 in a row, from
    // series[first_proven] on, prove the recurrence for every wider board
    static CountRule rule_from(Polynomial polynomial, std::vector<BigNumber> const& series, int first_width, int step,
                               size_t first_proven, size_t nr_needed);
    // Uses 1 rule for all widths if that needs fewer numbers to start
    void join_rules();
    void print_table(std::vector<CountRule const*> const& rules) const;

    int const height_;
    // The number of best groups for width 1, 2, ..., at least for every width that is too low
    // for the rules
    std::vector<BigNumber> known_counts_;
    std::vector<CountRule> rules_;
};

inline CountRecurrences::CountRecurrences(ColumnSteps const& steps, std::vector<BigNumber> const& counts) :
    height_{steps.height}, known_counts_(counts)
{
    for (int remainder = 0; remainder < 3; ++remainder)
        rules_.push_back(prove_rule(steps, (remainder + 3 - steps.width % 3) % 3));
    join_rules();
}

inline CountRule CountRecurrences::rule_from(Polynomial polynomial, std::vector<BigNumber> const& series, int first_width, int step,
                                             size_t first_proven, size_t nr_needed) {
    // Without these the recurrence holds too, from a later number on
    while (polynomial.back() == 0) polynomial.pop_back();
    size_t const nr_errors = series.size() - degree(polynomial);
    size_t first = nr_errors;
    while (first > 0 && recurrence_error(polynomial, series, first - 1) == 0) --first;
    if (nr_errors < std::max(first, first_proven) + nr_needed) throw std::logic_error("The recurrence is wrong");
    return CountRule{first_width + step * static_cast<int>(first), step, polynomial,
                     std::vector<BigNumber>(series.begin() + first, series.begin() + first + degree(polynomial))};
}

inline CountRule CountRecurrences::prove_rule(ColumnSteps const& steps, int end) {
    MergedColumns const merged(steps, end);
    NumberList const& start = merged.start_counts();
    // The numbers of best groups, and for each of these boards a random combination of the
    // counts of all merged columns before the first step
    std::vector<BigNumber> best_groups, combinations;
    std::mt19937_64 random(1);
    std::vector<int64_t> factors;
    for (size_t i = 0; i < start.size(); ++i) factors.push_back(random() >> 2);

    // Is this recurrence right for every merged column? Each has at most nr_bits bits. Then
    // the recurrence is right for every wider board too, because adding board columns to
    // errors of 0 gives errors of 0
    auto is_right = [&](Polynomial const& polynomial, int nr_bits) {
        int nr_coefficient_bits = 0;
        for (BigNumber const& coefficient: polynomial) nr_coefficient_bits = std::max(nr_coefficient_bits, coefficient.nr_bits());
        // So many that the final errors fit, with their sign. It doesn't matter if the numbers
        // on the way there don't fit
        size_t const nr_words = (nr_bits + nr_coefficient_bits + bits_needed(polynomial.size())) / 64 + 1;
        NumberList const wide_start = start.with_words(std::max(nr_words, start.nr_words()));
        NumberList errors(wide_start);
        for (size_t i = 1; i < polynomial.size(); ++i) {
            merged.add_board_columns(errors);
            for (size_t j = 0; j < errors.size(); ++j) errors.add(j, wide_start.words(j), polynomial[i]);
        }
        return errors.is_zero();
    };

    NumberList present(start);
    int nr_bits = 0;
    Polynomial of_all_columns;
    for (size_t nr_wanted = 16; of_all_columns.empty(); nr_wanted += nr_wanted / 4) {
        // A recurrence never needs more numbers than there are merged columns
        if (nr_wanted > 4 * start.size() + 100) throw std::logic_error("Did not find a recurrence");
        while (best_groups.size() < nr_wanted) {
            nr_bits = std::max(nr_bits, merged.make_room(present));
            NumberList combination(1, present.nr_words() + 2);
            NumberList const wide = present.with_words(combination.nr_words());
            for (size_t i = 0; i < start.size(); ++i) combination.add(0, wide.words(i), factors[i]);
            combinations.push_back(combination.number(0));
            best_groups.push_back(merged.add_board_columns(present));
        }
        of_all_columns = find_recurrence(combinations);
        if (!of_all_columns.empty() && !is_right(of_all_columns, nr_bits)) of_all_columns.clear();
    }

    // The errors of a recurrence for best_groups obey the recurrence of all columns
    Polynomial const polynomial = find_recurrence(best_groups);
    if (polynomial.empty()) throw std::logic_error("Did not find a recurrence for the number of best groups");
    std::vector<BigNumber> series;
    int const first_width = (steps.width + end - 1) % 3 + 1;
    for (int width = first_width; width < steps.width + end; width += 3) series.push_back(known_counts_.at(width - 1));
    size_t const nr_earlier = series.size();
    series.insert(series.end(), best_groups.begin(), best_groups.end());
    known_counts_.resize(std::max(known_counts_.size(), first_width + 3 * (series.size() - 1)));
    for (size_t i = 0; i < series.size(); ++i) known_counts_[first_width - 1 + 3 * i] = series[i];
    return rule_from(polynomial, series, first_width, 3, nr_earlier, degree(of_all_columns));
}

inline void CountRecurrences::join_rules() {
    size_t nr_start = 0;
    int last_first_width = 0;
    for (CountRule const& rule: rules_) {
        nr_start += rule.start.size();
        last_first_width = std::max(last_first_width, rule.first_width);
    }
    // From last_first_width on the errors of a recurrence for all widths obey the product of
    // the 3 polynomials, with 3 board columns as step. So 3 * nr_start errors of 0 are enough
    size_t const nr_earlier = last_first_width - 1, nr_numbers = 4 * nr_start + 10;
    std::vector<BigNumber> series(nr_earlier + nr_numbers);
    std::copy(known_counts_.begin(), known_counts_.begin() + std::min(known_counts_.size(), series.size()), series.begin());
    for (CountRule const& rule: rules_) {
        std::vector<BigNumber> numbers(rule.start);
        extend_series(rule.polynomial, numbers, series.size() / 3 + 1);
        for (size_t i = 0; rule.first_width + 3 * i <= series.size(); ++i) series[rule.first_width + 3 * i - 1] = numbers.at(i);
    }
    Polynomial const polynomial = find_recurrence(std::vector<BigNumber>(series.begin() + nr_earlier, series.end()));
    if (polynomial.empty() || degree(polynomial) >= nr_start) return;
    rules_.assign(1, rule_from(polynomial, series, 1, 1, nr_earlier, 3 * nr_start));
}

inline std::vector<BigNumber> CountRecurrences::counts(int first_width, int last_width) const {
    std::vector<BigNumber> result(last_width - first_width + 1);
    for (CountRule const& rule: rules_) {
        for (int width = (rule.first_width - 1) % rule.step + 1; width < rule.first_width && width <= last_width; width += rule.step)
            if (width >= first_width) result[width - first_width] = known_counts_.at(width - 1);
        // The last numbers. The one for rule.first_width + i * step is at place i % nr_needed
        std::vector<BigNumber> last(rule.start);
        size_t const nr_needed = degree(rule.polynomial);
        for (size_t i = 0; rule.first_width + rule.step * i <= static_cast<size_t>(last_width); ++i) {
            size_t const width = rule.first_width + rule.step * i;
            if (i >= nr_needed) {
                BigNumber next;
                for (size_t j = 1; j <= nr_needed; ++j) next = next - rule.polynomial[j] * last[(i - j) % nr_needed];
                last[i % nr_needed] = next;
            }
            if (width >= static_cast<size_t>(first_width)) result[width - first_width] = last[i % nr_needed];
        }
    }
    return result;
}

inline void CountRecurrences::print_table(std::vector<CountRule const*> const& rules) const {
    Polynomial const& polynomial = rules[0]->polynomial;
    auto width_of = [](CountRule const& rule, size_t i) { return std::to_string(rule.first_width + rule.step * i); };
    size_t const SPACE = 3;
    size_t width_size = 5, groups_size = 9, times_size = 5;
    for (size_t i = 0; i < degree(polynomial); ++i) {
        times_size = std::max(times_size, polynomial[i + 1].to_string().size());
        for (CountRule const* rule: rules) {
            width_size = std::max(width_size, width_of(*rule, i).size());
            groups_size = std::max(groups_size, rule->start[i].to_string().size());
        }
    }
    auto print_row = [&](std::string const& times, std::function<std::pair<std::string, std::string>(CountRule const&)> const& texts) {
        printf("    ");
        for (CountRule const* rule: rules) {
            auto const width_and_groups = texts(*rule);
            printf("%*s%*s", static_cast<int>(width_size + SPACE), width_and_groups.first.c_str(),
                   static_cast<int>(groups_size + SPACE), width_and_groups.second.c_str());
        }
        printf("%*s\n", static_cast<int>(times_size + SPACE), times.c_str());
    };
    print_row("times", [](CountRule const&) { return std::make_pair("width", "groups"); });
    for (size_t i = 0; i < degree(polynomial); ++i)
        print_row((-polynomial[degree(polynomial) - i]).to_string(), [&](CountRule const& rule) {
            return std::make_pair(width_of(rule, i), rule.start[i].to_string());
        });
}

inline void CountRecurrences::print() const {
    bool const has_table = std::any_of(rules_.begin(), rules_.end(), [](CountRule const& rule) { return !rule.is_constant(); });
    printf("  Recurrence for the number of best groups");
    if (has_table) printf(", x stands for %s wider", rules_[0].step == 1 ? "1 column" : "3 columns");
    printf(":\n");
    std::vector<bool> is_printed(rules_.size(), false);
    for (size_t i = 0; i < rules_.size(); ++i) {
        if (is_printed[i]) continue;
        // Rules with the same recurrence share a table
        std::vector<CountRule const*> together;
        std::string widths;
        for (size_t j = i; j < rules_.size(); ++j) {
            CountRule const& rule = rules_[j];
            if (j != i && (rule.is_constant() || rule.polynomial != rules_[i].polynomial)) continue;
            is_printed[j] = true;
            together.push_back(&rule);
            widths += widths.empty() ? "" : " and ";
            for (int k = 0; k < 3; ++k) widths += std::to_string(rule.first_width + k * rule.step) + ", ";
            widths += "...";
        }
        printf("  Width %s: %s\n", widths.c_str(), rules_[i].is_constant() ?
               ("always " + rules_[i].start[0].to_string()).c_str() : factors_text(rules_[i].polynomial, height_).c_str());
        if (!rules_[i].is_constant()) print_table(together);
    }
    if (has_table) printf("      The sum of groups * times gives the next width\n");
    fflush(stdout);
}

#endif /* COUNT_RECURRENCE_HPP */
