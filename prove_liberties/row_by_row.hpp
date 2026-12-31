#ifndef ROW_BY_ROW_HPP
#define ROW_BY_ROW_HPP

// What check_lowest_waste and check_lowest_waste_multiples_of_3 have in common: going
// through the rows of a board column from top to bottom, for all heights at once

#include <deque>
#include <map>
#include <stdexcept>
#include <tuple>

#include "lowest_waste.hpp"

// Above the top row, below the bottom row, or left of the first board column
static char const OUTSIDE_BOARD = ' ';
static char const POINTS[] = { LIBERTY_POINT, OPEN_POINT, STONE_POINT };

// In a front an open point is never next to a stone
inline bool can_be_neighbours(char a, char b) {
    return !(a == OPEN_POINT && b == STONE_POINT) && !(a == STONE_POINT && b == OPEN_POINT);
}

// The row of a point, for all heights together
struct BoardRow {
    // See LowestWaste::own_row()
    int number;
    bool is_at_least_4;

    static BoardRow top() { return BoardRow{1, false}; }
    BoardRow next() const { return BoardRow{LowestWaste::own_row(number + 1), is_at_least_4 || number == 3}; }
    // Row 5 is above row 6, which has number 3 again
    int number_above() const { return number == 3 && is_at_least_4 ? 5 : number - 1; }
    // Rows from 3 have the same number modulo 3 as the real row
    bool can_be_last(int height) const { return is_at_least_4 && number % 3 == height % 3; }
    std::tuple<int, bool> all() const { return std::make_tuple(number, is_at_least_4); }
};

// The lowest sum that is known for each situation
template <class Situation>
class LowestSums {
  public:
    void add(Situation const& situation, int sum) {
        auto const inserted = sums_.emplace(situation, sum);
        if (!inserted.second) {
            if (inserted.first->second <= sum) return;
            inserted.first->second = sum;
        }
        if (sum < -1000) throw std::runtime_error("The sum has no limit");
        to_do_.push_back(situation);
    }
    // Calls f(situation, sum). That can add more of them
    template <class Function>
    void for_all(Function const& f) {
        while (!to_do_.empty()) {
            Situation const situation = to_do_.front();
            to_do_.pop_front();
            f(situation, sums_.at(situation));
        }
    }
    size_t size() const { return sums_.size(); }

  private:
    std::map<Situation, int> sums_;
    std::deque<Situation> to_do_;
};

// Calls f(new point, cost) for an empty point and for a stone
template <class Function>
inline void add_new_point(char left, char above, bool is_last_row, bool is_joined, Function const& f) {
    int const nr_touching = (left == STONE_POINT) + (above == STONE_POINT);
    // An open point at the left never gets a stone next to it anymore
    int const empty_waste = (nr_touching == 2) + 2 * (left == OPEN_POINT);
    f(nr_touching ? LIBERTY_POINT : OPEN_POINT, 2 * empty_waste);

    int const stone_waste = (left == OUTSIDE_BOARD) + (above == OUTSIDE_BOARD) + is_last_row +
        (left == LIBERTY_POINT) + (above == LIBERTY_POINT);
    // A solid square of 2 by 2 stones is a loop, which is a waste of 2. Other stones
    // between 2 stones may join 2 chains
    int const new_chains_and_loops = nr_touching == 0 ? 1 : nr_touching == 1 ? 0 : is_joined ? 2 : -1;
    f(STONE_POINT, 2 * stone_waste + 2 * new_chains_and_loops);
}

#endif /* ROW_BY_ROW_HPP */
