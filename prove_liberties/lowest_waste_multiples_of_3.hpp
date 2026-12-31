#ifndef LOWEST_WASTE_MULTIPLES_OF_3_HPP
#define LOWEST_WASTE_MULTIPLES_OF_3_HPP

#include "lowest_waste.hpp"

// What the stones of a front are in the rows from the top until some row
enum StonesSoFar {
    // Exactly in rows 2, 5, 8, ... (with none in row 1 that is still possible)
    STRAIGHT,
    NO_STONES,
    OTHER_STONES
};

// The table for lemma 22 of README.md ("All boards with 2 sides that are multiples of
// 3"). As in LowestWaste T(front) is the sum of a number for every row and one more for
// the end. The number for a row depends on the last 3 points of the front and on the
// stones so far.
//
// There are 2 sets of numbers: "second" is for the front of board column 2 if board
// column 1 has no stones, "any" is for all other fronts. Each line of the file has the
// set, the row, the stones so far, the last points from top to bottom, and the number.
class LowestWasteMultiplesOf3 {
  public:
    // Only for fronts with a stone that are not straight
    enum Front { ANY, SECOND };

    LowestWasteMultiplesOf3(std::string const& file_name);
    int number(Front front, int row, StonesSoFar stones, std::string const& last_points) const {
        return find(std::make_tuple(front, LowestWaste::own_row(row), stones, last_points));
    }
    int end_number(Front front, std::string const& last_points) const {
        return find(std::make_tuple(front, LowestWaste::END, OTHER_STONES, last_points));
    }
    // T(front)
    int total(Front front, std::string const& points) const {
        int result = 0;
        StonesSoFar stones = STRAIGHT;
        std::string last_points;
        for (size_t row = 1; row <= points.size(); ++row) {
            stones = add_point(stones, row, points[row-1]);
            last_points = LowestWaste::add_point(last_points, points[row-1]);
            result += number(front, row, stones, last_points);
        }
        return result + end_number(front, last_points);
    }
    // The stones until this row, if this is its point. Before the first row they are STRAIGHT.
    // The row may also be its LowestWaste::own_row()
    static StonesSoFar add_point(StonesSoFar stones, int row, char point) {
        bool const is_stone = point == STONE_POINT;
        if (stones == STRAIGHT && is_stone == (row % 3 == 2)) return STRAIGHT;
        // A straight front has its first stone in row 2
        if (is_stone || stones == OTHER_STONES || (stones == STRAIGHT && row > 2)) return OTHER_STONES;
        return NO_STONES;
    }

  private:
    typedef std::tuple<Front, int, StonesSoFar, std::string> Place;

    int find(Place const& place) const {
        auto const found = numbers_.find(place);
        if (found == numbers_.end()) throw std::runtime_error("Points that are not in the table: " + std::get<3>(place));
        return found->second;
    }

    std::map<Place, int> numbers_;
};

inline LowestWasteMultiplesOf3::LowestWasteMultiplesOf3(std::string const& file_name) {
    std::ifstream file(file_name);
    if (!file) throw std::runtime_error("Can't open " + file_name);
    for (std::string line; std::getline(file, line);) {
        if (line.empty() || line[0] == '#') continue;
        std::istringstream words(line);
        std::string front, row, stones, last_points;
        int number;
        bool is_right = static_cast<bool>(words >> front >> row >> stones >> last_points >> number);
        is_right = is_right && (front == "any" || front == "second") &&
            (row == "end" ? stones == "-" : stones == "straight" || stones == "none" || stones == "other");
        if (!is_right || !numbers_.emplace(Place{
                    front == "any" ? ANY : SECOND, row == "end" ? LowestWaste::END : std::stoi(row),
                    stones == "straight" ? STRAIGHT : stones == "none" ? NO_STONES : OTHER_STONES, last_points}, number).second)
            throw std::runtime_error("Wrong line in " + file_name + ": " + line);
    }
}

#endif /* LOWEST_WASTE_MULTIPLES_OF_3_HPP */
