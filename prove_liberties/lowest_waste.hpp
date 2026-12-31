#ifndef LOWEST_WASTE_HPP
#define LOWEST_WASTE_HPP

#include <algorithm>
#include <fstream>
#include <map>
#include <sstream>
#include <stdexcept>
#include <string>
#include <tuple>

// The table for lemma 20 of README.md ("All boards with no side that is a multiple of 3").
// It gives a number for every last 3 points of a front, for each row. The sum of these
// for all rows and one more for the end is T(front). Points are written as
char const LIBERTY_POINT = '-', OPEN_POINT = 'o', STONE_POINT = 'X';

// Each line of the file has the height modulo 3, the number of board columns modulo 3,
// the row, the last points of the front from top to bottom, and the number
class LowestWaste {
  public:
    static int const NR_LAST_POINTS = 3;
    // The rows after this one have the same numbers as the one 3 rows higher
    static int const LAST_OWN_ROW = 5;
    // Instead of a row
    static int const END = 0;

    LowestWaste(std::string const& file_name);
    // Rows are numbered from 1, the top row. There is no number for points that
    // can't be next to each other, asking for one is an error
    int number(int height, int nr_board_columns, int row, std::string const& last_points) const {
        auto const found = numbers_.find(std::make_tuple(height % 3, nr_board_columns % 3, own_row(row), last_points));
        if (found == numbers_.end()) throw std::runtime_error("Points that are not in the table: " + last_points);
        return found->second;
    }
    // T(front)
    int total(int height, int nr_board_columns, std::string const& front) const {
        int result = number(height, nr_board_columns, END, points_until(front, height));
        for (int row = 1; row <= height; ++row)
            result += number(height, nr_board_columns, row, points_until(front, row));
        return result;
    }
    // The highest row with the same numbers as this one
    static int own_row(int row) {
        return row <= LAST_OWN_ROW ? row : LAST_OWN_ROW - 2 + (row - LAST_OWN_ROW + 2) % 3;
    }
    // The last points after one more row
    static std::string add_point(std::string const& last_points, char point) {
        return points_until(last_points + point, last_points.size() + 1);
    }

  private:
    // The last points of the first nr_rows rows of the front
    static std::string points_until(std::string const& front, size_t nr_rows) {
        size_t const first = nr_rows - std::min<size_t>(nr_rows, NR_LAST_POINTS);
        return front.substr(first, nr_rows - first);
    }

    // Index is the height and the number of board columns modulo 3, the row, and the last points
    std::map<std::tuple<int, int, int, std::string>, int> numbers_;
};

inline LowestWaste::LowestWaste(std::string const& file_name) {
    std::ifstream file(file_name);
    if (!file) throw std::runtime_error("Can't open " + file_name);
    for (std::string line; std::getline(file, line);) {
        if (line.empty() || line[0] == '#') continue;
        std::istringstream words(line);
        int height, nr_board_columns, number;
        std::string row, last_points;
        if (!(words >> height >> nr_board_columns >> row >> last_points >> number) ||
            !numbers_.emplace(std::make_tuple(height, nr_board_columns, row == "end" ? END : std::stoi(row), last_points), number).second)
            throw std::runtime_error("Wrong line in " + file_name + ": " + line);
    }
}

#endif /* LOWEST_WASTE_HPP */
