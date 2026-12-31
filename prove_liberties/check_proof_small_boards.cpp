// Checks lemma 1 to 4 of PROOF.md and both tables for every way to put stones on some
// small boards. Everything is counted directly from the stones.

#include <cstdint>
#include <cstdio>
#include <cstdlib>
#include <fstream>
#include <map>
#include <sstream>
#include <stdexcept>
#include <string>
#include <vector>

// Bit (column - 1) * height + row - 1 is the point in this row and column, both from 1
typedef uint32_t Board;
// Bit row - 1 is the point in this row of one column
typedef uint32_t Rows;

static int count(uint32_t points) { return __builtin_popcount(points); }

typedef std::map<std::string, std::vector<int>> Table;

static Table read_table(char const* file_name) {
    std::ifstream file(file_name);
    if (!file) throw std::runtime_error(std::string("Can't open ") + file_name);
    Table table;
    for (std::string line; std::getline(file, line);) {
        if (line.empty() || line[0] == '#') continue;
        std::istringstream words(line);
        std::string points;
        words >> points;
        for (int number; words >> number;) table[points].push_back(number);
    }
    return table;
}

struct Front {
    // Empty points that are not open have a stone next to them
    Rows stones, open;
};

class SmallBoard {
  public:
    SmallBoard(int height, int width, Table const& table_a, Table const& table_b);
    // Returns the number of mistakes
    long check_all() const;

  private:
    enum { TABLE_B = 3 };

    bool is_straight(Rows stones) const { return height_ % 3 == 0 && stones == straight_; }
    Rows stones_in(Board board, int column) const { return board >> (column - 1) * height_ & all_rows_; }
    // A(front) for this number of columns modulo 3, or B(front) for TABLE_B
    int number(int which, Front front) const { return numbers_[which][front.stones << height_ | front.open]; }
    bool is_group(Board board) const;
    int count_liberties(Board board) const;
    int count_connections(Board board) const;
    int count_squares(Board board) const;
    int column_cost(Front old_front, Front new_front) const;
    char const* find_mistake(Board board, bool& is_one_group) const;

    int height_, width_;
    Rows all_rows_, straight_;
    // Points that have a point above or below them on the board
    Board all_, not_top_, not_bottom_;
    // Index is the table and the front
    std::vector<int> numbers_[4];
};

SmallBoard::SmallBoard(int height, int width, Table const& table_a, Table const& table_b):
    height_(height), width_(width), all_rows_((UINT32_C(1) << height) - 1), straight_(0),
    all_((UINT32_C(1) << height * width) - 1), not_top_(0), not_bottom_(0) {
    for (int row = 2; row <= height; row += 3) straight_ |= UINT32_C(1) << (row - 1);
    for (int column = 0; column < width; ++column) {
        not_top_    |= (all_rows_ & ~UINT32_C(1)) << column * height;
        not_bottom_ |= (all_rows_ >> 1) << column * height;
    }
    for (std::vector<int>& numbers: numbers_) numbers.resize(static_cast<size_t>(1) << 2 * height);
    for (Rows stones = 0; stones <= all_rows_; ++stones)
        for (Rows open = 0; open <= all_rows_; ++open) {
            if (open & (stones | stones << 1 | stones >> 1)) continue;
            // With the imagined points in row -1 and 0
            std::string points = "X-";
            for (int row = 0; row < height; ++row)
                points += stones >> row & 1 ? 'X' : open >> row & 1 ? 'o' : '-';
            for (int which = 0; which <= TABLE_B; ++which) {
                int total = which == TABLE_B;
                for (int row = 1; row <= height; ++row) {
                    std::string const last_points = points.substr(row - 1, 3);
                    total += which == TABLE_B ? table_b.at(last_points).at(0) : table_a.at(last_points).at(3 * which + row % 3);
                }
                numbers_[which][stones << height | open] = total;
            }
        }
}

bool SmallBoard::is_group(Board board) const {
    // Start with one stone and add neighbours
    Board connected = board & -board, before;
    do {
        before = connected;
        connected |= ((connected & not_top_) >> 1 | (connected & not_bottom_) << 1 |
                      connected >> height_ | connected << height_) & board;
    } while (connected != before);
    return board && connected == board;
}

int SmallBoard::count_liberties(Board board) const {
    return count(((board & not_top_) >> 1 | (board & not_bottom_) << 1 | board >> height_ | board << height_) & all_ & ~board);
}

int SmallBoard::count_connections(Board board) const {
    return count((board & not_top_) >> 1 & board) + count(board >> height_ & board);
}

int SmallBoard::count_squares(Board board) const {
    Board const with_right = board & board >> height_;
    return count((with_right & not_top_) >> 1 & with_right);
}

int SmallBoard::column_cost(Front old_front, Front new_front) const {
    int cost = 0;
    for (int row = 0; row < height_; ++row) {
        auto has = [&](Rows points, int in_row) { return in_row >= 0 && (points >> in_row & 1); };
        if (!has(new_front.stones, row)) {
            cost += has(new_front.open, row) ? 2 : -1;
            continue;
        }
        bool const left = has(old_front.stones, row), above = has(new_front.stones, row - 1);
        cost += 5 - 3 * left - 3 * above + 3 * (left && above && has(old_front.stones, row - 1)) - 3 * has(old_front.open, row);
    }
    return cost;
}

// Returns what is wrong, or nullptr
char const* SmallBoard::find_mistake(Board board, bool& is_one_group) const {
    int first = 0, last = 0;
    for (int column = 1; column <= width_; ++column)
        if (stones_in(board, column)) {
            if (!first) first = column;
            last = column;
        }

    int cost = 0;
    // Lemma 4: the number of columns from where B is not too high. Not at all if there are
    // only stones in column 2, and not from the first straight column
    int const start_of_table_b = first == 1 ? 1 : first != 2 ? 2 : stones_in(board, 3) ? 3 : width_ + 1;
    bool has_straight = false;
    Front front{0, 0};
    for (int column = 1; column <= width_; ++column) {
        Rows const stones = stones_in(board, column);
        Front const new_front{stones, all_rows_ & ~(stones | stones << 1 | stones >> 1 | front.stones)};
        cost += column_cost(front, new_front);
        front = new_front;
        if (height_ % 3 && number(column % 3, front) > cost - column) return "lemma 3, table A";
        has_straight = has_straight || is_straight(stones);
        if (!has_straight && column >= start_of_table_b && number(TABLE_B, front) > cost - column) return "lemma 4, table B";
    }

    int const liberties = count_liberties(board), nr_points = height_ * width_;
    int const euler = count(board) - count_connections(board) + count_squares(board);
    if (cost != 2 * nr_points - 3 * liberties + 3 * euler) return "lemma 2";

    is_one_group = is_group(board);
    if (!is_one_group) return nullptr;
    if (euler > 1) return "lemma 1";
    if (height_ % 3 && width_ % 3 &&
        3 * liberties > 2 * nr_points - height_ - width_ + 2 + (height_ % 3 == 1 && width_ % 3 == 1)) return "the formula";
    // Boards of 3 columns are too small for a group with only stones in column 2
    if ((width_ >= 4 || first < last) && !has_straight && 3 * liberties > (2 * height_ - 1) * width_ + 2) return "lemma 4";
    return nullptr;
}

long SmallBoard::check_all() const {
    long nr_groups = 0, nr_mistakes = 0;
    #pragma omp parallel for schedule(dynamic, 4096) reduction(+:nr_groups, nr_mistakes)
    for (Board board = 0; board <= all_; ++board) {
        bool is_one_group = false;
        char const* mistake = find_mistake(board, is_one_group);
        nr_groups += is_one_group;
        if (!mistake) continue;
        ++nr_mistakes;
        #pragma omp critical (report)
        if (nr_mistakes <= 3) printf("%d rows, %d columns, board %x: %s is wrong\n", height_, width_, board, mistake);
    }
    printf("%d rows, %d columns: %u ways to put stones, %ld are one group, %ld mistakes\n",
           height_, width_, all_ + 1, nr_groups, nr_mistakes);
    return nr_mistakes;
}

int main() {
    try {
        Table const table_a = read_table("proof_table_a.txt"), table_b = read_table("proof_table_b.txt");
        long nr_mistakes = 0;
        int const sizes[][2] = {{ 4, 4 }, { 4, 5 }, { 5, 4 }, { 4, 6 }, { 6, 4 }, { 5, 5 }, { 6, 3 }, { 7, 3 }, { 8, 3 }};
        for (auto const& size: sizes) nr_mistakes += SmallBoard(size[0], size[1], table_a, table_b).check_all();
        printf(nr_mistakes ? "%ld MISTAKES\n" : "No mistakes\n", nr_mistakes);
        return nr_mistakes ? EXIT_FAILURE : EXIT_SUCCESS;
    } catch (std::exception const& e) {
        fprintf(stderr, "%s\n", e.what());
        return EXIT_FAILURE;
    }
}
