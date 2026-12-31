// Looks for mistakes in parts 1 to 5 and part 7 of PROOF.md. Everything is counted directly from the
// stones: for every way to put stones on small boards, and for random groups on larger ones.

#include <algorithm>
#include <cstdint>
#include <cstdio>
#include <cstdlib>
#include <random>
#include <utility>
#include <vector>

class Board {
  public:
    Board(int height, int width): height_(height), width_(width), stones_(height * width) {}

    int height() const { return height_; }
    int width() const { return width_; }

    // Rows and columns of points are numbered from 1. Outside the board there are no stones
    bool stone(int row, int column) const {
        return row >= 1 && row <= height_ && column >= 1 && column <= width_ && stones_[index(row, column)];
    }
    bool empty(int row, int column) const {
        return row >= 1 && row <= height_ && column >= 1 && column <= width_ && !stones_[index(row, column)];
    }
    void set(int row, int column, bool stone) { stones_[index(row, column)] = stone; }

    int count_stones() const { return std::count(stones_.begin(), stones_.end(), 1); }
    bool next_to_stone(int row, int column) const {
        return stone(row - 1, column) || stone(row + 1, column) || stone(row, column - 1) || stone(row, column + 1);
    }
    bool next_to_empty(int row, int column) const {
        return empty(row - 1, column) || empty(row + 1, column) || empty(row, column - 1) || empty(row, column + 1);
    }
    int count_liberties() const;
    // Every empty point has a stone next to it
    bool covers() const;
    bool is_one_group() const;

    Board quarter_turn() const;
    // Pushes this column and the next one together
    Board push_together(int column) const;

  private:
    int index(int row, int column) const { return (row - 1) * width_ + column - 1; }

    int height_, width_;
    std::vector<char> stones_;
};

int Board::count_liberties() const {
    int liberties = 0;
    for (int row = 1; row <= height_; ++row)
        for (int column = 1; column <= width_; ++column)
            liberties += !stone(row, column) && next_to_stone(row, column);
    return liberties;
}

bool Board::covers() const {
    for (int row = 1; row <= height_; ++row)
        for (int column = 1; column <= width_; ++column)
            if (!stone(row, column) && !next_to_stone(row, column)) return false;
    return true;
}

bool Board::is_one_group() const {
    std::vector<char> found(stones_.size());
    std::vector<std::pair<int, int>> to_do;
    auto add = [&](int row, int column) {
        if (!stone(row, column) || found[index(row, column)]) return;
        found[index(row, column)] = 1;
        to_do.emplace_back(row, column);
    };
    for (int row = 1; row <= height_ && to_do.empty(); ++row)
        for (int column = 1; column <= width_ && to_do.empty(); ++column) add(row, column);
    if (to_do.empty()) return false;
    while (!to_do.empty()) {
        std::pair<int, int> const point = to_do.back();
        to_do.pop_back();
        add(point.first - 1, point.second);
        add(point.first + 1, point.second);
        add(point.first, point.second - 1);
        add(point.first, point.second + 1);
    }
    return found == stones_;
}

Board Board::quarter_turn() const {
    Board turned(width_, height_);
    for (int row = 1; row <= height_; ++row)
        for (int column = 1; column <= width_; ++column) turned.set(column, height_ + 1 - row, stone(row, column));
    return turned;
}

Board Board::push_together(int column) const {
    Board pushed(height_, width_ - 1);
    for (int row = 1; row <= height_; ++row)
        for (int new_column = 1; new_column < width_; ++new_column) {
            bool const from_left = new_column <= column && stone(row, new_column);
            bool const from_right = new_column >= column && stone(row, new_column + 1);
            pushed.set(row, new_column, from_left || from_right);
        }
    return pushed;
}

// The corners of the points. Rows and columns of corners are numbered from 0
class Corners {
  public:
    explicit Corners(Board const& board);

    int rows() const { return rows_; }
    int columns() const { return columns_; }
    bool untouched(int row, int column) const { return around(row, column) == 0; }
    // Is this corner the centre of a 2x2 square of stones that are all next to an empty point?
    bool block(int row, int column) const { return blocks_[row * columns_ + column]; }
    // Untouched corners in a rectangle with this upper left corner
    int count_untouched(int row, int column, int nr_rows, int nr_columns) const;
    int count_blocks(int row, int column, int nr_rows, int nr_columns) const;
    // The highest number of triples that the row starts with
    int triples(int row) const;

  private:
    int around(int row, int column) const { return nr_stones_[row * columns_ + column]; }

    int rows_, columns_;
    // The number of stones around each corner
    std::vector<int> nr_stones_;
    std::vector<char> blocks_;
};

Corners::Corners(Board const& board): rows_(board.height() + 1), columns_(board.width() + 1) {
    for (int row = 0; row < rows_; ++row)
        for (int column = 0; column < columns_; ++column) {
            nr_stones_.push_back(board.stone(row, column) + board.stone(row, column + 1) +
                                 board.stone(row + 1, column) + board.stone(row + 1, column + 1));
            blocks_.push_back(nr_stones_.back() == 4 &&
                              board.next_to_empty(row, column) && board.next_to_empty(row, column + 1) &&
                              board.next_to_empty(row + 1, column) && board.next_to_empty(row + 1, column + 1));
        }
}

int Corners::count_untouched(int row, int column, int nr_rows, int nr_columns) const {
    int count = 0;
    for (int r = row; r < row + nr_rows; ++r)
        for (int c = column; c < column + nr_columns; ++c) count += untouched(r, c);
    return count;
}

int Corners::count_blocks(int row, int column, int nr_rows, int nr_columns) const {
    int count = 0;
    for (int r = row; r < row + nr_rows; ++r)
        for (int c = column; c < column + nr_columns; ++c) count += block(r, c);
    return count;
}

int Corners::triples(int row) const {
    int triples = 0;
    while (3 * triples + 1 < columns_ && untouched(row, 3 * triples) && !untouched(row, 3 * triples + 1)) ++triples;
    return triples;
}

// The lemmas about rows of corners. Turning the board checks them for columns
static char const* find_mistake_in_rows(Corners const& corners) {
    int const rows = corners.rows(), columns = corners.columns();
    auto untouched = [&](int row, int column) { return corners.untouched(row, column); };

    for (int row = 0; row < rows; ++row)
        for (int column = 0; column < columns; ++column) {
            if (untouched(row, column) && row + 1 < rows &&
                ((column > 0 && untouched(row + 1, column - 1)) ||
                 (column + 1 < columns && untouched(row + 1, column + 1)))) return "lemma 3, rule 1";
            bool const left = column == 0 || untouched(row, column - 1);
            bool const right = column + 1 == columns || untouched(row, column + 1);
            if (!untouched(row, column) && left && right) return "lemma 3, rule 2";
        }

    for (int row = 0; row < rows; ++row)
        for (int column = 0; column + 3 <= columns; ++column) {
            if (row + 2 <= rows) {
                int const upper = corners.count_untouched(row, column, 1, 3);
                int const lower = corners.count_untouched(row + 1, column, 1, 3);
                if ((upper >= 2 && lower) || (lower >= 2 && upper)) return "lemma 4";
                if (upper + lower > 2 && upper != 3 && lower != 3) return "lemma 5, 2x3";
                if (upper + lower > 3) return "lemma 5, 2x3";
                if (corners.count_untouched(row, column, 2, 2) > 2) return "lemma 5, 2x2";
            }
            if (row + 3 <= rows && corners.count_untouched(row, column, 3, 3) > 3) return "lemma 5, 3x3";
        }

    if (columns % 3 == 2)
        for (int row = 0; row < rows; ++row)
            if (3 * corners.triples(row) >= columns) return "number of triples";

    for (int row = 0; row + 3 <= rows; ++row) {
        int const lowest_triples = std::min({ corners.triples(row), corners.triples(row + 1), corners.triples(row + 2) });
        for (int triples = 0; 3 * triples + 2 <= columns; ++triples) {
            if (lowest_triples >= triples + 1) continue;
            int const limit = 3 * triples + 2 + corners.count_blocks(row + 1, 0, 1, 3 * triples + 2);
            if (corners.count_untouched(row, 0, 3, 3 * triples + 2) > limit) return "lemma 6";
        }
    }

    if (columns % 3 == 1)
        for (int row = 0; row + 3 <= rows; ++row) {
            bool regular = true;
            for (int column = 0; column < columns; ++column)
                regular = regular && untouched(row + 1, column) == (column % 3 == 0);
            if (corners.count_untouched(row, 0, 3, columns) > columns + (regular ? 2 : 0)) return "three rows on a board with both sides a multiple of 3";
        }

    // The strips of lemma 7, but with rows instead of columns
    if (columns % 3 != 1)
        for (int row = 0; row + 3 <= rows; ++row)
            if (corners.count_untouched(row, 0, 3, columns) > columns + corners.count_blocks(row + 1, 0, 1, columns))
                return "lemma 7";

    for (int row = 0; row < rows; ++row)
        for (int triples = 0; triples <= corners.triples(row) && 3 * triples + 2 <= columns; ++triples)
            for (int upper = std::max(row - 2, 0); upper <= row && upper + 2 <= rows; ++upper)
                if (corners.count_untouched(upper, 0, 2, 3 * triples + 2) > 2 * triples + 2) return "lemma 8";
    return nullptr;
}

// The highest value that part 5 gives for U - B. If only one side is a multiple of 3 that part uses no such value
static int highest_untouched(int height, int width) {
    int const nr_corners = (height + 1) * (width + 1);
    int const v = std::min(height, width) / 3, w = std::max(height, width) / 3;
    if (height % 3 == 0 && width % 3 == 0) return 3 * v * w + v + 3 * w;
    if (height % 3 == 0 || width % 3 == 0) return nr_corners;
    if (height % 3 == 1 && width % 3 == 1) return (nr_corners + 2) / 3;
    return nr_corners / 3;
}

static int lowest_stones(int height, int width) {
    int const nr_corners = (height + 1) * (width + 1);
    if (height % 3 == 0 && width % 3 == 0) return std::min(height, width) * (std::max(height, width) + 1) / 3;
    if (width % 3 == 0) return (height + 1) * width / 3;
    if (height % 3 == 0) return (width + 1) * height / 3;
    if (height % 3 == 1 && width % 3 == 1) return (nr_corners - 4) / 3;
    return nr_corners / 3 - 1;
}

static char const* find_mistake_in_pushing(Board const& board) {
    for (int column = 1; column < board.width(); ++column) {
        bool is_connected = false;
        for (int row = 1; row <= board.height(); ++row)
            is_connected = is_connected || (board.stone(row, column) && board.stone(row, column + 1));
        if (!is_connected) continue;
        Board const pushed = board.push_together(column);
        if (!pushed.is_one_group() || !pushed.covers() || pushed.count_stones() >= board.count_stones()) return "pushing two columns together";
    }
    return nullptr;
}

// Part 7. The board has 1, 2 or 3 rows and at least as many columns
static int lowest_stones_few_rows(int height, int width) {
    if (height == 1) return std::max(width - 2, 1);
    return height == 2 && width == 3 ? 2 : width;
}

// Returns what is wrong, or nullptr
static char const* find_mistake_few_rows(Board const& board) {
    if (!board.is_one_group()) return nullptr;
    int const height = board.height(), width = board.width(), lowest = lowest_stones_few_rows(height, width);
    if (board.count_liberties() > height * width - lowest) return "the theorem of part 7";
    if (!board.covers()) return nullptr;
    if (board.count_stones() < lowest) return "lowest number of stones in part 7";
    std::vector<int> in_column(width + 1);
    for (int row = 1; row <= height; ++row)
        for (int column = 1; column <= width; ++column) in_column[column] += board.stone(row, column);
    for (int column = 2; column < width; ++column)
        if (!in_column[column]) return "lemma 9, rule 1";
    if (width >= 2 && ((!in_column[1] && in_column[2] != height) || (!in_column[width] && in_column[width - 1] != height)))
        return "lemma 9, rule 2";
    return nullptr;
}

// Returns what is wrong, or nullptr
static char const* find_mistake(Board const& board) {
    int const height = board.height(), width = board.width();
    bool const is_one_group = board.is_one_group(), covers = board.covers();
    int const nr_stones = board.count_stones(), most_liberties = height * width - lowest_stones(height, width);
    Corners const corners(board);
    int const nr_untouched = corners.count_untouched(0, 0, height + 1, width + 1);
    int const nr_blocks = corners.count_blocks(0, 0, height + 1, width + 1);

    if (is_one_group) {
        if (board.count_liberties() > most_liberties) return "the theorem";
        if ((height + 1) * (width + 1) - nr_untouched > 2 * nr_stones + 2 - nr_blocks) return "lemma 2";
    }
    if (covers) {
        if (char const* mistake = find_mistake_in_rows(corners)) return mistake;
        if (char const* mistake = find_mistake_in_rows(Corners(board.quarter_turn()))) return mistake;
    }
    if (is_one_group && covers) {
        for (int row = 1; row < height; ++row)
            if (corners.count_untouched(row, 0, 1, width + 1) == width + 1) return "no complete row is untouched";
        for (int column = 1; column < width; ++column)
            if (corners.count_untouched(0, column, height + 1, 1) == height + 1) return "no complete column is untouched";
        int const untouched = height % 3 == 0 && width % 3 == 0 ? nr_untouched : nr_untouched - nr_blocks;
        if (untouched > highest_untouched(height, width)) return "part 5";
        if (nr_stones < lowest_stones(height, width)) return "lowest number of stones";
        return find_mistake_in_pushing(board);
    }
    return nullptr;
}

static bool report(Board const& board, char const* mistake) {
    if (!mistake) return false;
    #pragma omp critical (report)
    {
        printf("%s is wrong for\n", mistake);
        for (int row = 1; row <= board.height(); ++row) {
            for (int column = 1; column <= board.width(); ++column) putchar(board.stone(row, column) ? 'X' : '.');
            putchar('\n');
        }
    }
    return true;
}

static long check_all(int height, int width) {
    long nr_mistakes = 0;
    // The highest number of liberties found
    int most_liberties = 0;
    int const nr_points = height * width;
    #pragma omp parallel for schedule(dynamic, 4096) reduction(+:nr_mistakes) reduction(max:most_liberties)
    for (uint32_t stones = 1; stones < UINT32_C(1) << nr_points; ++stones) {
        Board board(height, width);
        for (int point = 0; point < nr_points; ++point)
            board.set(point / width + 1, point % width + 1, stones >> point & 1);
        nr_mistakes += report(board, height <= 3 ? find_mistake_few_rows(board) : find_mistake(board));
        if (board.is_one_group()) most_liberties = std::max(most_liberties, board.count_liberties());
    }
    int const lowest = height <= 3 ? lowest_stones_few_rows(height, width) : lowest_stones(height, width);
    if (most_liberties != height * width - lowest) {
        printf("No group on %dx%d has as many liberties as the theorem says\n", height, width);
        ++nr_mistakes;
    }
    printf("%2dx%-2d: all ways to put stones, %ld mistakes\n", height, width, nr_mistakes);
    return nr_mistakes;
}

// Starts with a full board and takes stones away in a random order, as long as the stones stay
// one group that covers the board
static Board random_group(int height, int width, std::mt19937& random) {
    Board board(height, width);
    std::vector<std::pair<int, int>> points;
    for (int row = 1; row <= height; ++row)
        for (int column = 1; column <= width; ++column) {
            board.set(row, column, true);
            points.emplace_back(row, column);
        }
    std::shuffle(points.begin(), points.end(), random);
    for (auto const& point: points) {
        board.set(point.first, point.second, false);
        if (!board.covers() || !board.is_one_group()) board.set(point.first, point.second, true);
    }
    return board;
}

static long check_random(int height, int width, int nr_groups) {
    std::mt19937 random(height * 100 + width);
    long nr_mistakes = 0;
    int least = height * width;
    for (int i = 0; i < nr_groups; ++i) {
        Board const board = random_group(height, width, random);
        least = std::min(least, board.count_stones());
        nr_mistakes += report(board, find_mistake(board));
    }
    printf("%2dx%-2d: %d random groups, %ld mistakes, at least %2d stones, the lowest possible number is %2d\n",
           height, width, nr_groups, nr_mistakes, least, lowest_stones(height, width));
    return nr_mistakes;
}

int main() {
    long nr_mistakes = 0;
    for (auto const& size: { std::make_pair(1, 12), std::make_pair(2, 8), std::make_pair(3, 6) })
        for (int width = size.first; width <= size.second; ++width) nr_mistakes += check_all(size.first, width);
    for (auto const& size: { std::make_pair(4, 4), std::make_pair(4, 5), std::make_pair(4, 6) })
        nr_mistakes += check_all(size.first, size.second);
    for (int height = 4; height <= 12; ++height)
        for (int width = height; width <= 12; ++width) nr_mistakes += check_random(height, width, 500);
    printf(nr_mistakes ? "%ld MISTAKES\n" : "No mistakes\n", nr_mistakes);
    return nr_mistakes ? EXIT_FAILURE : EXIT_SUCCESS;
}
