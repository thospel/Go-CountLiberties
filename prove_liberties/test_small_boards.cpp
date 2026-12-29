// Checks the rules of prove_liberties with all groups on some small boards that
// follow lemma 2 of README.md. See "Testing" there.

#define NO_MAIN
#include "prove_liberties.cpp"

// Bit x * height + y is the point in board column x and row y
typedef uint32_t Board;

static long nr_errors = 0;

static void check(bool is_right, char const* what, int height, int width, Board board) {
    if (is_right) return;
    if (++nr_errors <= 10)
        printf("ERROR on %dx%d, board %x: %s\n", width, height, board, what);
}

// The neighbours of a point that are on the board
static std::vector<int> neighbours(int point, int height, int nr_points) {
    std::vector<int> result;
    if (point % height)              result.push_back(point - 1);
    if (point % height < height - 1) result.push_back(point + 1);
    if (point >= height)             result.push_back(point - height);
    if (point + height < nr_points)  result.push_back(point + height);
    return result;
}

static int count_touching(Board board, int point, int height, int nr_points) {
    int nr_stones = 0;
    for (int neighbour: neighbours(point, height, nr_points)) nr_stones += board >> neighbour & 1;
    return nr_stones;
}

static bool follows_lemma_2(Board board, int height, int nr_points) {
    for (int point = 0; point < nr_points; ++point) {
        int row = point % height;
        if (!(board >> point & 1) || (row != 0 && row != height - 1)) continue;
        if (!(board >> (row ? point - 1 : point + 1) & 1)) return false;
        for (int side: { point - height, point + height })
            if (side < 0 || side >= nr_points || board >> side & 1 ||
                count_touching(board, side, height, nr_points) != 1) return false;
    }
    return true;
}

// The column for the first nr_known points, counted directly from the stones
static Column count_column(Board board, int nr_known, int height) {
    std::vector<int> chain_of(nr_known, -1);
    Column column{0, 0, 0, false, 0};
    auto is_stone = [&](int point) { return point >= 0 && point < nr_known && (board >> point & 1); };
    int nr_stones = 0, nr_contacts = 0;
    for (int point = 0; point < nr_known; ++point) {
        int row = point % height;
        bool is_front = point + height >= nr_known;
        int nr_touching = 0;
        // Points of this board column below the newest one are not known
        for (int neighbour: neighbours(point, height, nr_known))
            if (neighbour < nr_known) nr_touching += is_stone(neighbour);
        if (is_stone(point)) {
            ++nr_stones;
            nr_contacts += nr_touching;
            column.waste += (row == 0) + (row == height - 1) + (point < height);
            if (is_front) column.stones |= static_cast<Rows>(1) << row;
            if (chain_of[point] >= 0) continue;
            // Give the same number to all connected stones
            std::vector<int> to_do(1, point);
            chain_of[point] = column.nr_chains;
            while (!to_do.empty()) {
                int stone = to_do.back();
                to_do.pop_back();
                for (int neighbour: neighbours(stone, height, nr_known))
                    if (neighbour < nr_known && is_stone(neighbour) && chain_of[neighbour] < 0) {
                        chain_of[neighbour] = column.nr_chains;
                        to_do.push_back(neighbour);
                    }
            }
            ++column.nr_chains;
        } else if (nr_touching)
            column.waste += nr_touching - 1;
        else if (is_front)
            column.open |= static_cast<Rows>(1) << row;
        else
            column.waste += 2;
    }
    column.waste += 2 * (nr_contacts / 2 - (nr_stones - column.nr_chains));
    int newest = nr_known - 1;
    column.is_joined = newest % height != height - 1 &&
        is_stone(newest) && is_stone(newest - height) && is_stone(newest - height + 1);
    return column;
}

// Follow the group with the rules of the program. Gives the numbers_index and
// the waste after every number of points
template <class Tested>
static std::vector<std::pair<int, int>> follow(Tested const& prover, Board board, int height, int width) {
    std::vector<std::pair<int, int>> followed(1, std::make_pair(prover.edge_index(), 0));
    Column column{0, 0, 0, false, 0};
    for (int point = 0; point < height * width; ++point) {
        Column expected = count_column(board, point + 1, height);
        bool is_found = false;
        Column next = column;
        prover.add_point(column, point % height, point < height, [&](Column const& result) {
            if (result.stones    == expected.stones &&
                result.open      == expected.open &&
                result.nr_chains == expected.nr_chains &&
                result.is_joined == expected.is_joined) {
                is_found = true;
                next = result;
            }
        });
        check(is_found, "the rules do not allow the next point", height, width, board);
        if (!is_found) return followed;
        check(next.waste == expected.waste, "wrong waste", height, width, board);
        check(next.waste >= column.waste, "the waste decreases", height, width, board);
        column = next;
        followed.emplace_back(prover.numbers_index(column, point % height), column.waste);
    }
    return followed;
}

static void test_board_size(int height, int width) {
    int const nr_points = height * width;
    Prover<uint64_t> const prover(height, true, true);
    long nr_groups = 0, nr_with_edge_stones = 0;
    Board edge_rows = 0;
    for (int x = 0; x < width; ++x) edge_rows |= (1U | 1U << (height-1)) << x * height;

    #pragma omp parallel for schedule(dynamic, 4096) reduction(+:nr_groups, nr_with_edge_stones)
    for (Board board = 1; board < 1U << nr_points; ++board) {
        // Skips most boards quickly
        if (!follows_lemma_2(board, height, nr_points)) continue;
        if (!(board & (board - 1))) continue;
        if (count_column(board, nr_points, height).nr_chains != 1) continue;
        Board turned = 0;
        int nr_liberties = 0;
        for (int point = 0; point < nr_points; ++point)
            if (board >> point & 1) turned |= 1U << (nr_points - 1 - point);
            else nr_liberties += count_touching(board, point, height, nr_points) > 0;
        int const waste = 2 * nr_points + 2 - 3 * nr_liberties;

        auto left  = follow(prover, board,  height, width);
        auto right = follow(prover, turned, height, width);
        if (static_cast<int>(left.size()) <= nr_points || static_cast<int>(right.size()) <= nr_points) continue;
        for (int i = 0; i <= nr_points; ++i) {
            auto const& x = left[i];
            auto const& y = right[nr_points - i];
            check(x.second + y.second <= waste, "the parts waste more than the group", height, width, board);
            check(x.second + y.second + prover.lowest_cost(x.first, y.first) <= waste,
                  "the lowest cost is too high", height, width, board);
        }
        ++nr_groups;
        nr_with_edge_stones += (board & edge_rows) != 0;
    }
    printf("Board %dx%d: %ld groups followed, %ld with stones in the top or bottom row\n",
           width, height, nr_groups, nr_with_edge_stones);
}

int main() {
    test_board_size(4, 4);
    test_board_size(4, 5);
    test_board_size(5, 4);
    test_board_size(6, 3);
    test_board_size(7, 3);
    test_board_size(4, 6);
    test_board_size(6, 4);
    // Normally only used for higher boards
    check(Prover<unsigned __int128>(18, false, true).run(), "not proven with 128 bits", 18, 0, 0);
    printf(nr_errors ? "%ld ERRORS\n" : "No errors\n", nr_errors);
    return nr_errors != 0;
}
