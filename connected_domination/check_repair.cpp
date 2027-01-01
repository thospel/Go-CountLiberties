// Checks the proofs in REPAIRS.md by carrying them out on many boards.
//
//     g++ -std=c++17 -O2 -o check_repair check_repair.cpp
//     ./check_repair                 # boards of at most 56 points, 100 sets each
//     ./check_repair 72 300          # at most 72 points, 300 sets each
//
// The program first shows counterexamples to three steps in arXiv 2109.14108, as
// boards, and what the repaired proof does with the same boards. After that it
// tests the repaired proof.
//
// Words used in this file (point, stone and board after the game of Go):
//   point (x, y)  column x (1 to width) and row y (1 to height). Row 1 is
//                 printed at the bottom.
//   stone         a point that is in the set. Other points are empty.
//   board         a set of stones on a grid.
//   dominated     a point is dominated if it is a stone or is next to a stone.
//   valid set     a set of stones that is connected and dominates all points (a
//                 connected dominating set).

#include <algorithm>
#include <cstdlib>
#include <deque>
#include <functional>
#include <iostream>
#include <map>
#include <random>
#include <set>
#include <stdexcept>
#include <string>
#include <unordered_map>
#include <utility>
#include <vector>

using std::string;
using std::vector;

struct Point {
    int x;
    int y;
};

bool operator==(Point a, Point b) { return a.x == b.x && a.y == b.y; }
bool operator<(Point a, Point b) {
    return a.x != b.x ? a.x < b.x : a.y < b.y;
}

vector<Point> neighbours(Point point) {
    return {{point.x + 1, point.y},
            {point.x - 1, point.y},
            {point.x, point.y + 1},
            {point.x, point.y - 1}};
}

// ---------------------------------------------------------------------------
// Board: a set of stones on a grid
// ---------------------------------------------------------------------------

class Board {
public:
    Board(int width, int height)
        : width_(width), height_(height), stones_(width * height, false) {}

    // Rows are given as they are printed: the highest row first, '#' is a stone.
    explicit Board(const vector<string>& rows)
        : Board(rows[0].size(), rows.size()) {
        for (int y = 1; y <= height_; ++y)
            for (int x = 1; x <= width_; ++x)
                if (rows[height_ - y][x - 1] == '#') add({x, y});
    }

    int width() const { return width_; }
    int height() const { return height_; }

    bool inside(Point point) const {
        return 1 <= point.x && point.x <= width_ &&
               1 <= point.y && point.y <= height_;
    }

    // Points outside the grid count as empty.
    bool stone(Point point) const {
        return inside(point) && stones_[index(point)];
    }
    bool stone(int x, int y) const { return stone(Point{x, y}); }

    void add(Point point) { set(point, true); }
    void remove(Point point) { set(point, false); }

    int count() const {
        return std::count(stones_.begin(), stones_.end(), true);
    }

    vector<Point> points() const {
        vector<Point> result;
        for (int y = 1; y <= height_; ++y)
            for (int x = 1; x <= width_; ++x) result.push_back({x, y});
        return result;
    }

    // Points outside the grid count as dominated.
    bool dominated(Point point) const {
        if (!inside(point) || stone(point)) return true;
        for (Point next : neighbours(point))
            if (stone(next)) return true;
        return false;
    }

    bool operator<(const Board& other) const { return stones_ < other.stones_; }

private:
    int index(Point point) const {
        return (point.y - 1) * width_ + point.x - 1;
    }

    void set(Point point, bool value) {
        if (!inside(point)) throw std::logic_error("point outside the grid");
        stones_[index(point)] = value;
    }

    int width_;
    int height_;
    vector<bool> stones_;
};

bool dominates_all(const Board& board) {
    for (Point point : board.points())
        if (!board.dominated(point)) return false;
    return true;
}

// The extra edge of the repaired proof: (1, 2) and (1, 5) count as neighbours
// when connections are followed, but they do not dominate each other's
// neighbours.
enum class ExtraEdge { no, yes };

const Point extra_edge_low{1, 2};
const Point extra_edge_high{1, 5};

vector<Point> connected_neighbours(Point point, ExtraEdge extra_edge) {
    vector<Point> result = neighbours(point);
    if (extra_edge == ExtraEdge::yes) {
        if (point == extra_edge_low) result.push_back(extra_edge_high);
        if (point == extra_edge_high) result.push_back(extra_edge_low);
    }
    return result;
}

// All stones that are connected to `start`.
std::set<Point> connected_part(const Board& board, Point start,
                               ExtraEdge extra_edge) {
    std::set<Point> part{start};
    vector<Point> todo{start};
    while (!todo.empty()) {
        Point point = todo.back();
        todo.pop_back();
        for (Point next : connected_neighbours(point, extra_edge))
            if (board.stone(next) && part.insert(next).second)
                todo.push_back(next);
    }
    return part;
}

bool connected(const Board& board, ExtraEdge extra_edge = ExtraEdge::no) {
    for (Point point : board.points())
        if (board.stone(point)) {
            int size = connected_part(board, point, extra_edge).size();
            return size == board.count();
        }
    return false;
}

// ---------------------------------------------------------------------------
// The size of a smallest valid set according to the theorem: F(m, n)
// ---------------------------------------------------------------------------

int formula(int m, int n) {
    int m_rest = m % 3;
    int n_rest = n % 3;
    if (m_rest == 0 && n_rest == 0) return (m * n + std::min(m, n)) / 3;
    if (m_rest == 0) return m * (n + 1) / 3;
    if (n_rest == 0) return (m + 1) * n / 3;
    if (m_rest == 1 && n_rest == 1) return (m * n + m + n - 3) / 3;
    return (m * n + m + n - 2) / 3;
}

// ---------------------------------------------------------------------------
// Lemma A: make a row one stone longer
// ---------------------------------------------------------------------------

// The situation of lemma A: row `q` is filled up to column `p`.
struct Situation {
    int p;
    int q;
    std::function<bool(Point)> in_base;  // stones that have to stay
    ExtraEdge extra_edge;
};

struct ProofFailed : std::runtime_error {
    using std::runtime_error::runtime_error;
};

// Shortest path of stones from the base to `target`. The first point is in the
// base, all others are not.
vector<Point> path_from_base(const Board& board, const Situation& situation,
                             Point target) {
    std::map<Point, Point> previous;
    std::set<Point> seen;
    std::deque<Point> todo;
    for (Point point : board.points())
        if (situation.in_base(point)) {
            seen.insert(point);
            todo.push_back(point);
        }
    while (!todo.empty()) {
        Point point = todo.front();
        todo.pop_front();
        for (Point next : neighbours(point))
            if (board.stone(next) && seen.insert(next).second) {
                previous.insert({next, point});
                todo.push_back(next);
            }
    }
    if (!seen.count(target)) throw ProofFailed("no path to the base");

    vector<Point> path{target};
    while (previous.count(path.back()))
        path.push_back(previous.at(path.back()));
    std::reverse(path.begin(), path.end());
    return path;
}

// "How to gain a stone on a path" in the proof, for a path from the base to
// `target`. The caller adds the stones that close the gap.
// Returns true after the long step, where nothing may dominate (p+3, q+1).
bool gain_stone_on_path(Board& board, const Situation& situation, Point target,
                        string& case_name) {
    const int p = situation.p;
    const int q = situation.q;
    vector<Point> path = path_from_base(board, situation, target);
    if (path.size() < 3) throw ProofFailed("target is next to the base");
    const Point u = path[0];
    const Point v = path[1];
    const Point t = path[2];

    const bool starts_above_p = u == Point{p, q} && v == Point{p, q + 1};
    if (!starts_above_p) {
        const bool straight = v.x - u.x == t.x - v.x && v.y - u.y == t.y - v.y;
        if (!straight) throw ProofFailed("path does not go straight on");
        board.remove(v);
        case_name += ", v not above p";
        return false;
    }

    // The path starts with (p, q), (p, q+1), (p+1, q+1), (p+2, q+1), and there
    // is a row above it:
    //
    //     . . . .              . + . .
    //     # # # .              - # - .
    //     # . ? .   becomes    # . ? .     (row q is the lowest row shown)
    const bool long_step = t == Point{p + 1, q + 1} && path.size() > 3 &&
                           path[3] == Point{p + 2, q + 1};
    if (long_step && q + 1 < board.height()) {
        board.remove({p, q + 1});
        board.remove({p + 2, q + 1});
        board.add({p + 1, q + 2});
        case_name += ", long step";
        return true;
    }

    board.remove(v);
    case_name += ", v above p, no long step";
    return false;
}

// Carries out the proof of lemma A: returns a set with a stone on (p+1, q) that
// is not larger than `board`. `case_name` tells which case of the proof was used.
Board lemma_a(Board board, const Situation& situation, string& case_name) {
    const int p = situation.p;
    const int q = situation.q;
    const bool has_lower_row = q >= 5;  // row q-3 is filled and in the base

    // The columns after the filled part of row q.
    const int a = p + 1;
    const int b = p + 2;
    const int c = p + 3;
    const int d = p + 4;

    if (board.stone(a, q)) {
        case_name = "no change needed";
    } else if (board.stone(p, q - 1)) {
        case_name = "case 1";
        board.remove({p, q - 1});
        board.add({a, q});
    } else if (has_lower_row && board.stone(a, q - 2)) {
        case_name = "case 2";
        board.remove({a, q - 2});
        board.add({a, q});
    } else {
        // A stone on (a, q-1) is redundant. Without it only (b, q-1) can dominate
        // that point.
        if (board.stone(a, q - 1)) board.remove({a, q - 1});
        if (!board.stone(b, q - 1)) throw ProofFailed("(p+2, q-1) is empty");

        if (board.stone(b, q)) {
            case_name = "case 3";
            const bool long_step =
                gain_stone_on_path(board, situation, {b, q}, case_name);
            if (long_step && c <= board.width()) {
                board.remove({b, q - 1});
                board.add({c, q});
            }
            board.add({a, q});
        } else if (board.stone(c, q - 1)) {
            case_name = "case 4a";
            if (has_lower_row && board.stone(b, q - 2)) {
                board.remove({b, q - 2});
                board.add({c, q - 2});
            }
            board.remove({b, q - 1});
            board.add({a, q});
        } else {
            if (!has_lower_row || !board.stone(b, q - 2))
                throw ProofFailed("(p+2, q-1) is not connected");
            const bool dominated_otherwise =
                c > board.width() || board.stone(c, q) ||
                board.stone(c, q - 2) || board.stone(d, q - 1);
            if (dominated_otherwise) {
                case_name = "case 4b";
                board.remove({b, q - 1});
                board.add({a, q});
            } else {
                case_name = "case 4c";
                board.remove({b, q - 1});
                board.remove({b, q - 2});
                const Point target =
                    board.stone(d, q) ? Point{d, q} : Point{c, q + 1};
                gain_stone_on_path(board, situation, target, case_name);
                board.add({a, q});
                board.add({b, q});
                board.add({c, q});
            }
        }
    }

    // Row q is filled up to column a. These points are redundant if they are
    // stones.
    board.remove({p, q - 1});
    if (has_lower_row) board.remove({a, q - 2});
    if (a == board.width()) board.remove({a, q - 1});
    return board;
}

// Everything that lemma A promises about its result.
void check_lemma_a(const Board& before, const Board& after,
                   const Situation& situation) {
    if (!dominates_all(after)) throw ProofFailed("a point is not dominated");
    if (!connected(after, situation.extra_edge))
        throw ProofFailed("not connected");
    if (after.count() > before.count()) throw ProofFailed("more stones");
    if (!after.stone(situation.p + 1, situation.q))
        throw ProofFailed("(p+1, q) is empty");
    for (Point point : before.points())
        if (situation.in_base(point) && !after.stone(point))
            throw ProofFailed("a stone of the base is gone");

    // The points below the filled part of row q.
    const int p = situation.p;
    const int q = situation.q;
    auto must_be_empty = [&](Point point) {
        if (after.stone(point) && !situation.in_base(point))
            throw ProofFailed("a point below row q is not empty");
    };
    for (int x = 1; x <= p; ++x) must_be_empty({x, q - 1});
    if (p + 1 == after.width()) must_be_empty({p + 1, q - 1});
    if (q >= 5)
        for (int x = 1; x <= p + 1; ++x) must_be_empty({x, q - 2});
}

// ---------------------------------------------------------------------------
// Lemma B: a valid set for a grid that is 3 rows lower
// ---------------------------------------------------------------------------

// Row 2 is full and (1, 5) is a stone. The first half of the argument: removes
// one stone in row 3 that connects (1, 5) to row 2. The extra edge connects the
// two instead.
Board use_extra_edge(Board board) {
    std::map<Point, Point> previous;
    std::set<Point> seen{extra_edge_high};
    std::deque<Point> todo{extra_edge_high};
    while (!todo.empty()) {
        Point point = todo.front();
        todo.pop_front();
        if (point.y == 3) {  // row 2 is full, so it is the next point
            if (!(previous.at(point) == Point{point.x, 4}))
                throw ProofFailed("path does not enter row 3 from above");
            board.remove(point);
            return board;
        }
        for (Point next : neighbours(point))
            if (board.stone(next) && seen.insert(next).second) {
                previous.insert({next, point});
                todo.push_back(next);
            }
    }
    throw ProofFailed("(1, 5) is not connected to row 2");
}

// The situation of lemma A in the proof of lemma B: row 2 is full, row 5 is
// filled up to column p, and the extra edge connects them.
Situation second_row_situation(int p) {
    auto in_base = [p](Point point) {
        return point.y == 2 || (point.y == 5 && point.x <= p);
    };
    return {p, 5, in_base, ExtraEdge::yes};
}

// Rows 4 and up as a separate grid.
Board without_lowest_3_rows(const Board& board) {
    Board result(board.width(), board.height() - 3);
    for (Point point : result.points())
        if (board.stone(point.x, point.y + 3)) result.add(point);
    return result;
}

// Counts how often each case of the proofs was used.
std::map<string, long> case_count;

// The whole argument: returns the valid set for the smaller grid.
Board to_smaller_grid(const Board& start) {
    Board board = use_extra_edge(start);
    if (!dominates_all(board) || !connected(board, ExtraEdge::yes))
        throw ProofFailed("the extra edge does not keep the set valid");

    for (int p = 1; p < board.width(); ++p) {
        const Situation situation = second_row_situation(p);
        string case_name;
        Board next = lemma_a(board, situation, case_name);
        check_lemma_a(board, next, situation);
        ++case_count["lemma B, " + case_name];
        board = next;
    }

    const Board smaller = without_lowest_3_rows(board);
    if (!dominates_all(smaller) || !connected(smaller))
        throw ProofFailed("no valid set for the smaller grid");
    if (smaller.count() > start.count() - start.width() - 1)
        throw ProofFailed("too many stones on the smaller grid");
    return smaller;
}

// ---------------------------------------------------------------------------
// Random smallest valid sets
// ---------------------------------------------------------------------------

// Tells for every point if it has to be a stone, has to be empty, or is free.
class Pattern {
public:
    enum Kind { free, stone, empty };

    Pattern(int width, int height)
        : width_(width), height_(height), kinds_(width * height, free) {}

    int width() const { return width_; }
    int height() const { return height_; }
    Kind at(Point point) const { return kinds_[index(point)]; }
    void set(Point point, Kind kind) { kinds_[index(point)] = kind; }

    // Columns and rows exchanged.
    Pattern turned() const {
        Pattern result(height_, width_);
        for (int y = 1; y <= height_; ++y)
            for (int x = 1; x <= width_; ++x)
                result.set({y, x}, at({x, y}));
        return result;
    }

private:
    int index(Point point) const {
        return (point.y - 1) * width_ + point.x - 1;
    }

    int width_;
    int height_;
    vector<Kind> kinds_;
};

std::mt19937 random_generator(1);

int random_below(int limit) { return random_generator() % limit; }

// The points are decided one by one, row after row. The front has one character
// for each column, for the last decided point in that column:
//   '.'         empty and dominated
//   '?'         empty and not dominated. Only the point above it can do that.
//   'a', 'b'..  a stone. Stones with the same letter are connected.
using Front = string;

const char new_letter = 'z';

bool is_stone(char c) { return 'a' <= c && c <= 'z'; }

// Renames the letters in order of appearance, so equal situations have equal
// fronts.
Front with_standard_letters(Front front) {
    std::map<char, char> names;
    for (char& c : front)
        if (is_stone(c)) {
            const char next_name = 'a' + names.size();
            c = names.insert({c, next_name}).first->second;
        }
    return front;
}

// The ways to reach a front with the fewest stones.
struct Reached {
    int stones = 0;
    struct Step {
        Front previous;
        bool placed_stone;
    };
    vector<Step> steps;
};

using Fronts = std::unordered_map<Front, Reached>;

void remember(Fronts& fronts, const Front& front, int stones,
              const Front& previous, bool placed_stone) {
    Reached& reached = fronts[with_standard_letters(front)];
    if (reached.steps.empty() || stones < reached.stones) {
        reached.stones = stones;
        reached.steps.clear();
    }
    if (stones == reached.stones)
        reached.steps.push_back({previous, placed_stone});
}

// Decides that the point in column `x` (counted from 0) is empty.
void place_empty(Fronts& fronts, const Front& front, int stones, int x,
                 bool last_point) {
    const char below = front[x];
    const char left = x > 0 ? front[x - 1] : '.';
    if (below == '?') return;  // that point can never be dominated
    if (is_stone(below) && std::count(front.begin(), front.end(), below) == 1) {
        // The stones connected to `below` get no more neighbours. That is only
        // possible if they are all stones there are.
        const bool other_stones = std::any_of(
            front.begin(), front.end(),
            [below](char c) { return is_stone(c) && c != below; });
        if (!last_point || other_stones) return;
    }
    Front next = front;
    next[x] = is_stone(below) || is_stone(left) ? '.' : '?';
    remember(fronts, next, stones, front, false);
}

// Decides that the point in column `x` (counted from 0) is a stone.
void place_stone(Fronts& fronts, const Front& front, int stones, int x) {
    const char below = front[x];
    const char left = x > 0 ? front[x - 1] : '.';
    Front next = front;
    next[x] = new_letter;
    for (char& c : next)
        if (is_stone(c) && (c == below || c == left)) c = new_letter;
    if (left == '?') next[x - 1] = '.';
    remember(fronts, next, stones + 1, front, true);
}

// Different random valid sets that follow the pattern and have formula(width,
// height) stones. The result is empty if there are none. `amount` is the number
// of random choices, so there can be fewer sets.
vector<Board> random_smallest_sets(const Pattern& pattern, int amount) {
    // The front is a row, so it is best to have short rows.
    if (pattern.width() > pattern.height()) {
        vector<Board> result;
        for (const Board& turned :
             random_smallest_sets(pattern.turned(), amount)) {
            Board board(pattern.width(), pattern.height());
            for (Point point : turned.points())
                if (turned.stone(point)) board.add({point.y, point.x});
            result.push_back(board);
        }
        return result;
    }

    const int width = pattern.width();
    const int height = pattern.height();
    const int size = formula(width, height);
    const vector<Point> points = Board(width, height).points();

    // fronts[i] has the fronts after i points.
    vector<Fronts> fronts(points.size() + 1);
    fronts[0][Front(width, '.')].stones = 0;
    for (size_t i = 0; i < points.size(); ++i) {
        const Pattern::Kind kind = pattern.at(points[i]);
        const int x = points[i].x - 1;
        for (const auto& [front, reached] : fronts[i]) {
            if (kind != Pattern::stone)
                place_empty(fronts[i + 1], front, reached.stones, x,
                            i + 1 == points.size());
            if (kind != Pattern::empty && reached.stones < size)
                place_stone(fronts[i + 1], front, reached.stones, x);
        }
    }

    vector<Front> complete;
    for (const auto& [front, reached] : fronts.back()) {
        const bool valid = std::all_of(front.begin(), front.end(), [](char c) {
            return c == '.' || c == 'a';
        });
        if (valid && reached.stones == size) complete.push_back(front);
    }
    if (complete.empty()) return {};

    // Go back from a complete front to the start, with random choices.
    std::set<Board> result;
    for (int n = 0; n < amount; ++n) {
        Board board(width, height);
        Front front = complete[random_below(complete.size())];
        for (size_t i = points.size(); i > 0; --i) {
            const auto& steps = fronts[i].at(front).steps;
            const Reached::Step& step = steps[random_below(steps.size())];
            if (step.placed_stone) board.add(points[i - 1]);
            front = step.previous;
        }
        result.insert(board);
    }
    return {result.begin(), result.end()};
}

// Adds up to `amount` random stones next to other stones, but only on points
// that the pattern leaves free. The result is a valid set that is larger than
// needed: the proofs do not need a smallest set.
Board with_extra_stones(Board board, const Pattern& pattern, int amount) {
    for (int attempt = 0; attempt < 200 && amount > 0; ++attempt) {
        const Point point{1 + random_below(board.width()),
                          1 + random_below(board.height())};
        if (pattern.at(point) != Pattern::free || board.stone(point)) continue;
        if (!board.dominated(point)) continue;
        board.add(point);
        --amount;
    }
    return board;
}

// ---------------------------------------------------------------------------
// Printing
// ---------------------------------------------------------------------------

using Picture = vector<string>;  // the highest row first

Picture picture(const Board& board) {
    Picture result;
    for (int y = board.height(); y >= 1; --y) {
        string row;
        for (int x = 1; x <= board.width(); ++x)
            row += board.stone(x, y) ? '#' : '.';
        result.push_back(row);
    }
    return result;
}

void mark(Picture& rows, Point point, char c) {
    rows[rows.size() - point.y][point.x - 1] = c;
}

void print_side_by_side(const string& left_title, const Picture& left,
                        const string& right_title, const Picture& right) {
    const size_t column = 24;
    auto padded = [column](string text) {
        text.resize(std::max(text.size() + 2, column), ' ');
        return text;
    };
    std::cout << "    " << padded(left_title) << right_title << "\n";
    for (size_t i = 0; i < std::max(left.size(), right.size()); ++i)
        std::cout << "    " << padded(i < left.size() ? left[i] : "")
                  << (i < right.size() ? right[i] : "") << "\n";
}

// Before: '-' marks the stones that the step removes.
// After: '+' marks the stones that the step adds, '?' the points that are not
// dominated. If the stones are not connected, the ones that are not connected to
// the lowest stone are shown as 'o' (added ones too).
void print_step(const Board& before, const Board& after) {
    Picture left = picture(before);
    Picture right = picture(after);
    std::set<Point> lowest_part;
    for (Point point : after.points())
        if (after.stone(point)) {
            lowest_part = connected_part(after, point, ExtraEdge::no);
            break;
        }
    for (Point point : before.points()) {
        if (before.stone(point) && !after.stone(point)) mark(left, point, '-');
        if (!before.stone(point) && after.stone(point)) mark(right, point, '+');
        if (after.stone(point) && !lowest_part.count(point))
            mark(right, point, 'o');
        if (!after.dominated(point)) mark(right, point, '?');
    }
    print_side_by_side("before", left, "after", right);
    std::cout << "    " << before.count() << " stones before, " << after.count()
              << " after. All points dominated: "
              << (dominates_all(after) ? "yes" : "no")
              << ". Connected: " << (connected(after) ? "yes" : "no") << ".\n\n";
}

// ---------------------------------------------------------------------------
// The three steps in the paper that need a repair
// ---------------------------------------------------------------------------

// Lemma 4.12, case (c), figure 11 (19-1). Row 5 is filled up to column 4 and has
// to get a stone on (5, 5).
//
//     before     after
//     .#.....    .#.....
//     .#.####    .#.####
//     .###...    .###+..      + added:   (5, 5) and (7, 3)
//     .#...-.    .#...?.      - removed: (6, 4) and (6, 3)
//     .#...-.    .#....+      ? not dominated: (6, 4)
//     #######    #######
//     .......    .......
void show_counterexample_to_exchange() {
    const Board before({".#.....",
                        ".#.####",
                        ".###...",
                        ".#...#.",
                        ".#...#.",
                        "#######",
                        "......."});
    const int p = 4;
    const int q = 5;

    Board paper = before;
    paper.remove({p + 2, q - 1});
    paper.remove({p + 2, q - 2});
    paper.add({p + 1, q});
    paper.add({p + 3, q - 2});
    std::cout << "Counterexample to the step in the proof of lemma 4.12, case (c), "
                 "figure 11 (19-1),\nwith p' = 2, p = 4, q = 5\n\n  The step in the paper:\n\n";
    print_step(before, paper);

    // Base: row 2, column 2, and row 5 up to column 4.
    auto in_base = [](Point point) {
        return point.y == 2 || (point.x == 2 && point.y >= 2) ||
               (point.y == q && 2 <= point.x && point.x <= p);
    };
    const Situation situation{p, q, in_base, ExtraEdge::no};
    string case_name;
    const Board repaired = lemma_a(before, situation, case_name);
    check_lemma_a(before, repaired, situation);
    std::cout << "  The step of lemma A (" << case_name << "):\n\n";
    print_step(before, repaired);
}

// Lemma 4.13, figure 12 (7). The points (1, 3), (2, 3) and (2, 4) are empty. The
// paper says that this is impossible, because lemma 4.12 could then fill row 5.
//
// Here row 5 is filled up to column 2, and (3, 5) is a stone already. Condition
// (Q4) for column 3 wants (3, 3) to be empty. The paper says that it is empty
// because the set is as small as possible: everything around (3, 3) is dominated
// without it. But (3, 3) is what connects row 5 to row 2:
//
//     before     after
//     ###.       ooo.      - removed: (3, 3)
//     ..#.       ..o.      o not connected to row 2
//     ..-.       ....
//     ####       ####
//     ....       ....
void show_counterexample_to_lemma_4_12() {
    const Board before({"###.",
                        "..#.",
                        "..#.",
                        "####",
                        "...."});

    Board paper = before;
    paper.remove({3, 3});
    std::cout << "Counterexample to lemma 4.12 itself, with p' = 0, p = 2, q = 5,\n"
                 "where the proof of lemma 4.13 uses it, figure 12 (7)\n\n  Without (3, 3), as condition (Q4) "
                 "for p = 3 asks:\n\n";
    print_step(before, paper);

    // All conditions for row 5 if it is filled up to column `p`.
    auto sets_with_row_5 = [](int p) {
        Pattern pattern(4, 5);
        for (int x = 1; x <= 4; ++x) {
            pattern.set({x, 1}, Pattern::empty);
            pattern.set({x, 2}, Pattern::stone);
        }
        for (int x = 1; x <= p; ++x) {
            pattern.set({x, 3}, Pattern::empty);
            if (x < p) pattern.set({x, 4}, Pattern::empty);
            pattern.set({x, 5}, Pattern::stone);
        }
        return random_smallest_sets(pattern, 1000);
    };
    std::cout << "  Smallest sets with row 5 filled up to column 2, as the paper "
                 "defines it: "
              << (sets_with_row_5(2).empty() ? "none" : "they exist")
              << "\n  The same up to column 3: "
              << (sets_with_row_5(3).empty() ? "none" : "they exist")
              << "\n\n";

    const Board smaller = to_smaller_grid(before);
    std::cout << "  Lemma B: a valid set for the grid that is 3 rows lower, with "
                 "at least m+1 = 5\n  stones less:\n\n";
    print_side_by_side("before", picture(before), "smaller grid",
                       picture(smaller));
    std::cout << "    " << before.count() << " stones before, "
              << smaller.count() << " on the smaller grid.\n\n";
}

// The fewest stones that have to be added to `regular`, on points that are more
// than `p` columns to the right and more than `q` rows up, so that all points
// are dominated and, if `also_connected`, the set is connected too.
int fewest_irregular_stones(const Board& regular, int p, int q,
                            bool also_connected) {
    vector<Point> corner;
    for (Point point : regular.points())
        if (point.x > p && point.y > q) corner.push_back(point);
    int fewest = corner.size();
    for (int choice = 0; choice < 1 << corner.size(); ++choice) {
        Board board = regular;
        for (size_t i = 0; i < corner.size(); ++i)
            if (choice >> i & 1) board.add(corner[i]);
        const int added = board.count() - regular.count();
        if (added < fewest && dominates_all(board) &&
            (!also_connected || connected(board)))
            fewest = added;
    }
    return fewest;
}

// Lemma 4.7, case (c). The routine of the paper is finished, and here row 2 and
// column 2 are regular. The paper says that 3 stones are needed to dominate the
// last 4 points. But 2 stones can do that. The third one is needed to connect them:
//
//     2 stones        3 stones
//     .#.#.           .#.#.
//     .#.#.           .#.#.
//     .#...           .#.#.
//     #####           #####
//     .....           .....
void show_counterexample_to_reason_in_lemma_4_7() {
    const Board two_stones({".#.#.",
                            ".#.#.",
                            ".#...",
                            "#####",
                            "....."});
    Board repaired = two_stones;
    repaired.add({4, 3});
    std::cout << "Counterexample to the reason in the proof of lemma 4.7, case "
                 "(c-1), on the 5 x 5 grid:\n2 irregular stones dominate the last 4 "
                 "points, and the third one connects them\n\n";
    print_step(two_stones, repaired);

    std::cout << "  The fewest irregular stones in the last corner:\n\n";
    for (Point size : {Point{5, 5}, Point{5, 4}, Point{4, 5}, Point{4, 4}}) {
        Board regular(size.x, size.y);
        for (int x = 1; x <= size.x; ++x) regular.add({x, 2});
        for (int y = 3; y <= size.y; ++y) regular.add({2, y});
        std::cout << "    " << size.x << " x " << size.y
                  << " grid: " << fewest_irregular_stones(regular, 2, 2, false)
                  << " to dominate all points, "
                  << fewest_irregular_stones(regular, 2, 2, true)
                  << " if the set is connected too\n";
    }
    std::cout << "\n";
}

// ---------------------------------------------------------------------------
// Tests of the repaired proof
// ---------------------------------------------------------------------------

int sets_per_situation = 100;

[[noreturn]] void report_failure(const Board& board, const string& where,
                                 const ProofFailed& error) {
    std::cout << "FAILED: " << where << ": " << error.what() << "\n";
    for (const string& row : picture(board)) std::cout << "    " << row << "\n";
    std::exit(1);
}

// Tests lemma A on random sets that follow the pattern. Row `q` of the pattern is
// filled up to column `p`. The stones in the pattern are the base.
void test_lemma_a(const Pattern& pattern, int p, int q) {
    auto in_base = [&pattern](Point point) {
        return pattern.at(point) == Pattern::stone;
    };
    const Situation situation{p, q, in_base, ExtraEdge::no};
    for (const Board& smallest :
         random_smallest_sets(pattern, sets_per_situation))
        for (int extra = 0; extra <= 2; ++extra) {
            const Board before = with_extra_stones(smallest, pattern, extra);
            string case_name;
            try {
                const Board after = lemma_a(before, situation, case_name);
                check_lemma_a(before, after, situation);
            } catch (const ProofFailed& error) {
                report_failure(before, "lemma A, " + case_name, error);
            }
            ++case_count["lemma A, " + case_name];
        }
}

// Fills row `q` of the pattern from column `first` to the end, and tests lemma A
// for every column on the way. The rows below it get the empty points that belong
// to a filled row. Returns false if no smallest set has a stone on (first, q).
bool fill_row(Pattern& pattern, int first, int q) {
    for (int x = first; x <= pattern.width(); ++x) {
        pattern.set({x, q}, Pattern::stone);
        if (q >= 5) pattern.set({x, q - 2}, Pattern::empty);
        if (x > first) pattern.set({x - 1, q - 1}, Pattern::empty);
        if (x == pattern.width()) pattern.set({x, q - 1}, Pattern::empty);
        if (random_smallest_sets(pattern, 1).empty()) {
            if (x == first) return false;
            std::cout << "FAILED: no smallest set with row " << q
                      << " filled up to column " << x << "\n";
            std::exit(1);
        }
        if (x < pattern.width()) test_lemma_a(pattern, x, q);
    }
    return true;
}

// Column `p` is filled from row `q` up and row `q` from column `p` on. The next
// filled line is row q+3 or column p+3. Tests both, and everything after them.
void test_from_corner(const Pattern& pattern, int p, int q) {
    const int width = pattern.width();
    const int height = pattern.height();
    if (p <= width - 2 && q <= height - 4) {
        Pattern next = pattern;
        if (fill_row(next, p + 1, q + 3)) test_from_corner(next, p, q + 3);
    }
    if (p <= width - 4 && q <= height - 2) {
        Pattern next = pattern.turned();
        if (fill_row(next, q + 1, p + 3))
            test_from_corner(next.turned(), p + 3, q);
    }
}

// Tests the step to the smaller grid of lemma B on random sets with a full second
// row, (1, 5) a stone, and (1, 3), (2, 3) and (2, 4) empty.
void test_lemma_b(Pattern pattern) {
    if (pattern.height() < 5) return;
    pattern.set({1, 5}, Pattern::stone);
    for (Point point : {Point{1, 3}, Point{2, 3}, Point{2, 4}})
        pattern.set(point, Pattern::empty);
    for (const Board& smallest :
         random_smallest_sets(pattern, sets_per_situation))
        for (int extra = 0; extra <= 2; ++extra) {
            const Board before = with_extra_stones(smallest, pattern, extra);
            try {
                to_smaller_grid(before);
            } catch (const ProofFailed& error) {
                report_failure(before, "lemma B", error);
            }
            ++case_count["lemma B, complete step to the smaller grid"];
        }
}

void test_grid(int width, int height) {
    // Row 2 full and row 1 empty.
    Pattern pattern(width, height);
    if (!fill_row(pattern, 1, 2)) {
        std::cout << "FAILED: no set of the expected size on the " << width
                  << " x " << height << " grid\n";
        std::exit(1);
    }
    test_lemma_b(pattern);

    // Column 2 full and column 1 empty. The turned pattern has them as rows.
    Pattern turned = pattern.turned();
    if (fill_row(turned, 3, 2)) test_from_corner(turned.turned(), 2, 2);
}

int main(int argc, char** argv) {
    const int max_points = argc > 1 ? std::atoi(argv[1]) : 56;
    if (argc > 2) sets_per_situation = std::atoi(argv[2]);

    std::cout << "The vertices of the grid are called points, and the vertices in "
                 "the set are called\nstones (both after the game of Go). In the "
                 "pictures # is a stone.\n\n";
    show_counterexample_to_exchange();
    show_counterexample_to_lemma_4_12();
    show_counterexample_to_reason_in_lemma_4_7();
    case_count.clear();

    const int shortest_side = 4;
    const int longest_side = max_points / shortest_side;
    int grids = 0;
    for (int width = shortest_side; width <= longest_side; ++width)
        for (int height = shortest_side; height <= longest_side; ++height)
            if (width * height <= max_points) {
                test_grid(width, height);
                ++grids;
            }

    std::cout << "Tests on " << grids << " grids of at most " << max_points
              << " points. How often each case occurred:\n\n";
    for (const auto& [name, count] : case_count)
        std::cout << "    " << name << ": " << count << "\n";
    std::cout << "\nNo step failed.\n";
}
