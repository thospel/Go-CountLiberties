// Finds real groups by going back through the columns of a search. See "Going back" in
// README.md

#ifndef GO_BACK_HPP
#define GO_BACK_HPP

#include <algorithm>
#include <cstdint>
#include <cstdio>
#include <functional>
#include <map>
#include <stdexcept>
#include <string>
#include <utility>
#include <vector>

#include "board_rules.hpp"

// The stones of a number of adjacent board columns, from left to right
typedef std::vector<Rows> Stones;

inline bool is_stone(Stones const& stones, int board_column, int row) {
    return stones[board_column] >> row & 1;
}

// The connected stones in some board columns. Each chain has the rows of its
// stones for every board column
inline std::vector<Stones> find_chains(Stones const& stones, int height) {
    int const width = stones.size();
    std::vector<Stones> chains;
    Stones to_do = stones;
    for (int x = 0; x < width; ++x)
        while (to_do[x]) {
            chains.emplace_back(width, 0);
            Stones& chain = chains.back();
            std::vector<std::pair<int, int>> next(1, { x, __builtin_ctzll(to_do[x]) });
            while (!next.empty()) {
                int const board_column = next.back().first, row = next.back().second;
                next.pop_back();
                if (board_column < 0 || board_column >= width || row < 0 || row >= height ||
                    !is_stone(to_do, board_column, row)) continue;
                to_do[board_column] &= ~(static_cast<Rows>(1) << row);
                chain[board_column] |= static_cast<Rows>(1) << row;
                next.insert(next.end(), {
                    { board_column - 1, row }, { board_column + 1, row },
                    { board_column, row - 1 }, { board_column, row + 1 } });
            }
        }
    return chains;
}

inline int count_liberties(Stones const& stones, int height) {
    int const width = stones.size();
    int nr_liberties = 0;
    for (int x = 0; x < width; ++x) {
        Rows touched = stones[x] << 1 | stones[x] >> 1;
        if (x) touched |= stones[x-1];
        if (x + 1 < width) touched |= stones[x+1];
        nr_liberties += count_rows(touched & ~stones[x] & ((static_cast<Rows>(1) << height) - 1));
    }
    return nr_liberties;
}

inline void print_board(Stones const& stones, int height) {
    std::string const edge(stones.size() + 2, '*');
    printf("%s\n", edge.c_str());
    for (int row = 0; row < height; ++row) {
        std::string line = "*";
        for (int x = 0; x < static_cast<int>(stones.size()); ++x) line += is_stone(stones, x, row) ? 'O' : '.';
        printf("%s*\n", line.c_str());
    }
    printf("%s\n", edge.c_str());
}

// Checks the group without using columns, and shows it. start is the time when the
// program started looking for it
inline void show(Stones const& stones, int height, int waste, double start) {
    int const width = stones.size();
    int const nr_liberties = count_liberties(stones, height);
    if (find_chains(stones, height).size() != 1 || waste != 2 * height * width + 2 - 3 * nr_liberties)
        throw std::logic_error("The board that was found is wrong");
    printf("Solution %dx%d: %d liberties (%.2f s, %.0f MB)\n",
           width, height, nr_liberties, seconds() - start, peak_megabytes());
    print_board(stones, height);
}

/* ========================================================================= */

// Columns has the columns after some number of board columns, with their total waste.
// Of a column and its upside down version it may have only one. It has nr_parts()
// and read_part(part, f), which calls f(column) for each column in that part.
// Different threads read different parts
template <class Columns>
class GoBack {
  public:
    // Gets the stones and waste of a group. Returns the highest waste that is
    // still interesting, less than 0 to stop
    typedef std::function<int(Stones const&, int)> Found;

    GoBack(int height, int most_waste, Found const& found) :
        height_{height}, all_rows_{(static_cast<Rows>(1) << height) - 1}, most_waste_{most_waste}, found_{found} {}
    // Finds all groups of which the start is in left, and the start after
    // turning by 180 degrees is in turned_right. Except that of a group and
    // its upside down version it may find only one. Without turned_right the
    // columns in left go up to the right edge. False if it was stopped
    bool search(std::vector<Columns> const& left, std::vector<Columns> const& turned_right);

  private:
    // The part of the board of which the stones are known, together with
    // what is at the right of it: the edge of the board or a turned column
    struct KnownPart {
        // In the leftmost known board column
        Rows stones, open;
        // To be added to the waste of a column at the left
        int waste;
        // A lower limit
        int nr_chains;
        // Some chain can't be connected to the rest anymore
        bool is_impossible;
    };
    KnownPart known_part(Stones const& known, Column const* turned_right) const;
    // The waste of the complete group with this column at the left
    int total_waste(Column const& left, KnownPart const& right) const;
    // Two known parts with the same key can be completed in the same ways
    std::vector<Rows> key(Stones const& known, Column const* turned_right, KnownPart const& part) const;
    // The possible stones in the board column at the left, best first
    std::vector<Rows> next_stones(Columns const& columns, KnownPart const& right) const;
    // nr_left board columns at the left of the known ones are not known.
    // False if it was stopped
    bool go_left(Stones const& known, int nr_left, Column const* turned_right);

    int const height_;
    Rows const all_rows_;
    std::vector<Columns> left_, turned_right_;
    int most_waste_;
    Found found_;
    size_t nr_found_ = 0;
    // The lowest waste of known parts that can't be completed
    std::map<std::vector<Rows>, int> failed_;
};

template <class Columns>
auto GoBack<Columns>::known_part(Stones const& known, Column const* turned_right) const -> KnownPart {
    Rows const all_rows = all_rows_;
    Rows const right_stones = turned_right ? upside_down_rows(turned_right->stones, height_) : 0;
    Rows const right_open   = turned_right ? upside_down_rows(turned_right->open,   height_) : 0;
    // 2 for each loop if everything becomes one group: connections - stones + 1.
    // A chain at the right counts as one stone
    int nr_loops = 1 - (turned_right ? turned_right->nr_chains : 0);
    int waste = turned_right ? turned_right->waste : 0;
    if (known.empty())
        return KnownPart{right_stones, right_open, waste + 2 * nr_loops,
                         turned_right ? turned_right->nr_chains : 0, false};

    int const width = known.size();
    KnownPart part{known[0], 0, 0, 0, false};
    for (int x = 0; x < width; ++x) {
        bool const is_last = x == width - 1;
        Rows const here = known[x], right = is_last ? right_stones : known[x+1], left = x ? known[x-1] : 0;
        nr_loops += count_rows(here & here >> 1) + count_rows(here & right) - count_rows(here);
        waste += (here & 1) + (here >> (height_ - 1) & 1);
        if (is_last && !turned_right) waste += count_rows(here);
        // Every stone after the first one that touches an empty point
        Rows const above = here << 1, below = here >> 1, empty = all_rows & ~here;
        Rows const touched = (above | below | left | right) & empty;
        waste += count_rows(above & empty) + count_rows(below & empty) + count_rows(left & empty) +
            count_rows(right & empty) - count_rows(touched);
        if (x) waste += 2 * count_rows(empty & ~touched);
        else   part.open = empty & ~touched;
    }
    if (turned_right) {
        // Points at the right that already had a stone, or never get one
        waste += count_rows(known.back() & ~right_stones & ~right_open) + 2 * count_rows(right_open & ~known.back());
    }
    part.waste = waste + 2 * nr_loops;

    // All chains at the right may be connected to each other
    bool right_reaches_front = false, touches_right = false;
    int nr_without_front = 0;
    std::vector<Stones> const chains = find_chains(known, height_);
    for (Stones const& chain: chains) {
        bool const has_front = chain.front() != 0;
        if (chain.back() & right_stones) {
            touches_right = true;
            right_reaches_front |= has_front;
        } else {
            ++part.nr_chains;
            nr_without_front += !has_front;
        }
    }
    if (turned_right) {
        ++part.nr_chains;
        nr_without_front += !(touches_right && right_reaches_front);
        // Contacts with the right that are directly below each other join at most
        // 2 chains
        part.nr_chains = std::max<int>(part.nr_chains, chains.size() + turned_right->nr_chains -
                                       count_runs(known.back() & right_stones));
    }
    part.is_impossible = nr_without_front > 0 && part.nr_chains > 1;
    return part;
}

template <class Columns>
inline int GoBack<Columns>::total_waste(Column const& left, KnownPart const& right) const {
    Rows const contacts = left.stones & right.stones;
    // Contacts directly below each other are between the same 2 chains
    if (count_runs(contacts) < left.nr_chains + right.nr_chains - 1) return INFINITE;
    return left.waste + right.waste + 2 * (count_rows(contacts) - left.nr_chains) +
        count_rows(left.stones  & ~right.stones & ~right.open) +
        count_rows(right.stones & ~left.stones  & ~left.open) +
        2 * count_rows(left.open  & ~right.stones) +
        2 * count_rows(right.open & ~left.stones);
}

template <class Columns>
std::vector<Rows> GoBack<Columns>::key(Stones const& known, Column const* turned_right,
                                              KnownPart const& part) const {
    std::vector<Rows> result{part.stones, part.open};
    if (turned_right) {
        // The known part is later completed at the right too
        Rows const last = known.back();
        Rows const touched = last << 1 | last >> 1 | (known.size() > 1 ? known[known.size()-2] : 0);
        result.insert(result.end(), {
            turned_right->stones, turned_right->open, static_cast<Rows>(turned_right->nr_chains),
            static_cast<Rows>(turned_right->waste), last, touched & ~last & all_rows_ });
    }
    for (Stones const& chain: find_chains(known, height_)) {
        result.push_back(chain.front());
        if (turned_right) result.push_back(chain.back());
    }
    return result;
}

template <class Columns>
std::vector<Rows> GoBack<Columns>::next_stones(Columns const& columns, KnownPart const& right) const {
    typedef std::pair<Rows, int> StonesAndWaste;
    std::vector<StonesAndWaste> possible;
    #pragma omp parallel if(columns.nr_parts() > 1)
    {
        std::vector<StonesAndWaste> found;
        #pragma omp for schedule(static)
        for (size_t part = 0; part < columns.nr_parts(); ++part)
            columns.read_part(part, [&](Column column) {
                // Only one of a column and its upside down version is stored
                for (int i = 0; i < 2; ++i) {
                    int const waste = total_waste(column, right);
                    if (waste <= most_waste_) found.emplace_back(column.stones, waste);
                    column.stones = upside_down_rows(column.stones, height_);
                    column.open   = upside_down_rows(column.open,   height_);
                }
            });
        #pragma omp critical
        possible.insert(possible.end(), found.begin(), found.end());
    }
    // Keep the lowest waste for each set of stones
    std::sort(possible.begin(), possible.end());
    possible.erase(std::unique(possible.begin(), possible.end(), [](StonesAndWaste const& a, StonesAndWaste const& b) {
        return a.first == b.first;
    }), possible.end());
    std::stable_sort(possible.begin(), possible.end(), [](StonesAndWaste const& a, StonesAndWaste const& b) {
        return a.second < b.second;
    });
    std::vector<Rows> stones;
    for (auto const& stones_and_waste: possible) stones.push_back(stones_and_waste.first);
    return stones;
}

template <class Columns>
bool GoBack<Columns>::go_left(Stones const& known, int nr_left, Column const* turned_right) {
    KnownPart const part = known_part(known, turned_right);
    if (part.is_impossible) return true;
    if (nr_left == 0) {
        int const waste = part.waste + count_rows(part.stones) + 2 * count_rows(part.open);
        if (waste > most_waste_ || part.nr_chains != 1) return true;
        if (turned_right) {
            // Turn the board. Then the other side can be completed in the same way
            Stones turned(known.rbegin(), known.rend());
            for (Rows& stones: turned) stones = upside_down_rows(stones, height_);
            left_.swap(turned_right_);
            bool const is_continued = go_left(turned, left_.size(), nullptr);
            left_.swap(turned_right_);
            return is_continued;
        }
        ++nr_found_;
        most_waste_ = std::min(most_waste_, found_(known, waste));
        return most_waste_ >= 0;
    }

    std::vector<Rows> part_key;
    if (!known.empty()) {
        part_key = key(known, turned_right, part);
        // Different numbers of board columns have different columns at the left
        part_key.push_back(nr_left);
        part_key.push_back(turned_right != nullptr);
        auto const failed = failed_.find(part_key);
        if (failed != failed_.end() && failed->second <= part.waste) return true;
    }
    size_t const nr_found_before = nr_found_;
    for (Rows stones: next_stones(left_[nr_left-1], part)) {
        Stones longer(1, stones);
        longer.insert(longer.end(), known.begin(), known.end());
        if (!go_left(longer, nr_left - 1, turned_right)) return false;
    }
    if (nr_found_ == nr_found_before && !known.empty()) {
        auto const added = failed_.emplace(part_key, part.waste);
        if (!added.second) added.first->second = std::min(added.first->second, part.waste);
    }
    return true;
}

template <class Columns>
bool GoBack<Columns>::search(std::vector<Columns> const& left, std::vector<Columns> const& turned_right) {
    left_ = left;
    turned_right_ = turned_right;
    // It belongs to the columns that were used before
    failed_.clear();
    if (turned_right.empty()) return go_left(Stones(), left.size(), nullptr);

    std::vector<Column> rights;
    for (size_t part = 0; part < turned_right.back().nr_parts(); ++part)
        turned_right.back().read_part(part, [&](Column const& column) { rights.push_back(column); });
    std::stable_sort(rights.begin(), rights.end(), [](Column const& a, Column const& b) { return a.waste < b.waste; });
    for (Column const& right: rights) {
        if (right.waste > most_waste_) break;
        if (!go_left(Stones(), left.size(), &right)) return false;
    }
    return true;
}

#endif /* GO_BACK_HPP */
