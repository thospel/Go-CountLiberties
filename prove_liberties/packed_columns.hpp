// Columns with a relative waste: packed in an integer, and compressed lists of
// them in memory or on disk

#ifndef PACKED_COLUMNS_HPP
#define PACKED_COLUMNS_HPP

#include <algorithm>
#include <atomic>
#include <cerrno>
#include <climits>
#include <cstdint>
#include <cstring>
#include <memory>
#include <stdexcept>
#include <string>
#include <utility>
#include <vector>

#include <omp.h>
#include <parallel/algorithm>
#include <stdlib.h>
#include <unistd.h>

#include "board_rules.hpp"
#include "parallel_lists.hpp"

// From high to low bits: stones, open, nr_chains, is_joined, waste. The waste can
// be negative
template <class Packed>
class ColumnFormat {
  public:
    explicit ColumnFormat(int height) :
        height_{height},
        all_rows_{(static_cast<Rows>(1) << height) - 1},
        zero_waste_{lowest_waste(height)},
        chains_shift_{waste_bits(height) + 1},
        open_shift_{chains_shift_ + bits_needed(most_chains(height))}
    {
        if (nr_bits_needed(height) > int{sizeof(Packed) * CHAR_BIT})
            throw std::out_of_range("A column does not fit in the available bits");
    }

    static int nr_bits_needed(int height) {
        return 2 * height + bits_needed(most_chains(height)) + 1 + waste_bits(height);
    }

    Packed pack(Column const& column) const {
        int const waste = column.waste + zero_waste_;
        if (column.nr_chains > most_chains(height_) || waste < 0 || waste >> (chains_shift_ - 1))
            throw std::overflow_error("Column with " + std::to_string(column.nr_chains) +
                                      " chains and relative waste " + std::to_string(column.waste) + " does not fit");
        return
            (static_cast<Packed>(column.stones) << height_ | column.open) << open_shift_ |
            static_cast<Packed>(column.nr_chains) << chains_shift_ |
            static_cast<Packed>(column.is_joined) << (chains_shift_ - 1) |
            static_cast<Packed>(waste);
    }
    Column unpack(Packed packed) const {
        int const low = static_cast<int>(packed & ((static_cast<Packed>(1) << open_shift_) - 1));
        return Column{
            stones(packed),
            static_cast<Rows>(packed >> open_shift_) & all_rows_,
            low >> chains_shift_,
            (low >> (chains_shift_ - 1) & 1) != 0,
            (low & ((1 << (chains_shift_ - 1)) - 1)) - zero_waste_
        };
    }
    int height() const { return height_; }
    Rows all_rows() const { return all_rows_; }
    Rows stones(Packed packed) const { return static_cast<Rows>(packed >> stones_shift()); }
    int stones_shift() const { return open_shift_ + height_; }
    int open_shift() const { return open_shift_; }
    // Everything but the waste
    Packed front(Packed packed) const { return packed >> (chains_shift_ - 1); }
    Packed with_lowest_waste(Packed packed) const { return front(packed) << (chains_shift_ - 1); }
    Packed upside_down(Packed packed) const {
        Rows const open = static_cast<Rows>(packed >> open_shift_) & all_rows_;
        return
            (static_cast<Packed>(upside_down_rows(stones(packed), height_)) << height_ |
             upside_down_rows(open, height_)) << open_shift_ |
            (packed & ((static_cast<Packed>(1) << open_shift_) - 1));
    }
    // All columns of the parts, which become empty. The result is sorted, and keeps the
    // lowest waste of columns that are the same for the rest
    LongList<Packed> sorted_and_merged(std::vector<LongList<Packed>>& parts) const {
        return sorted_together(parts, [&](Packed packed) { return with_lowest_waste(packed); },
                               [&](Packed a, Packed b) { return front(a) == front(b); });
    }
    void sort_and_merge(LongList<Packed>& columns) const {
        std::vector<LongList<Packed>> parts(1);
        parts[0].swap(columns);
        columns = sorted_and_merged(parts);
    }

  private:
    // A series of stones ends at a row without stone, and once between the newest
    // point and the one below it
    static int most_chains(int height) { return (height + 3) / 2; }
    // Negative. The waste drops at most about height / 3 below the start
    static int lowest_waste(int height) { return height / 2; }
    static int waste_bits(int height) { return bits_needed(2 * height); }

    int height_;
    Rows all_rows_;
    int zero_waste_, chains_shift_, open_shift_;
};

/* ========================================================================= */

// Where lists of columns are stored that don't stay small
class ListDirectory {
  public:
    // Empty: in memory
    explicit ListDirectory(std::string const& name) : name_{name} {}
    bool is_used() const { return !name_.empty(); }
    // A new file that disappears when it is closed
    int open_file() const {
        std::string file_name = name_ + "/prove_liberties_XXXXXX";
        int const file = mkstemp(&file_name[0]);
        if (file < 0) fail("Can't create a file in directory '" + name_ + "'");
        if (unlink(file_name.c_str()) < 0) fail("Can't remove the name of file '" + file_name + "'");
        return file;
    }
    [[noreturn]] static void fail(std::string const& what) {
        fprintf(stderr, "%s: %s. Nothing is proven\n", what.c_str(), strerror(errno));
        _exit(1);
    }

  private:
    std::string name_;
};

// A sorted list of columns after a complete board column. Of a column and its
// upside down version only one is stored. It is compressed to about 4 bytes per
// column, and divided in slices that can be read separately
template <class Packed>
class ColumnList {
  public:
    typedef LongList<Packed> PackedColumns;
    static size_t const COLUMNS_PER_SLICE = 8192;

    ColumnList(ColumnFormat<Packed> const& format, ListDirectory const& directory) :
        format_{&format}, directory_{&directory},
        nr_low_rows_{std::min(format.height(), 14)},
        nr_by_low_stones_(static_cast<size_t>(1) << nr_low_rows_, 0) {}
    ColumnList(ColumnList&& other) { *this = std::move(other); }
    ColumnList& operator=(ColumnList&& other) {
        std::swap(format_, other.format_);
        std::swap(directory_, other.directory_);
        std::swap(nr_low_rows_, other.nr_low_rows_);
        std::swap(slices_, other.slices_);
        std::swap(nr_columns_, other.nr_columns_);
        std::swap(nr_bytes_, other.nr_bytes_);
        std::swap(file_, other.file_);
        std::swap(nr_by_low_stones_, other.nr_by_low_stones_);
        return *this;
    }
    ~ColumnList() { if (file_ >= 0) close(file_); }

    size_t size() const { return nr_columns_; }
    size_t nr_slices() const { return slices_.size(); }
    size_t slice_size(size_t slice) const { return slices_[slice].nr_columns; }
    Packed first_of_slice(size_t slice) const { return slices_[slice].first; }

    // How many columns have certain stones in the bottom rows, if both a column and
    // its upside down version are counted. The stones of a column >> high_rows()
    // are the index
    std::vector<size_t> const& nr_by_low_stones() const { return nr_by_low_stones_; }
    int high_rows() const { return format_->height() - nr_low_rows_; }

    // They must be sorted. Normally they are higher than what is in the list already.
    // Uses all threads
    void append(PackedColumns const& columns);
    // Calls f(packed) for each column in the slice
    template <class Function>
    void read_slice(size_t slice, Function const& f) const;
    PackedColumns read_all() const;
    // Free the memory of a slice that isn't needed anymore
    void forget_slice(size_t slice) { std::unique_ptr<uint8_t[]>().swap(slices_[slice].bytes); }
    bool is_equal(ColumnList const& other) const;

  private:
    // Shorter lists stay in memory
    static size_t const MOST_BYTES_IN_MEMORY = 4 << 20;

    struct Slice {
        Packed first;
        uint32_t nr_columns, nr_bytes;
        // Either in memory, or at this place in the file
        std::unique_ptr<uint8_t[]> bytes;
        size_t place;
    };

    // Numbers with 7 bits per byte. The high bit is set in all but the last one
    static void write_number(std::vector<uint8_t>& bytes, uint64_t number) {
        for (; number >= 128; number >>= 7) bytes.push_back(static_cast<uint8_t>(number) | 128);
        bytes.push_back(static_cast<uint8_t>(number));
    }
    static uint64_t read_number(uint8_t const*& bytes) {
        uint64_t number = 0;
        int shift = 0;
        for (; *bytes & 128; shift += 7) number |= static_cast<uint64_t>(*bytes++ & 127) << shift;
        return number | static_cast<uint64_t>(*bytes++) << shift;
    }
    // Moves the bits for these rows together, and back
    static uint64_t only_rows(Rows bits, Rows rows) {
        uint64_t result = 0;
        for (int i = 0; rows; rows &= rows - 1, ++i) result |= static_cast<uint64_t>((bits & rows & -rows) != 0) << i;
        return result;
    }
    static Rows spread_over_rows(uint64_t bits, Rows rows) {
        Rows result = 0;
        for (; bits; bits >>= 1, rows &= rows - 1) if (bits & 1) result |= rows & -rows;
        return result;
    }
    void compress(Packed const* columns, size_t nr_columns, std::vector<uint8_t>& bytes) const;
    void write_bytes(uint8_t const* bytes, size_t nr_bytes, size_t place) const;
    void move_to_file();

    ColumnFormat<Packed> const* format_ = nullptr;
    ListDirectory const* directory_ = nullptr;
    int nr_low_rows_ = 0;
    std::vector<Slice> slices_;
    size_t nr_columns_ = 0, nr_bytes_ = 0;
    int file_ = -1;
    std::vector<size_t> nr_by_low_stones_;
};

// First the lowest waste and the number of possible wastes. Then for each set of
// stones: the difference with the previous one, the number of columns, and for
// each column the difference of the open points and the chains with the waste
template <class Packed>
void ColumnList<Packed>::compress(Packed const* columns, size_t nr_columns, std::vector<uint8_t>& bytes) const {
    bytes.clear();
    int lowest = INT_MAX, highest = INT_MIN;
    for (size_t i = 0; i < nr_columns; ++i) {
        int const waste = format_->unpack(columns[i]).waste;
        lowest  = std::min(lowest, waste);
        highest = std::max(highest, waste);
    }
    int const nr_wastes = highest - lowest + 1;
    bytes.push_back(static_cast<uint8_t>(static_cast<int8_t>(lowest)));
    bytes.push_back(static_cast<uint8_t>(nr_wastes));
    Rows previous_stones = 0;
    for (size_t i = 0; i < nr_columns;) {
        Rows const stones = format_->stones(columns[i]), empty = format_->all_rows() & ~stones;
        size_t end = i;
        while (end < nr_columns && format_->stones(columns[end]) == stones) ++end;
        write_number(bytes, stones - previous_stones);
        write_number(bytes, end - i);
        previous_stones = stones;
        uint64_t previous_open = 0;
        for (; i < end; ++i) {
            Column const column = format_->unpack(columns[i]);
            uint64_t const open = only_rows(column.open, empty);
            write_number(bytes, open - previous_open);
            previous_open = open;
            write_number(bytes, column.nr_chains * nr_wastes + column.waste - lowest);
        }
    }
}

template <class Packed>
template <class Function>
void ColumnList<Packed>::read_slice(size_t slice_number, Function const& f) const {
    Slice const& slice = slices_[slice_number];
    std::vector<uint8_t> from_file;
    uint8_t const* bytes = slice.bytes.get();
    if (file_ >= 0) {
        from_file.resize(slice.nr_bytes);
        for (size_t done = 0; done < slice.nr_bytes;) {
            ssize_t const nr_read = pread(file_, &from_file[done], slice.nr_bytes - done, slice.place + done);
            if (nr_read < 0 && errno == EINTR) continue;
            if (nr_read <= 0) ListDirectory::fail("Can't read columns from disk");
            done += nr_read;
        }
        bytes = from_file.data();
    }
    int const lowest = static_cast<int8_t>(*bytes++), nr_wastes = *bytes++;
    Rows stones = 0;
    for (uint32_t i = 0; i < slice.nr_columns;) {
        stones += read_number(bytes);
        size_t const nr_with_stones = read_number(bytes);
        Rows const empty = format_->all_rows() & ~stones;
        uint64_t open = 0;
        for (size_t j = 0; j < nr_with_stones; ++j, ++i) {
            open += read_number(bytes);
            int const chains_and_waste = static_cast<int>(read_number(bytes));
            f(format_->pack(Column{stones, spread_over_rows(open, empty), chains_and_waste / nr_wastes, false,
                                   chains_and_waste % nr_wastes + lowest}));
        }
    }
}

template <class Packed>
void ColumnList<Packed>::write_bytes(uint8_t const* bytes, size_t nr_bytes, size_t place) const {
    for (size_t done = 0; done < nr_bytes;) {
        ssize_t const nr_written = pwrite(file_, bytes + done, nr_bytes - done, place + done);
        if (nr_written < 0 && errno == EINTR) continue;
        if (nr_written <= 0) ListDirectory::fail("Can't write columns to disk");
        done += nr_written;
    }
}

template <class Packed>
void ColumnList<Packed>::move_to_file() {
    file_ = directory_->open_file();
    for (Slice& slice: slices_) {
        write_bytes(slice.bytes.get(), slice.nr_bytes, slice.place);
        slice.bytes.reset();
    }
}

template <class Packed>
void ColumnList<Packed>::append(PackedColumns const& columns) {
    size_t const nr_new = (columns.size() + COLUMNS_PER_SLICE - 1) / COLUMNS_PER_SLICE, nr_old = slices_.size();
    slices_.resize(nr_old + nr_new);
    int const low_rows_shift = format_->stones_shift() + high_rows();
    #pragma omp parallel
    {
        std::vector<uint8_t> bytes;
        std::vector<uint32_t> nr_by_low_stones(nr_by_low_stones_.size(), 0);
        #pragma omp for schedule(dynamic, 1)
        for (size_t i = 0; i < nr_new; ++i) {
            size_t const begin = i * COLUMNS_PER_SLICE, end = std::min(begin + COLUMNS_PER_SLICE, columns.size());
            compress(&columns[begin], end - begin, bytes);
            Slice& slice = slices_[nr_old + i];
            slice.first = columns[begin];
            slice.nr_columns = end - begin;
            slice.nr_bytes = bytes.size();
            #pragma omp critical (column_list_place)
            {
                slice.place = nr_bytes_;
                nr_bytes_ += bytes.size();
            }
            if (file_ >= 0)
                write_bytes(bytes.data(), bytes.size(), slice.place);
            else {
                slice.bytes.reset(new uint8_t[bytes.size()]);
                std::copy(bytes.begin(), bytes.end(), slice.bytes.get());
            }
            for (size_t j = begin; j < end; ++j) {
                Packed const turned = format_->upside_down(columns[j]);
                ++nr_by_low_stones[static_cast<size_t>(columns[j] >> low_rows_shift)];
                if (turned != columns[j]) ++nr_by_low_stones[static_cast<size_t>(turned >> low_rows_shift)];
            }
        }
        #pragma omp critical (column_list_place)
        for (size_t i = 0; i < nr_by_low_stones.size(); ++i) nr_by_low_stones_[i] += nr_by_low_stones[i];
    }
    nr_columns_ += columns.size();
    if (file_ < 0 && directory_->is_used() && nr_bytes_ > MOST_BYTES_IN_MEMORY) move_to_file();
}

template <class Packed>
auto ColumnList<Packed>::read_all() const -> PackedColumns {
    std::vector<size_t> begin(slices_.size() + 1, 0);
    for (size_t i = 0; i < slices_.size(); ++i) begin[i+1] = begin[i] + slices_[i].nr_columns;
    PackedColumns columns(nr_columns_);
    #pragma omp parallel for schedule(dynamic, 4)
    for (size_t i = 0; i < slices_.size(); ++i) {
        size_t next = begin[i];
        read_slice(i, [&](Packed packed) { columns[next++] = packed; });
    }
    return columns;
}

// Equal lists can be divided in other slices
template <class Packed>
bool ColumnList<Packed>::is_equal(ColumnList const& other) const {
    if (nr_columns_ != other.nr_columns_ || nr_by_low_stones_ != other.nr_by_low_stones_) return false;
    PackedColumns columns, other_columns;
    size_t next_other = 0;
    for (size_t i = 0; i < slices_.size(); ++i) {
        columns.clear();
        read_slice(i, [&](Packed packed) { columns.push_back(packed); });
        while (other_columns.size() < columns.size())
            other.read_slice(next_other++, [&](Packed packed) { other_columns.push_back(packed); });
        if (!std::equal(columns.begin(), columns.end(), other_columns.begin())) return false;
        other_columns.erase(other_columns.begin(), other_columns.begin() + columns.size());
    }
    return true;
}

#endif /* PACKED_COLUMNS_HPP */
