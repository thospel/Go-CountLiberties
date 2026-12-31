// Long lists that are made, joined and sorted by all threads together

#ifndef PARALLEL_LISTS_HPP
#define PARALLEL_LISTS_HPP

#include <algorithm>
#include <cstddef>
#include <exception>
#include <functional>
#include <memory>
#include <new>
#include <parallel/algorithm>
#include <utility>
#include <vector>

#include <omp.h>

#include "memory_blocks.hpp"

// For a std::vector<T>. The memory comes from MemoryBlocks if there are many elements.
// std::vector<T>(size) leaves its elements without a value, instead of setting them to 0
// with 1 thread
template <class T>
struct LongListAllocator : std::allocator<T> {
    template <class Other>
    struct rebind { typedef LongListAllocator<Other> other; };

    T* allocate(size_t nr_elements) {
        if (!uses_blocks(nr_elements)) return std::allocator<T>::allocate(nr_elements);
        return static_cast<T*>(MemoryBlocks::get().take(nr_elements * sizeof(T)));
    }
    void deallocate(T* place, size_t nr_elements) {
        if (uses_blocks(nr_elements)) MemoryBlocks::get().give_back(place, nr_elements * sizeof(T));
        else std::allocator<T>::deallocate(place, nr_elements);
    }
    static bool uses_blocks(size_t nr_elements) {
        return nr_elements >= MemoryBlocks::LEAST_BYTES / sizeof(T) && MemoryBlocks::get().is_used();
    }
    template <class Other>
    void construct(Other* place) { ::new(static_cast<void*>(place)) Other; }
};

template <class T>
using LongList = std::vector<T, LongListAllocator<T>>;

// Prepares an empty list for at most this many elements, if space that stays unused
// costs nothing. So the list never has to move while it grows
template <class T>
void reserve_most(LongList<T>& list, size_t most_elements) {
    if (list.get_allocator().uses_blocks(most_elements)) list.reserve(most_elements);
}

// All parts in one list. The parts become empty
template <class T>
LongList<T> joined(std::vector<LongList<T>>& parts) {
    // For less than this, starting the threads takes longer than copying
    size_t const MANY = 10000;
    std::vector<size_t> begin(1, 0);
    for (auto const& part: parts) begin.push_back(begin.back() + part.size());
    LongList<T> all(begin.back());
    #pragma omp parallel for schedule(dynamic, 1) if(all.size() > MANY)
    for (size_t i = 0; i < parts.size(); ++i) {
        std::copy(parts[i].begin(), parts[i].end(), all.begin() + begin[i]);
        LongList<T>().swap(parts[i]);
    }
    return all;
}

// Joins equal elements that follow each other. add_if_equal(a, b) says if a and b are
// equal, and then adds b to a. Returns the end of what is left
template <class T, class AddIfEqual>
T* join_equal(T* begin, T* end, AddIfEqual const& add_if_equal) {
    if (begin == end) return end;
    T* last = begin;
    for (T* next = begin + 1; next != end; ++next)
        if (!add_if_equal(*last, *next)) *++last = *next;
    return last + 1;
}

// All parts in one sorted list, with equal elements joined by add_if_equal, see
// join_equal(). first_equal(a) is an element that is not above any element that is
// equal to a, and above all lower ones that are not equal. The parts become empty
template <class T, class FirstEqual, class AddIfEqual>
LongList<T> sorted_together(std::vector<LongList<T>>& parts, FirstEqual const& first_equal,
                            AddIfEqual const& add_if_equal) {
    // Dividing less than this over the threads is not worth it
    size_t const FEW = 8192;
    size_t const nr_threads = omp_get_max_threads();
    size_t nr_elements = 0;
    for (auto const& part: parts) nr_elements += part.size();
    if (nr_elements <= 2 * FEW || nr_threads == 1) {
        LongList<T> all = joined(parts);
        std::sort(all.begin(), all.end());
        all.resize(join_equal(all.data(), all.data() + all.size(), add_if_equal) - all.data());
        return all;
    }

    // Each run is sorted by one thread. There are more runs than threads, because some
    // take more time than others
    typedef std::pair<T*, T*> Run;	// begin, end
    size_t const run_size = std::max(FEW, nr_elements / (4 * nr_threads) + 1);
    std::vector<Run> runs;
    for (auto& part: parts)
        for (size_t i = 0; i < part.size(); i += run_size)
            runs.emplace_back(part.data() + i, part.data() + std::min(i + run_size, part.size()));

    // Then the elements are divided into ranges of about the same size. All elements
    // of a range are lower than those of the next one. For each range one thread merges
    // the elements from all runs. Samples from the runs tell where the ranges begin
    size_t const NR_SAMPLES = 64;	// of each run
    size_t const nr_ranges = std::min(8 * nr_threads, nr_elements / FEW + 1);
    std::vector<T> samples(runs.size() * NR_SAMPLES);
    std::vector<T> range_begins;	// of all ranges but the first one
    std::vector<LongList<T>> merged(nr_ranges);
    std::exception_ptr error;
    #pragma omp parallel
    {
        #pragma omp for schedule(dynamic, 1)
        for (size_t i = 0; i < runs.size(); ++i) {
            std::sort(runs[i].first, runs[i].second);
            size_t const size = runs[i].second - runs[i].first;
            for (size_t j = 0; j < NR_SAMPLES; ++j) samples[i * NR_SAMPLES + j] = runs[i].first[j * size / NR_SAMPLES];
        }
        #pragma omp single
        {
            std::sort(samples.begin(), samples.end());
            // Equal elements must be in the same range
            for (size_t i = 1; i < nr_ranges; ++i)
                range_begins.push_back(first_equal(samples[i * samples.size() / nr_ranges]));
        }
        #pragma omp for schedule(dynamic, 1)
        for (size_t range = 0; range < nr_ranges; ++range)
            // An exception can't leave a parallel region
            try {
                std::vector<Run> pieces;
                size_t size = 0;
                for (Run const& run: runs) {
                    T* const begin = range == 0 ? run.first :
                        std::lower_bound(run.first, run.second, range_begins[range-1]);
                    T* const end = range == nr_ranges - 1 ? run.second :
                        std::lower_bound(run.first, run.second, range_begins[range]);
                    if (begin >= end) continue;
                    pieces.emplace_back(begin, end);
                    size += end - begin;
                }
                LongList<T> elements(size);
                __gnu_parallel::multiway_merge(pieces.begin(), pieces.end(), elements.data(), size, std::less<T>(),
                                               __gnu_parallel::sequential_tag());
                elements.resize(join_equal(elements.data(), elements.data() + size, add_if_equal) - elements.data());
                merged[range].swap(elements);
            } catch (...) {
                #pragma omp critical
                error = std::current_exception();
            }
    }
    if (error) std::rethrow_exception(error);
    for (auto& part: parts) LongList<T>().swap(part);
    return joined(merged);
}

#endif /* PARALLEL_LISTS_HPP */
