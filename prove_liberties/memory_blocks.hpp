// Memory for long lists that is used again and again. Giving memory back to the system
// and asking for new memory is slow: the system clears each new page, and threads that
// do this at the same time have to wait for each other

#ifndef MEMORY_BLOCKS_HPP
#define MEMORY_BLOCKS_HPP

#include <algorithm>
#include <cstddef>
#include <cstdint>
#include <cstdio>
#include <mutex>
#include <new>
#include <vector>

#include <sys/mman.h>
#include <sys/resource.h>
#include <unistd.h>

// Blocks with much more address space than any normal list needs. Only the pages that
// are written use memory. So any block is fit for any list, and a list can reserve
// space for the most elements that it could get.
// This needs a system that lets a program reserve more than the memory that there is
// (overcommit). Without that is_used() is false, and nothing can be taken
class MemoryBlocks {
  public:
    // Smaller lists use normal memory
    static size_t const LEAST_BYTES = 256 << 10;

    static MemoryBlocks& get() {
        // Never destroyed, because lists in static variables may be destroyed later
        static MemoryBlocks& blocks = *new MemoryBlocks;
        return blocks;
    }

    bool is_used() const { return is_used_; }

    void* take(size_t nr_bytes) {
        Block block{nullptr, 0, 0};
        {
            std::lock_guard<std::mutex> lock(mutex_);
            auto const best = find_best(nr_bytes);
            if (best != free_.end()) {
                block = *best;
                *best = free_.back();
                free_.pop_back();
            }
        }
        if (!block.place) return reserve(space(nr_bytes));
        // Give the pages back that will not be used
        size_t const page_size = sysconf(_SC_PAGESIZE);
        size_t const end = (nr_bytes + page_size - 1) / page_size * page_size;
        if (block.nr_used > end + MOST_UNUSED_BYTES)
            madvise(static_cast<char*>(block.place) + end, block.nr_used - end, MADV_DONTNEED);
        return block.place;
    }
    // nr_bytes is the same as for take()
    void give_back(void* place, size_t nr_bytes) {
        std::lock_guard<std::mutex> lock(mutex_);
        free_.push_back(Block{place, space(nr_bytes), nr_bytes});
    }
    // Blocks that are not in use don't use memory until they are taken again. This is for
    // before a step that needs a lot of other memory
    void give_pages_back() {
        std::lock_guard<std::mutex> lock(mutex_);
        for (Block& block: free_) {
            madvise(block.place, block.nr_used, MADV_DONTNEED);
            block.nr_used = 0;
        }
    }

  private:
    // There is room for some 8000 of these blocks in the address space of a program
    static size_t const NORMAL_SPACE = static_cast<size_t>(16) << 30;
    // Giving pages back is not worth it for less than this
    static size_t const MOST_UNUSED_BYTES = 1 << 20;

    struct Block {
        void* place;
        size_t space;
        // How much the last list could use. Hardly any page after that uses memory
        size_t nr_used;
    };

    MemoryBlocks() : is_used_{can_overcommit()} {}

    static size_t space(size_t nr_bytes) { return nr_bytes > NORMAL_SPACE ? nr_bytes : NORMAL_SPACE; }

    static void* reserve(size_t space) {
        void* const place = mmap(nullptr, space, PROT_READ | PROT_WRITE, MAP_PRIVATE | MAP_ANONYMOUS | MAP_NORESERVE, -1, 0);
        if (place == MAP_FAILED) throw std::bad_alloc();
        return place;
    }

    static bool can_overcommit() {
        // The system counts all space that is reserved, also if it is never used
        int const NEVER_OVERCOMMIT = 2;
        int mode = 0;
        if (FILE* const file = fopen("/proc/sys/vm/overcommit_memory", "r")) {
            if (fscanf(file, "%d", &mode) != 1) mode = NEVER_OVERCOMMIT;
            fclose(file);
        }
        if (mode == NEVER_OVERCOMMIT) return false;
        // The limits of "ulimit -v" and "ulimit -d" also count all reserved space
        for (auto resource: {RLIMIT_AS, RLIMIT_DATA}) {
            rlimit limit;
            if (getrlimit(resource, &limit) != 0 || limit.rlim_cur != RLIM_INFINITY) return false;
        }
        try {
            munmap(reserve(NORMAL_SPACE), NORMAL_SPACE);
        } catch (std::bad_alloc const&) {
            return false;
        }
        return true;
    }

    // The block with the lowest nr_used that is at least nr_bytes, otherwise the one with
    // the highest nr_used. So as few pages as possible are given back or are new
    std::vector<Block>::iterator find_best(size_t nr_bytes) {
        auto best = free_.end();
        for (auto block = free_.begin(); block != free_.end(); ++block) {
            if (block->space < nr_bytes) continue;
            if (best == free_.end() ||
                (best->nr_used < nr_bytes ? block->nr_used > best->nr_used :
                 block->nr_used >= nr_bytes && block->nr_used < best->nr_used)) best = block;
        }
        return best;
    }

    bool const is_used_;
    std::mutex mutex_;
    std::vector<Block> free_;
};

// Asks the system for huge pages, for memory that will be used completely. The system
// may ignore this
inline void prefer_huge_pages(void* place, size_t nr_bytes) {
#ifdef MADV_HUGEPAGE
    uintptr_t const HUGE_PAGE = 2 << 20;
    uintptr_t const begin = (reinterpret_cast<uintptr_t>(place) + HUGE_PAGE - 1) / HUGE_PAGE * HUGE_PAGE;
    uintptr_t const end = (reinterpret_cast<uintptr_t>(place) + nr_bytes) / HUGE_PAGE * HUGE_PAGE;
    if (begin < end) madvise(reinterpret_cast<void*>(begin), end - begin, MADV_HUGEPAGE);
#else
    (void) place;
    (void) nr_bytes;
#endif
}

#endif /* MEMORY_BLOCKS_HPP */
