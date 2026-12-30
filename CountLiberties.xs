// Emacs: -*- mode: C++;-*-

// Activate assertions
// #undef NDEBUG

// Use tcmalloc, part of Google Performance Tools:
//   http://goog-perftools.sourceforge.net/
// This is optional. Standard system malloc works fine but is slower and bloats
// Notice that this define is NOT what decides that the program runs with
// tcmalloc. That is done with a preload (use count_liberties --tcmalloc)
// This define merely makes some tcmalloc memory statistics available
#define TCMALLOC

// Use jemalloc
//   http://www.canonware.com/jemalloc/
// This is optional. Standard system malloc works fine but is slower and bloats
// Notice that this define is NOT what decides that the program runs with
// jemalloc. That is done with a preload (use count_liberties --jemalloc)
// This define merely makes some jemalloc memory statistics available
#define JEMALLOC

// If CONDITION_VARIABLE is not defined mutexes will be used in an undefined way
// In particular the thread that unlocks will be different from the thread that
// locked. This is undefined behaviour in the C++ standard, but it works on all
// systems I have access to
// If however you are on a system where locking threads indeed "own" mutexes
// simply set CONDITION_VARIABLE and well defined C++ condition variables will
// be used instead. The resulting code will be a very tiny bit slower
#ifndef __linux
# define CONDITION_VARIABLE
#endif /* __linux */

#define PERL_NO_GET_CONTEXT	/* we want efficiency */
#define __STDC_LIMIT_MACROS

#include "EXTERN.h"
#include "perl.h"
#include "XSUB.h"

#define NEED_warner
#include "ppport.h"

#undef seed

#include "constants.hpp"
#include "vector.hpp"

#ifdef TCMALLOC
# include <gperftools/malloc_extension.h>
#endif /* TCMALLOC */

#ifdef JEMALLOC
# include <jemalloc/jemalloc.h>
#endif /* JEMALLOC */

#ifdef HAVE_ZSTD
# include <zstd.h>
#endif /* HAVE_ZSTD */

#include <errno.h>
#include <assert.h>

#include <cerrno>
#include <climits>
#include <cmath>
#include <cstring>
#include <cstdlib>

#include <system_error>
#include <array>
#include <iostream>
#include <fstream>
#include <sstream>
#include <algorithm>
#include <vector>
#include <thread>
#include <tuple>
#include <atomic>
#include <chrono>
#include <mutex>
#include <condition_variable>
#include <functional>
#include <memory>
#include <unordered_map>

#include <dlfcn.h>
#include <fcntl.h>
#include <sched.h>
#include <unistd.h>
#include <sys/mman.h>
#include <sys/resource.h>

// These are actually in revision.cpp
extern char const revision_system[];
extern char const parent_revision[];
extern char const current_revision[];
extern char const compile_date[];
extern char const compile_time[];

// For some reason this does not get defined in C++ even though gcc supports it
#undef PERL_UNUSED_DECL
#define PERL_UNUSED_DECL __attribute__unused__

/* Workaround for older perls without packWARN */
#ifndef packWARN
# define packWARN(a) (a)
#endif

/* Workaround for older perls without HvENAME */
#ifndef HvENAME
# define HvENAME(a)	HvNAME(a)
#endif /* HvENAME */

bool const DEBUG_FLOW     = false;
bool const DEBUG_STORE    = false;
bool const DEBUG_FETCH    = false;
bool const DEBUG_THREAD   = false;
bool const INITIAL_INSERT = false;
bool const COST           = true;

/*
 PRUNE_SIDES restricts where stones may be put on the top and bottom row:

   A. No two stones next to each other on the top or bottom row
   B. No stone directly to the right of a liberty on the top or bottom row that
      already touches a stone at its left, above or below

 Both rules are only applied if height >= 3. The program must still find the
 maximum number of liberties, so there has to be an optimal group (one with the
 maximum number of liberties) that follows both rules and that also survives the
 dropping of columns.

 Of all optimal groups take those with the fewest stones, and of those one with
 the fewest stones on the top and bottom row together. Call it G. A group of one
 stone follows both rules, so let G have at least 2 stones. The text is about
 the top row, the bottom row is the mirror image. Stones only move one row
 inwards, which is never the other edge row since height >= 3. In the drawings
 X is a stone, L is a liberty, . is an empty point, ? is anything and the lines
 are the board edge.

 A liberty is private to a stone if no other stone touches it.

 1. A stone without which the group stays connected has at least 2 private
    liberties. Removing it turns its point into a liberty and loses only its
    private liberties. So with 0 the total goes up and with 1 it stays the same
    with one stone less. Both contradict the choice of G.

 2. Rule A. Suppose the top row has a run of at least 2 adjacent stones, as long
    as possible.

    2a. No stone of the run has a stone below it. Then the run is the whole
        group. Moving it one row down keeps all liberties and gains more in the
        row below that.

    2b. Some stone of the run has a stone below it but the stone at one end
        (say the right) has not. That last stone only touches its left
        neighbour, so it has 2 private liberties (step 1): the points at its
        right and below it:

          -----
          XXXXL
          XLLL?

        The point at the bottom right is empty, since a stone there would touch
        the liberty below the last stone. Now there are 2 cases:

        - The bottom right point is a liberty. Move the last stone of the run
          there. The group stays connected, the number of liberties and stones
          stays the same and the top row has one stone less:

            -----          -----
            XXXXL  becomes XXXLL
            XLLLL          XLLLX

        - The bottom right point is not a liberty. Move all stones of the run
          to the right of the last stone with a stone below it one row down.
          They stay connected to the group, their old points become liberties,
          the liberty at the right of the run is lost but the bottom right
          point becomes a liberty:

            -----          -----
            XXXXL  becomes XLLL.
            XLLL.          XXXXL

        Either way G had not the fewest stones on the top and bottom row. So
        the run has a stone below both of its ends.

    2c. Both ends of the run have a stone below them.

        - If the stone next to the left end also has a stone below it we have a
          2x2 block. The left stone of the run can be removed without losing
          connection and has at most 1 private liberty (at its left). This
          contradicts step 1.

        - Otherwise move all stones between the left end and the next stone of
          the run that has a stone below it one row down. They connect these 2
          columns in the second row, their old points become liberties and no
          other liberty is lost. So G had not the fewest stones on the top row:

            -----          -----
            XXXXX  becomes XLLLX
            XLLLX          XXXXX

    So G follows rule A.

 3. Rule B. Suppose a top row stone has at its left a liberty that touches
    another stone. By rule A there is no stone at its right, so it only touches
    the stone below it. It can be removed without losing connection and has at
    most 1 private liberty (at its right). This contradicts step 1.
    So G follows rule B.

 4. Dropping columns. A column is one state of the front, the last known point of
    every row. A column X is dropped for a column F if
    liberties(X) + (empty points of X that are not empty in F) <= liberties(F),
    where F either has the same stones with the same or better connections, or F
    is an earlier fully connected column with a stone in every row (a full
    column). Here an empty point is one that no stone touches (yet).
    The program also never puts a stone if the points at its left, above and
    below are all liberties or off the board, but without such a stone a group
    has one liberty more, so no optimal group has one.
    Dropping on equality can remove all groups of the kind of G, so it remains
    to show that some optimal group that follows A and B survives.

    Let G be any optimal group that follows A and B. While its first two board
    columns have no stones shift it one to the left, which changes nothing
    else. Suppose the front X of G is dropped for F. Let H be the stones that
    lead to F followed by the stones that G has after the front of F. H is
    connected since in G a later stone is connected to earlier stones through a
    stone of the front, which F has too (and if G has no stones up to there, its
    stones touch the full column). H has at least as many liberties as G because
    of the condition for dropping, so it is optimal. The program built the
    part of H up to F, so that part follows the rules, and so does the part
    taken from G. Only where the two meet can a stone s on the top (or bottom)
    row break a rule: it is after F and at its left is a stone of F (rule A) or
    a liberty that in H touches another stone (rule B). Since G follows rule A
    there is no stone at the right of s, so in G s only touches the stone below
    it. So remove s from H:

    - H stays connected, since in G nothing hangs on s.
    - The point of s becomes a liberty, since it touches the stone below it or
      a stone of F at its left. At most the liberty at its right is
      lost, since at its left is a stone or a liberty touched by another stone.

          L s .     without s     L L .
          ? X ?                   ? X ?

    So H without s is still optimal, goes through F and follows both rules.

    This replacing of groups ends. If F has the same stones as X there are only
    finitely many better columns at the same point, and no 2 columns are dropped
    for each other. If F is a full column with v liberties, the new group keeps
    a full column as long as every next point is a stone, and a full column of
    an optimal group is never dropped (only a full column with more liberties
    could replace it). The first point without a stone is a
    liberty, so from then on the group has more than v liberties (and that
    number never gets lower). So a next full column for which it is dropped has
    more than v liberties, and this can only happen finitely often.

    So an optimal group that follows both rules survives.

 Rule B is tested by the program as "no stone to the right of a liberty", and a
 point only is a liberty if it touches a stone.

 Since we will only apply the rules in _process when direction > 0 or
 direction < 0 we can ignore height == 1 (only called with direction == 0) and
 height == 2 is only called with direction >= 0 so we only have to check
 height != 2 in the direction > 0 case
*/
bool const PRUNE_SIDES  = true;

size_t const PAGE_SIZE = 4096;

bool const ARENA_MALLOC = true;
// size_t const ARENA_ALIGNMENT = _CACHE_LINE;
size_t const ARENA_ALIGNMENT = PAGE_SIZE;

void fatal(std::string const message) NORETURN COLD;
void sys_fatal(std::string const message) NORETURN COLD;

NOINLINE void fatal(std::string message) {
    if (true) {
        std::cerr << message << std::endl;
        abort();
    } else {
        throw std::logic_error(message);
    }
}

NOINLINE void sys_fatal(std::string message) {
    message += ": ";
    message += strerror(errno);
    fatal(message);
}

// Number of 0 bits above the highest 1 bit. x may not be 0
ALWAYS_INLINE int clz(unsigned int       x) { return __builtin_clz(x);   }
ALWAYS_INLINE int clz(unsigned long      x) { return __builtin_clzl(x);  }
ALWAYS_INLINE int clz(unsigned long long x) { return __builtin_clzll(x); }

class CountLiberties {
  public:
    typedef uint8_t Liberties;
    typedef uint8_t State;

    enum {
        BLACK		= 0,
        BLACK_UP	= 1,
        BLACK_DOWN	= 2,
        BLACK_UP_DOWN	= 3,
	// EMPTY and LIBERTY must take positions 4 and 7 because they get
        // processed with STONE_MASK applied and therefore map to BLACK and
        // BLACK_UP_DOWN. And only these two don't change under bit reverse
        // We chose LIBERTY = 4 so that the initial "all liberties" has value 0
        LIBERTY		= 4,
        EMPTY		= 7,
        STATES		= 8,

        BITS_PER_VERTEX = 2,
        VERTICES_PER_BYTE = 8 / BITS_PER_VERTEX,		//  4

        LIBERTY_BITS    = sizeof(Liberties)*CHAR_BIT,		// 8
        // Mask to select the 2 bits of a vertex
        STONE_MASK	= (1 << BITS_PER_VERTEX) -1,		// 0x03,

        // MAX_SIZE will effectively be rounded up to the next multiple of 4
        // (result available as EXPANDED_SIZE)
        // MAX_SIZE can be increased up to 24, but 21 or above leave only
        // 8 HISTORY_BITS, so finding an actual solution will be slow
        MAX_SIZE	= 19,					// 19
        // MAX_SIZE	= 24,					// 24
        MAX_BITS	= MAX_SIZE*BITS_PER_VERTEX,		// 38
        COMPRESSED_SIZE	= (MAX_BITS+7)/8,			//  5
        EXPANDED_SIZE   = COMPRESSED_SIZE*8/BITS_PER_VERTEX,	// 20

        HISTORY_BYTES	= sizeof(uint64_t) - COMPRESSED_SIZE - sizeof(Liberties),      		//  2
        HISTORY_BITS	= HISTORY_BYTES*8,			// 16

        // The most liberty count can grow during one round (up, left, down)
        MAX_GROWTH	= 3,
        // Exact value doesn't matter, just needed to put some reasonable limit
        MAX_THREADS	= 1024,
    };

    static constexpr float MAP_LOAD_FACTOR	= 0.5;
    static constexpr float TOPOLOGY_LOAD_FACTOR	= 0.4;

    enum Operation {
        WAITING = 0,
        CALL_DOWN,
        CALL_UP,
        CALL_ASYM_FINAL,
        CALL_SYM_FINAL,
        SIGNATURE,
        FINISH,
    };

    // typedef uint Stones;
    class Stones {
        friend CountLiberties;
      public:
#if UINT_MAX >> EXPANDED_SIZE
        typedef uint value_type;
#else  // UINT_MAX >> EXPANDED_SIZE
        typedef uint64_t value_type;
#endif // UINT_MAX >> EXPANDED_SIZE
        ALWAYS_INLINE
        Stones() {}
        ALWAYS_INLINE
        explicit Stones(value_type index): stones_{index} {}

        ALWAYS_INLINE
        explicit operator bool() const { return stones_ != 0; }

        ALWAYS_INLINE
        Stones& operator ++() {	// prefix ++
            ++stones_;
            return *this;
        }
        ALWAYS_INLINE
        Stones& operator &=(Stones const& rhs) {
            stones_ &= rhs.stones_;
            return *this;
        }
        ALWAYS_INLINE
        Stones& operator |=(Stones const& rhs) {
            stones_ |= rhs.stones_;
            return *this;
        }
        ALWAYS_INLINE
        bool operator ==(Stones const& rhs) const {
            return stones_ == rhs.stones_;
        }
        ALWAYS_INLINE
        bool operator !=(Stones const& rhs) const {
            return stones_ != rhs.stones_;
        }
        ALWAYS_INLINE
        bool operator >=(Stones const& rhs) const {
            return stones_ >= rhs.stones_;
        }
        ALWAYS_INLINE
        bool operator <=(Stones const& rhs) const {
            return stones_ <= rhs.stones_;
        }
        ALWAYS_INLINE
        bool operator >(Stones const& rhs) const {
            return stones_ > rhs.stones_;
        }
        ALWAYS_INLINE
        bool operator <(Stones const& rhs) const {
            return stones_ < rhs.stones_;
        }

        // Return true if any position in mask has no stone above it
        ALWAYS_INLINE
        value_type nostone_up(Stones mask) {
            return ~(stones_ << 1) & mask.stones_;
        }
        // Return true if any position in mask has no stone below it
        ALWAYS_INLINE
        value_type nostone_down(Stones mask) {
            return ~(stones_ >> 1) & mask.stones_;
        }
        // Return true if any position in mask has no stones alongside
        // (either up or down)
        ALWAYS_INLINE
        value_type nostone_up_down(Stones mask) {
            return ~(stones_ << 1 | stones_ >> 1) & mask.stones_;
        }

        // Convert current "upper limit" to what it can be if you also can set
        // "single_stone"
        // E.g. upper_limit = 10100
        //       single_stone = 100
        // then 10011 is a candidate without single_stone, so 10111 is possible
        // after putting down a stone
        ALWAYS_INLINE
        Stones upper_bound(Stones single_stone) const {
            return stones_ & single_stone.stones_ ?
                *this:
                Stones{(stones_ & ~single_stone.stones_) | (single_stone.stones_-1)};
        }

        // Return 1 if there is a stone above position pos, 0 otherwise
        // Take care that this works for pos == 0 (and gives 0)
        // Would fail for the top stone if EXPANDED_SIZE == 31
        // but EXPANDED_SIZE%4==0
        ALWAYS_INLINE
        uint up_stone(uint pos) const { return (2*stones_ >> pos) & 1; }
        // Return 2 if there is a stone below position pos, 0 otherwise
        // Take care that this works for pos == height-1 (and gives 0)
        ALWAYS_INLINE
        uint down_stone(uint pos) const { return (stones_ >> pos) & 2; }
        ALWAYS_INLINE
        auto index() const { return stones_; }

        ALWAYS_INLINE
        Stones reverse(uint height) const {
            value_type bits = stones_;
            value_type reverse = 0;
            for (uint j=0; j<height;++j) {
                reverse = 2 * reverse + (bits & 1);
                bits /= 2;
            }
            return Stones{reverse};
        }
        // Assumes nr_classes is 2**height
        ALWAYS_INLINE
        Stones punch_empty(Stones::value_type nr_classes) const {
            return Stones{~stones_ & (nr_classes - 1)};
        }

        void to_string(char* result, uint height) const {
            auto s = stones_;
            for (uint i=0; i<height; ++i) {
                *result++ = '0' + (s & 1);
                s >>= 1;
            }
            *result = 0;
        }
        std::string to_string(uint height) const {
            char buffer[EXPANDED_SIZE+1];
            to_string(buffer, height);
            return std::string(buffer, height);
        }

        friend std::ostream& operator<<(std::ostream& os, Stones const& stones);

      private:
        static value_type const ONE = 1;
        value_type stones_;
    };

    ALWAYS_INLINE
    static Stones no_stones() { return Stones{0}; }
    ALWAYS_INLINE
    static Stones one_stone() { return Stones{1}; }
    ALWAYS_INLINE
    static Stones undef_stones() { return Stones{static_cast<Stones::value_type>(0)-1}; }
    ALWAYS_INLINE
    static Stones one_stone(uint pos) { return Stones{Stones::ONE << pos}; }
    ALWAYS_INLINE
    static Stones one_stone( int pos) { return Stones{Stones::ONE << pos}; }

    // Represent a column as an array of vertices that each have a State
    class Column {
      public:
        Column() {};
        Column(char const* from, int height);

        auto      & operator[](int i)       { return column_[i]; }
        auto const& operator[](int i) const { return column_[i]; }

        // Construct a string as a sequence of the actual numeric state values
        std::string to_raw_string(uint height) const;

        // Construct a "smart" string indicating which stones are connected
        // and which empties are liberties or not
        char to_string(char* result, uint height) const;
        auto to_string(const uint height) const {
            char buffer[EXPANDED_SIZE+1];
            to_string(buffer, height);
            return std::string(buffer, height);
        }

      private:
        std::array<State, EXPANDED_SIZE> column_;
    };

    static_assert(HISTORY_BYTES >= 0,
                  "We won't be able to fit an Entry in an uint64_t");

    // Represent a whole column state inside a single integer
    // This is not enough information to recover the full state in itself
    // It needs to be combined with information with which vertices
    // have stones or are empty
    //  MSB                                          LSB
    // +-------------------+----------------+-----------+
    // + Column (2 bits    | history        | number of |
    // + per vertex        | (8 or 16 bits) | liberties |
    // +-------------------+----------------+-----------+
    //  zero [bottom    top]<------ Mask::shift64 ------
    //  1111111111111111111 0000000000000000 000000000000: Mask::column_mask64

    // number of liberties will often be an offset from some fixed value to be
    // able to handle liberties >= 256

    class Entry;
    class EntrySet;

    class CompressedColumn {
      public:
        class Mask {
            friend class CompressedColumn;
            friend class Entry;
            friend class EntrySet;
          private:
            static uint const shift64 = CHAR_BIT*(sizeof(uint64_t) - COMPRESSED_SIZE);
            static uint64_t const column_mask64	= UINT64_C(-1) << shift64;

            // Repeated 01 bit pattern in the upper COMPRESSED_SIZE bytes
            static uint64_t const FILL_MULTIPLIER = UINT64_C(-1) / 3 << shift64;

          public:
            ALWAYS_INLINE
            Mask() {}
            // Create a proper 2 bit mask for position "pos" to be used in
            // set_liberty, set_empty and set_black
            ALWAYS_INLINE
            explicit operator bool() const { return mask_ != 0; }
            //Mask operator~() const {
            //    return Mask{~mask_};
            //}
            template <class any>
            ALWAYS_INLINE
            Mask operator<<=(any const& shift) {
                mask_ <<= shift;
                return *this;
            }
            template <class any>
            ALWAYS_INLINE
            Mask operator>>=(any const& shift) {
                mask_ >>= shift;
                return *this;
            }
            ALWAYS_INLINE
            Mask& operator&=(Mask const& rhs) {
                mask_ &= rhs.mask_;
                return *this;
            }
            ALWAYS_INLINE
            static Mask stone_mask(uint pos) {
                // Take care! do not use if shift can be >= sizeof(uint64_t)
                return _stone_mask(stone_shift(pos));
            }
            ALWAYS_INLINE
            static uint stone_shift(uint pos) {
                return pos * BITS_PER_VERTEX + shift64;
            }
            ALWAYS_INLINE
            static Mask _stone_mask(uint pos, uint64_t mask= STONE_MASK) {
                // Take care! do not use if pos can be >= sizeof(uint64_t)
                return Mask{mask << pos};
            }
            // A mask targeting only the stone positions. This selects the part
            // that represents column topology (how the stones are connected)
            // e.g. stones "01001" becomes "yyyy0011000011xxxxxxx"
            // (yyy are 0 for out of board, xxx are 0 for history and bits)
            static Mask topology_mask(Stones::value_type index) {
                uint64_t mask{0};
                uint64_t add{static_cast<uint64_t>(STONE_MASK) << Mask::shift64};
                while (index) {
                    if (index & 1) mask += add;
                    index >>= 1;
                    add <<= BITS_PER_VERTEX;
                }
                return Mask{mask};
            }
            auto black_mask() const;
            auto black_up_mask() const;
            auto black_down_mask() const;
            auto black_up_down_mask() const;

          private:
            ALWAYS_INLINE
            explicit Mask(uint64_t mask) : mask_{mask} {}
            ALWAYS_INLINE
            Mask& operator|=(uint64_t mask) {
                mask_ |= mask;
                return *this;
            }
            ALWAYS_INLINE
            Mask& operator>>=(uint shift) {
                mask_ >>= shift;
                return *this;
            }
            ALWAYS_INLINE
            auto value() const { return mask_; }

            uint64_t mask_;
        };
        // At some point make this a separate type.
        // Rethink the Mask/Topology/CompressedColumn hierarchy
        typedef Mask Topology;

        // Number of bytes in the Column part
        constexpr size_t length() const { return COMPRESSED_SIZE; }
        // Fetch the Column bits
        ALWAYS_INLINE
        uint64_t column() const {
            return _column() >> Mask::shift64;
        }
        // Set only the Column bits, leave history and liberties as is
        ALWAYS_INLINE
        void column(uint64_t column) {
            value_ = (value_ & ~Mask::column_mask64) | column << Mask::shift64;
        }
        static auto __fast_hash(uint64_t column, uint shift = Mask::shift64) -> uint64_t {
            return column * lcm_multiplier >> shift;
        }
        static auto _fast_hash(uint64_t column, uint shift = Mask::shift64) -> uint64_t {
            return __fast_hash(column >> Mask::shift64, shift);
        }
        // Calculate a low quality hash over the Column bits
        // (excluding liberties and history)
        // Result is of the same length as the Column bits if shift not given
        // In general shift can be used to limit the range of the result while
        // using the high bits (which are of better quality)
        // This hash is used to place elements in the EntrySet
        auto fast_hash(uint shift = Mask::shift64) const -> uint64_t {
            // return murmur_mix(column());
            // return column();	// Very bad collisions
            // Terrible hash, but seems to perform really well for our case
            return _fast_hash(_column(), shift);
        }
        // Calculate a higher quality hash over Column bits
        // (excluding liberties and history)
        // This hash is used to calculate the signature of a column set
        auto murmur(uint64_t seed = murmur_seed) const {
            // Derived from the glibc variant of a 64-bit Murmur hash
            // This is NOT any of the "official" murmur hashes
            // I just needed a fast reasonably good full 64 bit hash
            uint64_t hash = seed ^ column();
            hash = murmur_mix(hash);
            hash = murmur_mix(hash);
            return hash;
        }
        auto hash(uint64_t seed) const { return murmur(seed); }
        auto hash()              const { return murmur(); }

        // Clears a full column and (optionally) sets liberties
        void clear(Liberties liberties = 0) {
            value_ = liberties;
        }
        // Are there any EMPTY (NOT LIBERTY) vertices that are not EMPTY in mask
        auto any_empty(Mask topology_mask, CompressedColumn mask) const -> bool;
        // The number of EMPTY (NOT LIBERTY) vertices that are not EMPTY in mask
        ALWAYS_INLINE
        auto nr_empty(Mask topology_mask,
                      CompressedColumn mask) const -> uint {
            return nr_empty(topology_mask, mask._column());
        }
        ALWAYS_INLINE
        auto nr_empty(Mask topology_mask) const -> uint {
            return nr_empty(topology_mask, 0);
        }

        // Return true if and only if Column contains more than 1 chain
        // "mask" is a topology_mask indicating which vertices are stones
        bool multichain(Mask topology_mask) const;
        // Recover a full column from a compressed column and a mask "from"
        // "from" must have a 1 in each position that has a stone
        // Height indicates how many fields we have to fill in
        void expand(Column& column, Stones from, int height) const;

        Topology test_vertex(Mask mask) const {
            return  Mask{_column() & mask.value()};
        }
        ALWAYS_INLINE
        auto get_vertex(uint shift) const {
            // Take care! do not use if shift can be >= sizeof(uint64_t)
            return  _column() >> shift & STONE_MASK;
        }
        // Force position (2 set bits in mask) to an empty that is a liberty
        void set_liberty(Mask mask) {
            clear_stone_mask(mask);
        }
        // Force position (2 set bits in mask) to an empty that is not a liberty
        void set_empty(Mask mask) {
            set_stone_mask(mask);
        }
        // Force position (2 set bits in mask) to be an isolated stone
        // (if some of the mask bits are zero then keep pre-existing direction)
        void set_black(Mask mask) {
            clear_stone_mask(mask);
        }
        // Add direction determined by 1 bits to stone set using set_black()
        void add_direction(Mask mask) {
            set_stone_mask(mask);
        }
        std::string raw_column_string() const;

        // Remove the down pointer to the current group looking up
        void terminate_up(Mask down_mask, Topology value);
        // Remove the up pointer to the current group looking down
        void terminate_down(Mask up_mask, Topology value);
        // Go to the top of the current group and make it point up
        void join_up(Mask stone_mask, Topology value);
        // Go to the bottom of the current group and make it point down
        void join_down(Mask stone_mask, Topology value);

        // Check if 2 compressed columns have equal Column bits
        friend bool equal(CompressedColumn const& lhs, CompressedColumn const& rhs);
        // Check if 2 compressed columns are completely equal
        // (including history and liberties)
        friend bool _equal(CompressedColumn const& lhs, CompressedColumn const& rhs);
        // Check if a compressed column comes before another
        // (only looking at Column bits, ignoring history and liberties)
        friend bool less(CompressedColumn const& lhs, CompressedColumn const& rhs);
        // Check if a compressed column comes before another
        // (looking at Column bits, then history and then liberties)
        friend bool _less(CompressedColumn const& lhs, CompressedColumn const& rhs);
      protected:
        static uint const shift8  = sizeof(uint64_t) * CHAR_BIT - 8;
        static uint64_t const murmur_seed       = UINT64_C(0xc70f6907);
        static uint64_t const lcm_multiplier    = UINT64_C(6364136223846793005);
        static uint64_t const murmur_multiplier = UINT64_C(0xc6a4a7935bd1e995);

        // Get raw column value
        ALWAYS_INLINE
        uint64_t _column() const {
            return value_;
        }
        // Set raw column value
        ALWAYS_INLINE
        void _column(uint64_t value) {
            value_ = value;
        }
        static uint64_t murmur_mix(uint64_t v) {
            v *= murmur_multiplier;
            return v ^ (v >> 47);
        }
        void set_stone_mask(Mask mask) {
            _column(_column() |  mask.value());
        }
        void clear_stone_mask(Mask mask) {
            _column(_column() & ~mask.value());
        }
        auto nr_empty(Mask topology_mask, uint64_t mask) const -> uint;

      private:
        // The actual column data is in the COMPRESSED_SIZE MSBs
        // For Entry: liberties will be in the LSB
        // For Entry: history bits will be in between,
        //            byte [1, 8-COMPRESSED_SIZE-1]
        uint64_t value_;
    };

    // Entry is a CompressedColumn for use inside an EntrySet
    class Entry: public CompressedColumn {
        friend EntrySet;
      public:
        // Get liberties but shifted into the high bits
        ALWAYS_INLINE
        auto _liberties() const { return _column() << shift8; }
        // Get liberties
        ALWAYS_INLINE
        auto liberties() const { return _column() & liberty_mask; }
        // Get liberties shifted by offset
        ALWAYS_INLINE
        uint liberties(int offset) const {
            return static_cast<int>(liberties()) + offset;
        }
        // Increase liberties by add. Caller must ensure there is no overflow
        ALWAYS_INLINE
        void liberties_add(uint64_t add) {
            // Caller should make sure this doesn't overflow
            _column(_column() + add);
        };
        // Decrease liberties by sub. Caller must ensure there is no underflow
        ALWAYS_INLINE
        void liberties_subtract(uint64_t sub) {
            // Caller should make sure this doesn't underflow
            _column(_column() - sub);
        };

        // Calculate hash signature of a finished column
        // Used to recognize repeated columns
        uint64_t signature(Liberties max, Stones from) const {
            // Notice that diff can be "negative" because max is only over
            // the entries with at most 1 chain. In such case the result will
            // wrap since Liberties is an unsigned type, so diff will end up
            // positive. We don't care, it still leads to a unique result
            Liberties diff = max - liberties();

            uint64_t seed =
                murmur_seed ^
                (static_cast<uint64_t>(from.index()) << sizeof(Liberties) * CHAR_BIT) ^
                diff;
            return hash(seed);
        }
        bool unset()      const { return _column() == UNSET; }
        bool terminator() const { return _column() == TERMINATOR; }

        // Set all history bits to 0
        void history_clear() { _column(_column() & ~history_mask); }
        // Set history bit "record" to 0
        void record0(int record) {
            if (record >= 0)
                _column(_column() & ~(1 << (record + 8)));
        }
        // Set history bit "record" to 1
        void record1(int record) {
            if (record >= 0)
                _column(_column() |  (1 << (record + 8)));
        }
        // Get history bit "bit"
        auto history(int bit) const { return _column() >> (bit+8) & 1; }
        // Get the string of history bits (grouped by 8)
        std::string history_bitstring() const;

        // An Entry that is not equal to any valid column
        ALWAYS_INLINE
        static Entry invalid() {
            Entry temp;
            temp._column(BLACK_UP << Mask::shift64);
            return temp;
        }
        // An entry with all stones indicated by topology_mask filled in
        // and all stones are connected. The empties are all LIBERTYs
        static Entry full(CompressedColumn::Mask topology_mask) {
            // Take topology_mask and remove the first and last 1
            // E.g 0001100...01100 becomes 0000100...01000
            // so [BLACK_UP BLACK_UP_DOWN* BLACK_DOWN] or just [BLACK]
            uint64_t mask = topology_mask.value();
            mask &= (UINT64_C(-1) >> 1) >> clz(mask);
            mask &= mask - 1;
            Entry result;
            result._column(mask);
            return result;
        }
      private:
        static uint64_t const liberty_mask = UINT64_C(0xff);
        static uint64_t const history_mask = UINT64_C(-1) >> 8*(COMPRESSED_SIZE+1) << 8;
        static uint8_t  const UNSET8       = -1;
        static uint64_t const UNSET        = -1;
        // Entry set just beyond the Entry array
        static uint64_t const TERMINATOR   =  0;
    };
    typedef std::vector<Entry> EntryVector;

    // Very specialised version of std::unordered_set<Entry>
    // Never resize except if empty
    // Never give back memory
    // Never erase
    // Knows what an invalid Entry looks like
    // As a result it's WAY faster than any normal hash implementation
    class EntrySet {
      public:
        typedef size_t size_type;

        class iterator {
          public:
            ALWAYS_INLINE
            iterator(Entry* ptr): ptr_{ptr} {}
            ALWAYS_INLINE
            bool operator== (iterator const& rhs) const {
                return ptr_ == rhs.ptr_;
            }
            ALWAYS_INLINE
            bool operator!= (iterator const& rhs) const {
                return ptr_ != rhs.ptr_;
            }
            // Skip to the next set entry (could be the TERMINATOR)
            iterator& operator++() {	// prefix ++
                do {
                    ++ptr_;
                    // std::cout << "Consider " << *ptr_ << "\n";
                } while (ptr_->unset());
                // std::cout << "Iterated to " << *ptr_ << "\n";
                return *this;
            }
            ALWAYS_INLINE
            iterator operator++(int) {	// postfix ++
                iterator old{*this};
                ++*this;
                return old;
            }
            ALWAYS_INLINE
            Entry& operator*() {
                return *ptr_;
            }
            ALWAYS_INLINE
            Entry* operator->() {
                return ptr_;
            }
          private:
            Entry* ptr_;
        };
        class const_iterator {
          public:
            ALWAYS_INLINE
            const_iterator(Entry const* ptr): ptr_{ptr} {}
            ALWAYS_INLINE
            bool operator== (const_iterator const& rhs) const {
                return ptr_ == rhs.ptr_;
            }
            ALWAYS_INLINE
            bool operator!= (const_iterator const& rhs) const {
                return ptr_ != rhs.ptr_;
            }
            // Skip to the next set entry (could be the TERMINATOR)
            const_iterator& operator++() {	// prefix ++
                do {
                    ++ptr_;
                    // std::cout << "Consider " << *ptr_ << "\n";
                } while (ptr_->unset());
                // std::cout << "Const Iterated to " << *ptr_ << "\n";
                return *this;
            }
            ALWAYS_INLINE
            const_iterator operator++(int) {	// postfix ++
                const_iterator old{*this};
                ++*this;
                return old;
            }
            ALWAYS_INLINE
            Entry const& operator*() const {
                return *ptr_;
            }
            ALWAYS_INLINE
            Entry const* operator->() const {
                return ptr_;
            }
          private:
            Entry const* ptr_;
        };

        auto size()  const { return size_; }
        auto empty() const { return size_ == 0; }
        auto used()  const { return mask_+1; }

        EntrySet():
            arena_{nullptr},
            mask_{0},
            size_{0}
            {
            }
        ~EntrySet() {
            // No memory is freed because we don't allocate any
        };
        // Takes space for max+1 Entries rounded up to CACHE_LINE size from ptr
        // (The +1 is for the TERMINATOR)
        void alloc_arena(Entry* &ptr, size_t max) {
            if (size_) fatal("Cannot alloc if not empty");
            //  std::cout << "arena " << ptr << ", size " << max << "+1 Entry\n";
            arena_ = ptr;
            ptr += ((max+1) * sizeof(Entry) + _CACHE_LINE - 1) / _CACHE_LINE * _CACHE_LINE / sizeof(Entry);
            mask_ = 0;
        }

        // Make sure we don't copy a map by accident
        EntrySet(EntrySet const& map)  = delete;
        EntrySet(EntrySet const&& map) = delete;
        EntrySet& operator= (EntrySet const&) = delete;

        iterator	begin()		{
            // dump();
            // std::cout << "Iterate over " << (void *) this << "\n";
            iterator pos{&arena_[-1]};
            return ++pos;
        }
        const_iterator	begin() const	{
            // dump();
            // std::cout << "Const Iterate over " << (void *) this << "\n";
            const_iterator pos{&arena_[-1]};
            return ++pos;
        }
        iterator	end()		{ return &arena_[used()]; }
        const_iterator	end() const	{ return &arena_[used()]; }
        // Debug: Raw dump of all Entries in EntrySet
        void dump() const {
            std::cout << "dump " << (void*) this << " =";
            for (size_type i=0; i < used(); ++i)
                std::cout << "\t" << arena_[i]._column();
            std::cout << "\n";
        }
        // Make EntrySet empty again
        void clear() {
            // std::cout << "Clear " << (void*) this << "\n";
            // repeated UNSET8 leads to UNSET
            if (size_) {
                std::memset(reinterpret_cast<char *>(&arena_[0]), Entry::UNSET8, used() * sizeof(Entry));
                size_ = 0;
            }
        }
        // Reserve space for elements*load_multiplier Entries
        // (rounded up to the next power of 2 entries)
        // Does NOT clear(), but does make sure of a proper TERMINATOR and that
        // the old TERMINATOR is changed to UNSET (on resize)
        // (The load_multiplier is needed to reduce hash collisions)
        void reserve(size_type elements, float load_multiplier) {
            // Most reserves are for size 0
            // Ignoring size 0, most reserves end up at 1 << (height()+1)/2
            // std::cout << "Reserve " << (void*) this << ": " << elements << "\n";
            if (size_) fatal("reserve only supported on empty EntrySets");
            size_type target = elements * load_multiplier;
            if (target) {
                --target;
                if (target < elements) target = elements;
                // We must have at least 1 empty to prevent find() from looping
                assert(target > 0);
                shift_ = clz(target);
                // Set all bits after the first one
                target = (static_cast<size_type>(0) - 1) >> shift_;
                shift_ += (sizeof(uint64_t) - sizeof(target)) * CHAR_BIT;
            }
            // std::cout << "Really Reserve " << target+1 << "\n";
            if (target == mask_) return;
            arena_[used()]._column(Entry::UNSET);
            mask_ = target;
            arena_[used()]._column(Entry::TERMINATOR);
        }
        // Normally insert returns pair of iterator and bool
        // We return true in case the entry already existed
        // (based on only the Column bits without history and liberties)
        // In all cases we set the address for the relevant old/new entry
        bool insert(Entry entry, Entry*& where) {
            assert(!entry.unset());
            assert(!entry.terminator());
            // if (size_ >= used() * max_load_factor_) fatal("size " + std::to_string(size_) + ", used=" + std::to_string(used()));
            // if (used_ <= 2) fatal("Insert while not enough reserved");
            size_type pos = entry.fast_hash(shift_);
            if (arena_[pos].unset()) {
                arena_[pos] = entry;
                // std::cout << "Insert " << arena_[pos] << " at " << (void *) this << "[" << pos << "] (try 1)\n";
                // std::cout << "Insert at DIB 1\n";
                ++size_;
                where = &arena_[pos];
                return false;
            }
            // Quadratic probing
            uint64_t column = entry.column();
            size_type add  = 1;
            size_type add2 = 2;
            while (true) {
                if (arena_[pos].column() == column) {
                    // std::cout << "Clash " << arena_[pos] << " at " << (void *) this << "[" << pos << "] (try " << add2-1 << ") versus " << entry._column() << "\n";
                    // std::cout << "Clash at DIB " << add2-1 << "\n";
                    where = &arena_[pos];
                    return true;
                }
                pos = (pos + add) & mask_;
                if (arena_[pos].unset()) {
                    arena_[pos] = entry;
                    // std::cout << "Insert " << arena_[pos] << " at " << (void *) this << "[" << pos << "] (try " << add2 << ")\n";
                    // std::cout << "Insert at DIB " << add2 << "\n";
                    ++size_;
                    where = &arena_[pos];
                    return false;
                }
                add += add2;
                ++add2;
            }
        }
        // Same as normal insert, but we detect already existing entries
        // by only looking at the bits determined by mask
        // (always use the same mask or no mask)
        bool insert(Entry entry, Entry*& where, CompressedColumn::Mask mask) {
            assert(!entry.unset());
            assert(!entry.terminator());
            // if (size_ >= used() * max_load_factor_) fatal("size " + std::to_string(size_) + ", used=" + std::to_string(used()));
            // if (used() <= 2) fatal("Insert while not enough reserved");
            uint64_t column = entry._column() & mask.value();
            size_type pos = Entry::_fast_hash(column, shift_);
            if (arena_[pos].unset()) {
                arena_[pos] = entry;
                // std::cout << "Insert " << arena_[pos] << " at " << (void *) this << "[" << pos << "] (try 1)\n";
                // std::cout << "Insert at DIB 1\n";
                ++size_;
                where = &arena_[pos];
                return false;
            }
            // Quadratic probing
            size_type add  = 1;
            size_type add2 = 2;
            while (true) {
                if ((arena_[pos]._column() & mask.value()) == column) {
                    // std::cout << "Clash " << arena_[pos] << " at " << (void *) this << "[" << pos << "] (try " << add2-1 << ") versus " << entry._column() << "\n";
                    // std::cout << "Clash at DIB " << add2-1 << "\n";
                    where = &arena_[pos];
                    return true;
                }
                pos = (pos + add) & mask_;
                if (arena_[pos].unset()) {
                    arena_[pos] = entry;
                    // std::cout << "Insert " << arena_[pos] << " at " << (void *) this << "[" << pos << "] (try " << add2 << ")\n";
                    // std::cout << "Insert at DIB " << add2 << "\n";
                    ++size_;
                    where = &arena_[pos];
                    return false;
                }
                add += add2;
                ++add2;
            }
        }
        // Normally find returns an iterator to the position or end()
        // Instead we return a direct pointer to the position or nullptr
        // (match based on only the Column bits without history and liberties)
        Entry* find(Entry entry) {
            // dump();
            size_type pos = entry.fast_hash(shift_);
            // std::cout << "Try pos " << pos << "\n";
            if (arena_[pos].unset()) {
                // std::cout << "Not found at DIB 1\n";
                return nullptr;
            }
            // Quadratic probing
            uint64_t column = entry.column();
            size_type add  = 1;
            size_type add2 = 2;
            while (true) {
                if (arena_[pos].column() == column) {
                    // std::cout << "Found at DIB " << add2-1 << "\n";
                    return &arena_[pos];
                }
                pos = (pos + add) & mask_;
                // std::cout << "Retry pos " << pos << "\n";
                if (arena_[pos].unset()) {
                    // std::cout << "Not found at DIB " << add2 << "\n";
                    return nullptr;
                }
                add += add2;
                ++add2;
                // if (add2 > 10) fatal("Too much looping");
            }
        }
        // Same as normal find, but we find entries by only looking at the bits
        // determined by mask
        // (always use the same mask or no mask)
        Entry* find(Entry entry, CompressedColumn::Mask mask) {
            // dump();
            uint64_t column = entry._column() & mask.value();
            size_type pos = Entry::_fast_hash(column, shift_);
            // std::cout << "Try pos " << pos << "\n";
            if (arena_[pos].unset()) {
                // std::cout << "Not found at DIB 1\n";
                return nullptr;
            }
            // Quadratic probing
            size_type add  = 1;
            size_type add2 = 2;
            while (true) {
                if ((arena_[pos]._column() & mask.value()) == column) {
                    // std::cout << "Found at DIB " << add2-1 << "\n";
                    return &arena_[pos];
                }
                pos = (pos + add) & mask_;
                // std::cout << "Retry pos " << pos << "\n";
                if (arena_[pos].unset()) {
                    // std::cout << "Not found at DIB " << add2 << "\n";
                    return nullptr;
                }
                add += add2;
                ++add2;
                // if (add2 > 10) fatal("Too much looping");
            }
        }
      private:
        Entry* arena_;		// Entry array
        size_type mask_;        // size of Entry array - 1
        size_type size_;        // Number of set entries in Entry array
        int shift_;		// Helper constant for fast_hash() so that
                                // the result falls exactly in [0, mask_+1[
    };

    typedef EntrySet::size_type size_type;
    typedef EntrySet::iterator iterator;
    typedef EntrySet::const_iterator const_iterator;

    // Data managed by each single thread
    class ThreadData {
      public:
        ThreadData();
        ThreadData(ThreadData&&) {
            // Needed because you can't simply resize a vector of objects
            // that contain a std::mutex
            // (because you cannot move a locked mutex)
            fatal("ThreadData is not designed to be movable");
        }
        auto& operator[](uint i) {
            return maps_[i];
        }
        auto const& operator[](uint i) const {
            return maps_[i];
        }
        auto  begin()       { return maps_.begin(); }
        auto  begin() const { return maps_.begin(); }
        auto  end  ()       { return maps_.end(); }
        auto  end  () const { return maps_.end(); }
	~ThreadData();
#ifdef CONDITION_VARIABLE
        void work_init() {
        }
        void work_finish() {
        }
#else  /* CONDITION_VARIABLE */
        void work_init() {
            work_mutex_.lock();
        }
        void work_finish() {
            work_mutex_.unlock();
        }
#endif /* CONDITION_VARIABLE */
        // Allocate memory for the class hashes and the topology hash
        void alloc_arenas(Entry*& ptr, size_t max_map, size_t max_topology) {
            maps_[0].alloc_arena(ptr, max_map);
            maps_[1].alloc_arena(ptr, max_map);
            maps_[2].alloc_arena(ptr, max_map);
            topology_set.alloc_arena(ptr, max_topology);
        }
      public:
        // Maximum over all entries.
        // This includes multichains that may never become a proper solution
        uint raw_max CACHE_ALIGNED;
        // Maximum over single chain/empty entries.
        // These indicate a maximum over real solutions
        uint new_max;
        uint new_min;
        // Highest index we've seen in this thread (during entry transfer)
        Stones max_classes;
      private:
        // We need up to 3 output EntrySets while processing a bump
        // (4 really but by being careful about the order we can already send
        //  out the first before the last is needed)
        std::array<EntrySet, 3> maps_;
      public:
        // Lookup topology part only. Used to prune during entry_transfer
        EntrySet topology_set;
        // Column with 1 or 0 chains with the most liberties (new_max)
        Entry max_entry;
        // Stone distribution of max_entry
        Stones max_stones;
        // Result of executing operation_ for the operations that have one
        // (only SIGNATURE calculation really)
        uint64_t result;
        int filter, record;
#ifdef CONDITION_VARIABLE
        // Signal that operation_ is set and the thread can start
        std::condition_variable work_condition_;
#endif /* CONDITION_VARIABLE */
        std::mutex work_mutex_;		// Mutex protecting operation_
        int operation_;			// Command this thread is executing
    };

    // Manage all threads
    class Threads {
      public:
        Threads(uint nr_threads, bool save_thread = true);
        ~Threads();
        auto nr_threads() const { return threads_data_.size(); }
        auto& operator[](uint i) {
            return threads_data_[i];
        }
        auto const& operator[](uint i) const {
            return threads_data_[i];
        }
        auto  begin()       { return threads_data_.begin(); }
        auto  begin() const { return threads_data_.begin(); }
        auto  end  ()       { return threads_data_.end(); }
        auto  end  () const { return threads_data_.end(); }

#ifdef CONDITION_VARIABLE
        // Get ready to send work to all threads
        void work_prepare() {
            std::unique_lock<std::mutex> lock{left_mutex_};
            left_waiting_ = 0;
        }
        // Thread with thread_data waits until work is sent to it
        void work_wait(ThreadData* thread_data) {
            std::unique_lock<std::mutex> lock{thread_data->work_mutex_};
            while (thread_data->operation_ == WAITING)
                thread_data->work_condition_.wait(lock);
        }
        // Wait for all threads to finish their work
        void work_done_wait() {
            std::unique_lock<std::mutex> lock{left_mutex_};
            while (!left_waiting_)
                left_condition_.wait(lock);
        }
        // Tell thread with thread_data to start its work
        void work_start(ThreadData& thread_data) {
            {
                std::unique_lock<std::mutex> lock{thread_data.work_mutex_};
                thread_data.operation_ = operation_;
            }
            thread_data.work_condition_.notify_one();
        }
        // Thread thread_data uses this to say it is done with its work
        void work_done(ThreadData* thread_data) {
            thread_data->operation_ = WAITING;
            if (DEBUG_THREAD)
                std::cout <<
                    "Thread " << thread_data - &threads_data_[0] <<
                    " Job finished\n";
            if (save_thread_)
                --threads_left_;
            else if (--threads_left_ == 0) {
                {
                    std::unique_lock<std::mutex> lock{left_mutex_};
                    left_waiting_ = 1;
                }
                left_condition_.notify_one();
            }
        }
#else  /* CONDITION_VARIABLE */
        void work_prepare() {}
        void work_wait(ThreadData* thread_data) {
            thread_data->work_mutex_.lock();
        }
        void work_done_wait() {
            left_mutex_.lock();
        }
        void work_start(ThreadData& thread_data) {
            thread_data.operation_ = operation_;
            thread_data.work_mutex_.unlock();
        }
        void work_done(ThreadData* thread_data) {
            thread_data->operation_ = WAITING;
            if (DEBUG_THREAD)
                std::cout <<
                    "Thread " << thread_data - &threads_data_[0] <<
                    " Job finished\n";
            if (save_thread_)
                --threads_left_;
            else if (--threads_left_ == 0)
                left_mutex_.unlock();
        }
#endif /* CONDITION_VARIABLE */
        // Go back to waiting
        void waiting() {
            operation_ = WAITING;
        }

        // Main loop for each thread (except the main thread)
        // wait for commands, execute them, wait again
        // exit on the command FINISH, which stop_threads() sends
        void thread_loop(CountLiberties* count_liberties, ThreadData* thread_data);
        // Used by threads to pick up one unique unit of work
        // The job is in some datastructure indexed by the result of this call
        // If the returned index is negative there is no more work and the
        // thread should go back to sleep
        int get_work() {
	    return --atop_;
	    // return atop_--;
	    // return atop_.fetch_sub(1, std::memory_order_relaxed);
	}
        // Start all needed threads and have them enter their thread_loop()
        void start(CountLiberties* count_liberties);
        // Start one operation. This is only meant for the "save_thread"
        void do_work(CountLiberties* countliberties, ThreadData& threads_data);
        // Next operation: calculate signatures
        void signature() {
            operation_ = SIGNATURE;
        }
        // Next operation: Move a bump down
        //  .X       .X
        //  X    to  .X
        //  X        X
        void call_down(uint pos) {
            pos_ = pos;
            operation_ = CALL_DOWN;
        }
        // Next operation: Move a bump up
        //  X        X
        //  X    to  .X
        //  .X       .X
        void call_up(uint pos) {
            pos_ = pos;
            operation_ = CALL_UP;
        }
        // Next operation: Move the final bump which is not in the middle
        // (even length columns)
        //  .X       .X
        //  .X       .X
        //  X    to  .X
        //  .X       .X
        void call_asym_final(uint pos) {
            pos_ = pos;
            operation_ = CALL_ASYM_FINAL;
        }
        // Next operation: Move the final bump which is in the middle
        // (odd length columns)
        //  .X       .X
        //  X    to  .X
        //  .X       .X
        void call_sym_final(uint pos) {
            pos_ = pos;
            operation_ = CALL_SYM_FINAL;
        }
        // Make all started threads leave thread_loop() and join them.
        // The calling thread does no work for this
        void stop_threads();
        // Run one work unit and keep the current operation for a next
        // execute(). The unit is for threads_data_[0], so it is executed by
        // the calling thread if that does work, and else by the thread that
        // was started for threads_data_[0]. No other thread may ever execute
        // on behalf of that thread: it can still be on its way to work_wait(),
        // would then see the new operation_ and execute it too, and the extra
        // work_done() makes execute() wait forever
        void execute_keeping_operation(CountLiberties* count_liberties) {
            auto op = operation_;
            execute(count_liberties, 1);
            operation_ = op;
        }
        // Tell all threads to start working on the currently set operation
        // There are ttop new work units to be finished
        // Only start as many threads as needed if there is not enough work
        // If any thread had an exception rethrow it in the main thread
        // (if multiple threads die only the last exception is remembered)
        uint execute(CountLiberties* count_liberties, Stones::value_type ttop) {
            if (ttop == 0) fatal("No work to start (operation " + std::to_string(operation_) + ")");
            uint threads = ttop < nr_threads() ? ttop : nr_threads();
            work_prepare();
            threads_left_ = threads;
            atop_ = ttop;
            if (DEBUG_THREAD)
                std::cout << "Execute, threads=" << threads << ", ttop=" << ttop << ", operation=" << operation_ << "\n";

            for (uint t = save_thread_; t < threads; ++t) {
                if (DEBUG_THREAD)
                    std::cout << "Notify thread " << t << "\n";
                work_start(threads_data_[t]);
            }
            if (save_thread_) {
                do_work(count_liberties, threads_data_[0]);

                // Do a busy wait. Since we got here we know there is no work
                // left so the other threads are at most finishing their last
                // work packet
                while (threads_left_);
            } else {
                if (DEBUG_THREAD)
                    std::cout << "Master thread starts to wait\n";
                work_done_wait();
            }
            waiting();
            if (has_eptr_) {
                std::cout << "rethrow exception\n";
                auto e = eptr_;
                eptr_ = nullptr;
                has_eptr_ = false;
                std::rethrow_exception(e);
            }
            if (DEBUG_THREAD)
                std::cout << "Executed\n";
            return threads;
        }
        void catch_exception();

      private:
        // Special exception a thread can throw to cause an immediate clean exit
        class finish_exception: public std::exception {
        };

        // Internal helper: this thread will now execute one operation
        // (Keep selecting one unit of work from the queue until no more work)
        void _do_work(CountLiberties* countliberties, ThreadData& threads_data);

        // Counter of work still to be done
        std::atomic<Stones::value_type> atop_;
        // How many threads are left that still haven't returned to WAITING
        std::atomic_int threads_left_;
        // Per thread data
        std::vector<ThreadData> threads_data_;
        // Notice that threads_ can have one element less than threads_data_
        std::vector<std::thread> threads_;
        // Last not yet rethrown exception any thread had
        std::exception_ptr eptr_;
#ifdef CONDITION_VARIABLE
        // left_waiting_ == 1 indicates all threads are ready and waiting. The
        // variable is protected by left_mutex_ and signalled by left_condition_
        int left_waiting_;
        std::condition_variable left_condition_;
#endif /* CONDITION_VARIABLE */
        std::mutex left_mutex_;
        // Mutex so eptr_ is set by only one thread
        std::mutex eptr_mutex_;
        // The operation to be done next (WAITING if nothing to be done yet)
        int operation_;
        // Where the next operation should be done if relevant
        // (typically where the bump should be done)
        uint pos_;
        // if 1 then start 1 less thread and do its work in the main thread
        uint const save_thread_;
        // This boolean exists because checking eptr_ directly is slow
        bool has_eptr_;
    };

    // Args was introduced because the common argument set of some important
    // functions was growing longer and longer. This collects them all
    // Should possibly just be made part of per thread data
    struct Args {
        // Set after putting down nothing (map0) or a stone (map1)
        EntrySet *map0, *map1;
        // Position of the stone
        int pos;
        // Before: stones0 (pos was empty) or stones1 (pos was stone)
        // After:
        //    - put nothing on pos: stones0 or rstones0 (if reversed)
        //    - put stone   on pos: stones1 or rstones1 (if reversed)
        Stones stones0, rstones0;
        Stones stones1, rstones1;
        //   -1: put nothing
        //    0: no filter (yet)
        //    1: put stone
        int filter;
        int record;
        uint64_t old_min;
    };

    // A position on the board . (0, 0) is the top left
    class Coordinate {
      public:
        Coordinate(int x, int y) : x_{x}, y_{y} {}
        auto x() const { return x_; }
        auto y() const { return y_; }
        bool operator<(Coordinate const& rhs) const {
                  if (x() < rhs.x()) return true;
                  if (x() > rhs.x()) return false;
                  return y() < rhs.y();
        }
      private:
        int x_, y_;
    };

    // Memory usage by the current process in bytes
    static size_t get_memory();
    // Maximum board height we support
    static auto max_height() { return EXPANDED_SIZE; }

    CountLiberties(int height, uint nr_threads = 1, bool save_thread = true);
    ~CountLiberties();
    void clear(bool keep_record = false);
    void clear_filter();
    void strict(bool strict) { strict_ = strict; }
    auto no_entries() const { return no_entries_; }
    auto reversed() const { return reversed_; }
    auto height() const { return height_; }
    auto target_width() const { return target_width_; }
    void target_width(int target_width);
    auto max_raw_max() const { return max_raw_max_; }
    auto raw_max() const { return old_raw_max_; }
    auto raw_min() const { return old_min_+1; }
    auto max_size() const { return max_size_+1; }

    void sym_compress(CompressedColumn& compressed, Stones stones, Stones rstones) const HOT;

    void expand(Column& column, CompressedColumn const& compressed, Stones from) const;
    // Return true if and only if "compressed" contains more than 1 chain
    // mask is a topology_mask indicating which vertices are stones
    bool multichain(CompressedColumn const& compressed, CompressedColumn::Mask topology_mask) const {
        return compressed.multichain(topology_mask);
    }

    void insert(ThreadData& thread_data, EntrySet* map, Entry const entry) HOT;
    uint64_t signature() HOT;
    ALWAYS_INLINE
    EntryVector const& class_entries(Stones i) const {
        return classes_[i.index()];
    }
    ALWAYS_INLINE
    EntryVector& class_entries(Stones i) {
        return classes_[i.index()];
    }
    ALWAYS_INLINE
    auto nr_classes() const { return nr_classes_; }
    ALWAYS_INLINE
    size_t nr_entries(Stones i) const {
        // std::cout << "    nr_entries(" << i << ")=" << classes_[i.index()].size() << "\n";
        return class_entries(i).size();
    }
    auto nr_entries() const {
        size_type size = 0;
        for (auto const& entries: classes_)
            size += entries.size();
        return size;
    }
    auto nr_entries_max() const {
        size_type size = 0;
        // We consider the injection entry separately here
        for (auto const& entries: classes_)
            if (entries.size() > size) size = entries.size();
        return size;
    }
    auto nr_entries_min() const {
        // We combine the injection entry with classes_[0] here otherwise we
        // will always get 0 or 1
        size_type size = nr_entries(no_stones()) + classes_[nr_classes()].size();
        for (auto i=one_stone(); i < Stones{nr_classes()}; ++i)
            if (nr_entries(i) < size && nr_entries(i)) size = nr_entries(i);
        return size;
    }
    auto nr_classes_non_empty() const {
        uint nr_classes_non_empty = nr_entries(no_stones()) + classes_[nr_classes()].size() ?
            1 : 0;
        for (auto i=one_stone(); i < Stones{nr_classes()}; ++i)
            if (nr_entries(i)) ++nr_classes_non_empty;
        return nr_classes_non_empty;
    }
    bool valid_class(Stones i) const {
        return i <= reverse_bits_[i.index()];
    }
    auto maximum_history(int bit) const {
        return max_entry_.history(bit);
    }
    auto maximum_column()  const { return max_stones_; }
    auto maximum() const { return old_max_ - old_min_ + offset_; }
    auto no_solution() const { return old_max_ == 0; }
    auto _offset() const { return offset_ - old_min_; }
    auto  begin()       { return classes_.begin(); }
    auto  begin() const { return classes_.begin(); }
    auto  end  ()       { return classes_.end(); }
    auto  end  () const { return classes_.end(); }
    Stones index(EntryVector const& classes) const {
        return Stones{static_cast<Stones::value_type>(&classes - &classes_[0]) & (nr_classes()-1)};
    }
    auto filter(int x, int y) const { return filter_.at(x).at(y); }
    void filter(int x, int y, int filter) {
        if (filter_.at(x).at(y))
            throw std::logic_error("Filter already set");
        if (!filter)
            throw std::logic_error("Filter not being set");
        filter_[x][y] = filter;
        --filter_need_;
        if (COST) cost_propagate(x, y);
    }
    auto record_need() const { return filter_need_ - record_size(); }
    auto record_map(int x, int y) const { return record_map_.at(x).at(y); }
    void record_map(int x, int y, int record) { record_map_.at(x).at(y) = record; }
    auto record_map(Coordinate const& c) const {
        return record_map(c.x(), c.y());
    }
    void record_map(Coordinate const& c, int record) {
        record_map(c.x(), c.y(), record);
    }
    void record(int x, int y);
    uint record_last_column(int index, int* y0);
    void record_sort();
    void record_by_cost();
    void record_flush(Entry const& entry);
    void record_flush() { record_flush(max_entry_); }
    auto record_size() const -> size_t { return record_.size(); }
    auto const& records() const { return record_; }
    double cost(int pos);
    void cost(int pos, double cost);

    std::string to_string(Stones stones) const {
        return stones.to_string(height());
    }
    char to_string(char* result, Column const& column);
    std::string to_string(Column const& column);
    char column_string(char* result, CompressedColumn const& compressed, Stones from);
    std::string column_string(CompressedColumn const& compressed, Stones from);

    void new_round() HOT;
    int run_round(int x, int y) HOT;
    void call_signature(ThreadData& thread_data) HOT;
    void call_down(int pos, ThreadData& thread_data) HOT;
    void call_up(int pos, ThreadData& thread_data) HOT;
    void call_sym_final(int pos, ThreadData& thread_data) HOT;
    void call_asym_final(int pos, ThreadData& thread_data) HOT;

    void inject(int direction, Args args, ThreadData& thread_data, Stones stones) HOT;
    void process(int direction, Args const args, ThreadData& thread_data) HOT;
    void process_down(Args const args, ThreadData& thread_data) HOT;
    void process_up(Args const args, ThreadData& thread_data) HOT;
    void process_final(Args const args, ThreadData& thread_data) HOT;
    void process_asym(int direction, Args const args, ThreadData& thread_data) HOT;

    void map_load_factor     (float factor) {
        map_load_multiplier_ = 1. / factor;
    }
    void topology_load_factor(float factor) {
        topology_load_multiplier_ = 1. / factor;
    }
    // Number of bits raw_class_bits() uses for one entry:
    // the column followed by the liberties relative to the maximum
    int raw_entry_bits() const {
        return height() * BITS_PER_VERTEX + LIBERTY_BITS;
    }
    void raw_class_bits(char *ptr, Stones stones) const COLD;

  private:
    void _call_asym(int direction, int pos, ThreadData& thread_data) HOT;

    // Do bump. Before column is in "from"
    // left_black indicates current pos starts out as a stone
    void _process(bool inject, int direction, Args const args,
                  Stones from, bool left_black, ThreadData& thread_data) HOT;
    void reserve_thread_maps(size_t max);
    void map_reserve(EntrySet* set, EntrySet::size_type size) {
        set->reserve(size, map_load_multiplier_);
        if (UNLIKELY(set->used() > max_map_))
            fatal("map overflow used " + std::to_string(set->used()) + " > max_map " + std::to_string(max_map_));
    }
    void topology_reserve(EntrySet& set, EntrySet::size_type size) {
        set.reserve(size, topology_load_multiplier_);
        if (UNLIKELY(set.used() > max_topology_)) fatal("topology overflow");
    }
    // Empty the corresponding Entry vector and release unneeded memory
    void entry_clear(Stones stones) HOT {
        entry_clear(class_entries(stones));
    }
    static void entry_clear(EntryVector& entries) HOT {
        entries.clear();
        entries.reserve(0);
        entries.shrink_to_fit();
    }
    static auto all_topology_masks(Stones::value_type nr_classes) -> std::vector<CompressedColumn::Mask>;
    static auto all_reverse_bits(Stones::value_type nr_classes, int height) -> std::vector<Stones>;

    void entry_transfer(ThreadData& thread_data, EntrySet* map,
                        Stones stones, uint pos,
                        Stones::value_type pos_isolated,
                        Stones::value_type rpos_isolated) HOT;
    void cost_propagate(int x, int y) { cost_propagate(x * height() + y); }
    void cost_propagate(int pos);

    static uint8_t const bit_reverse_table_[256];
    static uint const start_table_[STATES];
    static Liberties const MAX_LIBERTIES = -1;
    static double const cost_divider;
    static double const cost_multiplier;

    // Stuff shared among threads
    int const height_ CACHE_ALIGNED;
    // Number possible stone configurations (1 << height_)
    Stones::value_type const nr_classes_;
    // classes_ represents all possible stone configurations on a column
    // It will have size nr_classes_+1 because we will keep the injection
    // parent in classes_[nr_classes_]
    std::vector<EntryVector> classes_;
    // Array of indices that need to be processed by the worker threads
    Stones* indices_ = nullptr;
    EntryVector entry00_;

    // Stuff not accessed from within a thread or constant during a thread
    Threads threads_;
    std::vector<std::vector<int>> filter_;
    std::vector<std::vector<int>> record_map_;
    std::vector<CompressedColumn::Mask> const topology_masks_;
    // Helper array so we can look up a column reversal
    std::vector<Stones> const reverse_bits_;
    std::vector<double> cost_;
    std::vector<Coordinate> record_;
    std::vector<uint64_t> full_liberties_;
    // The full column, *every* stone is set and they are all connected
    // (all connected is indeed an extra connection because of bumps)
    Entry const full_column_;
    Entry max_entry_;
    // Stone distribution of max_entry_
    Stones max_stones_;
    // The maximum of max_classes of each thread. This is the highest actual
    // index seen in any thread and so a convenient upper bound when
    // looping over all indices
    Stones max_classes_;
    // Most liberties any full_column_ has had up to this point.
    // Only updated if full_column_ is actually realized (wasn't pruned)
    uint64_t current_full_liberties_;
    // Normally a column is also dropped if another column can do no worse than
    // it. This keeps the maximum, but not necessarily a group that satisfies
    // a given set of filters: the other column may only reach the maximum with
    // a group that does not satisfy them. If strict_ is 1 a column is only
    // dropped if another column does strictly better. That other column would
    // reach more than the maximum from any column of a maximum group, so no
    // such column is ever dropped. It is slower and uses more memory.
    uint strict_ = 0;
    // No column survived the last round
    bool no_entries_ = false;
    uint64_t old_min_;
    // Current Liberty renormalization. The *real* number of liberties of an
    // entry is entry->liberties() + offset_
    // Since we always make sure entry->liberties() >=1 and start with
    // empty->liberties == 1 this value starts off as -1 and so must be signed.
    // offset_ is needed since entry->liberties is only LIBERTY_BITS wide so
    // that would overflow on bigger boards. But by that time even the worst
    // column has quite a few liberties so we can subtract that (and increase
    // offset_ by the same amount) and so keep the maximum under control
    int offset_;
    // At the end of a round the "new" values are copied to the "old" values
    // and the "new" values get reinitialized. So between rounds the interesting
    // values are in fact in the "old" variables
    uint old_raw_max_;		// Use to detect risk of Liberty overflow
    uint new_raw_max_;
    // Highest value raw_max_ ever reached (over all rounds). Used to debug how
    // close we ever came to overflowing LIBERTY_BITS. PS, we can't overflow
    // without noticing. The possibility of overflow is checked at the start of
    // each round and an exception is raised if overflow is at all possible)
    uint max_raw_max_;
    // max differs from raw_max in that it only considers columns with 1 or 0
    // chains, so it only runs over realized solutions
    uint old_max_;
    uint new_max_;
    // Used to renormalize the liberty counts so we don't overflow Liberty
    uint new_min_;
    // For how many positions we don't have a filter yet.
    // Once this reaches 0 the complete board is known
    uint filter_need_;
    // Board width we are working towards.
    // Only important for sizing history/filter
    int target_width_;
    float map_load_multiplier_;
    float topology_load_multiplier_;
    // Maximum size we will allow for the three "map" EntrySets in this round.
    // Is a power of 2
    size_t max_map_;
    // Maximum size we will allow for the "topology" EntrySet in this round.
    // Is a power of 2
    size_t max_topology_;

    // The "map" and topology EntrySets for all threads are carved out of
    // a global threads_arena_ area so we don't have to allocate and deallocate
    // all the time
    size_t threads_arena_map_ = 0;
    size_t threads_arena_topology_ = 0;
    size_t threads_arena_allocated_ = 0;
    Entry* threads_arena_ = nullptr;
    // Maximum index we ever *use* on indices0_ vector during the current round
    // This is for development, and makes sure counting sort remains efficient
    size_t max_size_;
    // Reversed is a threads shared non atomic variable unprotected by any lock
    // We only ever will *use* it if there is only one column in the current
    // EntrySets, in which case only one thread will have updated it
    // (in the other cases it has been updated all the time in a possibly
    //  unsafe manner but we will ignore the unsafe value)
    // Mutable since it's just a logging variable that does not change the
    // logical object state and I don't want to declare rcompress() to not
    // be a const method
    mutable bool reversed_;

    // These mutable vectors don't really belong in the object and could be
    // allocated on stack in case of need. However to avoid repeated mallocs
    // and frees we put them inside the object
    class Size {
      public:
        Stones stones;
        // size should in principle be a size_t, but the data is spread over the
        // classes_ vector and bucket size remains modest even for the largest
        // board size this program can hope to handle. Therefore an uint will
        // be OK.
        // (saves some memory and makes the program about 1% faster)
        uint size;
    };
    // We use sizes as a scratch array during counting sort
    Size* sizes_ = nullptr;
    // Height  1: max_size=     4
    // Height  2: max_size=     7
    // Height  3: max_size=     5
    // Height  4: max_size=     7
    // Height  5: max_size=     7
    // Height  6: max_size=    12
    // Height  7: max_size=    14
    // Height  8: max_size=    29
    // Height  9: max_size=    30
    // Height 10: max_size=    79
    // Height 11: max_size=    85
    // Height 12: max_size=   241
    // Height 13: max_size=   254
    // Height 14: max_size=   762
    // Height 15: max_size=   767
    // Height 16: max_size=  2435
    // Height 17: max_size=  2475
    // Height 18: max_size=  7933
    // Height 19: max_size=  8180
    // Height 20: max_size= 27109
    // Height 21: max_size= 27977
    // Height 22: max_size= 93268
    // Height 23: max_size= 94567
    // Helper vector used for counting sort.
    // All values are kept at 0 when not in use
    // (due to vector value initialization to 0 we don't need to do this
    //  ourselves on creation or resize)
    std::vector<Stones::value_type> indices0_;
};

/* ========================================================================= */

ALWAYS_INLINE
CountLiberties::Stones operator&(CountLiberties::Stones lhs, CountLiberties::Stones const& rhs) {
    return lhs &= rhs;
}

ALWAYS_INLINE
CountLiberties::Stones operator|(CountLiberties::Stones lhs, CountLiberties::Stones const& rhs) {
    return lhs |= rhs;
}

ALWAYS_INLINE
std::ostream& operator<<(std::ostream& os, CountLiberties::Stones const& stones) {
    os << stones.stones_;
    return os;
}

/* ========================================================================= */

ALWAYS_INLINE
CountLiberties::CompressedColumn::Mask operator&(CountLiberties::CompressedColumn::Mask lhs, CountLiberties::CompressedColumn::Mask const& rhs) {
    return lhs &= rhs;
}

template <class any>
ALWAYS_INLINE
CountLiberties::CompressedColumn::Mask operator<<(CountLiberties::CompressedColumn::Mask lhs, any const& rhs) {
    return lhs <<= rhs;
}

template <class any>
ALWAYS_INLINE
CountLiberties::CompressedColumn::Mask operator>>(CountLiberties::CompressedColumn::Mask lhs, any const& rhs) {
    return lhs >>= rhs;
}

ALWAYS_INLINE
auto CountLiberties::CompressedColumn::Mask::black_mask() const {
    return Mask{mask_ & FILL_MULTIPLIER * BLACK };
}
ALWAYS_INLINE
auto CountLiberties::CompressedColumn::Mask::black_up_mask() const {
    return Mask{mask_ & FILL_MULTIPLIER * BLACK_UP };
}
ALWAYS_INLINE
auto CountLiberties::CompressedColumn::Mask::black_down_mask() const {
    return Mask{mask_ & FILL_MULTIPLIER * BLACK_DOWN };
}
ALWAYS_INLINE
auto CountLiberties::CompressedColumn::Mask::black_up_down_mask() const {
    // return Mask{mask_ & FILL_MULTIPLIER * BLACK_UP_DOWN };
    // All bits will be 1, so just pass on value
    // Not *exactly* the same. This doesn't mask the history/liberty bits
    // but these should not matter in any valid use of the Mask type
    return *this;
}

/* ========================================================================= */

uint8_t const CountLiberties::bit_reverse_table_[256] =
{
#   define R2(n)     n,     n + 2*64,     n + 1*64,     n + 3*64
#   define R4(n) R2(n), R2(n + 2*16), R2(n + 1*16), R2(n + 3*16)
#   define R6(n) R4(n), R4(n + 2*4 ), R4(n + 1*4 ), R4(n + 3*4 )
    R6(0), R6(2), R6(1), R6(3)
};

// Count  BLACK,BLACK_UP (since that combination is also usable as <= BLACK_UP)
uint const CountLiberties::start_table_[STATES] =
{ 1, 1, 0, 0, 0, 0, 0, 0 };

double const CountLiberties::cost_divider = 2.;
double const CountLiberties::cost_multiplier = 1. / cost_divider;

/* ========================================================================= */

CountLiberties::ThreadData::ThreadData() :
    operation_{WAITING}
{
    work_init();
}

// Not inline. We absolutely do not care about ThreadData destructor speed
CountLiberties::ThreadData::~ThreadData() {
    work_finish();
}

/* ========================================================================= */

ALWAYS_INLINE
char CountLiberties::Column::to_string(char* result, uint height) const {
    char stack[EXPANDED_SIZE];
    char unused = 'A';
    int stack_top = -1;

    if (height > EXPANDED_SIZE)
        throw std::out_of_range("Column cannot be of that size");

    for (uint i = 0; i<height; ++i)
        switch(column_[i]) {
            case BLACK:
              result[i] = unused++;
              break;
            case BLACK_UP:
              if (stack_top < 0)
                  fatal("Invalid encoding value BLACK_UP in " + to_raw_string(height));
              result[i] = stack[stack_top--];
              break;
            case BLACK_DOWN:
              result[i] = stack[++stack_top] = unused++;
              break;
            case BLACK_UP_DOWN:
              if (stack_top < 0)
                  fatal("Invalid encoding value BLACK_UP_DOWN in " + to_raw_string(height));
              result[i] = stack[stack_top];
              break;
            case EMPTY:
              result[i] = '0';
              break;
            case LIBERTY:
              result[i] = '1';
              break;
            default:
              fatal("Invalid encoding value " + std::to_string(column_[i]) + " in " + to_raw_string(height));
        }
    if (UNLIKELY(stack_top != -1)) {
        std::stringstream ss;
        ss << "<";
        for (uint i = 0; i<height; ++i) ss << (uint) column_[i];
        ss << ">\n";

        fatal("Invalid encoded string " +
              to_raw_string(height) +
              " (unterminated chains)");
    }
    result[height] = 0;
    return unused;
}

std::string CountLiberties::Column::to_raw_string(uint height) const {
    std::stringstream ss;

    ss << "<";
    for (uint i = 0; i<height; ++i) ss << static_cast<uint>(column_[i]);
    ss << ">\n";
    return ss.str();
}

CountLiberties::Column::Column(char const* from, int height) {
    char unused = 'A';
    for (int i=0; i<height; ++i)
        switch(from[i]) {
            case '0':
              (*this)[i] = EMPTY;
              break;
            case '1':
              (*this)[i] = LIBERTY;
              break;
            default:
              if (from[i] < 'A' || from[i] > 'Z')
                  throw std::logic_error("Unknown character " + std::to_string(from[i]));
              State result = BLACK;
              if (from[i] > unused)
                  throw std::logic_error("Out of sequence character " + std::to_string(from[i]));

              if (from[i] == unused) ++unused;
              else result |= BLACK_UP;

              if (std::memchr(&from[i+1], from[i], height-1-i))
                  result |= BLACK_DOWN;

              (*this)[i] = result;
              break;
        }
}

/* ========================================================================= */

ALWAYS_INLINE
auto CountLiberties::CompressedColumn::any_empty(Mask topology_mask, CompressedColumn mask) const -> bool {
    topology_mask |= mask._column();
    auto value = (_column() & ~topology_mask.value()) >> Mask::shift64;
    return value != 0;
}

ALWAYS_INLINE
auto CountLiberties::CompressedColumn::nr_empty(Mask topology_mask, uint64_t mask) const -> uint {
    topology_mask |= mask;
   // Left are either EMPTY (11) or LIBERTY (00). So to count EMPTY we count
   // half the bits
#ifdef __POPCNT__
    auto value = (_column() & ~topology_mask.value()) >> Mask::shift64;
    return _mm_popcnt_u64(value) / 2;
#else  /* __POPCNT__ */
    auto value = _column() & ~topology_mask.value();
    value &= UINT64_C(0x5555555555555555) << Mask::shift64;
    // Special implementation of popcount32 for our use case
    uint32_t v = value + (value >> 32);
    v  = (v & 0x33333333) + ((v >> 2) & 0x33333333);
    v  = (v + (v >> 4)) & 0xF0F0F0F;
    return v * 0x1010101 >> 24;
#endif  /* __POPCNT__ */
}

// Remove the down pointer to the current group looking up
void CountLiberties::CompressedColumn::terminate_up(Mask down_mask, Topology value) {
    int depth = 0;
    // Shifted value so that a test against down_mask is really up_mask
    auto value2 = value << 1;
    while (true) {
        // Walk the mask up the board
        down_mask >>= BITS_PER_VERTEX;
        if (value & down_mask) {
            // BLACK_DOWN or BLACK_UP_DOWN
            if (depth <= 0) {
                // Found corresponding down pointing stone. Remove pointer
                value_ &= ~down_mask.value();
                return;
            }
            if (!(value2 & down_mask))
                // BLACK_DOWN, end of an in-between group
                --depth;
        } else if (value2 & down_mask)
            // BLACK_UP, start of an in-between group
            ++depth;
    }
}

// Remove the up pointer to the current group looking down
void CountLiberties::CompressedColumn::terminate_down(Mask up_mask, Topology value) {
    int depth = 0;
    // Shifted value so that a test against up_mask is really down_mask
    auto value2 = value >> 1;
    while (true) {
        // Walk the mask down the board
        up_mask <<= BITS_PER_VERTEX;
        if (value & up_mask) {
            // BLACK_UP or BLACK_UP_DOWN
            if (depth <= 0) {
                // Found corresponding up pointing stone. Remove pointer
                value_ &= ~up_mask.value();
                return;
            }
            if (!(value2 & up_mask))
                // BLACK_UP, end of an in-between group
                --depth;
        } else if (value2 & up_mask)
            // BLACK_DOWN, start of an in-between group
            ++depth;
    }
}

// Go to the top of the current group and make it point up
void CountLiberties::CompressedColumn::join_up(Mask stone_mask, Topology value) {
    int depth = 1;
    while (true) {
        stone_mask >>= BITS_PER_VERTEX;
        auto vertex = value & stone_mask;
        if (vertex.black_down_mask()) {
            if (!(vertex.black_up_mask())) {
                // BLACK_DOWN
                if (--depth == 0) {
                    // set to BLACK_UP_DOWN
                    value_ |= stone_mask.value();
                    return;
                }
            }
        } else if (vertex.black_up_mask())
            // BLACK_UP
            ++depth;
    }
}

// Go to the bottom of the current group and make it point down
void CountLiberties::CompressedColumn::join_down(Mask stone_mask, Topology value) {
    int depth = 1;
    while (true) {
        stone_mask <<= BITS_PER_VERTEX;
        auto vertex = value & stone_mask;
        if (vertex.black_up_mask()) {
            // BLACK_UP or BLACK_UP_DOWN
            if (!(vertex.black_down_mask())) {
                // BLACK_UP
                if (--depth == 0) {
                    // set to BLACK_UP_DOWN
                    value_ |= stone_mask.value();
                    return;
                }
            }
        } else if (vertex.black_down_mask())
            // BLACK_DOWN
            ++depth;
    }
}

// Return true if and only if Column contains more than 1 chain
// mask is a topology_mask indicating which vertices are stones
inline bool CountLiberties::CompressedColumn::multichain(Mask topology_mask) const {
    // ~ column changes BLACK and BLACK_UP to 11 and 10 respectively
    // & 0xAAAAAAAAAAAAAAAA changes them both to 10 (and other blacks are 00)
    // & Mask::column_mask64 gets rid of history and liberties
    // & topology_mask gets rid of EMPTY/LIBERTY
    uint64_t bits = (~_column() & (UINT64_C(0xAAAAAAAAAAAAAAAA) & Mask::column_mask64) & topology_mask.value());
    // bits now contains as many 1 bits as there are chains
    // reverse power of 2 check (0 is considered a power of 2 which is wanted)
    return (bits & (bits - 1)) != 0;
}

std::string CountLiberties::CompressedColumn::raw_column_string() const {
    std::stringstream ss;

    ss << "{";
    auto value = column();
    for (size_t i = 0; i<length(); ++i) {
        if (i) ss << " ";
        for (int j=0; j < 4; ++j) {
            if (j) ss << ":";
            ss << (value & STONE_MASK);
            value >>= BITS_PER_VERTEX;
        }
    }
    ss << "}";
    return ss.str();
}

ALWAYS_INLINE
bool equal(CountLiberties::CompressedColumn const& lhs, CountLiberties::CompressedColumn const& rhs) {
    return lhs.column() == rhs.column();
}

ALWAYS_INLINE
bool _equal(CountLiberties::CompressedColumn const& lhs, CountLiberties::CompressedColumn const& rhs) {
    return lhs._column() == rhs._column();
}

ALWAYS_INLINE
bool less(CountLiberties::CompressedColumn const& lhs, CountLiberties::CompressedColumn const& rhs) {
    return lhs.column() < rhs.column();
}

ALWAYS_INLINE
bool _less(CountLiberties::CompressedColumn const& lhs, CountLiberties::CompressedColumn const& rhs) {
    return lhs._column() < rhs._column();
}

/* ========================================================================= */
std::string CountLiberties::Entry::history_bitstring() const {
    std::stringstream ss;
    for (int i=0; i<HISTORY_BITS; ++i) {
        if (i && i%8==0) ss << " ";
        ss << (history(i) ? 1 : 0);
    }
    return ss.str();
}

/* ========================================================================= */

CountLiberties::Threads::Threads(uint nr_threads, bool save_thread) :
    operation_{WAITING},
    save_thread_{save_thread ? 1U : 0U},
    has_eptr_{false}
{
    if (!atop_.is_lock_free())
        throw std::logic_error("std::atomic_int is not lockfree");
    if (nr_threads < 1)
        throw std::out_of_range("Need at least 1 thread");
    if (nr_threads > MAX_THREADS)
        throw std::out_of_range("Cannot use more than " + std::to_string(MAX_THREADS) + " threads");

    threads_data_.resize(nr_threads);

#ifdef CONDITION_VARIABLE
    left_waiting_ = 1;
#else  /* CONDITION_VARIABLE */
    left_mutex_.lock();
#endif  /* CONDITION_VARIABLE */
}

CountLiberties::Threads::~Threads() {
    if (threads_.size()) stop_threads();
#ifndef CONDITION_VARIABLE
    left_mutex_.unlock();
#endif  /* CONDITION_VARIABLE */
}

void CountLiberties::Threads::stop_threads() {
    operation_ = FINISH;
    work_prepare();
    threads_left_ = threads_.size();
    for (uint t = save_thread_; t < nr_threads(); ++t)
        work_start(threads_data_[t]);
    // Without a saved thread the last thread to finish signals this
    if (!save_thread_) work_done_wait();
    for (auto& thread: threads_)
        thread.join();
}

void CountLiberties::Threads::catch_exception() {
    std::cout << "Caught exception\n";
    std::unique_lock<std::mutex> lock(eptr_mutex_);
    eptr_ = std::current_exception();
    has_eptr_ = true;
}

ALWAYS_INLINE
void CountLiberties::Threads::_do_work(CountLiberties* count_liberties,
                                       ThreadData& thread_data) {
    switch(thread_data.operation_) {
        case CALL_DOWN:
          count_liberties->call_down(pos_, thread_data);
          break;
        case CALL_UP:
          count_liberties->call_up(pos_, thread_data);
          break;
        case CALL_ASYM_FINAL:
          count_liberties->call_asym_final(pos_, thread_data);
          break;
        case CALL_SYM_FINAL:
          count_liberties->call_sym_final(pos_, thread_data);
          break;
        case SIGNATURE:
          count_liberties->call_signature(thread_data);
          break;
        case FINISH:
          throw finish_exception();
          break;
        default:
          fatal("Unknown operation " + std::to_string(operation_));
    }
    if (DEBUG_THREAD)
        std::cout <<
            "Thread " << &thread_data - &threads_data_[0] <<
            " Job finished\n";
    work_done(&thread_data);
}

ALWAYS_INLINE
void CountLiberties::Threads::do_work(CountLiberties* count_liberties,
                                       ThreadData& thread_data) {
    thread_data.operation_ = operation_;
    try {
        _do_work(count_liberties, thread_data);
        return;
    } catch(...) {
        catch_exception();
    }
    work_done(&thread_data);
}

void CountLiberties::Threads::thread_loop(CountLiberties* count_liberties, ThreadData* thread_data) {
    bool busy = true;

    if (DEBUG_THREAD)
        std::cout <<
            "Thread " << thread_data - &threads_data_[0] <<
            " start" << std::endl;

    while (busy) {
        try {
            while (true) {
                if (DEBUG_THREAD)
                    std::cout <<
                        "Thread " << thread_data - &threads_data_[0] <<
                        " goes into wait" << std::endl;
                work_wait(thread_data);
                if (DEBUG_THREAD)
                    std::cout <<
                        "Thread " << thread_data - &threads_data_[0] <<
                        " Wake " << thread_data->operation_ << "\n";
                _do_work(count_liberties, *thread_data);
            }
        } catch(finish_exception &e) {
            busy = false;
        } catch(...) {
            catch_exception();
        }
        if (DEBUG_THREAD)
            std::cout <<
                "Thread " << thread_data - &threads_data_[0] <<
                " Job finished\n";
        work_done(thread_data);
    }
}

inline void CountLiberties::Threads::start(CountLiberties* count_liberties) {
    for (uint t = save_thread_; t < nr_threads(); ++t)
        threads_.emplace_back(&CountLiberties::Threads::thread_loop, this, count_liberties, &threads_data_[t]);
    if (DEBUG_THREAD)
        std::cout << "Started\n";
}

/* ========================================================================= */

void CountLiberties::target_width(int target_width) {
    if (target_width <= 0)
        throw std::logic_error("target_width must be positive");
    // It's actually ok to have a target_width > height(), we just don't
    // use that functionality currently so trying it indicates a bug
    if (target_width > height())
        throw std::logic_error("target_width must not be above height (optional constraint)");

    target_width_ = target_width;

    if (COST) {
        int pos = target_width * height();
        cost_.resize(pos + height());
        for (int i=0; i < height(); ++i)
            cost_[pos+i] = 0.;
    }

    filter_.resize(target_width);
    for (auto& row: filter_)
        row.resize(height());

    record_map_.resize(target_width);
    for (auto& row: record_map_)
        row.resize(height());

    clear_filter();
}

void CountLiberties::record(int x, int y) {
    if (record_map(x, y) >= 0)
        throw std::logic_error("Duplicate record attempt");
    if (record_.size() >= HISTORY_BITS)
        throw std::logic_error("Record overflows HISTORY_BITS");
    if (record_.size() >= filter_need_)
        throw std::logic_error("Record overflows filter need");
    record_map(x, y, record_.size());
    record_.emplace_back(Coordinate{x, y});
}

uint CountLiberties::record_last_column(int index, int* y0) {
    int x   = target_width() - 1;
    int top = height()-1;
    uint hits = 0;
    for (int  low = 0, high = top;
         low <= high;
         ++low, --high) {
        int bit = index >> low & 1;
        int y = 2*low;
        if (bit == (index >> high & 1)) {
            if (!filter_[x][y]) {
                filter_[x][y] = bit ? 1 : -1;
                y0[hits++] = y;
                if (COST) cost_propagate(x, y);
            }
            if (low != high && !filter_[x][y+1]) {
                filter_[x][y+1] = bit ? 1 : -1;
                y0[hits++] = y+1;
                if (COST) cost_propagate(x, y+1);
            }
        } else if (!filter_[x][y] && filter_[x][y+1]) {
            // This currently never triggers due to our order
            filter_[x][y] = -filter_[x][y+1];
            y0[hits++] = y;
            if (COST) cost_propagate(x, y);
        } else if (filter_[x][y] && !filter_[x][y+1]) {
            // This very rarely triggers
            filter_[x][y+1] = -filter_[x][y];
            y0[hits++] = y+1;
            if (COST) cost_propagate(x, y+1);
        }
    }
    filter_need_ -= hits;
    return hits;
}

void CountLiberties::record_by_cost() {
    if (!COST) throw std::logic_error("Cost not implemented");

    while (record_size() < HISTORY_BITS && record_need()) {
        double sum = 0.;
        double max = -1.;
        int head = target_width() * height();
        int tail = head + height();
        int max_x0{0}, max_y0{0};
        for (int x0 = target_width()-1; x0 >= 0 ; --x0) {
            for (int y0 = height()-1; y0 >= 0; --y0) {
                --head;
                --tail;
                sum += cost_[head];
                sum -= cost_[tail];
                if (sum > max && record_map_[x0][y0] < 0 && !filter_[x0][y0]) {
                    max = sum;
                    max_x0  = x0;
                    max_y0  = y0;
                }
            }
        }
        if (max < 0.) fatal("No max");
        // print "Add record [$max_x0, $max_y0] at $max_pos [@nr_entries_guess]\n";
        record(max_x0, max_y0);
        cost_propagate(max_x0, max_y0);
    }
}

void CountLiberties::record_sort() {
    std::sort(record_.begin(), record_.end());
    int pos = 0;
    for (Coordinate const&c: record_) {
        record_map(c, pos);
        ++pos;
    }
}

void CountLiberties::record_flush(Entry const& entry) {
    int pos = 0;
    for (Coordinate const&c: record_) {
        record_map(c, -1);
        filter(c.x(), c.y(), entry.history(pos) ? 1 : -1);
        ++pos;
    }
    record_.clear();
}

double CountLiberties::cost(int pos) {
    if (!COST)
        throw std::logic_error("Cost not implemented");
    if (pos < 0)
        throw std::logic_error("cost index must not be negative");
    if (pos >= target_width() * height())
        throw std::logic_error("cost index too high");
    return cost_[pos];
}

void CountLiberties::cost(int pos, double cost) {
    if (!COST)
        throw std::logic_error("Cost not implemented");
    if (pos < 0)
        throw std::logic_error("cost index must not be negative");
    if (pos >= target_width() * height())
        throw std::logic_error("cost index too high");
    cost_[pos] = cost;
}

void CountLiberties::cost_propagate(int pos) {
    if (!COST) throw std::logic_error("Cost not implemented");

    for (int i = 0; i < height(); ++i)
        cost_[pos+i] *= cost_multiplier;
}

ALWAYS_INLINE
void CountLiberties::expand(Column& column,
                            CompressedColumn const& compressed,
                            Stones from) const {
    compressed.expand(column, from, height());
}

// Recover a full column from a compressed column and a mask "from"
// "from" must have a 1 in each position that has a stone
// Height indicates how many fields we have to fill in
ALWAYS_INLINE
void CountLiberties::CompressedColumn::expand(Column& expanded,
                                              Stones from, int height) const {
    auto from_mask = ~from.index() << 2;
    auto value = column();
    for (int i = 0; i < height; ++i) {
        expanded[i] = (from_mask & 0x4) | (value & STONE_MASK);
        from_mask >>= 1;
        value >>= BITS_PER_VERTEX;
    }
}

// This is basically a bitwise reverse and compare of the result
// Caller already made sure that rindex <= index
void CountLiberties::sym_compress(CompressedColumn& compressed, Stones stones, Stones rstones) const {
    int64_t value  = compressed.column();
    int64_t rvalue = 0;
    int compressed_height = (height()+(VERTICES_PER_BYTE-1))/VERTICES_PER_BYTE;
    for (int i=0; i < compressed_height; ++i) {
        rvalue = rvalue << 8 | bit_reverse_table_[value & 0xff];
        value >>= 8;
    }
    rvalue >>= (-height() & (VERTICES_PER_BYTE-1)) * BITS_PER_VERTEX;
    if (stones == rstones) {
        value = compressed.column();
        if (value <= rvalue) return;
    }
    compressed.column(rvalue);
    reversed_ = true;
}

ALWAYS_INLINE
void CountLiberties::insert(ThreadData& thread_data, EntrySet* map, Entry const entry) {
    // std::cout << "         Insert count " << (uint) entry.liberties() << "\n";
    // std::cout << "         Out: " << column_string(entry, index) << " -> " << (uint) entry.liberties() << "\n";

    Entry* result;
    if (map->insert(entry, result)) {
        // Already existed
        // std::cout << "           Already exists with count " << (uint) result->liberties() << "\n";
        if (entry.liberties() > result->liberties())
          *result = entry;
    }
}

void CountLiberties::call_signature(ThreadData& thread_data) {
    auto* indices = &indices_[0];
    uint64_t signature = 0;
    while (true) {
        int i = threads_.get_work();
        if (i < 0) break;
        auto stones = indices[i];
        // std::cout << "  select " << index << "\n";

        for (auto const& entry : class_entries(stones))
            signature += entry.signature(old_max_, stones);
    }
    thread_data.result = signature;
}

auto CountLiberties::signature() -> uint64_t {
    threads_.signature();

    auto* indices0 = &indices0_[0];

    size_t max = 0;
    auto* sizes = &sizes_[0];
    for (auto i = CountLiberties::no_stones(); i <= max_classes_; ++i) {
        auto size = nr_entries(i);
        if (size > 0) {
            sizes->stones = i;
            sizes->size   = size;
            ++sizes;
            if (size > max) {
                max = size;
                if (max >= indices0_.size()) {
                    indices0_.resize(2*max);
                    indices0 = &indices0_[0];
                }
            }
            ++indices0[size];
        }
    }

    uint64_t signature = 0;

    if (max) {
        // Process counting results to get a sorted list
        ++max;
        if (max > max_size_) max_size_ = max;
        // std::cout << "ttop=" << ttop << ", max=" << max << "\n";
        Stones::value_type accu = 0;
        for (uint i=0; i < max; ++i) {
            auto tmp = indices0[i];
            indices0[i] = accu;
            accu += tmp;
        }
        auto* indices  = &indices_[0];
        for (auto s = &sizes_[0]; s < sizes; ++s)
            indices[indices0[s->size]++] = s->stones;
        // Restore indices0 to be completely 0
        std::memset(indices0, 0, max*sizeof(indices0[0]));

        // At this point array indices is filled with non empty indices
        // sorted by count (highest last, so will be processed first)

        auto ttop = accu;
        if (0) {
            std::cout << "Signature=" << ttop << "non zero buckets\n";
            for (Stones::value_type i=0; i<ttop; ++i) {
                std::cout << "    index " << indices[i] << ": size " << nr_entries(indices[i]) << "\n";
            }
        }

        // With less work units than threads only some threads get started.
        // The others did not set their result, so don't look at it
        uint threads = threads_.execute(this, ttop);
        for (uint t=0; t<threads; ++t)
            signature += threads_[t].result;
    }
    // std::cout << "-> Sig " << signature << "\n";
    return signature;
}

// Takes the filled Entryset "map" (result of bump movement), converts it
// to an EntryVector and stores it in the proper class slot. "map" gets cleared.
// The caller is responsible to make sure that the class slots are not currently
// in use (typically because it already has been processed into an EntrySet)
// The caller also makes sure that the processing happens in equal input and
// output sets of EntryVectors which essentially causes the input EntryVectors
// to be released since they will get replaced by the new ones
// It also does some pruning while doing all this.
// pos_isolated should be set to true if there is no stone on pos and also
// no stone next to pos. Since we are moving the bump this typically means
// only the direction the bump came from should be checked since the other side
// is outside the column
// rpos_isolated is the same for the mirrored position
// The *isolated parameters should only be non zero if no stone was placed
// If the result was guaranteed not mirrored only pos_isolated should be set
// If the result was guaranteed mirrored only rpos_isolated should be set
// (the bump at the other side has already been handled in the previous round)
// However if the result could have been mirrored or not we must handle both
// bumps which fortunately must be at opposite sides (bits and rbits)
// so in that case BOTH pos_isolated and rpos_isolated should be set
// (it is always safe to set both to 0, but then their pruning won't be done)
void CountLiberties::entry_transfer(ThreadData& thread_data,
                                    EntrySet* map, Stones stones, uint pos,
                                    Stones::value_type  pos_isolated,
                                    Stones::value_type rpos_isolated) {
    if (DEBUG_STORE)
        std::cout << "   Write entryset " << stones << "\n";
    auto& entries = class_entries(stones);
    if (map->empty()) {
        entry_clear(entries);
        if (DEBUG_STORE)
            std::cout << "   Close entryset " << stones << "\n";
        return;
    }

    auto& topology_set = thread_data.topology_set;
    auto topology_mask = topology_masks_[stones.index()];

    entries.clear();
    entries.reserve(map->size());
    topology_reserve(topology_set, map->size());
    auto   up_mask = CompressedColumn::Mask::stone_mask(pos);
    auto down_mask = CompressedColumn::Mask::stone_mask(height() - 1 - pos);
    // std::cout << "map size=" << map->size() << "\n";
#ifndef NDEBUG
    // Getting the pos_isolated arguments right is a bit tricky
    // This code does *some* sanity checking
    if (pos_isolated) {
        if (pos < height() - 1 - pos) {
            if (!stones.nostone_up(one_stone(pos))) {
                std::cerr << "Stones " << to_string(stones) << ",pos=" << pos << "\n";
                fatal("pos isolated with stone up");
            }
        }
        if (pos > height() - 1 - pos) {
            if (!stones.nostone_down(one_stone(pos))) {
                std::cerr << "Stones " << to_string(stones) << ",pos=" << pos << "\n";
                fatal("pos isolated with stone down");
            }
        }
    }
    if (rpos_isolated) {
        if (pos < height() - 1 - pos) {
            if (!stones.nostone_down(one_stone(height() - 1 - pos))) {
                std::cerr << "Stones " << to_string(stones) << ",pos=" << pos << "\n";
                fatal("rpos_isolated with stone up");
            }
        }
        if (pos > height() - 1 - pos) {
            if (!stones.nostone_up(one_stone(height() - 1 - pos))) {
                std::cerr << "Stones " << to_string(stones) << ",pos=" << pos << "\n";
                fatal("rpos_isolated with stone down");
            }
        }
    }
#endif // NDEBUG

    // Maximum over all indices
    uint64_t full_liberties = current_full_liberties_;
    // std::cout << "Full: raw liberties=" << full_liberties << " (libs=" << full_liberties+offset_ << ")\n";
    for (auto const entry: *map) {
        uint64_t liberties = entry.liberties();

        if (liberties <= full_liberties) {
            // A continuation could convert each EMPTY to LIBERTY
            // So the sum is the best we can ever expect from this column
            // And any continuation is also a valid continuation from the full
            // column. So if we can't beat it we can prune
            auto libs = liberties + entry.nr_empty(topology_mask);
            // std::cout << "Entry " << column_string(entry, stones) << " raw liberties " << liberties << ", libs=" << libs << "\n";
            if (libs < full_liberties) continue;
            // Of course take care not to prune the full column itself,
            // that would be pruning against ourselves
            if (libs == full_liberties && !strict_ &&
                !equal(entry, full_column_))
                continue;
        }

        if (pos_isolated) {
            // isolated means it has no stone and not a forced LIBERTY
            // So check if pos is EMPTY or LIBERTY
            if (entry.test_vertex(up_mask)) {
                // EMPTY
                Entry probe{entry};
                probe.set_liberty(up_mask);	// Set LIBERTY
                auto found = map->find(probe);
                if (found)
                    // If we already have an entry with a LIBERTY instead of
                    // EMPTY and for the rest exactly the same then we can gain
                    // one more liberty in the continuation. If that still
                    // doesn't beat what we already have it won't be a win
                    if (liberties + strict_ < found->liberties()) {
                        // std::cout << "up 1 " << column_string(entry, stones) << " raw libs=" << liberties << " pruned by " << column_string(*found, stones) << " raw libs=" << found->liberties() << std::endl;
                        continue;
                    }
            } else {
                // LIBERTY
                Entry probe{entry};
                probe.set_empty(up_mask);	// Set EMPTY
                auto found = map->find(probe);
                if (found)
                    // If we already have an entry with an EMPTY
                    // instead of a LIBERTY then we'd better be already beating
                    // it because the existing one could still gain 1 liberty
                    // and still be no worse
                    if (liberties + strict_ <= found->liberties()) {
                        // std::cout << "up 2 " << column_string(entry, stones) << " raw libs=" << liberties << " pruned by " << column_string(*found, stones) << " raw libs=" << found->liberties() << std::endl;
                        continue;
                    }
            }
        }
        // Same comments as for pos_isolated apply, only now on rpos
        if (rpos_isolated) {
            if (entry.test_vertex(down_mask)) {
                // EMPTY
                Entry probe{entry};
                probe.set_liberty(down_mask);	// Set LIBERTY
                auto found = map->find(probe);
                if (found)
                    if (liberties + strict_ < found->liberties()) {
                        // std::cout << "down 1 " << column_string(entry, stones) << " raw libs=" << liberties << " pruned by " << column_string(*found, stones) << " raw libs=" << found->liberties() << std::endl;
                        continue;
                    }
            } else {
                // LIBERTY
                Entry probe{entry};
                probe.set_empty(down_mask);	// Set EMPTY
                auto found = map->find(probe);
                if (found)
                    if (liberties + strict_ <= found->liberties()) {
                        // std::cout << "down 2 " << column_string(entry, stones) << " raw libs=" << liberties << " pruned by " << column_string(*found, stones) << " raw libs=" << found->liberties() << std::endl;
                        continue;
                    }
            }
        }

        //if (0)
        //    std::cout <<
        //        "I Entry: "     << column_string(entry,    stones) <<
        //        ", Backbone: " << column_string(topology, stones) <<
        //        " (raw liberties=" << topology.liberties() << ")\n";
        Entry* result;

        // Try to find the "best" entry for each topology
        // Store/lookup just the topology part (how the stones are connected)
        if (topology_set.insert(entry, result, topology_mask)) {
            // If the current entry has more liberties just store that
            if (liberties > result->liberties())
                *result = entry;
            else if (liberties == result->liberties()) {
                // If equal in liberties we prefer the one with the most
                // potential (the most EMPTY since they could become LIBERTY)
                auto new_empty = entry.nr_empty(topology_mask);
                auto old_empty = result->nr_empty(topology_mask);
                if (new_empty > old_empty)
                    *result = entry;
                else if (new_empty == old_empty) {
                    // This shouldn't really matter too much. But we want:
                    // - more canonical result not depending on hash order
                    // - very slight reduction of the probability of a reverse
                    // - possible better bit sharing with smaller boards
                    if (_less(entry, *result))
                        *result = entry;
                }
            }
        }

        // The entry survived the first round of pruning. Push it on the vector
        entries.emplace_back(entry);
    }
    // std::cout << "topology size=" << topology_set.size() << "\n";

    // Fully connected column with these stones (the rest is LIBERTY, but that
    // doesn't matter since we will do a find() that ignores them)
    // Don't confuse this with full_column_, that one has no empty at all
    Entry full = Entry::full(topology_mask);
    auto found_full = topology_set.find(full, topology_mask);
    full_liberties = 0;
    if (found_full) {
        full = *found_full;
        // full_liberties > 0
        // (since we always make sure liberties() > 0 for every entry)
        full_liberties = full.liberties();
    }

    // We are going to prune the Entry vector
    // nr_entries will point to the first empty slot
    size_t nr_entries = 0;

    // The program logic ensures that entries is already cleared and shrunk
    uint64_t new_min = thread_data.new_min;
    uint64_t new_max = thread_data.new_max;
    if (topology_set.size() == entries.size()) {
        // If the sizes are equal no topology pruning can happen since
        // every empty already has a different topology
        // But we can still do pruning based on Entry full
        for (auto const entry: entries) {
            // Every continuation of entry is also a valid continuation of full
            uint64_t liberties = entry.liberties();

            if (liberties <= full_liberties) {
                uint64_t nr_empty = entry.nr_empty(topology_mask, full);
                // Current entry can gain at most nr_empty more liberties
                // So if that doesn't beat full we can as well give up,
                // but DO avoid pruning full itself
                if (liberties + nr_empty + strict_ <= full_liberties &&
                    !equal(entry, full)) continue;
            }

            // Keep the raw minimum and maximum liberties updated
            if (liberties < new_min) new_min = liberties;
            // std::cout << "           New\n";
            // invariant: new_max <= raw_max
            if (liberties > new_max) {
                if (liberties > thread_data.raw_max)
                    thread_data.raw_max = liberties;
                // If we have 2 or more chains the new maximum doesn't count
                // since we can't be sure the chains will get connected
                // For example:
                // ****************
                // *              *
                // *XXXXXXXXXXXXXX*
                // *              *
                // *              *
                // *XXXXXXXXXXXXXX*
                // *              *
                // ****************
                // Any *real* solution must at the end collapse to 1 chain
                // or even disappear and become 0 chains
                // (A multichain can't disappear since _process checks for
                //  chain loss while there is still another one)
                if (!multichain(entry, topology_mask)) {
                    // If we get here there are NOT two or more different chains
                    // So no chains or 1 connected chain
                    new_max   = liberties;
                    thread_data.new_max    = new_max;
                    thread_data.max_entry  = entry;
                    thread_data.max_stones = stones;
                    if (DEBUG_FLOW) {
                        std::cout << "            New maximum " << liberties + offset_ << " for '" << column_string(entry, stones) << " (" << entry.history_bitstring() << ")\n";
                    }
                }
            }

            if (DEBUG_STORE)
                std::cout << "      Store " << column_string(entry, stones) <<
                    " " << entry.raw_column_string() << " (" <<
                    entry.history_bitstring() << ", raw libs=" <<
                    liberties << ")\n";
            entries[nr_entries++] = entry;
        }
    } else {
        for (auto const entry: entries) {
            uint64_t liberties = entry.liberties();
            //if (0)
            //    std::cout <<
            //        "O Entry: "     << column_string(entry,    stones) <<
            //        ", Backbone: " << column_string(topology, stones) <<
            //        " (raw liberties=" << topology.liberties() << ")\n";

            if (liberties <= full_liberties) {
                // Current entry can gain at most nr_empty more liberties
                // So if that doesn't beat full we can as well give up,
                // but DO avoid pruning full itself
                uint64_t nr_empty = entry.nr_empty(topology_mask, full);
                if (liberties + nr_empty + strict_ <= full_liberties &&
                    !equal(entry, full)) continue;
            }

            auto found = topology_set.find(entry, topology_mask);
            // Interesting. Doing this test makes the program marginally faster
            if (!found) fatal("Did not find entry topology");
            if (!equal(entry, *found)) {
                uint64_t max_liberties = found->liberties();
                uint64_t nr_empty = entry.nr_empty(topology_mask, *found);
                // std::cout << "nr_empty=" << nr_empty << "\n";
                if (liberties + nr_empty + strict_ <= max_liberties) continue;
            }

            if (liberties < new_min) new_min = liberties;
            // std::cout << "           New\n";
            if (liberties > new_max) {
                if (liberties > thread_data.raw_max)
                    thread_data.raw_max = liberties;
                if (!multichain(entry, topology_mask)) {
                    // If we get here there are NOT two or more different chains
                    // So no chains or 1 connected chain
                    new_max   = liberties;
                    thread_data.new_max    = new_max;
                    thread_data.max_entry  = entry;
                    thread_data.max_stones = stones;
                    if (DEBUG_FLOW) {
                        std::cout << "            New maximum " << liberties + offset_ << " for '" << column_string(entry, stones) << " (" << entry.history_bitstring() << ")\n";
                    }
                }
            }

            if (DEBUG_STORE)
                std::cout << "      Store " << column_string(entry, stones) <<
                    " " << entry.raw_column_string() << " (" <<
                    entry.history_bitstring() << ", raw libs=" <<
                    liberties << ")\n";
            entries[nr_entries++] = entry;
        }
    }
    entries.resize(nr_entries);
    entries.shrink_to_fit();
    thread_data.new_min = new_min;
    if (stones > thread_data.max_classes) thread_data.max_classes = stones;
    // std::cout << "entries size=" << entries.size() << "\n";

    map->clear();
    topology_set.clear();
    // This is a slight speedup. Possibly because it does not delay fixing
    // up the TERMINATOR position (it's still in cache now)
    topology_reserve(topology_set, 0);
    // Shrink since we probably pruned
    if (DEBUG_STORE)
        std::cout << "   Close entryset " << stones << "\n";
}

// inject() puts initial stones on an empty board. This is in principle needed
// since the program logic should distinguish between empty columns where a
// stone has never been placed and where it has. The program logic however does
// not distinguish these so it could be that we improperly prune an empty column
// that never had stones (if it ever had stones it will have more liberties so
// that one won't be pruned). To compensate for the possible loss of empty
// columns with no liberties this routine injects them back in.
// Running the program without this function and comparing the column checksums
// shows that the bad pruning never happens so this code is not actually needed.
// But I am unable to prove that this is so for column positions < 3. So I leave
// this method in. The slowdown this causes is extremely minor anyways
void CountLiberties::inject(int direction, Args args,
                            ThreadData& thread_data, Stones stones) {
    map_reserve(args.map1, 1 + nr_entries(stones));
    // We could optimize this.
    // If there already is an entry in classes_[stones] it will always prune the
    // entry created by inject EXCEPT on the second column along the sides
    // Since our caller however filters the left corners for height >= 3 even
    // this can only happen for height 1 and 2 boards. But there is at most 1
    // entry in classes_[stones] anyways and this code never even triggers after
    // column 2. There is no point in making the code more fragile for a speedup
    // that can hardly even be measured for any interesting board size
    Entry* result;
    // std::cout << "Inject in:\n";
    for (auto entry: class_entries(stones)) {
        // std::cout << " Entry " << column_string(entry, stones) << " raw libs=" << entry.liberties() << "\n";
        args.map1->insert(entry, result);
    }

    if      (direction < 0) _process(true, -1, args, no_stones(), false, thread_data);
    else if (direction > 0) _process(true,  1, args, no_stones(), false, thread_data);
    else                    _process(true,  0, args, no_stones(), false, thread_data);
    classes_[nr_classes()].clear();
    if (entry00_.size()) {
        for (auto const& entry: entry00_) {
            // At most one entry so don't move stuff out of the loop
            uint liberties = entry.liberties();
            // liberties will always be 1, but let's not depend on the program logic
            if (liberties < thread_data.new_min) thread_data.new_min = liberties;
            if (liberties > thread_data.new_max) {
                thread_data.new_max    = liberties;
                thread_data.max_entry  = entry;
                thread_data.max_stones = no_stones();
            }
        }
        classes_[nr_classes()].reserve(1);
        classes_[nr_classes()].swap(entry00_);
    }
    entry_transfer(thread_data, args.map1, stones, args.pos, false, false);
    //std::cout << "Inject out:\n";
    //for (auto entry: class_entries(stones))
    //    std::cout << " Entry " << column_string(entry, stones) << " raw libs=" << entry.liberties() << "\n";
    //std::cout << std::endl;
}

ALWAYS_INLINE
void CountLiberties::process(int direction, Args const args,
                             ThreadData& thread_data) {
    _process(false, direction, args, args.stones0, false, thread_data);
    _process(false, direction, args, args.stones1, true,  thread_data);
}

// Inline because it only has 1 call site
ALWAYS_INLINE
void CountLiberties::process_down(Args const args, ThreadData& thread_data) {
    process( 1, args, thread_data);
}

NOINLINE
void CountLiberties::process_up(Args const args, ThreadData& thread_data) {
    process(-1, args, thread_data);
}

NOINLINE
void CountLiberties::process_final(Args const args, ThreadData& thread_data) {
    process( 0, args, thread_data);
}

ALWAYS_INLINE
void CountLiberties::process_asym(int direction, Args const args, ThreadData& thread_data) {
    if (direction)
        process_up(args, thread_data);
    else
        process_final(args, thread_data);
}

// This is the core logic of the whole program.
// Add a bump in the given direction (0 combines two bumps to a flat column)
// Apply symmetry at the end (except when going down, direction > 0)
// left_black indicates that we start with a stone on pos
ALWAYS_INLINE
void CountLiberties::_process(bool inject, int direction, Args args,
                              Stones from, bool left_black,
                              ThreadData& thread_data) {
#ifdef __OPTIMIZE__
    // Make sure these tests get shortcircuited
    // (without optimization nothing gets inlined. That is slow but still works)
    if (!__builtin_constant_p(inject))
        fatal("inlining did not make inject a constant");
    if (!__builtin_constant_p(direction))
        fatal("inlining did not make direction a constant");
    if (!__builtin_constant_p(left_black))
        fatal("inlining did not make left_black a constant");
#endif /* __OPTIMIZE__ */

    // std::cout << "   From: " << from << "[[" << args.stones0 << ", " << args.stones1 << "], [" << args.rstones0 << ", " << args.rstones1 << "]] (final)\n";

    uint stone_shift = CompressedColumn::Mask::stone_shift(args.pos);

    uint up_black, down_black, up_or_down_black;
    CompressedColumn::Mask up_mask, down_mask;
    bool liberty_prune = false;
    // Short circuit the test. compiler dead code elimination will do it for us
    if (direction >= 0) {
        // Make sure that args.pos == 0 works and results in up_black == 0
        // Should really be based on from, but args.stones0 has the same bits
        // at position args.pos-1
        // up_black = from.up_stone(args.pos);
        up_black = args.stones0.up_stone(args.pos);

    	up_mask = up_black ?
            CompressedColumn::Mask::_stone_mask(stone_shift - BITS_PER_VERTEX, BLACK_DOWN) :
            args.pos ? CompressedColumn::Mask::_stone_mask(stone_shift - BITS_PER_VERTEX) : CompressedColumn::Mask::_stone_mask(0, 0);
        // auto const up_black_down	= up_mask & BLACK_DOWN_MASK;
        // Test should be against (from & 0x2), but args.stones0 has the same bit
        // Need height != 2 otherwise the reverses make both sides impossible
        if (PRUNE_SIDES && direction > 0 && args.pos == 0 && height() != 2) {
            // std::cout << "Hit up" << std::endl;
            liberty_prune = true;
            // Never put two consecutive stones directly below the top edge
            if (left_black) args.filter = -1;
        }
    }

    // Short circuit the test. compiler dead code elimination will do it for us
    if (direction <= 0) {
        // Should really be based on from, but args.stones0 has the same bits
        // at position args.pos+1
        // down_black = from.down_stone(args.pos);
        down_black = args.stones0.down_stone(args.pos);

        // We need to test args.pos. Normally you would think that if too big
        // the stone mask will shift out. However with the barrel shifter of
        // modern CPUs it will actually not shift at all
        down_mask	= down_black ?
            CompressedColumn::Mask::_stone_mask(stone_shift + BITS_PER_VERTEX, BLACK_UP) :
            args.pos < EXPANDED_SIZE-1 ?
                       CompressedColumn::Mask::_stone_mask(stone_shift + BITS_PER_VERTEX) : CompressedColumn::Mask::_stone_mask(0,0);
        // auto const down_black_up	= down_mask & BLACK_UP_MASK;
        // No need to check for height != 2 since that never has direction < 0
        if (PRUNE_SIDES && direction < 0 && args.pos == height()-1) {
            liberty_prune = true;
            // std::cout << "Hit down" << std::endl;
            // Never put two consecutive stones directly above the bottom edge
            if (left_black) args.filter = -1;
        }
    }

    // Short circuit the test. compiler dead code elimination will do it for us
    if (direction == 0) up_or_down_black = up_black | down_black;

    // Will we need to mirror after putting nothing ?
    bool sym0 = direction <= 0 && args.stones0 >= args.rstones0;
    // Will we need to mirror after putting a stone ?
    bool sym1 = direction <= 0 && args.stones1 >= args.rstones1;

    // Select current vertex
    auto const stone_mask	= CompressedColumn::Mask::_stone_mask(stone_shift);
    // Masks to check if the current stone connected up/down/up_down
    auto const black_up		= stone_mask.black_up_mask();
    auto const black_down	= stone_mask.black_down_mask();
    auto const black_up_down	= stone_mask; // stone_mask & BLACK_UP_DOWN_MASK

    // topology_mask should be based on from, but except at the current position
    // args.stones0 has the same bits and we will never look at the different bit
    // auto topology_mask	= topology_masks_[from.index()];
    auto topology_mask	= topology_masks_[args.stones0.index()];

    if (DEBUG_FETCH) std::cout << "   Read entryset " << from << "\n";

    // std::cout << "\tentries " << from << " size " << classes_[inject ? nr_classes() : from].size() << "\n";
    for (auto entry: classes_[inject ? nr_classes() : from.index()]) {
        if (DEBUG_FETCH) std::cout << "      Entry: " << entry.raw_column_string() << ", raw libs=" << static_cast<uint>(entry.liberties()) << "\n";
        entry.liberties_subtract(args.old_min);
        if (DEBUG_FLOW) {
            std::cout << "      " << (inject ? "Inject" : "In") << ": '" <<
                column_string(entry, from) << "' -> " <<
                entry.liberties(offset_) <<
                " dir " << direction << " (" <<
                entry.history_bitstring() << ")\n";
        }

        auto left = entry.get_vertex(stone_shift);
        // std::cout << "left=" << left << ", left_black = " << left_black << "\n";

        // Set empty
        if (args.filter <= 0) {
            // No filter or put nothing
            Entry result = entry;
            if (left_black) {
                if (left == BLACK) {
                    // We just lost a chain. In general we don't accept
                    // disconnection. Losing the last chain is ok however
                    // as long as we won't accept putting a new stone later
                    // (except if no stones at all have been added yet)
                    if (args.stones0) goto BLACK_STONE;
                } else if (left == BLACK_UP) {
                    result.terminate_up(black_down, result.test_vertex(topology_mask));
                } else if (left == BLACK_DOWN) {
                    result.terminate_down(black_up, result.test_vertex(topology_mask));
                }
                // BLACK_UP_DOWN stays connected so nothing to do

                result.set_liberty(stone_mask);	// sets LIBERTY
                result.liberties_add(1);
            } else if (direction >  0 ?   up_black :
                       direction <  0 ? down_black :
                       up_or_down_black) {
                result.set_liberty(stone_mask);	// sets LIBERTY
                result.liberties_add(1);
            } else {
                // left >= EMPTY, up >= EMPTY, down >= EMPTY
                result.set_empty(stone_mask);	// sets EMPTY
            }

            if (sym0) sym_compress(result, args.stones0, args.rstones0);
            // The history map is initialized with zeroes so record0 is a no op
            // result.record0(args.record);
            if (DEBUG_FLOW) {
                std::cout << "         Empty: '" <<
                    column_string(result, sym0 ? args.rstones0 : args.stones0) <<
                    "' -> " << result.liberties(offset_) << " (" <<
                    result.history_bitstring() << ") set=" << (sym0 ? args.rstones0 : args.stones0) << "\n";
            }
            if (inject) entry00_.emplace_back(result);
            else insert(thread_data, args.map0, result);
        }

      BLACK_STONE:
        // Set black

        // Avoid complete disconnect. Notice that we used to also test
         // for libs + offset_ here so we would keep empty columns where no
        // stone was ever placed. These however get added back by inject()
        if (inject || from) {
            if (args.filter < 0) continue;
            // No filter or put stone

            Entry& result = entry;

            // nogain checks for the following situation:
            // .L
            // LX
            // .L
            // Putting a stone on X never gains anything and may be a loss
            // nogain should be eliminated by the compiler unless direction == 0
            int nogain = 3;

            if (!left_black) {
                if (left != (LIBERTY & STONE_MASK)) {
                    // EMPTY which will become a LIBERTY when putting down black
                    result.set_black(stone_mask);
                    result.liberties_add(1);
                } else {
                    // LIBERTY
                    // direction and inject are compile time constants
                    // So use them to short circuit this
                    // Don't put a stone after a liberty at top or bottom
                    if (direction != 0 && liberty_prune) continue;
                    if (direction == 0 && !inject) --nogain;
                    // We don't need to set to BLACK since LIBERTY and BLACK
                    // use the same bits
                    // result.set_black(stone_mask);
                }
                left = BLACK;
            }

            if (direction >= 0) {
                // std::cout << "up=" << up << ", up_black = " << up_black << "\n";
                if (up_black) {
                    // There was a stone above. Join
                    auto up = entry.test_vertex(up_mask);
                    // Check if the stone above has a DOWN flag
                    if (up) {
                        if (left & BLACK_UP) {
                            // They were already connected, so we just created
                            // a loop. No new connection bits need to be set.
                        } else {
                            // This stone wasn't connected upward yet
                            // But now it will be and it inherits the down flag
                            // from the stone above
                            result.add_direction(black_up_down);
                            // If we already pointed down connect the whole
                            // group and make the lowest stone point down
                            if (left & BLACK_DOWN)
                                result.join_down(stone_mask, result.test_vertex(topology_mask));
                            left = BLACK_UP_DOWN;
                        }
                    } else {
                        // Stone above did not have a DOWN flag. So add it
                        // up |= BLACK_DOWN
                        result.add_direction(up_mask);
                        if (left & BLACK_UP) {
                            // If we already pointed up make the new group do so
                            result.join_up(stone_mask, result.test_vertex(topology_mask));
                        } else {
                            // Otherwise simply join to the stone above
                            left |= BLACK_UP;
                            result.add_direction(black_up);
                        }
                    }
                } else {
                    // There was no stone above, so EMPTY, LIBERTY or edge
                    // We made sure up_mask is 0 if pos is too small (edge)
                    auto up = entry.test_vertex(up_mask);
                    if (up) {
                        // EMPTY
                        // up = LIBERTY
                        result.set_liberty(up_mask);
                        result.liberties_add(1);
                    } else {
                        // LIBERTY
                        if (direction == 0 && !inject) --nogain;
                    }
                }
            }

            if (direction <= 0) {
                // std::cout << "down=" << down << ", down_black = " << down_black << "\n";
                if (down_black) {
                    // Join
                    auto down = entry.test_vertex(down_mask);
                    if (down) {
                        if (left & BLACK_DOWN) {
                            // They were already connected, so we just created
                            // a loop. No new connection bits need to be set.
                        } else {
                            result.add_direction(black_up_down);
                            if (left & BLACK_UP)
                                result.join_up(stone_mask, result.test_vertex(topology_mask));
                            // left = BLACK_UP_DOWN;
                        }
                    } else {
                        // down |= BLACK_UP
                        result.add_direction(down_mask);
                        if (left & BLACK_DOWN) {
                            result.join_down(stone_mask, result.test_vertex(topology_mask));
                        } else {
                            // left |= BLACK_DOWN;
                            result.add_direction(black_down);
                        }
                    }
                } else {
                    auto down = entry.test_vertex(down_mask);
                    if (down) {
                        // We made sure down is 0 if pos is too big
                        // down = LIBERTY
                        result.set_liberty(down_mask);
                        result.liberties_add(1);
                    } else {
                        // LIBERTY
                        if (direction == 0 && !inject) --nogain;
                    }
                }
            }

            if (direction == 0 && !inject && nogain == 0)
                continue;

            if (sym1) sym_compress(result, args.stones1, args.rstones1);

            result.record1(args.record);

            if (DEBUG_FLOW) {
                std::cout << "         Black: '" <<
                    column_string(result, sym1 ? args.rstones1 : args.stones1) <<
                    "' -> " << result.liberties(offset_) << " (" <<
                    result.history_bitstring() << ") set=" << (sym1 ? args.rstones1 : args.stones1) << "\n";
            }
            insert(thread_data, args.map1, result);
        }
    }
    // This would be the place to clear the entry vector
    // But we delay that to entry_transfer so the reuse there will be faster
    // if (!inject) entry_clear(from);
}

void CountLiberties::call_down(int pos, ThreadData& thread_data) {
    Stones bits  = one_stone(pos);

    auto map0 = &thread_data[0];
    auto map1 = &thread_data[1];

    Args args;
    args.map0    = map0;
    args.map1    = map1;
    args.filter  = thread_data.filter;
    args.record  = thread_data.record;
    args.old_min = old_min_;
    args.pos     = pos;
    args.stones0 = undef_stones();

    while (true) {
        int i = threads_.get_work();
        if (i < 0) break;
        Stones j = indices_[i];

        // std::cout << "call_down\n";
        args.stones0  = j;
        args.stones1  = j | bits;
        // We won't do a reverse, so it doesn't matter what we put in rstones
        // Just avoid uninitialized warnings
        args.rstones0 = j;
        args.rstones1 = j | bits;

        size_t grow = nr_entries(j) + nr_entries(j | bits);
        map_reserve(map0, grow);
        map_reserve(map1, grow);

        // Actually do the bump
        process_down(args, thread_data);

        // If a neighbour of the given position is a guaranteed LIBERTY
        // Consider only the up direction since the bump is not down yet
        // No mirroring so only pos_isolated is set
        auto pos_isolated = j.nostone_up(bits);
        entry_transfer(thread_data, map0, j,        pos, pos_isolated, false);
        entry_transfer(thread_data, map1, j | bits, pos, false,        false);
    }
    // args.stones0 == no_stones means the last j we processed was j=no_stones
    if (args.stones0 == no_stones() && classes_[nr_classes()].size())
        inject(1, args, thread_data, bits);
    // std::cout << "end" << std::endl;
}

void CountLiberties::call_sym_final(int pos, ThreadData& thread_data) {
    Stones bits = one_stone(pos);

    auto map0 = &thread_data[0];
    auto map1 = &thread_data[1];

    Args args;
    args.map0    = map0;
    args.map1    = map1;
    args.filter  = thread_data.filter;
    args.record  = thread_data.record;
    args.old_min = old_min_;
    args.pos     = pos;
    args.stones0 = undef_stones();

    while (true) {
        int i = threads_.get_work();
        if (i < 0) break;
        Stones j  = indices_[i];
        Stones rj = reverse_bits_[j.index()];

        // std::cout << "call_sym_final\n";
        assert(j <= rj);
        // Normally we would need to distinguish between j == rj or not
        // in the j != rj case we would have to worry about reversing
        // However sym_final is only ever called from a symmetrized position
        // so the extra case simply does not happen. The assert checks this
        assert(j == rj || nr_entries(rj) == 0);
        assert(j == rj || nr_entries(rj | bits) == 0);

        args.stones0  = j;
        args.stones1  = j  | bits;
        args.rstones0 = rj;
        args.rstones1 = rj | bits;

        size_t grow = nr_entries(j) + nr_entries(j | bits);
        map_reserve(map0, grow);
        map_reserve(map1, grow);

        process_final(args, thread_data);

        // Consider both directions since the bump is getting straightened here.
        // We could also call as entry_transfer(..., false, neighbours);
        // No mirroring so only pos_isolated is set
        auto pos_isolated = j.nostone_up_down(bits);
        entry_transfer(thread_data, map0, j,         pos, pos_isolated, false);
        entry_transfer(thread_data, map1, j | bits,  pos, false,        false);
        // rj and rj + bits are already empty (for j != rj) so no clear needed
        // if (j != rj) {
        //     entry_clear(rj);
        //     entry_clear(rj|bits);
        // }
    }
    // args.stones0 == no_stones means the last j we processed was j=no_stones
    if (args.stones0 == no_stones() && classes_[nr_classes()].size())
        inject(0, args, thread_data, bits);
    // std::cout << "end" << std::endl;
}

ALWAYS_INLINE
void CountLiberties::_call_asym(int direction, int pos,
                                ThreadData& thread_data) {
    Stones  bits = one_stone(pos);
    Stones rbits = one_stone(height() - 1 - pos);
    Stones cbits = bits | rbits;

    assert(bits > rbits);

    auto map0 = &thread_data[0];
    auto map1 = &thread_data[1];
    auto map2 = &thread_data[2];

    Args args;
    args.filter  = thread_data.filter;
    args.record  = thread_data.record;
    args.old_min = old_min_;
    args.pos     = pos;
    args.stones0 = undef_stones();

    while (true) {
        int i = threads_.get_work();
        if (i < 0) break;
        Stones  j = indices_[i];
        Stones rj = reverse_bits_[j.index()];

        if (j == rj) {
            // std::cout << "call_asym j==rj, direction=" << direction << "\n";

            size_t grow1 = nr_entries(j) + nr_entries(j | bits);
            size_t grow2 = nr_entries(j | rbits) + nr_entries(j | cbits);
            map_reserve(map1, grow1 + grow2);
            map_reserve(map0, grow1);

            args.map0     = map0;
            args.map1     = map1;
            args.stones0  =  j;
            args.stones1  =  j |  bits;
            args.rstones0 = rj;
            args.rstones1 = rj | rbits;

            process_asym(direction, args, thread_data);

            // Since bits > rbits we must check down (the bump moves up there)
            // May or may not mirror, so both isolated must be set
            // since j is symmetric the same isolated can be used for both args
            auto isolated = j.nostone_down(bits);
            entry_transfer(thread_data, map0, j, pos, isolated, isolated);

            map_reserve(map0, grow2);

            args.map0     = map1;
            args.map1     = map0;
            args.stones0  =  j | rbits;
            args.stones1  =  j | cbits;
            args.rstones0 = rj | bits;
            args.rstones1 = rj | cbits;
            process_asym(direction, args, thread_data);

            // The j | bits map can never get filled since rj | bits is smaller
            entry_clear(j | bits);
            // Guaranteed not to mirror, so only pos_isolated may be set
            entry_transfer(thread_data, map1, j | rbits, pos, isolated & direction, false);
        } else {
            // std::cout << "call_asym j!=rj, direction=" << direction << "\n";
            assert(j < rj);
            // These two can never have gotten filled during the previous
            // call_down round (call_down only changes bits at the top half
            // of a column, that is the low bits)
            assert(nr_entries(rj | bits ) == 0);
            assert(nr_entries(rj | cbits) == 0);

            // One of j|bits and rj|rbits will be unused

            // size_t grow3 = nr_entries(rj|rbits) + nr_entries(rj|cbits);
            size_t grow3 = nr_entries(rj | rbits);
            size_t grow4 = nr_entries( j | rbits) + nr_entries(j | cbits);
            // size_t grow2 = nr_entries(rj) + nr_entries(rj|bits);
            size_t grow2 = nr_entries(rj);
            map_reserve(map1, grow2+grow4);
            size_t grow1 = nr_entries(j) + nr_entries(j|bits);
            map_reserve(map2, grow1+grow3);
            map_reserve(map0, grow1+grow2);

            args.map0     = map0;
            args.map1     = map2;
            args.stones0  =  j;
            args.stones1  =  j | bits;
            args.rstones0 = rj;
            args.rstones1 = rj | rbits;
            process_asym(direction, args, thread_data);

            if (grow2) {
                args.map0     = map0;
                args.map1     = map1;
                args.stones0  = rj;
                args.stones1  = rj | bits;
                args.rstones0 =  j;
                args.rstones1 =  j | rbits;
                process_asym(direction, args, thread_data);
            }

            // Since bits > rbits we must check bits in the down direction
            // May or may not mirror, so both isolated must be set
            // Notice that if direction == 0 then rbits is not set so
            // we still have to use a one-sided test
            auto  pos_isolated = j.nostone_down( bits);
            auto rpos_isolated = j.nostone_up  (rbits);
            entry_transfer(thread_data,  map0, j, pos, pos_isolated, rpos_isolated);
            // The rj map can never get filled since j is smaller
            entry_clear(rj);

            map_reserve(map0, grow3+grow4);

            if (grow3) {
                args.map0    = map2;
                args.map1    = map0;
                args.stones0  = rj | rbits;
                args.stones1  = rj | cbits;
                args.rstones0 =  j |  bits;
                args.rstones1 =  j | cbits;
                process_asym(direction, args, thread_data);
            }

            if ((j | bits) <= (rj | rbits)) {
                assert((j | bits) < (rj | rbits));
                entry_clear(rj | rbits);
                // Guaranteed to mirror, so only rpos_isolated may be set
                // If direction == 0 then rbits is directly above the bump so
                // the stone isn't isolated
                entry_transfer(thread_data,  map2, j | bits,  pos, false, rpos_isolated & direction);
            } else {
                entry_clear(j | bits);
                // Guaranteed not to mirror, so only pos_isolated may be set
                // But since we started from a mirrored position its value is
                // rpos_isolated
                entry_transfer(thread_data, map2, rj | rbits, pos, rpos_isolated & direction, false);
            }

            args.map0     = map1;
            args.map1     = map0;
            args.stones0  =  j | rbits;
            args.stones1  =  j | cbits;
            args.rstones0 = rj |  bits;
            args.rstones1 = rj | cbits;
            process_asym(direction, args, thread_data);

            // Guaranteed not to mirror, so only pos_isolated may be set
            entry_transfer(thread_data,  map1, j | rbits, pos, pos_isolated & direction, false);
            // The rj|bits map can never get filled since j|rbits is smaller
            entry_clear(rj|bits);
            // The rj|cbits map can never get filled since j|cbits is smaller
            entry_clear(rj|cbits);
        }
        entry_transfer(thread_data, map0, j|cbits, pos, false, false);
    }
    // args.stones0 == rbits means the last j we processed was j=no_stones
    if (args.stones0 == rbits && classes_[nr_classes()].size()) {
        args.map0     = map0;
        args.map1     = map1;
        args.stones0  = no_stones();
        args.stones1  = bits;
        args.rstones0 = no_stones();
        args.rstones1 = rbits;

        inject(direction, args, thread_data, rbits);
    }
    // std::cout << "end" << std::endl;
}

void CountLiberties::call_up(int pos, ThreadData& thread_data) {
    _call_asym(-1, pos, thread_data);
}

void CountLiberties::call_asym_final(int pos, ThreadData& thread_data) {
    _call_asym(0, pos, thread_data);
}

void CountLiberties::reserve_thread_maps(size_t max) {
    if (max) {
        --max;
        max_map_ = max * map_load_multiplier_;
        // We must have at least 1 empty to prevent find() from looping
        if (max_map_ < max) max_map_ = max;
        assert(max_map_ > 0);
        // Set all bits after the first one
        max_map_ = (static_cast<size_t>(0) - 1) >> clz(max_map_);
        ++max_map_;
        // Now max_map_ is a power of 2

        max_topology_ = max * topology_load_multiplier_;
        // We must have at least 1 empty to prevent find() from looping
        if (max_topology_ < max) max_topology_ = max;
        assert(max_topology_ > 0);
        // Set all bits after the first one
        max_topology_ = (static_cast<size_t>(0) - 1) >> clz(max_topology_);
        ++max_topology_;
        // Now max_topology_ is a power of 2
        ++max;
    } else {
        max_map_      = 0;
        max_topology_ = 0;
    }
    // +1 for the TERMINATOR
    size_t size_map = ((max_map_+1) * sizeof(Entry) + _CACHE_LINE -1) / _CACHE_LINE * _CACHE_LINE;
    // +1 for the TERMINATOR
    size_t size_topology = ((max_topology_+1) * sizeof(Entry) + _CACHE_LINE -1) / _CACHE_LINE * _CACHE_LINE;
    size_t needed = (3*size_map + size_topology) * threads_.nr_threads();
    // std::cout << "max=" << max << " (3*" << size_map << " + " << size_topology << ") * " << threads_.nr_threads() << " = " << needed << "\n";

    // Check if the currently assigned areas are big enough
    if (max_map_      <= threads_arena_map_ &&
        max_topology_ <= threads_arena_topology_) return;

    // std::cout << "max_map_=" << max_map_ << ",max_topology_=" << max_topology_ << "\n";
    if (needed > threads_arena_allocated_) {
        if (ARENA_MALLOC) {
            free(threads_arena_);
        } else
            delete[] threads_arena_;
        threads_arena_ = nullptr;
        if (false) {
            // Go a factor 2 over to avoid many small increases
            max_map_      *= 2;
            max_topology_ *= 2;
            size_t size_map = ((max_map_+1) * sizeof(Entry) + _CACHE_LINE -1) / _CACHE_LINE * _CACHE_LINE;
            size_t size_topology = ((max_topology_+1) * sizeof(Entry) + _CACHE_LINE -1) / _CACHE_LINE * _CACHE_LINE;
            needed = (3*size_map + size_topology) * threads_.nr_threads();
        }
        struct alignas(_CACHE_LINE) Dummy {
            Entry dummy[_CACHE_LINE / sizeof(Entry)];
        };
        // std::cout << "(3*" << size_map << " + " << size_topology << ") * " << threads_.nr_threads() << " = " << needed << "\n";
        if (ARENA_MALLOC) {
            threads_arena_allocated_ = (needed + ARENA_ALIGNMENT - 1) / ARENA_ALIGNMENT * ARENA_ALIGNMENT;
            threads_arena_ = reinterpret_cast<Entry *>(aligned_alloc(ARENA_ALIGNMENT, threads_arena_allocated_));
            if (!threads_arena_) throw std::bad_alloc();
        } else {
            threads_arena_allocated_ = needed;
            threads_arena_ = reinterpret_cast<Entry *>(new Dummy[threads_arena_allocated_ / sizeof(Dummy)]);
        }
        // std::cout << "allocated " << threads_arena_ << ", size " << threads_arena_allocated_ << " bytes\n";
    }

    auto ptr = threads_arena_;

    for (auto& thread: threads_)
        thread.alloc_arenas(ptr, max_map_, max_topology_);
    std::memset(reinterpret_cast<char *>(threads_arena_), -1, (ptr - threads_arena_) * sizeof(Entry));

    threads_arena_map_      = max_map_;
    threads_arena_topology_ = max_topology_;
    // std::cout << "Used " << ptr - threads_arena_  << " bytes\n";
}

// Orchestrate threads to do all work needed to move one bump
// x is the column number, pos is just an increasing step counter.
// run_round determines for itself (from pos) where on the column it will act
int CountLiberties::run_round(int x, int pos) {
    int filter = x < target_width() ? filter_[x].at(pos) :  0;
    int record = x < target_width() ? record_map_[x].at(pos) : -1;

    // Give all threads a private copy of some state data
    // so they can update their version independently.
    // After the round they can be combined
    for (auto& thread_data: threads_) {
        thread_data.max_entry = Entry::invalid();
        thread_data.raw_max = new_raw_max_;
        thread_data.new_max  = new_max_;
        thread_data.filter   = filter;
        thread_data.record   = record;
        thread_data.new_min  = new_min_;
        thread_data.max_classes = no_stones();
    }

    // Helpers for counting sort
    auto* sizes    = &sizes_[0];
    auto* indices0 = &indices0_[0];

    //for (int j=0; j<nr_classes(); ++j) {
    //    std::cout << "From keys(" << j << ")=" << nr_entries(j) << "\n";
    //}

    reversed_ = false;

    bool const final = pos == height()-1;
    int i = pos >> 1;
    int pos_left;
    Stones bits, rbits;
    size_t max = 0;

    // Highest stones number from the previous round.
    // This will determine the highest number we can reach in this round
    Stones limit = max_classes_;
    if ((pos & 1) == 0 && !final) {
        // even, work from top down
        pos_left = i;

        // Which command we will execute where
        threads_.call_down(pos_left);

        // We will do no symmetry check in this round, so only bits gets a value
        bits  = one_stone(pos_left);
        rbits = undef_stones();

        limit = limit.upper_bound(bits);
        for (Stones j=no_stones(); j<=limit; ++j) {
            // this j will be processed under the auspices of j & ~bits
            if (j & bits) continue;
            auto size = nr_entries(j) + nr_entries(j | bits);
            // If the class with or without bits is empty we can skip it
            if (size) {
                sizes->stones = j;
                sizes->size   = size;
                ++sizes;
                if (size > max) {
                    max = size;
                    if (max >= indices0_.size()) {
                        indices0_.resize(2*max);
                        indices0 = &indices0_[0];
                    }
                }
                ++indices0[size];
            }
        }
        // Stone pattern that can become a full column
        // IF this index is in sizes then it's the last element
        limit = bits.punch_empty(nr_classes());
    } else {
        // odd, work from bottom up
        pos_left = height()-1-i;

        // We will do the symmetry check in this round so also calculate reverse
        // since we might mirror the column
        bits  = one_stone(pos_left);
        rbits = one_stone(i);
        // Combined mask for where the bump could end up
        Stones cbits = bits | rbits;

        // Which command we will execute where
        if (final) {
            if (bits == rbits)
                // Odd height, last bump is symmetric
                threads_.call_sym_final(pos_left);
            else {
                // Even height, last bump is asymmetric
                assert(bits > rbits);
                threads_.call_asym_final(pos_left);
            }
        } else {
            // Non final, bump on low side of the board
            assert(bits > rbits);
            threads_.call_up(pos_left);
        }

        auto const* reverse_bits = &reverse_bits_[0];
        // Due to the up/down symmetry test doing the bump on bits after
        // mirroring can effectively be a bump on rbits, so upper_bound both
        limit = limit.upper_bound(rbits);
        limit = limit.upper_bound(bits);
        for (Stones j=no_stones(); j<=limit; ++j) {
            // this j will be processed under the auspices of j & ~cbits
            if (j & cbits) continue;
            Stones rj = reverse_bits[j.index()];
            // Since from j we will consider also reversal, each with all
            // combinations of bits and rbits we will get the exact same result
            // starting from rj. To avoid duplication drop rj
            if (j > rj) continue;
            size_t size = nr_entries(j) + nr_entries(j | bits);
            // Again avoid duplication if bits == rbits
            if (bits != rbits)
                size += nr_entries(j | rbits) + nr_entries(j | cbits);
            // Again avoid duplication if j == rj
            if (j != rj) {
                size += nr_entries(rj) + nr_entries(rj | bits);
                if (bits != rbits)
                    size += nr_entries(rj | rbits) + nr_entries(rj | cbits);
            }
            if (size) {
                sizes->stones = j;
                sizes->size   = size;
                ++sizes;
                if (size > max) {
                    max = size;
                    if (max >= indices0_.size()) {
                        indices0_.resize(2*max);
                        indices0 = &indices0_[0];
                    }
                }
                ++indices0[size];
            }
        }
        // Stone pattern that can become a full column
        // IF this index is in sizes then it's the last element
        limit = cbits.punch_empty(nr_classes());
    }

    // Turn off injection for column positions >= 3
    // (counting from 1, x counts from 0, so the test is x >= 2)
    // It's easy to prove that if there is a solution where the first stone is
    // in column 3, there is at least as good a solution with a stone in column
    // 2, so after this point we don't need to inject empty columns anymore
    // Easier way to see it: A full column on column 2 after an empty on column
    // 1 already has height() liberties. Empty up to column 2 can at most equal
    // that
    if (classes_[nr_classes()].size()) {
        if (x >= 2) classes_[nr_classes()].clear();
        else {
            if (sizes > sizes_ && sizes_[0].stones == no_stones()) {
                // Make it sort to the start of the indices array
                if (sizes_[0].size >= max) {
                    max = sizes_[0].size + 1;
                    if (max >= indices0_.size()) {
                        indices0_.resize(2*max);
                        indices0 = &indices0_[0];
                    }
                }
                --indices0[sizes_[0].size];
                sizes_[0].size = 0;
            } else {
                // This seems always true. Why ?
                assert(sizes == sizes_ || sizes[-1].stones != limit);
                // There is no no_stones() entry yet. Create one
                sizes->stones = no_stones();
                sizes->size   = 0;
                ++sizes;
                // No need to resize indices0, it starts at size 100
                if (max <= 0) max = 1;
            }
            ++indices0[0];
        }
    }

    Stones::value_type ttop = sizes - &sizes_[0];
    if (ttop == 0) fatal("No work");

    if (false) {
        std::cout <<
            "Unsorted Width=" << nr_classes() <<
            ", ttop=" << ttop <<
            ", bits=" << bits << ", rbits=" << rbits <<
            ", full=" << limit << ",x=" << x << "\n";
        for (auto s = &sizes_[0]; s < sizes; ++s)
            std::cout << "    stones " << s->stones << ": size " << s->size << "\n";
    }

    // We could tighten max_map_ and max_topology_ by a factor of 2 or so for
    // the common case of call_asym j!=rj
    // Even though inject is already accounted for in max in the actual code
    // we always grow the maps that CAN be injected by 1, so we need a +1
    reserve_thread_maps(max+1);

    size_t vertex = x * height() + pos+1;
    current_full_liberties_ = full_liberties_[vertex-1];
    if (ttop && sizes[-1].stones == limit) {
        if (current_full_liberties_) {
            if (current_full_liberties_ > offset_ + UINT64_C(1))
                current_full_liberties_ = current_full_liberties_ - (offset_ +1);
            else
                current_full_liberties_ = 0;
        }
        // Execute the full column on its own, before all other columns
        // This entry can never be very big
        // (trivially <= 32, in reality probably <= 8)
        --ttop;
        --sizes;
        --indices0[sizes->size];
        indices_[0] = limit;
        threads_.execute_keeping_operation(this);

        // Find the number of liberties of the fully connected column (if any)
        // current_full_liberties_ = 0;
        // In principle we should set current_full_liberties_ 0 in case
        // there is no full column. But the PRUNE_SIDES option will quite often
        // prune a bumpy full column. We can however safely keep the current
        // value as a cutoff since liberties can only go up and any column that
        // loses enough EMPTYs to hit the cutoff did not actually reach its
        // potential and should have been pruned (though we didn't know it at
        // the time)
        // A few columns that could have been pruned in the just executed group
        // might slip through since we processed the group with the old
        // current_full_liberties. They never seem to grow to a big set so
        // it's not worth killing them
        current_full_liberties_ = full_liberties_[vertex-1];
        size_t full_index = nr_classes()-1;
        for (auto const& entry: classes_[full_index]) {
            // If there are bumps the column can be disconnected
            if (equal(entry, full_column_)) {
                // +1 makes sure full_liberties > 0 even if real liberties == 0
                // so we can distinguish it from when no full entry exists
                current_full_liberties_ = entry.liberties() + (offset_+1);
                break;
            }
        }
    }
    if (vertex >= full_liberties_.size()) {
        full_liberties_.resize(vertex);
        full_liberties_.emplace_back(current_full_liberties_);
    } else if (current_full_liberties_ < full_liberties_[vertex])
        current_full_liberties_ = full_liberties_[vertex];
    // std::cout << "Set full to " << current_full_liberties_-1 << " liberties" << ", offset=" << offset_ << std::endl;
    if (current_full_liberties_) {
        if (current_full_liberties_ > offset_ + UINT64_C(1))
            current_full_liberties_ = current_full_liberties_ - (offset_ +1);
        else
            current_full_liberties_ = 0;
    }

    // Process counting results to get a sorted list
    // I suspect that at a big enough problem size max will start growing
    // with an exponent above 2 and counting sort will start losing to a plain
    // sort on sizes_. However for any problem sizes we can realistically handle
    // on current computers max is pretty restricted (e.g. it is only 14814 for
    // a 19x19 board and the growth factor is still below 2).
    ++max;	// size = max index + 1
    if (max > max_size_) {
        //    std::cout << "max_max=" << max_max << std::endl;
        max_size_ = max;
    }
    // std::cout << "ttop=" << ttop << ", max=" << max << "\n";

    // Do counting sort
    Stones::value_type accu = 0;
    for (EntryVector::size_type i=0; i < max; ++i) {
        auto tmp = indices0[i];
        indices0[i] = accu;
        accu += tmp;
    }

    auto* indices  = &indices_[0];
    for (auto s = &sizes_[0]; s < sizes; ++s)
        indices[indices0[s->size]++] = s->stones;
    // Restore indices0 to be completely 0
    std::memset(indices0, 0, max*sizeof(indices0[0]));

    if (false) {
        std::cout <<
            "Sorted Width=" << nr_classes() <<
            ", ttop=" << ttop <<
            ", bits=" << bits << ", rbits=" << rbits <<
            ", full=" << limit << ", x=" << x << "\n";
        auto i = ttop;
        while (--i >= 0)
            std::cout << "    index " << indices[i] << "\n";
    }

    // Do the actual work (move 1 bump).
    // If there was nothing to do pick up the initial values from 1 thread
    uint threads = ttop ? threads_.execute(this, ttop) : 1;

    max_classes_ = no_stones();
    uint t_max = threads;
    for (uint t=0; t<threads; ++t) {
        if (threads_[t].new_max > new_max_) {
            new_max_ = threads_[t].new_max;
            t_max = t;
        }

        if (threads_[t].raw_max > new_raw_max_) {
            new_raw_max_ = threads_[t].raw_max;
            if (new_raw_max_ > max_raw_max_) max_raw_max_ = new_raw_max_;
        }

        if (threads_[t].new_min < new_min_)
            new_min_ = threads_[t].new_min;

        if (threads_[t].max_classes > max_classes_)
            max_classes_ = threads_[t].max_classes;
    }
    if (t_max < threads) {
        max_stones_ = threads_[t_max].max_stones;
        max_entry_  = threads_[t_max].max_entry;
    }

    if (DEBUG_FLOW) {
        std::cout << "   Final maximum " << new_max_ + offset_ << " for '" << column_string(max_entry_, max_stones_) << " (" << max_entry_.history_bitstring() << ")\n";
    }

    if (DEBUG_FLOW || DEBUG_STORE || DEBUG_FETCH || DEBUG_THREAD)
        std::cout << std::flush;

    new_round();

    return pos_left;
}

// Memory usage by the current process in bytes
auto CountLiberties::get_memory() -> size_t {
    // This is linux specific,
    // but on non-linux it shouldn't hurt, just won't get any result
    std::ifstream statm;
    // statm.exceptions( std::ios::failbit );
    statm.open("/proc/self/statm");
    size_t mem = 0;
    statm >> mem;
    if (mem) return mem * PAGE_SIZE;

#ifdef JEMALLOC
    // If we're not on linux try to get the jemalloc idea of memory
    // Will be a reasonable but too low value.
    // E.g. 555M might be reported as 450M (why? diff seems more than code size)
    // Also notice that this query is pretty slow. It noticeably slows down the
    // whole program!
    size_t len = sizeof(mem);
    mallctl("stats.mapped", &mem, &len, nullptr, 0);
    uint64_t epoch;
    len = sizeof(epoch);
    mallctl("epoch", nullptr, nullptr, &epoch, len);
#else  /* JEMALLOC */
# ifdef TCMALLOC
    // If we're not on linux try to get the tcmalloc idea of memory
    // Will be a reasonable but too low value.
    // E.g. 583M might be reported as 477M (why? diff seems more than code size)
    MallocExtension::instance()->GetNumericProperty("generic.heap_size", &mem);
# endif /* TCMALLOC */
#endif /* JEMALLOC */
    // If neither linux nor compiled with jemalloc or tcmalloc we have no idea and return 0
    return mem;
}

char CountLiberties::to_string(char* result, Column const& column) {
    return column.to_string(result, height());
}

std::string CountLiberties::to_string(Column const& column) {
    char buffer[EXPANDED_SIZE+1];
    column.to_string(buffer, height());
    return std::string(buffer, height());
}

char CountLiberties::column_string(char* result, CompressedColumn const& compressed, Stones from) {
    Column column;
    expand(column, compressed, from);
    return to_string(result, column);
}

std::string CountLiberties::column_string(CompressedColumn const& compressed, Stones from) {
    char buffer[EXPANDED_SIZE+1];
    column_string(buffer, compressed, from);
    return std::string(buffer, height());
}

void CountLiberties::new_round() {
    // No max is only a problem on the last round, so check that external
    // if (new_max_ == 0)
    //    fatal("No maximum");

    // Without entries there is nothing to renormalize and no solution. The
    // caller must check no_entries() since no further rounds are possible
    no_entries_ = new_min_ == MAX_LIBERTIES;
    if (no_entries_) {
        old_max_ = new_max_ = 0;
        old_raw_max_ = new_raw_max_ = 0;
        return;
    }
    if (new_min_ <= 0)
        fatal("Some entry has 0 liberty offset. However, all entries should have an offset of at least 1");
    old_min_ = new_min_-1;
    offset_ += old_min_;
    // std::cout << "offset=" << offset_ << ", libs in [" << static_cast<uint>(old_min_+1) << ", " << static_cast<uint>(new_raw_max_) << "]\n";
    new_min_ = MAX_LIBERTIES;

    // An extra -1 could be needed here because we use -1 as UNSET in EntrySet
    // so we could get to such a value if the number of liberties gets to 255
    // Possible if the column is completely filled with a combination EMPTY and
    // BLACK_UP_DOWN. If any BLACK_UP_DOWN there must be at least one BLACK_UP
    // and BLACK_DOWN, so that cannot happen. If pure EMPTY then the last set
    // must have been an EMPTY and there was actually no growth. So not
    // subtracting an extra 1 is safe (a debug build checks this on insert())
    if (new_raw_max_ - old_min_ >= MAX_LIBERTIES - MAX_GROWTH)
        throw std::logic_error("Liberty range is growing too large (" + std::to_string(new_raw_max_ - old_min_) + "). Unable to renormalize");

    old_max_  = new_max_;
    new_max_  = 0;
    old_raw_max_ = new_raw_max_;
    new_raw_max_ = 0;
}

// With keep_record the points to record stay selected, so the same run can be
// done again
void CountLiberties::clear(bool keep_record) {
    no_entries_ = false;
    max_size_ = 0;
    for (auto& entry: classes_)
        entry.clear();
    if (!keep_record) record_.clear();

    // Notice we do NOT clear the filter since we probably want to run again
    // using the new filter bits. To clear the filter call clear_filter()

    // We also do NOT clear the full_column_ vector since with the extra filter
    // the full column can have fewer liberties than the real full column without
    // filtering. This could then start pruning real solutions

    offset_   = -1;
    new_max_  =  0;
    old_min_  =  0;
    new_raw_max_ = 0;
    max_raw_max_ = 0;
    new_min_ = MAX_LIBERTIES;

    current_full_liberties_ = 0;

    // Add the empty inject column at index nr_classes()
    Entry empty_column;
    empty_column.clear(-offset_);
    classes_[nr_classes()].reserve(1);
    classes_[nr_classes()].emplace_back(empty_column);

    if (INITIAL_INSERT) {
        // Initial insert. Conceptually not needed since inject() will put
        // initial stones. But without this run_round will see all entries as
        // empty and not even get going
        threads_[0].new_min  = new_min_;
        threads_[0].new_max  = new_max_;
        threads_[0].raw_max = 0;
        auto map0 = &threads_[0][0];
        insert(threads_[0], map0, empty_column);
        new_min_    = threads_[0].new_min;
        new_max_    = threads_[0].new_max;
        max_stones_ = threads_[0].max_stones;
        max_entry_  = threads_[0].max_entry;
        entry_transfer(threads_[0], map0, no_stones(), 0, false, false);

        // no need to initialize most old_ variables. new_round() will set them
        new_round();
    } else {
        old_max_  = 0;
        old_raw_max_ = 0;
    }
}

void CountLiberties::clear_filter() {
    for (auto& row: filter_)
        for (auto& elem: row)
            elem = 0;

    for (auto& row: record_map_)
        for (auto& elem: row)
            elem = -1;

    filter_need_ = height() * target_width();
}

// Write everything that determines how the entries of a class will develop in
// the following columns: the column bits and how many liberties each entry is
// below the maximum. This is the same information signature() is based on.
// Caller is responsible for allocating a large enough character array
void CountLiberties::raw_class_bits(char *ptr, Stones stones) const {
    auto& entries = class_entries(stones);
    // Quickly check if there is anything to do
    if (entries.empty()) return;
    // Make a copy so we can sort without changing CountLiberties
    auto entry_vector = entries;
    std::sort(entry_vector.begin(), entry_vector.end(),
              [](Entry const& lhs, Entry const& rhs) -> bool {
                  // We really only want to sort on the column bits,
                  // but since they are at the most significant bits we can
                  // use sort on everything instead
                  // return less(lhs, rhs);
                  return _less(lhs, rhs);
              });
    int h = raw_entry_bits() - CHAR_BIT;
    char byte = 0;
    int bits_used = 0;
    for (auto& entry: entry_vector) {
        // Wraps around for an entry with more liberties than the maximum over
        // the single chain columns. The result is still unique
        Liberties diff = old_max_ - entry.liberties();
        uint64_t value =
            entry.column() |
            static_cast<uint64_t>(diff) << height() * BITS_PER_VERTEX;
        byte |= value << bits_used;
        // bits = bits_in_entry - (CHAR_BIT - bits_used)
        int bits = h + bits_used;
        // new_bits_unused = bits_unused - bits_in_entry = -bits
        if (bits < 0) {
            // new_bits_unused > 0 so we didn't fill the byte
            bits_used = bits + CHAR_BIT;
        } else {
            // We filled the byte
            *ptr++ = byte;
            value >>= (CHAR_BIT - bits_used);
            while (bits >= CHAR_BIT) {
                *ptr++ = value;
                value >>= CHAR_BIT;
                bits -= CHAR_BIT;
            }
            byte = value;
            bits_used = bits;
        }
    }
    if (bits_used) *ptr++ = byte;
}

auto CountLiberties::all_topology_masks(Stones::value_type nr_classes) -> std::vector<CompressedColumn::Mask> {
    std::vector<CompressedColumn::Mask> topology_masks;
    topology_masks.reserve(nr_classes);
    for (Stones::value_type i = 0; i < nr_classes; ++i)
        topology_masks.emplace_back(CompressedColumn::Mask::topology_mask(i));
    //topology_masks.shrink_to_fit();
    return topology_masks;
}

auto CountLiberties::all_reverse_bits(Stones::value_type nr_classes, int height) -> std::vector<Stones> {
    std::vector<Stones> reverse_bits;
    reverse_bits.reserve(nr_classes);
    for (Stones::value_type i = 0; i < nr_classes; ++i)
        reverse_bits.emplace_back(Stones{i}.reverse(height));
    //reverse_bits.shrink_to_fit();
    return reverse_bits;
}

CountLiberties::CountLiberties(int _height, uint nr_threads, bool save_thread) :
    height_{_height},
    nr_classes_{Stones::ONE << height_},
    threads_{nr_threads, save_thread},
    topology_masks_{all_topology_masks(nr_classes())},
    reverse_bits_{all_reverse_bits(nr_classes_, height())},
    full_column_{Entry::full(topology_masks_[nr_classes()-1])},
    max_classes_{no_stones()},
    map_load_multiplier_{1. / MAP_LOAD_FACTOR},
    topology_load_multiplier_{1. / TOPOLOGY_LOAD_FACTOR}
{

    // std::cout << "height=" << height() << "\n";
    if (height() > EXPANDED_SIZE)
        throw std::out_of_range
            ("Height " + std::to_string(height()) +
             " is bigger than " + std::to_string(EXPANDED_SIZE));
    if (height() < 0)
        throw std::out_of_range
            ("Height " + std::to_string(height()) + " is below 0");

    target_width(height());

    entry00_.reserve(1);
    // One extra to hold the empty column injector
    classes_.resize(nr_classes()+1);
    sizes_   = new Size  [nr_classes()];
    indices_ = new Stones[nr_classes()];
    // 100 is an arbitrary starting point to the exponential resizes
    // Avoid the need of many small initial steps before serious progress
    indices0_.resize(100);
    full_liberties_.emplace_back(0);

    clear();

    // reserve_thread_maps(28106);
    threads_.start(this);
}

CountLiberties::~CountLiberties() {
    if (ARENA_MALLOC) {
        free(threads_arena_);
    } else
        delete[] threads_arena_;
    delete[] indices_;
    delete[] sizes_;
}

/* ========================================================================= */

/*
 CountChains: the same maximum with columns that only remember how many chains
 they have, not which stones are connected.

 The board is built point by point, column after column. In each column points
 are added from both edges inwards: rows 0, height-1, 1, height-2, ... The front
 is the last known point of every row, so the upper and lower rows of the front
 are already in the newest board column and the rows in the middle are still in
 the previous one. A chain is a set of connected stones, the group is the
 complete result on the board. A column describes a front with:

   - the stones (the pattern)
   - the open points: empty points that no stone touches (yet)
   - the number of chains. Every chain has at least one stone in the front
   - the number of liberties so far
   - the joins: there are 2 places where a point of the newest board column is
     next to a row that is still in the previous board column (the upper and the
     lower meeting place). Those 2 points do not touch, but if both are stones
     and there was also a stone at the left of the newest one then they are
     surely one chain. There is one bit for each meeting place

 A run is a series of stones directly below each other in the front. A run ends
 at a meeting place, except if its join bit is set. All stones of a run are
 connected, so there can never be more chains than runs.

 Adding a point:

   - Empty: it is a liberty if a stone touches it, otherwise it is open. The
     number of chains stays the same and must still be at most the number of
     runs. The only exception is a front without any stone and one chain: the
     group is finished and no stone may follow.
   - Stone: the open points next to it become liberties. If it touches no other
     stones there is one more chain. If it touches m stones these can be in 1 to
     m different chains, so the number of chains goes down by 0 to m-1 (less if
     join bits show that some are the same chain). Which of these are possible
     is not known anymore, so a new column is made for each of them.

 At the right edge a column must have exactly 1 chain.

 For every real group one of the choices is always the one that really happens,
 so the maximum that is found is never too low. It could be too high since a
 combination of choices may be impossible for a real group. So the result only
 is a proof if there is a group that has that many liberties.

 Dropping columns. Column F covers column G of the same front if

   1. F has a stone in every row where G has a stone
   2. liberties(F) >= liberties(G) + (points that are open in G but not in F)
   3. F has 1 chain, or chains(F) <= chains(G) - m, where m is how many times
      runs of G get connected by the extra stones and joins of F

 A column that is covered by another one can be dropped. Compare a column F with
 the front X of a real group, with its real connections. Call F good for X if 1
 and 2 hold, and if F has at most as many chains as X has left after connecting
 the chains of X that have stones in the same run of F.

   - If F is good for X and the group adds a point, then F can add the same
     point and still be good. The extra stones of F only touch more points, so F
     gets every liberty X gets, except for points that are open in X and not in
     F, but these were counted in 2. If chains of X get connected, or a stone
     touches an extra stone of F, then one of the choices for the number of
     chains of F follows that. If a run of F disappears the runs that are left
     are enough, since each chain of X still has a stone in the front.
   - If G is good for X and F covers G, then F is good for X, since at most m
     more chains of X get connected and there is always at least one left.
   - At the right edge X is one group, so a column that is good for it has 1
     chain and at least as many liberties.

 So for every real group there always is a column that is good for it, whatever
 gets dropped, even if columns are dropped for others that are only equally
 good. This uses nothing about loops or about stones at the edge of the board.

 Stones on the top and bottom row. If height >= 3 the rules of PRUNE_SIDES are
 also applied here (see the comment about these at the start of this file):

   A. No stone directly to the right of a stone on the top or bottom row
   B. No stone directly to the right of a liberty on the top or bottom row that
      already touches a stone

 So such a stone is only put if the point at its left is open or off the board.
 Steps 1 to 3 of that comment show that for each board size there is a group with
 the maximum number of liberties that follows both rules. (It can be shifted to
 the left until it has a stone in the first two board columns, so dropping the
 empty board after these does not matter.) But a column that is
 good for a group that follows the rules can have extra stones, so it may not be
 allowed to add the same stone. It turns out that it can then do without it.

 Let M be the number of liberties of a group that follows the rules. Say column F
 has e liberties to spare for a group H if F is good for the front X of H, even
 when F gets e liberties less. The claim is that at every point there is a column
 F and a group H that follows the rules, where F has e liberties to spare for H
 and liberties(H) + e >= M. At the start F is the empty board, H is the group with
 M liberties and e = 0. When F is dropped for another column that one takes its
 place. If H adds a point then F can add the same point as shown above, except if
 it is a stone s on the top (or bottom) row and the point p at the left of s is a
 stone or a touched point in F:

   - H follows the rules, so in H point p is open. In F it is not, so 2 gives F
     one liberty for p. p is not in the next front, so that one is to spare.
   - H already has other stones, since without any stone F has none either. H has
     no stone at the left of s, and by rule A none at the right. So s only touches
     the stone below it. So H without s is still one group.
   - Without s the point of s is a liberty, and at most the liberties at the left
     and right of s are lost. So H without s has at most 1 liberty less than H.
   - H without s follows the rules. A stone 2 points to the right of s would break
     rule B in H, since the point in between touches s.
   - F adds an empty point instead of s and is good for H without s. If p is a
     stone in F this point is a liberty of F while it is still open in H, so then
     F gets the liberty that 2 asks for.

 So take H without s for H, and e+1 for e. At the right edge F has 1 chain and at
 least liberties(H) + e >= M liberties. So the maximum is still never too low.

 A chain that is only a stone on the top or bottom row. If the point next to it in
 the same board column is known and empty, that chain can only be connected by a
 stone at its right. That is not allowed by rule A. So a column is also dropped if
 it has more than one chain and one of them surely is only such a stone. That is
 sure if every run is a chain of its own, apart from runs connected by joins:

    chains + joins = runs

 Proof that such a column F, here with the stone on the top row, is never good for
 the front X of a group H that follows the rules:

   - Connect the chains of X that have stones in the same run of F, where runs
     connected by a join count as one run. So F has "runs - joins" of these runs.
     Suppose F is good for X. Then at least chains(F) = runs - joins chains of X
     are left.
   - Each of these has a stone in the front, which is also a stone of F. Two of
     them never have a stone in the same run. So each run has exactly one of them.
   - The stone on the top row is a run, since the point below it is empty. So one
     of the chains of X has that stone as its only stone in the front.
   - The point below it is also empty in X and is already in the newest board
     column. So only a stone at its right can still connect that chain, and by rule
     A H has none there.
   - F has more than one chain, so X has other chains that never get connected to
     this one. But H is one group, so this is impossible.

 The proofs above only need a column that is good for the front of a group that
 follows the rules, at every point. F is not one of these, so dropping it changes
 nothing. This does not use the number of liberties, so it also holds if columns
 are only dropped for others that have liberties to spare. The bottom row is the
 same upside down.

 How covered columns are found. Columns with the same pattern are compared with
 each other while making them. After that every column G is compared with the
 columns F whose pattern has exactly one stone more. This only uses the rule given
 above for when F covers G, so it is correct if there always is a column that
 stays:

   - A column with the same pattern is only dropped for one that stays in the
     comparison with that pattern.
   - After that F may be dropped too, but only for a column with still more
     stones. There are never more stones than rows, so this ends at a column that
     stays. If F is good for X with e liberties to spare then so is each column
     that takes its place, with at least e to spare.

 A column that is only covered by columns with 2 or more extra stones is not found.
 That is always safe, and there are few of these.

 Most of these comparisons can be skipped. open() is the number of open points. At
 least open(G) - open(F) points are open in G but not in F, so by 2 F can only
 cover G if

    liberties(F)           >= liberties(G)
    liberties(F) + open(F) >= liberties(G) + open(G)

 If F must have E liberties more than needed, E is added to both right sides. The
 first one is made stricter by also adding the points that are open in G and are
 closed by the extra stone, since these are never open in F. For each pattern
 BestColumns has the highest values of the left sides for 1, at most 2, at most 3
 and any number of chains. By 3 F has at most as many chains as G, one less if the
 extra stone connects the stones above and below it, or 1. So if the best of the
 columns with that many chains is not good enough then no F with that pattern
 covers G. A value that does not fit in BestColumns is stored as better than it
 is, so that never skips an F that covers G. For one G all rows where F can have
 its extra stone are compared at the same time. Only the patterns that are good
 enough in both are really searched.

 A covered column is first only marked, since it can cover other columns itself.
 When all columns have been compared the marked ones are removed.

 A column turned upside down has the same future, but upside down. So after both
 points of a pair of rows only one of these two columns is kept.

 The columns of the next board column only depend on the current ones. So when a
 complete set repeats, apart from a fixed increase of the liberties, it keeps
 repeating and the maximum is known for every width.
 (Making the first board column is different since it has nothing at its left, but
 the sets that are compared come after that.)

 How the columns are stored. The rows are divided in the top 5 rows and the
 lower rows. The pattern of the lower rows is called lower_rows in the code. For
 each lower_rows the columns of the 32 patterns that the top rows can have are
 stored together. Example for height 19: the lower rows are 14 rows, so there are
 2**14 = 16384 different lower_rows. For the lower_rows with only a stone in row
 7 by_lower_rows has the address of the columns of the pattern with just that
 stone. These are directly followed by the columns of the pattern that also has a
 stone in row 0, and so on for all 32 patterns.

 The columns of many lower_rows are in one piece of memory (ColumnMemory, 1 MiB).
 That can be used again as soon as none of its columns are needed anymore. To make
 that happen early the lower_rows are handled in a special order
 (lower_rows_in_release_order_), where all lower_rows that are needed to make the
 same new columns are close together. LowerRowsReleasedTogether are lower_rows
 whose columns are released at the same time.

 Making a board. A step adds one pair of points. Start with the best columns at
 the right edge and go back step by step. For each column find all columns of the
 step before that can become it with exactly the right number of liberties. All
 these are followed, each together with the board at the right of the front and
 which stones of the front are connected by the stones at the right (RightPart).
 If a chain at the right has no stone in the front anymore while there are other
 stones left it can never become part of one group, so then that way back stops.
 Every way that reaches the empty board gives one group with the maximum number of
 liberties.

 A step does not depend on the width of the board. So all widths can be done
 while going back once: when the end of a board column is passed the best columns
 for the board that ends there join in.

 Going back needs the columns after every step. Only those after every
 save_interval_ steps are saved while calculating the maximums. The ones in
 between are calculated again, and saved until the search has passed them. So
 every step is done twice, but only about 2 * sqrt(number of steps) column sets
 are saved at the same time.

 Most heights need less since the columns repeat before the board is a square.
 Suppose the columns at the right edge of width 12 are the same as those of width
 9, and the board must become 19 wide. Then widths 13 to 15 are calculated while
 saving the columns after every step. Width 15 must again have the same columns.
 The columns after any later step are the same as those one or more times 3 board
 columns earlier, so nothing is calculated for widths 16 to 19. They have the
 same best columns at the right edge as widths 13 to 15, with the liberties that
 are added by each repeat. Going back uses the saved columns again and again until
 width 9. The columns of the smaller widths are found as described above.

 Proof that this gives the same result as calculating every width. The relative
 columns after a step are the columns with their shortfall, so without knowing how
 many liberties the best one has.

   1. The relative columns after a step only depend on the relative columns before
      it and on which pair of points is added, from the second board column on.
      Making columns, comparing them, only keeping one of a column and its upside
      down version, and extra_liberties(E) with the same E all only use
      differences in liberties. Dropping columns because of a stone on the top or
      bottom row only uses the stones, chains and joins. The rules of PRUNE_SIDES
      need to know if the point at the left is open, which is a part of each
      column. Two things are different in the first board column: PRUNE_SIDES does
      not apply when putting stones and the empty board is not dropped at the end.
   2. The increase in the liberties of the best column during a step also only
      depends on these.
   3. Let the relative columns at the right edge of widths a and a+p be the same.
      a is at least 1, so all steps after width a are at least in the second board
      column. By 1 the relative columns after each number of steps after width a
      are the same as those after that number of steps after width a+p. That
      includes the ones halfway through a board column. By 2 the liberties of the
      best column differ by the same amount for all these steps. So everything
      after width a repeats every p board columns.
   4. The right edge of a width uses the columns with 1 chain and the wanted number
      of liberties. For the maximum the relative columns decide which these are. If
      wanted liberties are given the repeat is only used if these also increase by
      the liberties of one repeat.
   5. Going back over a step uses the relative columns before the step, the
      increase in the liberties of the best column, the pair of points, the rules
      of PRUNE_SIDES and what was found up to there. By 3 these are the same if the
      columns come from one or more repeats earlier. So the search follows exactly
      the same columns.

 So this is correct with and without PRUNE_SIDES, and also for the search with
 extra_liberties(E). The only assumption is that columns with the same signature
 and the same number of columns are the same (--paranoid really compares them). If
 that were wrong a width could get a wrong maximum. Then the search most likely
 finds no board for it, and it never results in a wrong board since the liberties
 of every board are counted again.

 It can happen that none of the best columns comes from a single group: it was
 dropped for an equally good column that does not. For that the search can be
 repeated with extra_liberties(E), E >= 1. A column is then only dropped if the
 other one has at least E liberties more than needed to cover it. Suppose a group
 that follows the rules for the top and bottom row has M liberties. If one of its
 columns were dropped, the column it is dropped for has E liberties to spare for
 that group. As shown above liberties(H) + e never goes down, so at the right edge
 there would be a column with 1 chain and at least M+E liberties. So if the maximum
 of the run with E is less than M+E all columns of all these groups are kept, and
 the search finds one if there is any. And no group has more than M liberties, so
 if any group has M liberties there also is one that follows the rules.

 M is the maximum of the run with E = 0. The run with E = 1 can have a higher
 maximum, since it can also keep more combinations that are not a single group.
 Then E has to be increased until the maximum is less than M+E. This always works
 since the maximum can't be higher than without dropping any column. Nothing here
 uses what the maximum should be.
*/
class CountChains {
  public:
    // Which rows have a stone. Bit 0 is the top row
    typedef uint32_t Pattern;
    // One column in a single number, without the pattern. From low to high bit:
    //   closed:    one bit per row, 0 if the point is open, 1 otherwise
    //   joins:     one bit for each meeting place (upper, lower)
    //   chains:    number of chains
    //   shortfall: how many liberties it has less than reference_liberties_
    // The highest bit of the stored bytes is COVERED_MARK. It is not a part of
    // PackedColumn
    // For columns with the same pattern this means that a column can only be
    // covered by one with a lower (or the same) number
    typedef uint64_t PackedColumn;

    enum {
        MAX_HEIGHT		= sizeof(Pattern)*CHAR_BIT-1,	// 31
        JOIN_UPPER		= 1,
        JOIN_LOWER		= 2,
        JOIN_BITS		= 2,
        // PackedColumn has at least this many bits for the shortfall and
        // COVERED_MARK together
        MIN_SHORTFALL_BITS	= 7,
        // Columns of patterns that only differ in the top rows are stored
        // together
        NR_TOP_ROWS		= 5,
        NR_TOP_ROWS_PATTERNS	= 1 << NR_TOP_ROWS,		// 32
        // More pairs release memory earlier but there is more to administrate
        MAX_RELEASE_ROW_PAIRS	= 6,
        // Highest number of chains that BestColumns knows
        BEST_COLUMNS_CHAINS	= 4,
        // BestColumns has this many bits for each number
        BEST_COLUMNS_BITS	= 4,
        // In the last byte of a stored column: another column covers it
        COVERED_MARK		= 0x80,
        // Bytes read or written for each stored column can be more than needed
        SPARE_BYTES		= sizeof(PackedColumn),
        // This many are saved and compressed together
        LOWER_ROWS_PER_PART	= 256,
    };
    // For current_nr_steps_ if columns_ has nothing for the search
    static size_t const NOT_CURRENT = SIZE_MAX;
    // Set to false to put stones on the top and bottom row without restrictions.
    // Gives the same maximums but is slower
    static bool const PRUNE_SIDES = true;
    // Number of columns of a pattern that means "look in nr_if_many"
    static uint const MANY_COLUMNS = UINT16_MAX;

    CountChains(int height, uint nr_threads = 1, bool save_thread = true);
    ~CountChains();
    CountChains(CountChains const&) = delete;
    CountChains& operator=(CountChains const&) = delete;

    static uint max_height() { return MAX_HEIGHT; }
    // Estimated number of bytes needed for a given height
    static double expected_memory(int height);
    static int bytes_per_column(int height) {
        return (height + JOIN_BITS + chain_bits(height) + MIN_SHORTFALL_BITS + CHAR_BIT-1) / CHAR_BIT;
    }
    // Highest number of bytes that were really in use by this process
    static size_t peak_memory();

    // Go back to the empty board
    void clear();
    // Add the next board column at the right. If the columns repeat and enough was
    // saved for boards, this only looks up the result. See repeated_width()
    void add_board_column();
    // 0 if the last board column was calculated. Otherwise the calculated width
    // that has the same columns
    uint repeated_width() const {
        return save_width_ && width_ > last_calculated_width() ? calculated_width(width_) : 0;
    }

    uint height() const { return height_; }
    // Width of the board up to now
    uint width() const { return width_; }
    size_t nr_patterns() const { return nr_patterns_; }
    int bytes_per_column() const { return column_bytes_; }
    size_t nr_columns() const { return nr_columns_; }
    size_t nr_columns(Pattern pattern) const {
        size_t nr_stored = columns_.nr_by_pattern[pattern];
        return LIKELY(nr_stored != MANY_COLUMNS) ?
            nr_stored : columns_.nr_if_many.at(pattern);
    }
    // Of a pattern and its upside down version only the lowest one is used
    bool is_stored(Pattern pattern) const {
        return pattern <= upside_down(pattern);
    }
    // False if there is no way to have exactly one chain
    bool has_maximum() const { return maximum_ >= 0; }
    // Most liberties of all columns with one chain
    int maximum() const { return maximum_; }
    // Hash of all columns, with liberties relative to the best column
    uint64_t signature() const { return signature_; }
    // Only drop a column if the other one has at least this many liberties more
    // than needed to cover it. Keeps many more columns if this is not 0
    void extra_liberties(uint extra_liberties) { extra_liberties_ = extra_liberties; }

    // A board without its liberties
    struct Board {
        // False if no group was found. Then this is a board with several chains
        // that together have the wanted number of liberties
        bool is_one_group;
        // The stones in each board column. Empty if no column at the right edge
        // has the wanted number of liberties
        std::vector<Pattern> columns;
    };
    // From the empty board on save what is needed to find boards up to the given
    // width. This goes to a file without a name in the directory, or to memory if
    // directory is empty. wanted_liberties has the number of liberties the boards
    // must have for width 1, 2, ... Widths that are not in there get the maximum
    void save_for_boards(std::string const& directory, uint width,
                         std::vector<int> const& wanted_liberties);
    // Start to search a board with the wanted number of liberties for each of these
    // widths. Must be called after adding all these board columns, and only once
    void start_boards(std::vector<uint> const& widths);
    // Continue the search through one more board column, from right to left.
    // Returns the number of board columns that are still to do
    uint go_back_board_column();
    // How many columns the search is following
    size_t nr_followed_columns() const;
    // The boards for the widths given to start_boards(), when no board columns
    // are left to do
    std::vector<Board> boards();
    // Highest number of bytes that were saved at the same time for the boards
    size_t peak_saved_bytes() const { return peak_saved_bytes_; }
    // How long reading and writing saved columns took so far, as the average
    // of all threads
    double disk_wait_seconds() const {
        return disk_wait_nanoseconds_ / 1e9 / workers_.nr_threads();
    }
    static bool compresses_saved_columns();

    // Copies all columns of one pattern, bytes_per_column() for each, with
    // liberties relative to the best column
    void copy_columns(char* destination, Pattern pattern) const COLD;

  private:
    // Piece of memory with the columns of a number of lower_rows. It is aligned
    // to BYTES, so the start can be derived from the address of any column. The
    // size is BYTES, or more if the columns of a single lower_rows need that
    struct ColumnMemory {
        static size_t const BYTES = 1 << 20;
        // How many of these are allocated at the same time. There can be unused
        // memory between aligned allocations. If the system uses huge pages for all
        // memory these gaps really take memory, so there must be few allocations
        static size_t const ALLOCATED_TOGETHER = 32;
        // The size of a huge page on x86_64
        static size_t const ALLOCATION_ALIGNMENT = 1 << 21;

        size_t nr_bytes;
        // How many lower_rows still need it, plus one if a thread is filling it
        std::atomic<uint> nr_users;

        char* begin() { return reinterpret_cast<char *>(this) + _CACHE_LINE; }
        char* end()   { return reinterpret_cast<char *>(this) + nr_bytes - SPARE_BYTES; }
    };
    // All columns of one front
    struct ColumnSet {
        // Number of columns per pattern
        std::vector<uint16_t> nr_by_pattern;
        // Address of the columns of all patterns with these lower rows, nullptr
        // if there are none
        std::vector<char *> by_lower_rows;
        // Number of columns of the patterns with MANY_COLUMNS or more columns
        std::unordered_map<Pattern, size_t> nr_if_many;

        // Exchange the columns of two fronts without a temporary ColumnSet
        void swap(ColumnSet& other) {
            nr_by_pattern.swap(other.nr_by_pattern);
            by_lower_rows.swap(other.by_lower_rows);
            nr_if_many.swap(other.nr_if_many);
        }
        // Defined outside the class so it is not an inline function: nothing
        // speed critical calls it, the compiler may call it or inline it
        ~ColumnSet();
    };
    // A file that is gone when the program stops, however that happens
    class NamelessFile {
      public:
        // In memory if directory is empty. The time spent in write and read is
        // added to wait_nanoseconds
        NamelessFile(std::string const& directory,
                     std::atomic<uint64_t>& wait_nanoseconds);
        ~NamelessFile() { close(fd_); }
        NamelessFile(NamelessFile const&) = delete;
        NamelessFile& operator=(NamelessFile const&) = delete;

        void write(char const* bytes, size_t nr_bytes, size_t offset);
        void read(char* bytes, size_t nr_bytes, size_t offset) const;

      private:
        std::string place_;
        std::atomic<uint64_t>& wait_nanoseconds_;
        int fd_;
    };
    // Adds how long it exists to nanoseconds
    class AddElapsedTime {
      public:
        AddElapsedTime(std::atomic<uint64_t>& nanoseconds) :
            nanoseconds_(nanoseconds),
            begin_{std::chrono::steady_clock::now()} {}
        ~AddElapsedTime() {
            nanoseconds_ += std::chrono::duration_cast<std::chrono::nanoseconds>
                (std::chrono::steady_clock::now() - begin_).count();
        }
        AddElapsedTime(AddElapsedTime const&) = delete;
        AddElapsedTime& operator=(AddElapsedTime const&) = delete;

      private:
        std::atomic<uint64_t>& nanoseconds_;
        std::chrono::steady_clock::time_point const begin_;
    };
    // A ColumnSet in the file
    struct SavedColumnSet {
        // The columns of LOWER_ROWS_PER_PART lower_rows
        struct Part {
            size_t offset, nr_bytes;
            // Different from nr_bytes if the part is compressed
            size_t nr_uncompressed_bytes;
        };
        std::vector<Part> parts;
        // How many steps were done since the empty board
        size_t nr_steps;
        // Where its first part can be in the file
        size_t begin_offset;
    };
    // A column and the board at the right of it
    struct RightPart {
        Pattern pattern;
        PackedColumn column;
        // For each row of the front 0 if there is no stone, otherwise a number.
        // Stones that are connected by the stones at the right have the same
        // number
        std::array<uint8_t, MAX_HEIGHT> chain_nrs;
        // The stones in each board column, only for the known points
        std::array<Pattern, MAX_HEIGHT> board;

        bool operator<(RightPart const& other) const {
            return
                std::tie(      pattern,       column,       chain_nrs,       board) <
                std::tie(other.pattern, other.column, other.chain_nrs, other.board);
        }
        bool has_same_front(RightPart const& other) const {
            return
                std::tie(      pattern,       column,       chain_nrs) ==
                std::tie(other.pattern, other.column, other.chain_nrs);
        }
    };
    // The search for a board of one width
    struct BoardSearch {
        uint width;
        // False once it is known that there is no single group. Then any board is
        // good and there is only one right part
        bool one_group;
        std::vector<RightPart> right_parts;
    };
    // About the columns after the last step of a board column
    struct RightEdge {
        uint64_t signature;
        size_t nr_columns;
        int maximum;
        // The columns with 1 chain and the wanted number of liberties
        std::vector<RightPart> right_parts;
    };
    // Runs functions on all threads
    class Workers {
      public:
        Workers(uint nr_threads, bool save_thread);
        ~Workers();
        uint nr_threads() const { return nr_threads_; }
        // Call function(thread_nr) once in every thread and wait until all
        // are done. Throws the first exception any thread had
        void run(std::function<void(uint)> const& function);

      private:
        void thread_loop(uint thread_nr);
        void call_function(uint thread_nr);

        uint const nr_threads_;
        // 1 if the calling thread also does work
        uint const save_thread_;
        std::vector<std::thread> threads_;
        std::mutex mutex_;
        std::condition_variable start_condition_;
        std::condition_variable done_condition_;
        std::function<void(uint)> const* function_ = nullptr;
        // Counts calls to run()
        uint64_t nr_calls_ = 0;
        uint nr_busy_ = 0;
        bool stop_ = false;
        std::exception_ptr exception_;
    };
    // The point that gets added
    struct Point {
        int row;
        Pattern stone;
        // On the top or bottom row and PRUNE_SIDES applies
        bool prune_sides;
        // Last point of the board column
        bool is_last;
        // The neighbours above and below in the same board column are known
        bool knows_upper, knows_lower;
        // The known neighbours at the left, above and below, as rows
        Pattern neighbours;
        // First row after each meeting place once the point has been added
        Pattern run_starts;
        // The join bit that is not changed by this point
        uint kept_join;
        // The new join bit, set if there is a stone at the left of a new stone
        // and also in the row join_neighbour
        uint new_join;
        Pattern join_neighbour;
        // A single column cannot get more liberties than this
        uint max_new_liberties;
    };
    // The points that get added together: row and height-1-row, or only the
    // middle row
    struct PointPair {
        std::vector<Point> points;
        // Rows of these points
        Pattern stones;
        // The power of 3 that is the weight of the digit for these rows in the
        // release number, 0 if they do not influence the release number
        uint release_digit_weight;
    };
    // All lower_rows with the same release number:
    // lower_rows_in_release_order_[begin ... end-1]
    struct LowerRowsReleasedTogether {
        size_t begin, end;
    };
    typedef std::vector<PackedColumn> PackedColumns;
    // The best columns of one pattern. A closed point is touched from the left if
    // it is empty and no stone of the front is next to it. Each member has 4
    // numbers of BEST_COLUMNS_BITS bits, for the columns with 1, at most 2, at
    // most 3 and any number of chains. Each is a minimum over these columns, with
    // the shortfall relative to min_shortfall_. The highest number that fits means
    // that or more, or that there are no such columns
    struct BestColumns {
        uint16_t shortfall;
        uint16_t shortfall_and_touched_from_left;
    };
    // One byte for each row
    struct RowBytes {
        __m128i rows_0_to_15, rows_16_to_31;
    };
    // What one more stone in a certain row does to the columns of a pattern
    struct ExtraStone {
        // The rows whose point can't be open anymore
        Pattern closes;
        // If there is a stone directly above and below that is always connected to
        // the extra stone
        bool connects_above, connects_below;
        // If there is a meeting place between the extra stone and a stone above or
        // below: the join that connects these, as it is in PackedColumn. Otherwise 0
        PackedColumn join_above, join_below;
        // The joins at meeting places that are not next to the extra stone
        PackedColumn other_joins;
    };
    // The columns with one more stone in a certain row
    struct ColumnsWithExtraStone {
        char const *begin, *end;
        // They are stored for the upside down version of the pattern
        bool is_upside_down;
        ExtraStone extra_stone;
    };
    // ColumnsBeingMade::finished[begin ... end-1]
    struct PartOfFinishedColumns {
        size_t begin, end;
    };
    // The columns that one thread is making
    struct CACHE_ALIGNED ColumnsBeingMade {
        // The memory that is being filled with finished columns
        ColumnMemory* memory = nullptr;
        char* first_unused_byte = nullptr;
        // Index says which rows of the point pair have a stone: 1 for the first
        // point plus 2 for the second point
        std::array<PackedColumns, 4> before_points, after_first_point, after_all_points;
        // Columns of all patterns with one or a few lower_rows
        PackedColumns finished;
        // Which part of finished belongs to each of these patterns
        std::array<PartOfFinishedColumns, 4*NR_TOP_ROWS_PATTERNS> finished_by_pattern;
        // About all columns this thread made
        size_t nr_columns;
        uint min_shortfall;
        int maximum;
        uint64_t signature;
    };

    Pattern upside_down(Pattern pattern) const {
        pattern = (pattern >> 1 & 0x55555555) | (pattern & 0x55555555) << 1;
        pattern = (pattern >> 2 & 0x33333333) | (pattern & 0x33333333) << 2;
        pattern = (pattern >> 4 & 0x0f0f0f0f) | (pattern & 0x0f0f0f0f) << 4;
        return __builtin_bswap32(pattern) >> (32 - height_);
    }
    PackedColumn upside_down_column(PackedColumn column) const {
        PackedColumn joins = column >> height_;
        return
            (column & ~low_bits(height_+JOIN_BITS)) |
            (joins & JOIN_UPPER) << (height_+1) |
            (joins & JOIN_LOWER) >> 1 << height_ |
            upside_down(column & all_rows_);
    }
    // Bits needed for the number of chains. The front has at most 3 parts
    // between meeting places, so at most (height+3)/2 runs
    static int chain_bits(int height) {
        return CHAR_BIT*sizeof(uint) - clz(static_cast<uint>((height+3)/2));
    }
    static PackedColumn low_bits(int bits) {
        return (static_cast<PackedColumn>(1) << bits) - 1;
    }
    PackedColumn pack(Pattern closed_points, uint joins, uint nr_chains, uint shortfall) const {
        return
            closed_points |
            static_cast<PackedColumn>(joins)     << height_ |
            static_cast<PackedColumn>(nr_chains) << chains_shift_ |
            static_cast<PackedColumn>(shortfall) << shortfall_shift_;
    }
    Pattern closed_points(PackedColumn column) const { return column & all_rows_; }
    uint nr_open_points(PackedColumn column) const {
        return __builtin_popcount(~column & all_rows_);
    }
    uint joins (PackedColumn column) const { return column >> height_ & 3; }
    uint nr_chains_of(PackedColumn column) const {
        return column >> chains_shift_ & max_storable_chains_;
    }
    uint shortfall(PackedColumn column) const { return column >> shortfall_shift_; }

    PackedColumn load_column(char const* address) const {
        PackedColumn column;
        std::memcpy(&column, address, sizeof(column));
        return column & column_mask_;
    }
    // Overwrites SPARE_BYTES - column_bytes_ bytes after the column
    static void store_column(char* address, PackedColumn column) {
        std::memcpy(address, &column, sizeof(column));
    }

    static size_t lower_rows_of(Pattern pattern) { return pattern / NR_TOP_ROWS_PATTERNS; }
    // Number of patterns with the same lower rows
    size_t nr_top_rows_patterns() const {
        return std::min<size_t>(nr_patterns_, NR_TOP_ROWS_PATTERNS);
    }
    // Number of patterns of the lower rows
    size_t nr_lower_rows() const { return nr_patterns_ / nr_top_rows_patterns(); }
    // Where the columns of pattern are in columns_
    char const* address_of_columns(Pattern pattern) const;

    // Where the program is, for error messages
    std::string board_position() const COLD;
    void throw_does_not_fit(uint nr_chains, uint shortfall) const COLD NORETURN;

    PointPair make_point_pair(int first_point) const;
    void make_release_order();
    uint release_digit_weight(int upper_row) const;

    ColumnMemory* new_column_memory(size_t nr_bytes);
    void release_column_memory(ColumnMemory* column_memory);
    // Set columns to nullptr after giving back its memory
    void release_columns(char*& columns);
    char* reserve_column_memory(ColumnsBeingMade& being_made, size_t nr_bytes);
    void stop_filling_column_memory(ColumnsBeingMade& being_made);
    void store_finished_columns(ColumnsBeingMade& being_made, size_t lower_rows,
                                PartOfFinishedColumns const* finished_by_top_rows);

    // Append all columns of pattern to columns
    void load_columns(Pattern pattern, PackedColumns& columns) const;
    int nr_runs(Pattern pattern, Point const& point) const {
        return __builtin_popcount(pattern & ~(pattern << 1 & ~point.run_starts));
    }
    void add_empty(Point const& point, Pattern pattern,
                   PackedColumns const& columns_before, PackedColumns& columns_after) const HOT;
    void add_stone(Point const& point, Pattern pattern,
                   PackedColumns const& columns_before, PackedColumns& columns_after) const HOT;
    // F and G have the same pattern, and G has at least one chain
    bool covers(PackedColumn f, PackedColumn g) const;
    void drop_covered_by_same_pattern(PackedColumns& columns) const HOT;

    void add_point_pair(PointPair const& pair);
    void add_point_pair_to_lower_rows(PointPair const& pair, size_t lower_rows,
                                      ColumnsBeingMade& being_made) HOT;
    void add_point_pair_to_pattern(PointPair const& pair, Pattern pattern,
                                   uint points_in_lower_rows,
                                   ColumnsBeingMade& being_made) HOT;
    // Drop columns that can never get exactly one chain because one of the chains
    // is only a stone on the top or bottom row. last_point is the last one added
    void drop_unconnectable_edge_stones(Pattern pattern, Point const& last_point,
                                        PackedColumns& columns) const;

    // The points without a stone that no stone of the pattern is next to
    Pattern untouched_points(Pattern pattern, Pattern run_starts) const {
        return all_rows_ & ~(pattern | (pattern << 1 & ~run_starts) | (pattern & ~run_starts) >> 1);
    }
    static RowBytes bytes_of_rows(Pattern rows);
    static RowBytes minus_nr_closed(Pattern open_points, Pattern run_starts);
    // Find the best columns of all patterns
    void fill_best_columns(Pattern run_starts) HOT;
    // run_starts are the first rows after each meeting place
    ExtraStone make_extra_stone(Pattern pattern, int row, Pattern run_starts) const;
    ColumnsWithExtraStone columns_with_extra_stone(Pattern pattern, int row, Pattern run_starts) const;
    // Is g covered by one of the columns that have one more stone ?
    bool is_covered(PackedColumn g, ColumnsWithExtraStone const& with_extra_stone) const HOT;
    // Set COVERED_MARK in the columns of pattern that are covered by a column with
    // one more stone. columns is the address of the first one
    void mark_covered(Pattern pattern, Pattern run_starts, char* columns) const HOT;
    // Do that for all patterns
    void mark_all_covered(Pattern run_starts);
    // Remove the columns with COVERED_MARK and make the best column the reference
    void drop_marked_columns(bool board_column_done) HOT;
    // Add a pair of points and drop columns
    void do_step(size_t pair_nr);

    // nr_steps is the number of steps done since the empty board
    void save_columns(size_t nr_steps);
    void make_columns_after(size_t nr_steps);
    // Make a saved column set the current one
    void load_saved_columns(SavedColumnSet const& saved);
    void forget_last_saved_columns();
    // How many liberties a board of this width must have
    int wanted_liberties(uint width) const {
        return width <= wanted_liberties_.size() ? wanted_liberties_[width-1] : right_edges_[width-1].maximum;
    }
    // Look if the last board column has the same columns as an earlier one
    void find_repeat();
    // Check that the board columns that were calculated after finding a repeat
    // are the same as those before it
    void check_repeat() const;
    // Add a board column that is the same as an earlier one
    void repeat_board_column();
    // After this width nothing needs to be calculated
    uint last_calculated_width() const {
        return repeat_period_ ? first_repeated_width_ + 2 * repeat_period_ : UINT_MAX;
    }
    // The width in the last calculated period that has the same columns as this
    // higher width
    uint calculated_width(uint width) const {
        return last_calculated_width() - (repeat_period_-1) +
            (width - last_calculated_width() - 1) % repeat_period_;
    }
    int liberties_per_repeat() const {
        size_t nr_steps = first_repeated_width_ * point_pairs_.size();
        return
            reference_liberties_after_[nr_steps + repeat_period_ * point_pairs_.size()] -
            reference_liberties_after_[nr_steps];
    }
    // The columns with 1 chain and this number of liberties at the right edge
    std::vector<RightPart> right_edge_parts(int liberties);
    RightPart upside_down_right_part(RightPart const& right_part) const;
    // Go from the front after adding point to the front before that, which has
    // this pattern. Returns false if the board can't become a single group
    bool remove_point(Point const& point, bool has_stone, Pattern pattern,
                      std::array<uint8_t, MAX_HEIGHT>& chain_nrs) const;
    // Add the right parts for the columns in columns_ that become right_part by
    // adding pair in the given board column.
    void find_previous(PointPair const& pair, uint board_column,
                       uint lost_shortfall, bool one_group,
                       RightPart const& right_part,
                       std::vector<RightPart>& previous) const;
    // Move all searches one step back, to the front of columns_
    void go_back(std::vector<BoardSearch>& searches, size_t step);

    int const height_;
    size_t const nr_patterns_;
    Pattern const all_rows_;
    int chains_shift_, shortfall_shift_, column_bytes_;
    uint max_storable_chains_, max_storable_shortfall_;
    PackedColumn column_mask_;
    std::vector<PointPair> point_pairs_;

    // Release number of lower_rows: each of some pairs of rows (row and
    // height-1-row) has no stones (0), 2 stones (1) or one stone (2). These are
    // the digits of a number with base 3. So a pattern and its upside down
    // version have the same release number. Adding a pair of points only needs
    // columns with release numbers that differ in at most one digit. By going
    // through the release numbers one by one the memory of the previous front is
    // released while the next one is made
    int nr_release_row_pairs_;
    std::vector<uint> lower_rows_in_release_order_;
    // Index is the release number
    std::vector<LowerRowsReleasedTogether> released_together_;

    ColumnSet columns_, next_columns_;
    size_t nr_columns_;
    // A column has reference_liberties_ - shortfall liberties
    int reference_liberties_;
    uint min_shortfall_;
    uint width_;
    int nr_points_done_;
    int maximum_;
    uint64_t signature_;
    uint extra_liberties_ = 0;

    // Board columns up to this width are saved to find boards
    uint save_width_;
    size_t save_interval_;
    std::unique_ptr<NamelessFile> file_;
    // The last one is always at the end of the used part of the file
    std::vector<SavedColumnSet> saved_column_sets_;
    // Width first_repeated_width_ + repeat_period_ has the same columns as
    // first_repeated_width_. repeat_period_ is 0 if this is not used
    uint first_repeated_width_ = 0, repeat_period_ = 0;
    std::atomic<size_t> end_offset_;
    size_t peak_saved_bytes_ = 0;
    // Time in reads and writes of saved columns, summed over all threads
    std::atomic<uint64_t> disk_wait_nanoseconds_{0};
    // Index is the number of steps since the empty board
    std::vector<int> reference_liberties_after_;
    // Index is the width - 1
    std::vector<int> wanted_liberties_;
    std::vector<RightEdge> right_edges_;

    // The search for boards
    std::vector<uint> board_widths_;
    std::vector<BoardSearch> searches_;
    // The searches are at the columns after this many steps
    size_t nr_steps_to_do_ = 0;
    // During the search columns_ are the columns after this many steps
    size_t current_nr_steps_ = NOT_CURRENT;

    // Index is the pattern
    BestColumns* best_columns_ = nullptr;

    std::vector<ColumnsBeingMade> being_made_by_thread_;
    std::mutex mutex_;		// Protects nr_if_many and the next members
    std::vector<ColumnMemory *> unused_column_memory_;
    // Memory for ColumnMemory::ALLOCATED_TOGETHER times a ColumnMemory of
    // ColumnMemory::BYTES each. Only freed by the destructor
    std::vector<char *> allocations_;
    // How many ColumnMemory at the end of the last allocation were never used
    size_t nr_never_used_ = 0;
    // Last since threads must be gone before the rest is destroyed
    Workers workers_;
};

/* ========================================================================= */

CountChains::Workers::Workers(uint nr_threads, bool save_thread) :
    nr_threads_{nr_threads},
    save_thread_{save_thread ? 1U : 0U}
{
    if (nr_threads < 1)
        throw std::out_of_range("Need at least 1 thread");
    if (nr_threads > CountLiberties::MAX_THREADS)
        throw std::out_of_range("Cannot use more than " + std::to_string(CountLiberties::MAX_THREADS) + " threads");
    for (uint thread_nr = save_thread_; thread_nr < nr_threads_; ++thread_nr)
        threads_.emplace_back(&Workers::thread_loop, this, thread_nr);
}

CountChains::Workers::~Workers() {
    {
        std::unique_lock<std::mutex> lock{mutex_};
        stop_ = true;
    }
    start_condition_.notify_all();
    for (auto& thread: threads_) thread.join();
}

void CountChains::Workers::call_function(uint thread_nr) {
    try {
        (*function_)(thread_nr);
    } catch(...) {
        std::unique_lock<std::mutex> lock{mutex_};
        if (!exception_) exception_ = std::current_exception();
    }
}

void CountChains::Workers::thread_loop(uint thread_nr) {
    uint64_t nr_calls_done = 0;
    while (true) {
        {
            std::unique_lock<std::mutex> lock{mutex_};
            start_condition_.wait(lock, [&]{ return stop_ || nr_calls_ != nr_calls_done; });
            if (stop_) return;
            nr_calls_done = nr_calls_;
        }
        call_function(thread_nr);
        std::unique_lock<std::mutex> lock{mutex_};
        if (--nr_busy_ == 0) done_condition_.notify_one();
    }
}

void CountChains::Workers::run(std::function<void(uint)> const& function) {
    {
        std::unique_lock<std::mutex> lock{mutex_};
        function_ = &function;
        nr_busy_  = threads_.size();
        ++nr_calls_;
    }
    start_condition_.notify_all();
    if (save_thread_) call_function(0);
    std::unique_lock<std::mutex> lock{mutex_};
    done_condition_.wait(lock, [&]{ return nr_busy_ == 0; });
    if (exception_) {
        std::exception_ptr exception;
        std::swap(exception, exception_);
        std::rethrow_exception(exception);
    }
}

/* ========================================================================= */

CountChains::CountChains(int height, uint nr_threads, bool save_thread) :
    height_{height >= 1 && height <= MAX_HEIGHT ? height :
            throw std::out_of_range("Height must be between 1 and " + std::to_string(MAX_HEIGHT))},
    nr_patterns_{static_cast<size_t>(1) << height},
    all_rows_{static_cast<Pattern>(nr_patterns_ - 1)},
    workers_{nr_threads, save_thread}
{
    chains_shift_           = height_ + JOIN_BITS;
    shortfall_shift_        = chains_shift_ + chain_bits(height_);
    column_bytes_           = bytes_per_column(height_);
    max_storable_chains_    = low_bits(chain_bits(height_));
    max_storable_shortfall_ = low_bits(column_bytes_ * CHAR_BIT - 1 - shortfall_shift_);
    // Everything except COVERED_MARK
    column_mask_            = low_bits(column_bytes_ * CHAR_BIT - 1);

    make_release_order();
    for (int point=0; point < height_; point += 2)
        point_pairs_.emplace_back(make_point_pair(point));

    for (auto column_set: {&columns_, &next_columns_}) {
        column_set->nr_by_pattern.resize(nr_patterns_);
        column_set->by_lower_rows.resize(nr_lower_rows());
    }
    being_made_by_thread_.resize(workers_.nr_threads());

    void* address;
    if (posix_memalign(&address, PAGE_SIZE, nr_patterns_ * sizeof(*best_columns_)))
        throw std::runtime_error("Not enough memory for the best columns of height " + std::to_string(height_));
    best_columns_ = static_cast<BestColumns *>(address);

    clear();
}

CountChains::ColumnSet::~ColumnSet() = default;

CountChains::~CountChains() {
    for (auto& being_made: being_made_by_thread_) stop_filling_column_memory(being_made);
    for (auto column_set: {&columns_, &next_columns_})
        for (auto& columns: column_set->by_lower_rows) release_columns(columns);
    for (auto allocation: allocations_) free(allocation);
    free(best_columns_);
}

void CountChains::clear() {
    for (auto& being_made: being_made_by_thread_) stop_filling_column_memory(being_made);
    for (auto column_set: {&columns_, &next_columns_}) {
        for (auto& columns: column_set->by_lower_rows) release_columns(columns);
        std::fill(column_set->nr_by_pattern.begin(), column_set->nr_by_pattern.end(), 0);
        column_set->nr_if_many.clear();
    }

    width_ = 0;
    save_width_ = 0;
    nr_points_done_ = 0;
    maximum_ = -1;
    signature_ = 0;
    reference_liberties_ = 0;
    min_shortfall_ = 0;
    nr_columns_ = 1;

    // The left edge of the board: no stones and nothing that can still become a
    // liberty
    auto& being_made = being_made_by_thread_[0];
    columns_.by_lower_rows[0] = reserve_column_memory(being_made, column_bytes_);
    store_column(columns_.by_lower_rows[0], pack(all_rows_, 0, 0, 0));
    columns_.nr_by_pattern[0] = 1;
    stop_filling_column_memory(being_made);
}

double CountChains::expected_memory(int height) {
    // The best columns, and for both column sets the number of columns per
    // pattern and the addresses in by_lower_rows
    double fixed_bytes = std::pow(2., height) *
        (sizeof(*best_columns_) + 2*sizeof(uint16_t) + 2*sizeof(char *) / NR_TOP_ROWS_PATTERNS);
    // Measured: about 83 million columns in memory at height 24 and 2.15 times
    // as many for each extra row
    double nr_columns = 83e6 * std::pow(2.15, height - 24);
    return fixed_bytes + nr_columns * bytes_per_column(height);
}

size_t CountChains::peak_memory() {
    struct rusage usage;
    if (getrusage(RUSAGE_SELF, &usage)) return 0;
    // KiB on linux
    return static_cast<size_t>(usage.ru_maxrss) * 1024;
}

std::string CountChains::board_position() const {
    return "height " + std::to_string(height_) +
        ", width " + std::to_string(width_) +
        ", point " + std::to_string(nr_points_done_ + 1);
}

void CountChains::throw_does_not_fit(uint nr_chains, uint shortfall) const {
    throw std::overflow_error
        (nr_chains > max_storable_chains_ ?
         "A column with " + std::to_string(nr_chains) + " chains does not fit at " + board_position() + " (at most " + std::to_string(max_storable_chains_) + ")" :
         "A column with " + std::to_string(shortfall) + " liberties less than the best does not fit at " + board_position() + " (at most " + std::to_string(max_storable_shortfall_) + ")");
}

/* ========================================================================= */

auto CountChains::make_point_pair(int first_point) const -> PointPair {
    PointPair pair;
    pair.stones = 0;
    for (int point_nr = first_point; point_nr < first_point+2 && point_nr < height_; ++point_nr) {
        bool from_top = point_nr % 2 == 0;
        Point point;
        point.row     = from_top ? point_nr/2 : height_-1 - point_nr/2;
        point.stone   = static_cast<Pattern>(1) << point.row;
        point.prune_sides = PRUNE_SIDES && height_ >= 3 && first_point == 0;
        point.is_last = point_nr == height_-1;
        point.knows_upper = point.row > 0         && (from_top  || point.is_last);
        point.knows_lower = point.row < height_-1 && (!from_top || point.is_last);
        point.neighbours = point.stone |
            (point.knows_upper ? point.stone >> 1 : 0) |
            (point.knows_lower ? point.stone << 1 : 0);
        point.max_new_liberties = __builtin_popcount(point.neighbours);
        point.run_starts = 0;
        point.kept_join = point.new_join = 0;
        point.join_neighbour = 0;
        if (!point.is_last) {
            // How many rows are already in the newest board column
            int nr_new_top_rows = point_nr/2+1, nr_new_bottom_rows = (point_nr+1)/2;
            point.run_starts = static_cast<Pattern>(1) << nr_new_top_rows;
            if (nr_new_bottom_rows) point.run_starts |= static_cast<Pattern>(1) << (height_-nr_new_bottom_rows);
            point.kept_join = from_top ? JOIN_LOWER : JOIN_UPPER;
            point.new_join  = from_top ? JOIN_UPPER : JOIN_LOWER;
            point.join_neighbour = from_top ? point.stone << 1 : point.stone >> 1;
        }
        pair.points.emplace_back(point);
        pair.stones |= point.stone;
    }
    pair.release_digit_weight = release_digit_weight(first_point/2);
    return pair;
}

// The release number does not depend on the top rows, so all patterns with the
// same lower rows have the same release number
uint CountChains::release_digit_weight(int upper_row) const {
    if (upper_row < NR_TOP_ROWS || upper_row >= NR_TOP_ROWS + nr_release_row_pairs_)
        return 0;
    uint digit_weight = 1;
    while (--upper_row >= NR_TOP_ROWS) digit_weight *= 3;
    return digit_weight;
}

void CountChains::make_release_order() {
    nr_release_row_pairs_ = std::min(std::max(height_ / 2 - NR_TOP_ROWS, 0), static_cast<int>(MAX_RELEASE_ROW_PAIRS));
    size_t nr_release_numbers = 1;
    for (int i=0; i<nr_release_row_pairs_; ++i) nr_release_numbers *= 3;

    // Sort all lower_rows by release number with a counting sort
    std::vector<uint16_t> release_numbers(nr_lower_rows());
    std::vector<size_t> next_index(nr_release_numbers+1);
    for (size_t lower_rows = 0; lower_rows < nr_lower_rows(); ++lower_rows) {
        Pattern pattern = lower_rows * NR_TOP_ROWS_PATTERNS;
        uint release_number = 0;
        for (int row = NR_TOP_ROWS; row < NR_TOP_ROWS + nr_release_row_pairs_; ++row) {
            bool upper_stone = pattern >> row & 1;
            bool lower_stone = pattern >> (height_-1-row) & 1;
            release_number += release_digit_weight(row) *
                (upper_stone != lower_stone ? 2 : upper_stone);
        }
        release_numbers[lower_rows] = release_number;
        ++next_index[release_number+1];
    }
    for (size_t release_number = 0; release_number < nr_release_numbers; ++release_number) {
        next_index[release_number+1] += next_index[release_number];
        released_together_.emplace_back
            (LowerRowsReleasedTogether{next_index[release_number], next_index[release_number+1]});
    }
    lower_rows_in_release_order_.resize(nr_lower_rows());
    for (size_t lower_rows = 0; lower_rows < nr_lower_rows(); ++lower_rows)
        lower_rows_in_release_order_[next_index[release_numbers[lower_rows]]++] = lower_rows;
}

/* ========================================================================= */

// The caller counts as one user
auto CountChains::new_column_memory(size_t nr_bytes) -> ColumnMemory* {
    auto allocate = [this](size_t alignment, size_t nr_allocated_bytes) {
        void* allocated;
        if (posix_memalign(&allocated, alignment, nr_allocated_bytes))
            throw std::runtime_error("Not enough memory at " + board_position());
        return static_cast<char *>(allocated);
    };
    char* address;
    if (nr_bytes == ColumnMemory::BYTES) {
        std::unique_lock<std::mutex> lock{mutex_};
        if (!unused_column_memory_.empty()) {
            auto column_memory = unused_column_memory_.back();
            unused_column_memory_.pop_back();
            column_memory->nr_users = 1;
            return column_memory;
        }
        if (nr_never_used_ == 0) {
            // So that adding the allocation can't fail
            allocations_.reserve(allocations_.size() + 1);
            allocations_.emplace_back(allocate(ColumnMemory::ALLOCATION_ALIGNMENT, ColumnMemory::ALLOCATED_TOGETHER * ColumnMemory::BYTES));
            nr_never_used_ = ColumnMemory::ALLOCATED_TOGETHER;
        }
        address = allocations_.back() + (ColumnMemory::ALLOCATED_TOGETHER - nr_never_used_) * ColumnMemory::BYTES;
        --nr_never_used_;
    } else
        address = allocate(ColumnMemory::BYTES, nr_bytes);
    auto column_memory = new(address) ColumnMemory;
    column_memory->nr_bytes = nr_bytes;
    column_memory->nr_users = 1;
    return column_memory;
}

// One of the users does not need this memory anymore
void CountChains::release_column_memory(ColumnMemory* column_memory) {
    if (--column_memory->nr_users) return;
    if (column_memory->nr_bytes == ColumnMemory::BYTES) {
        std::unique_lock<std::mutex> lock{mutex_};
        unused_column_memory_.emplace_back(column_memory);
    } else
        free(column_memory);
}

void CountChains::release_columns(char*& columns) {
    if (!columns) return;
    release_column_memory(reinterpret_cast<ColumnMemory *>
                          (reinterpret_cast<uintptr_t>(columns) & ~static_cast<uintptr_t>(ColumnMemory::BYTES-1)));
    columns = nullptr;
}

void CountChains::stop_filling_column_memory(ColumnsBeingMade& being_made) {
    if (being_made.memory) release_column_memory(being_made.memory);
    being_made.memory = nullptr;
    being_made.first_unused_byte = nullptr;
}

// Get memory for the columns of one lower_rows
char* CountChains::reserve_column_memory(ColumnsBeingMade& being_made, size_t nr_bytes) {
    if (!being_made.memory ||
        static_cast<size_t>(being_made.memory->end() - being_made.first_unused_byte) < nr_bytes) {
        stop_filling_column_memory(being_made);
        size_t nr_bytes_with_overhead = _CACHE_LINE + nr_bytes + SPARE_BYTES;
        if (nr_bytes_with_overhead > ColumnMemory::BYTES)
            // This memory is for one lower_rows only
            return new_column_memory(nr_bytes_with_overhead)->begin();
        being_made.memory = new_column_memory(ColumnMemory::BYTES);
        being_made.first_unused_byte = being_made.memory->begin();
    }
    char* columns = being_made.first_unused_byte;
    being_made.first_unused_byte += nr_bytes;
    ++being_made.memory->nr_users;
    return columns;
}

// Store the columns of all patterns with these lower rows in next_columns_.
// finished_by_top_rows says for each pattern of the top rows which part of
// being_made.finished it has
void CountChains::store_finished_columns(ColumnsBeingMade& being_made, size_t lower_rows,
                                         PartOfFinishedColumns const* finished_by_top_rows) {
    size_t nr_columns = 0;
    for (size_t top_rows = 0; top_rows < nr_top_rows_patterns(); ++top_rows) {
        Pattern pattern = lower_rows * NR_TOP_ROWS_PATTERNS + top_rows;
        size_t nr_pattern_columns = finished_by_top_rows[top_rows].end - finished_by_top_rows[top_rows].begin;
        nr_columns += nr_pattern_columns;
        if (UNLIKELY(nr_pattern_columns >= MANY_COLUMNS)) {
            std::unique_lock<std::mutex> lock{mutex_};
            next_columns_.nr_if_many[pattern] = nr_pattern_columns;
            nr_pattern_columns = MANY_COLUMNS;
        }
        next_columns_.nr_by_pattern[pattern] = nr_pattern_columns;
    }
    being_made.nr_columns += nr_columns;
    if (!nr_columns) {
        next_columns_.by_lower_rows[lower_rows] = nullptr;
        return;
    }
    char* column_address = reserve_column_memory(being_made, nr_columns * column_bytes_);
    next_columns_.by_lower_rows[lower_rows] = column_address;
    for (size_t top_rows = 0; top_rows < nr_top_rows_patterns(); ++top_rows)
        for (size_t i = finished_by_top_rows[top_rows].begin; i < finished_by_top_rows[top_rows].end; ++i) {
            store_column(column_address, being_made.finished[i]);
            column_address += column_bytes_;
        }
}

char const* CountChains::address_of_columns(Pattern pattern) const {
    size_t lower_rows = lower_rows_of(pattern);
    size_t nr_columns_before = 0;
    if (nr_patterns_ >= NR_TOP_ROWS_PATTERNS && columns_.nr_if_many.empty()) {
        // Always looking at all patterns of the top rows is faster since the
        // compiler can then do several at the same time
        auto const* nr_by_top_rows = &columns_.nr_by_pattern[lower_rows * NR_TOP_ROWS_PATTERNS];
        uint const top_rows = pattern % NR_TOP_ROWS_PATTERNS;
        for (uint before = 0; before < NR_TOP_ROWS_PATTERNS; ++before)
            nr_columns_before += before < top_rows ? nr_by_top_rows[before] : 0;
    } else
        for (Pattern before = lower_rows * NR_TOP_ROWS_PATTERNS; before < pattern; ++before)
            nr_columns_before += nr_columns(before);
    return columns_.by_lower_rows[lower_rows] + nr_columns_before * column_bytes_;
}

void CountChains::load_columns(Pattern pattern, PackedColumns& columns) const {
    Pattern stored_pattern = std::min(pattern, upside_down(pattern));
    size_t nr_loaded = nr_columns(stored_pattern);
    if (!nr_loaded) return;
    char const* column_address = address_of_columns(stored_pattern);
    size_t old_size = columns.size();
    columns.resize(old_size + nr_loaded);
    auto* loaded = &columns[old_size];
    for (size_t i=0; i<nr_loaded; ++i, column_address += column_bytes_)
        loaded[i] = load_column(column_address);
    if (stored_pattern != pattern)
        for (size_t i=0; i<nr_loaded; ++i) loaded[i] = upside_down_column(loaded[i]);
}

void CountChains::copy_columns(char* destination, Pattern pattern) const {
    PackedColumns columns;
    if (is_stored(pattern)) load_columns(pattern, columns);
    for (auto column: columns) {
        for (int i=0; i<column_bytes_; ++i) *destination++ = column >> i * CHAR_BIT;
    }
}

/* ========================================================================= */

// pattern still has the point at the left in the row of the new point
void CountChains::add_empty(Point const& point, Pattern pattern,
                            PackedColumns const& columns_before, PackedColumns& columns_after) const {
    bool is_liberty = pattern & point.neighbours;
    Pattern new_pattern = pattern & ~point.stone;
    int nr_new_runs = nr_runs(new_pattern, point);
    PackedColumn const added_shortfall = pack(0, 0, 0, point.max_new_liberties - is_liberty);
    PackedColumn const kept_bits = ~pack(point.stone, 3 & ~point.kept_join, 0, 0);
    PackedColumn const set_bits  = is_liberty ? pack(point.stone, 0, 0, 0) : 0;
    for (auto column: columns_before) {
        uint nr_chains = nr_chains_of(column);
        column = (column & kept_bits) | set_bits;
        if (static_cast<int>(nr_chains) > nr_new_runs - __builtin_popcount(joins(column)) &&
            !(nr_chains == 1 && !new_pattern)) continue;
        column += added_shortfall;
        if (UNLIKELY(shortfall(column) > max_storable_shortfall_)) throw_does_not_fit(nr_chains, shortfall(column));
        columns_after.emplace_back(column);
    }
}

void CountChains::add_stone(Point const& point, Pattern pattern,
                            PackedColumns const& columns_before, PackedColumns& columns_after) const {
    bool stone_at_left = pattern & point.stone;
    // In the first board column there is nothing at the left
    bool prune_sides = point.prune_sides && width_ > 1;
    if (prune_sides && stone_at_left) return;
    uint nr_touched = __builtin_popcount(pattern & point.neighbours);
    int nr_new_runs = nr_runs(pattern | point.stone, point);
    // The join bits that say that 2 of the touched stones are the same chain
    uint same_chain_joins = stone_at_left ?
        (point.knows_upper ? static_cast<uint>(JOIN_UPPER) : 0) |
        (point.knows_lower ? static_cast<uint>(JOIN_LOWER) : 0) : 0;
    uint new_join = stone_at_left && (pattern & point.join_neighbour) ? point.new_join : 0;
    for (auto column: columns_before) {
        uint nr_chains = nr_chains_of(column);
        // The group was already finished
        if (nr_chains && !pattern) continue;
        if (prune_sides && column & point.stone) continue;
        uint old_joins = joins(column);
        uint new_joins = (old_joins & point.kept_join) | new_join;
        uint new_shortfall = shortfall(column) + point.max_new_liberties -
            __builtin_popcount(~column & point.neighbours);
        if (UNLIKELY(new_shortfall > max_storable_shortfall_)) throw_does_not_fit(0, new_shortfall);
        Pattern new_closed_points = closed_points(column) | point.neighbours;
        int max_nr_chains = nr_new_runs - __builtin_popcount(new_joins);

        int most_chains, fewest_chains;
        if (nr_touched) {
            most_chains = nr_chains;
            fewest_chains = nr_chains + 1 + __builtin_popcount(old_joins & same_chain_joins) - nr_touched;
            if (fewest_chains < 1) fewest_chains = 1;
        } else
            most_chains = fewest_chains = nr_chains + 1;
        if (most_chains > max_nr_chains) most_chains = max_nr_chains;
        if (most_chains >= fewest_chains && UNLIKELY(most_chains > static_cast<int>(max_storable_chains_))) throw_does_not_fit(most_chains, 0);
        for (int new_nr_chains = fewest_chains; new_nr_chains <= most_chains; ++new_nr_chains)
            columns_after.emplace_back(pack(new_closed_points, new_joins, new_nr_chains, new_shortfall));
    }
}

ALWAYS_INLINE
bool CountChains::covers(PackedColumn f, PackedColumn g) const {
    uint nr_chains_f = nr_chains_of(f), nr_chains_g = nr_chains_of(g);
    // The number of chains is tested first since that is fast and often rejects F.
    // Both have the same stones, so only the joins of F can connect runs of G
    return
        nr_chains_f && nr_chains_f <= nr_chains_g &&
        shortfall(f) + __builtin_popcount(closed_points(f) & ~g) + extra_liberties_ <= shortfall(g) &&
        (nr_chains_f == 1 ||
         nr_chains_f + __builtin_popcount(joins(f) & ~joins(g)) <= nr_chains_g);
}

void CountChains::drop_covered_by_same_pattern(PackedColumns& columns) const {
    if (columns.size() < 2) return;
    // A column can only be covered by an earlier one after sorting
    std::sort(columns.begin(), columns.end());
    auto* begin = &columns[0];
    auto* end = begin;
    for (auto column: columns) {
        if (nr_chains_of(column)) {
            auto* f = begin;
            while (f != end && *f != column && !covers(*f, column)) ++f;
            if (f != end) continue;
        }
        *end++ = column;
    }
    columns.resize(end - begin);
}

void CountChains::drop_unconnectable_edge_stones(Pattern pattern, Point const& last_point,
                                                 PackedColumns& columns) const {
    // The point next to the edge stone must be in the same board column, otherwise
    // a stone there could still connect it
    if (!PRUNE_SIDES || height_ < 3 || last_point.run_starts & 2) return;
    bool only_top_stone    = (pattern & 3) == 1;
    bool only_bottom_stone = pattern >> (height_-2) == 2;
    if (!only_top_stone && !only_bottom_stone) return;
    int nr_pattern_runs = nr_runs(pattern, last_point);
    if (nr_pattern_runs < 2) return;
    // With this many chains each run that is not connected by a join is a chain
    auto is_unconnectable = [&](PackedColumn column) {
        int nr_chains = nr_chains_of(column);
        return nr_chains > 1 && nr_chains + __builtin_popcount(joins(column)) == nr_pattern_runs;
    };
    columns.erase(std::remove_if(columns.begin(), columns.end(), is_unconnectable), columns.end());
}

// Make all columns of the patterns that only differ from pattern in the rows of
// the pair. pattern has no stones in these rows.
// Bit i of points_in_lower_rows is set if point i is not in the top rows. The
// results go to being_made.finished, finished_by_pattern says where
void CountChains::add_point_pair_to_pattern(PointPair const& pair, Pattern pattern,
                                            uint points_in_lower_rows,
                                            ColumnsBeingMade& being_made) {
    uint nr_points = pair.points.size();
    // pair_stones says which points of the pair have a stone: 1 for the first
    // point plus 2 for the second point
    uint end_pair_stones = 1 << nr_points;
    auto with_pair_stones = [&](uint pair_stones) -> Pattern {
        Pattern with_stones = pattern;
        for (uint i=0; i<nr_points; ++i)
            if (pair_stones >> i & 1) with_stones |= pair.points[i].stone;
        return with_stones;
    };
    // Same pattern upside down. This swaps pair_stones 1 and 2
    bool is_symmetric = upside_down(pattern) == pattern;

    bool is_needed[4], is_any_needed = false;
    for (uint pair_stones = 0; pair_stones < end_pair_stones; ++pair_stones) {
        is_needed[pair_stones] = is_stored(with_pair_stones(pair_stones));
        is_any_needed |= is_needed[pair_stones];
    }
    if (!is_any_needed) return;

    // Needed to make the columns with pair_stones 1 since the upside down
    // version of the columns with pair_stones 2 is added to these
    if (is_symmetric && nr_points == 2) is_needed[2] = true;

    for (auto& columns: being_made.before_points)     columns.clear();
    for (auto& columns: being_made.after_first_point) columns.clear();
    for (auto& columns: being_made.after_all_points)  columns.clear();

    for (uint pair_stones = 0; pair_stones < end_pair_stones; ++pair_stones)
        // If symmetric pair_stones 2 is the upside down version of 1, and it
        // gives the upside down version of what 1 gives
        if (!(is_symmetric && pair_stones == 2))
            load_columns(with_pair_stones(pair_stones), being_made.before_points[pair_stones]);

    if (nr_points == 1) {
        for (uint old_stones = 0; old_stones < 2; ++old_stones) {
            add_empty(pair.points[0], with_pair_stones(old_stones),
                      being_made.before_points[old_stones], being_made.after_all_points[0]);
            add_stone(pair.points[0], with_pair_stones(old_stones),
                      being_made.before_points[old_stones], being_made.after_all_points[1]);
        }
    } else {
        // The rows of the pair first have the old stones, those of the previous
        // board column. Then the first and after that the second are replaced
        for (uint new_first = 0; new_first < 2; ++new_first) {
            if (!is_needed[new_first] && !is_needed[new_first|2]) continue;
            for (uint old_second = 0; old_second < 4; old_second += 2) {
                uint mixed_stones = new_first | old_second;
                auto& mixed_columns = being_made.after_first_point[mixed_stones];
                for (uint old_stones = old_second; old_stones < old_second+2; ++old_stones)
                    if (new_first)
                        add_stone(pair.points[0], with_pair_stones(old_stones),
                                  being_made.before_points[old_stones], mixed_columns);
                    else
                        add_empty(pair.points[0], with_pair_stones(old_stones),
                                  being_made.before_points[old_stones], mixed_columns);
                drop_covered_by_same_pattern(mixed_columns);
                if (is_needed[new_first])
                    add_empty(pair.points[1], with_pair_stones(mixed_stones),
                              mixed_columns, being_made.after_all_points[new_first]);
                if (is_needed[new_first|2])
                    add_stone(pair.points[1], with_pair_stones(mixed_stones),
                              mixed_columns, being_made.after_all_points[new_first|2]);
            }
        }
    }

    if (is_symmetric) {
        // Keep one of each column and its upside down version
        if (nr_points == 2) {
            for (auto column: being_made.after_all_points[2])
                being_made.after_all_points[1].emplace_back(upside_down_column(column));
            is_needed[2] = false;
        }
        for (uint pair_stones: {0U, end_pair_stones-1})
            for (auto& column: being_made.after_all_points[pair_stones])
                column = std::min(column, upside_down_column(column));
    }

    auto& finished_columns = being_made.finished;
    for (uint pair_stones = 0; pair_stones < end_pair_stones; ++pair_stones) {
        if (!is_needed[pair_stones]) continue;
        auto& columns = being_made.after_all_points[pair_stones];
        if (columns.empty()) continue;
        drop_unconnectable_edge_stones(with_pair_stones(pair_stones), pair.points.back(), columns);
        if (columns.empty()) continue;
        drop_covered_by_same_pattern(columns);
        being_made.min_shortfall = std::min(being_made.min_shortfall, shortfall(columns[0]));
        size_t begin = finished_columns.size();
        finished_columns.insert(finished_columns.end(), columns.begin(), columns.end());

        size_t top_rows = with_pair_stones(pair_stones) % NR_TOP_ROWS_PATTERNS;
        // Which of the lower_rows that are made together this is
        uint lower_rows_index = 0;
        for (uint i=0, index_bit=1; i<nr_points; ++i)
            if (points_in_lower_rows >> i & 1) {
                if (pair_stones >> i & 1) lower_rows_index |= index_bit;
                index_bit <<= 1;
            }
        being_made.finished_by_pattern[lower_rows_index * NR_TOP_ROWS_PATTERNS + top_rows] =
            {begin, finished_columns.size()};
    }
}

// Make the columns for lower_rows and for all that differ from it in the rows of
// the pair
void CountChains::add_point_pair_to_lower_rows(PointPair const& pair, size_t lower_rows,
                                               ColumnsBeingMade& being_made) {
    // The lower_rows to make. With 2 points in the lower rows these have no
    // stone, only the first, only the second and both
    std::array<size_t, 4> made_together;
    uint nr_made_together = 1;
    uint points_in_lower_rows = 0;
    made_together[0] = lower_rows;
    for (uint i=0; i<pair.points.size(); ++i)
        if (pair.points[i].row >= NR_TOP_ROWS) {
            points_in_lower_rows |= 1 << i;
            for (uint j=0; j<nr_made_together; ++j)
                made_together[nr_made_together+j] = made_together[j] | lower_rows_of(pair.points[i].stone);
            nr_made_together *= 2;
        }

    being_made.finished.clear();
    std::fill_n(being_made.finished_by_pattern.begin(), nr_made_together * NR_TOP_ROWS_PATTERNS,
                PartOfFinishedColumns{0, 0});
    for (size_t top_rows = 0; top_rows < nr_top_rows_patterns(); ++top_rows) {
        Pattern pattern = lower_rows * NR_TOP_ROWS_PATTERNS + top_rows;
        if (!(pattern & pair.stones))
            add_point_pair_to_pattern(pair, pattern, points_in_lower_rows, being_made);
    }
    for (uint j=0; j<nr_made_together; ++j)
        store_finished_columns(being_made, made_together[j],
                               &being_made.finished_by_pattern[j * NR_TOP_ROWS_PATTERNS]);
}

// Make next_columns_ by adding 1 or 2 points to columns_, then make these the
// current columns
void CountChains::add_point_pair(PointPair const& pair) {
    uint max_new_liberties = 0;
    for (auto const& point: pair.points) max_new_liberties += point.max_new_liberties;

    // Release numbers that only differ in the digit of this pair are done
    // together. Only the ones where that digit is 0 are in digit_0_numbers
    uint const digit_weight = pair.release_digit_weight;
    size_t const pair_stones_in_lower_rows = lower_rows_of(pair.stones);
    std::vector<size_t> digit_0_numbers;
    // The work is to go through all lower_rows with these release numbers.
    // For each of the numbers how much work there is up to and including it
    std::vector<size_t> work_end;
    size_t total_work = 0;
    for (size_t release_number = 0; release_number < released_together_.size(); ++release_number) {
        if (digit_weight && release_number / digit_weight % 3) continue;
        total_work += released_together_[release_number].end - released_together_[release_number].begin;
        digit_0_numbers.emplace_back(release_number);
        work_end.emplace_back(total_work);
    }
    std::unique_ptr<std::atomic<size_t>[]> work_left{new std::atomic<size_t>[digit_0_numbers.size()]};
    for (size_t i=0; i<digit_0_numbers.size(); ++i)
        work_left[i] = work_end[i] - (i ? work_end[i-1] : 0);

    std::atomic<size_t> next_work{0};
    size_t const LOWER_ROWS_AT_ONCE = 8;
    workers_.run([&](uint thread_nr) {
        auto& being_made = being_made_by_thread_[thread_nr];
        being_made.nr_columns = 0;
        being_made.min_shortfall = max_storable_shortfall_;
        // Index in digit_0_numbers
        size_t i = 0;
        while (true) {
            size_t work = next_work.fetch_add(LOWER_ROWS_AT_ONCE);
            if (work >= total_work) break;
            size_t thread_work_end = std::min(work + LOWER_ROWS_AT_ONCE, total_work);
            while (work < thread_work_end) {
                while (work >= work_end[i]) ++i;
                size_t release_number = digit_0_numbers[i];
                size_t work_begin = i ? work_end[i-1] : 0;
                size_t same_number_end = std::min(thread_work_end, work_end[i]);
                size_t nr_done = same_number_end - work;
                for (; work < same_number_end; ++work) {
                    size_t lower_rows = lower_rows_in_release_order_
                        [released_together_[release_number].begin + (work-work_begin)];
                    if (!(lower_rows & pair_stones_in_lower_rows))
                        add_point_pair_to_lower_rows(pair, lower_rows, being_made);
                }
                if (work_left[i].fetch_sub(nr_done) == nr_done)
                    // Nobody needs the current columns with these release
                    // numbers anymore
                    for (uint digit = 0; digit < (digit_weight ? 3 : 1); ++digit) {
                        auto const& released = released_together_[release_number + digit * digit_weight];
                        for (size_t j = released.begin; j < released.end; ++j)
                            release_columns(columns_.by_lower_rows[lower_rows_in_release_order_[j]]);
                    }
            }
        }
        stop_filling_column_memory(being_made);
    });

    columns_.swap(next_columns_);
    next_columns_.nr_if_many.clear();
    reference_liberties_ += max_new_liberties;
    nr_columns_ = 0;
    min_shortfall_ = max_storable_shortfall_;
    for (auto const& being_made: being_made_by_thread_) {
        nr_columns_ += being_made.nr_columns;
        min_shortfall_ = std::min(min_shortfall_, being_made.min_shortfall);
    }
}

/* ========================================================================= */

// -1 for each of these rows, 0 for the others
ALWAYS_INLINE
auto CountChains::bytes_of_rows(Pattern rows) -> RowBytes {
    auto const row_bits = _mm_set1_epi64x(INT64_C(0x8040201008040201));
    auto all_rows = _mm_set1_epi32(rows);
    auto rows_0_to_15  = _mm_shuffle_epi8(all_rows, _mm_set_epi8(1,1,1,1,1,1,1,1,0,0,0,0,0,0,0,0));
    auto rows_16_to_31 = _mm_shuffle_epi8(all_rows, _mm_set_epi8(3,3,3,3,3,3,3,3,2,2,2,2,2,2,2,2));
    return {_mm_cmpeq_epi8(_mm_and_si128(rows_0_to_15,  row_bits), row_bits),
            _mm_cmpeq_epi8(_mm_and_si128(rows_16_to_31, row_bits), row_bits)};
}

// For each row minus the number of these open points that would be closed by a
// stone in that row
ALWAYS_INLINE
auto CountChains::minus_nr_closed(Pattern open_points, Pattern run_starts) -> RowBytes {
    auto same_row  = bytes_of_rows(open_points);
    auto above_row = bytes_of_rows(open_points << 1 & ~run_starts);
    auto below_row = bytes_of_rows((open_points & ~run_starts) >> 1);
    return {_mm_add_epi8(same_row.rows_0_to_15,
                         _mm_add_epi8(above_row.rows_0_to_15,  below_row.rows_0_to_15)),
            _mm_add_epi8(same_row.rows_16_to_31,
                         _mm_add_epi8(above_row.rows_16_to_31, below_row.rows_16_to_31))};
}

void CountChains::fill_best_columns(Pattern run_starts) {
    uint const MOST = low_bits(BEST_COLUMNS_BITS);
    // Index is the number of chains - 1
    typedef std::array<uint, BEST_COLUMNS_CHAINS> LeastByChains;
    auto pack_least = [](LeastByChains const& least) {
        // Less chains is also good
        uint packed = 0, least_up_to_now = least[0];
        for (int i=0; i<BEST_COLUMNS_CHAINS; ++i) {
            least_up_to_now = std::min(least_up_to_now, least[i]);
            packed |= least_up_to_now << i * BEST_COLUMNS_BITS;
        }
        return static_cast<uint16_t>(packed);
    };
    std::atomic<size_t> next_lower_rows{0};
    size_t const LOWER_ROWS_AT_ONCE = 256;
    workers_.run([&](uint) {
        while (true) {
            size_t lower_rows = next_lower_rows.fetch_add(LOWER_ROWS_AT_ONCE);
            if (lower_rows >= nr_lower_rows()) break;
            size_t end = std::min(lower_rows + LOWER_ROWS_AT_ONCE, nr_lower_rows());
            for (; lower_rows < end; ++lower_rows) {
                char const* column_address = columns_.by_lower_rows[lower_rows];
                for (size_t top_rows = 0; top_rows < nr_top_rows_patterns(); ++top_rows) {
                    Pattern pattern = lower_rows * NR_TOP_ROWS_PATTERNS + top_rows;
                    if (!is_stored(pattern)) continue;
                    LeastByChains least_shortfall, least_sum;
                    least_shortfall.fill(MOST);
                    least_sum.fill(MOST);
                    uint nr_untouched_points = __builtin_popcount(untouched_points(pattern, run_starts));
                    size_t nr_pattern_columns = nr_columns(pattern);
                    for (size_t i=0; i<nr_pattern_columns; ++i, column_address += column_bytes_) {
                        auto column = load_column(column_address);
                        uint nr_chains = nr_chains_of(column);
                        // Without chains it can't cover anything
                        if (!nr_chains) continue;
                        uint chains_index = std::min<uint>(nr_chains, BEST_COLUMNS_CHAINS) - 1;
                        uint less_than_best = shortfall(column) - min_shortfall_;
                        uint nr_touched_from_left = nr_untouched_points - nr_open_points(column);
                        least_shortfall[chains_index] = std::min(least_shortfall[chains_index], less_than_best);
                        least_sum[chains_index] = std::min(least_sum[chains_index], less_than_best + nr_touched_from_left);
                    }
                    best_columns_[pattern] = best_columns_[upside_down(pattern)] =
                        BestColumns{pack_least(least_shortfall), pack_least(least_sum)};
                }
            }
        }
    });
}

auto CountChains::make_extra_stone(Pattern pattern, int row, Pattern run_starts) const -> ExtraStone {
    Pattern const stone = static_cast<Pattern>(1) << row, stone_below = stone << 1;
    // If there are meeting places the upper one is before the first run start and
    // the lower one before the second
    auto join_before = [&](Pattern run_start) -> PackedColumn {
        if (!(run_starts & run_start)) return 0;
        bool is_upper = !(run_starts & (run_start-1));
        return static_cast<PackedColumn>(is_upper ? JOIN_UPPER : JOIN_LOWER) << height_;
    };
    PackedColumn const join_above = join_before(stone), join_below = join_before(stone_below);
    bool const has_stone_above = pattern & stone >> 1, has_stone_below = pattern & stone_below;

    ExtraStone extra_stone;
    extra_stone.closes = all_rows_ &
        (stone | (join_above ? 0 : stone >> 1) | (join_below ? 0 : stone_below));
    extra_stone.connects_above = has_stone_above && !join_above;
    extra_stone.connects_below = has_stone_below && !join_below;
    extra_stone.join_above = has_stone_above ? join_above : 0;
    extra_stone.join_below = has_stone_below ? join_below : 0;
    extra_stone.other_joins = pack(0, JOIN_UPPER | JOIN_LOWER, 0, 0) & ~(join_above | join_below);
    return extra_stone;
}

auto CountChains::columns_with_extra_stone(Pattern pattern, int row, Pattern run_starts) const -> ColumnsWithExtraStone {
    Pattern with_stone = pattern | static_cast<Pattern>(1) << row;
    Pattern stored_pattern = std::min(with_stone, upside_down(with_stone));
    ColumnsWithExtraStone with_extra_stone;
    with_extra_stone.begin = address_of_columns(stored_pattern);
    with_extra_stone.end   = with_extra_stone.begin + nr_columns(stored_pattern) * column_bytes_;
    // The meeting places are at the same distance from the top and the bottom
    with_extra_stone.is_upside_down = stored_pattern != with_stone;
    with_extra_stone.extra_stone = with_extra_stone.is_upside_down ?
        make_extra_stone(upside_down(pattern), height_-1-row, run_starts) :
        make_extra_stone(pattern, row, run_starts);
    return with_extra_stone;
}

ALWAYS_INLINE
bool CountChains::is_covered(PackedColumn g, ColumnsWithExtraStone const& with_extra_stone) const {
    auto const& extra_stone = with_extra_stone.extra_stone;
    Pattern const open_in_g = ~g & all_rows_;
    uint const nr_chains_g = nr_chains_of(g);
    int const most_shortfall = static_cast<int>(shortfall(g)) - static_cast<int>(extra_liberties_);
    // These points are closed in every F
    int const most_shortfall_f = most_shortfall - __builtin_popcount(open_in_g & extra_stone.closes);
    for (char const* address = with_extra_stone.begin; address != with_extra_stone.end; address += column_bytes_) {
        auto f = load_column(address);
        int shortfall_f = shortfall(f);
        // They are sorted by shortfall
        if (shortfall_f > most_shortfall_f) return false;
        uint nr_chains_f = nr_chains_of(f);
        // This is tested first since it is fast and skips most of them
        if (nr_chains_f > nr_chains_g) continue;
        if (shortfall_f + __builtin_popcount(closed_points(f) & open_in_g) > most_shortfall) continue;
        if (nr_chains_f == 1) return true;
        // How many times runs of G get connected
        uint nr_connections = __builtin_popcountll(f & ~g & extra_stone.other_joins) +
            ((extra_stone.connects_above || f & extra_stone.join_above) &&
             (extra_stone.connects_below || f & extra_stone.join_below));
        if (nr_chains_f + nr_connections <= nr_chains_g) return true;
    }
    return false;
}

void CountChains::mark_covered(Pattern pattern, Pattern run_starts, char* columns) const {
    // Index is the row of the extra stone. Rows that already have a stone are
    // skipped later
    int const NR_ROWS = MAX_HEIGHT+1;
    alignas(16) std::array<uint16_t, NR_ROWS> best_shortfalls, best_sums;
    best_shortfalls.fill(0);
    best_sums.fill(0);
    for (int row = 0; row < height_; ++row) {
        auto const& best = best_columns_[pattern | static_cast<Pattern>(1) << row];
        best_shortfalls[row] = best.shortfall;
        best_sums[row]       = best.shortfall_and_touched_from_left;
    }

    // Where a stone connects the stone above it to the one below it
    auto const connects = bytes_of_rows((pattern << 1 & ~run_starts) & (pattern & ~run_starts) >> 1);
    // The least of the best columns that have few enough chains to cover a column
    // with nr_chains chains. Never more than in BestColumns, so nothing is missed
    auto least_for_chains = [&](std::array<uint16_t, NR_ROWS> const& best, uint nr_chains) {
        auto least_up_to_chains = [&](uint most_chains) {
            auto const shift = _mm_cvtsi32_si128((std::min<uint>(most_chains, BEST_COLUMNS_CHAINS) - 1) * BEST_COLUMNS_BITS);
            auto const number_mask = _mm_set1_epi16(low_bits(BEST_COLUMNS_BITS));
            auto numbers_of_8_rows = [&](int first_row) {
                auto packed = _mm_load_si128(reinterpret_cast<__m128i const*>(&best[first_row]));
                return _mm_and_si128(_mm_srl_epi16(packed, shift), number_mask);
            };
            return RowBytes{_mm_packs_epi16(numbers_of_8_rows( 0), numbers_of_8_rows( 8)),
                            _mm_packs_epi16(numbers_of_8_rows(16), numbers_of_8_rows(24))};
        };
        auto least = least_up_to_chains(nr_chains);
        // One chain covers everything
        auto least_if_connects = least_up_to_chains(std::max(nr_chains, 2U) - 1);
        return RowBytes{_mm_blendv_epi8(least.rows_0_to_15,  least_if_connects.rows_0_to_15,  connects.rows_0_to_15),
                        _mm_blendv_epi8(least.rows_16_to_31, least_if_connects.rows_16_to_31, connects.rows_16_to_31)};
    };
    // Index is the number of chains. A higher number of chains than the last one
    // has the same result
    std::array<RowBytes, BEST_COLUMNS_CHAINS+2> least_shortfall, least_sum;
    uint known_chains = 0;

    Pattern const untouched = untouched_points(pattern, run_starts);
    int const nr_untouched_points = __builtin_popcount(untouched);
    auto const minus_untouched_closed = minus_nr_closed(untouched, run_starts);

    // Index is the row of the extra stone
    std::array<ColumnsWithExtraStone, NR_ROWS> with_extra_stone;
    Pattern known_rows = 0;

    size_t const nr_pattern_columns = nr_columns(pattern);
    for (size_t i=0; i<nr_pattern_columns; ++i, columns += column_bytes_) {
        PackedColumn const column = load_column(columns);
        // Nothing covers the empty board
        if (!nr_chains_of(column)) continue;
        uint const nr_chains = std::min<uint>(nr_chains_of(column), BEST_COLUMNS_CHAINS+1);
        if (!(known_chains >> nr_chains & 1)) {
            known_chains |= 1U << nr_chains;
            least_shortfall[nr_chains] = least_for_chains(best_shortfalls, nr_chains);
            auto least = least_for_chains(best_sums, nr_chains);
            least_sum[nr_chains] = RowBytes{_mm_sub_epi8(least.rows_0_to_15,  minus_untouched_closed.rows_0_to_15),
                                            _mm_sub_epi8(least.rows_16_to_31, minus_untouched_closed.rows_16_to_31)};
        }

        // First find the rows where the best columns are good enough. The numbers
        // that are compared are at most low_bits(BEST_COLUMNS_BITS)+3, so using a
        // lower number for a very high shortfall finds no row less
        Pattern const open_points = ~column & all_rows_;
        int const less_than_best = static_cast<int>(shortfall(column) - min_shortfall_) - static_cast<int>(extra_liberties_);
        int const nr_touched_from_left = nr_untouched_points - __builtin_popcount(open_points);
        auto limit = [](int number) { return _mm_set1_epi8(std::max(std::min(number, 64), -64)); };
        auto const most_shortfall = limit(less_than_best);
        auto const most_sum       = limit(less_than_best + nr_touched_from_left);
        auto const minus_closed   = minus_nr_closed(open_points, run_starts);
        auto rows_not_good_enough = [&](__m128i least_shortfall, __m128i least_sum, __m128i minus_closed) -> Pattern {
            return _mm_movemask_epi8(_mm_or_si128(_mm_cmpgt_epi8(least_shortfall, _mm_add_epi8(most_shortfall, minus_closed)),
                                                  _mm_cmpgt_epi8(least_sum, most_sum)));
        };
        Pattern const not_good_enough =
            rows_not_good_enough(least_shortfall[nr_chains].rows_0_to_15,  least_sum[nr_chains].rows_0_to_15,  minus_closed.rows_0_to_15) |
            rows_not_good_enough(least_shortfall[nr_chains].rows_16_to_31, least_sum[nr_chains].rows_16_to_31, minus_closed.rows_16_to_31) << 16;

        // Then look at the columns that have an extra stone in one of these rows
        for (Pattern rows = all_rows_ & ~pattern & ~not_good_enough; rows; rows &= rows-1) {
            int row = __builtin_ctz(rows);
            if (!(known_rows >> row & 1)) {
                known_rows |= static_cast<Pattern>(1) << row;
                with_extra_stone[row] = columns_with_extra_stone(pattern, row, run_starts);
            }
            if (is_covered(with_extra_stone[row].is_upside_down ? upside_down_column(column) : column, with_extra_stone[row])) {
                // Other threads can read this column at the same time, but
                // load_column() ignores the mark and nothing else changes
                columns[column_bytes_-1] |= COVERED_MARK;
                break;
            }
        }
    }
}

void CountChains::mark_all_covered(Pattern run_starts) {
    std::atomic<size_t> next_index{0};
    size_t const LOWER_ROWS_AT_ONCE = 32;
    workers_.run([&](uint) {
        while (true) {
            // Index in lower_rows_in_release_order_
            size_t index = next_index.fetch_add(LOWER_ROWS_AT_ONCE);
            if (index >= nr_lower_rows()) break;
            size_t end = std::min(index + LOWER_ROWS_AT_ONCE, nr_lower_rows());
            for (; index<end; ++index) {
                size_t lower_rows = lower_rows_in_release_order_[index];
                char* columns = columns_.by_lower_rows[lower_rows];
                if (!columns) continue;
                for (size_t top_rows = 0; top_rows < nr_top_rows_patterns(); ++top_rows) {
                    Pattern pattern = lower_rows * NR_TOP_ROWS_PATTERNS + top_rows;
                    size_t nr_pattern_columns = nr_columns(pattern);
                    if (!nr_pattern_columns) continue;
                    mark_covered(pattern, run_starts, columns);
                    columns += nr_pattern_columns * column_bytes_;
                }
            }
        }
    });
}

void CountChains::drop_marked_columns(bool board_column_done) {
    std::atomic<size_t> next_index{0};
    size_t const LOWER_ROWS_AT_ONCE = 32;
    // A group that starts after the second board column can be moved to the left
    bool const drop_empty_board = board_column_done && width_ >= 2;
    // From now on the best column is the reference and has shortfall 0
    int const best_liberties = reference_liberties_ - min_shortfall_;
    PackedColumn const packed_min_shortfall = pack(0, 0, 0, min_shortfall_);
    workers_.run([&](uint thread_nr) {
        auto& being_made = being_made_by_thread_[thread_nr];
        being_made.nr_columns = 0;
        being_made.maximum = -1;
        being_made.signature = 0;
        auto& finished_columns = being_made.finished;
        while (true) {
            // Index in lower_rows_in_release_order_
            size_t index = next_index.fetch_add(LOWER_ROWS_AT_ONCE);
            if (index >= nr_lower_rows()) break;
            size_t end = std::min(index + LOWER_ROWS_AT_ONCE, nr_lower_rows());
            for (; index<end; ++index) {
                size_t lower_rows = lower_rows_in_release_order_[index];
                char const* column_address = columns_.by_lower_rows[lower_rows];
                finished_columns.clear();
                for (size_t top_rows = 0; top_rows < nr_top_rows_patterns(); ++top_rows) {
                    Pattern pattern = lower_rows * NR_TOP_ROWS_PATTERNS + top_rows;
                    size_t begin = finished_columns.size();
                    size_t nr_old_columns = nr_columns(pattern);
                    if (nr_old_columns) {
                        for (size_t i=0; i<nr_old_columns; ++i, column_address += column_bytes_) {
                            if (column_address[column_bytes_-1] & COVERED_MARK) continue;
                            auto column = load_column(column_address);
                            if (drop_empty_board && !nr_chains_of(column)) continue;
                            finished_columns.emplace_back(column - packed_min_shortfall);
                        }
                        if (board_column_done)
                            for (size_t i=begin; i<finished_columns.size(); ++i) {
                                auto column = finished_columns[i];
                                if (nr_chains_of(column) == 1)
                                    being_made.maximum = std::max(being_made.maximum, best_liberties - static_cast<int>(shortfall(column)));
                                uint64_t hash = column;
                                hash = (hash ^ hash >> 32) * UINT64_C(0x9E3779B97F4A7C15);
                                hash = (hash ^ hash >> 29 ^ pattern) * UINT64_C(0xBF58476D1CE4E5B9);
                                hash = (hash ^ hash >> 32) * UINT64_C(0x94D049BB133111EB);
                                being_made.signature += hash ^ hash >> 31;
                            }
                    }
                    being_made.finished_by_pattern[top_rows] = {begin, finished_columns.size()};
                }
                store_finished_columns(being_made, lower_rows, &being_made.finished_by_pattern[0]);
                release_columns(columns_.by_lower_rows[lower_rows]);
            }
        }
        stop_filling_column_memory(being_made);
    });

    columns_.swap(next_columns_);
    next_columns_.nr_if_many.clear();
    reference_liberties_ = best_liberties;
    min_shortfall_ = 0;
    nr_columns_ = 0;
    maximum_ = -1;
    signature_ = 0;
    for (auto const& being_made: being_made_by_thread_) {
        nr_columns_ += being_made.nr_columns;
        maximum_ = std::max(maximum_, being_made.maximum);
        signature_ += being_made.signature;
    }
}

void CountChains::do_step(size_t pair_nr) {
    auto const& pair = point_pairs_[pair_nr];
    add_point_pair(pair);
    Pattern run_starts = pair.points.back().run_starts;
    fill_best_columns(run_starts);
    mark_all_covered(run_starts);
    nr_points_done_ += pair.points.size();
    drop_marked_columns(nr_points_done_ == height_);
}

void CountChains::add_board_column() try {
    if (save_width_ && width_ >= last_calculated_width()) {
        repeat_board_column();
        return;
    }
    ++width_;
    nr_points_done_ = 0;
    for (size_t pair_nr = 0; pair_nr < point_pairs_.size(); ++pair_nr) {
        if (width_ <= save_width_) {
            size_t nr_steps = (width_-1) * point_pairs_.size() + pair_nr;
            if (repeat_period_ || nr_steps % save_interval_ == 0) save_columns(nr_steps);
        }
        do_step(pair_nr);
        if (width_ <= save_width_)
            reference_liberties_after_.emplace_back(reference_liberties_);
    }
    if (width_ <= save_width_) {
        right_edges_.emplace_back(RightEdge{signature_, nr_columns_, maximum_, {}});
        right_edges_.back().right_parts = right_edge_parts(wanted_liberties(width_));
        if (!repeat_period_)
            find_repeat();
        else if (width_ == last_calculated_width())
            check_repeat();
    }
} catch(std::bad_alloc const&) {
    throw std::runtime_error("Not enough memory at " + board_position());
}

/* ========================================================================= */

CountChains::NamelessFile::NamelessFile(std::string const& directory,
                                        std::atomic<uint64_t>& wait_nanoseconds) :
    wait_nanoseconds_(wait_nanoseconds)
{
    if (directory.empty()) {
        place_ = "in memory";
#ifdef MFD_CLOEXEC
        fd_ = memfd_create("count_liberties", MFD_CLOEXEC);
#else /* MFD_CLOEXEC */
        fd_ = -1;
        errno = ENOSYS;
#endif /* MFD_CLOEXEC */
    } else {
        place_ = "in directory '" + directory + "'";
        std::string name = directory + "/count_liberties_XXXXXX";
        fd_ = mkostemp(&name[0], O_CLOEXEC);
        if (fd_ >= 0 && unlink(name.c_str())) {
            int unlink_errno = errno;
            close(fd_);
            throw std::system_error(unlink_errno, std::system_category(), "Could not remove the name of file '" + name + "'");
        }
    }
    if (fd_ < 0)
        throw std::system_error(errno, std::system_category(), "Could not create a file " + place_);
}

void CountChains::NamelessFile::write(char const* bytes, size_t nr_bytes, size_t offset) {
    AddElapsedTime add_elapsed_time{wait_nanoseconds_};
    while (nr_bytes) {
        ssize_t nr_written = pwrite(fd_, bytes, nr_bytes, offset);
        if (nr_written < 0) {
            if (errno == EINTR) continue;
            throw std::system_error(errno, std::system_category(), "Could not save columns " + place_ + " after " + std::to_string(offset / 1000000) + " MB");
        }
        bytes    += nr_written;
        nr_bytes -= nr_written;
        offset   += nr_written;
    }
}

void CountChains::NamelessFile::read(char* bytes, size_t nr_bytes, size_t offset) const {
    AddElapsedTime add_elapsed_time{wait_nanoseconds_};
    while (nr_bytes) {
        ssize_t nr_read = pread(fd_, bytes, nr_bytes, offset);
        if (nr_read < 0) {
            if (errno == EINTR) continue;
            throw std::system_error(errno, std::system_category(), "Could not read the columns that were saved " + place_);
        }
        if (nr_read == 0)
            throw std::runtime_error("Saved columns are missing " + place_);
        bytes    += nr_read;
        nr_bytes -= nr_read;
        offset   += nr_read;
    }
}

bool CountChains::compresses_saved_columns() {
#ifdef HAVE_ZSTD
    return true;
#else /* HAVE_ZSTD */
    return false;
#endif /* HAVE_ZSTD */
}

/* A saved part has for its lower_rows, in the order of
   lower_rows_in_release_order_:
     - for each pattern nr_by_pattern
     - for each pattern with MANY_COLUMNS nr_if_many
     - all columns
*/
void CountChains::save_columns(size_t nr_steps) {
    saved_column_sets_.emplace_back();
    auto& saved = saved_column_sets_.back();
    saved.nr_steps = nr_steps;
    saved.begin_offset = end_offset_;
    saved.parts.resize((nr_lower_rows() + LOWER_ROWS_PER_PART-1) / LOWER_ROWS_PER_PART);
    std::atomic<size_t> next_part{0};
    workers_.run([&](uint) {
        std::vector<char> uncompressed;
        auto append = [&](void const* bytes, size_t nr_bytes) {
            auto begin = static_cast<char const *>(bytes);
            uncompressed.insert(uncompressed.end(), begin, begin + nr_bytes);
        };
#ifdef HAVE_ZSTD
        std::vector<char> compressed;
        std::unique_ptr<ZSTD_CCtx, size_t (*)(ZSTD_CCtx*)> compressor{ZSTD_createCCtx(), ZSTD_freeCCtx};
        if (!compressor) throw std::bad_alloc();
#endif /* HAVE_ZSTD */
        while (true) {
            size_t part_nr = next_part++;
            if (part_nr >= saved.parts.size()) break;
            size_t begin = part_nr * LOWER_ROWS_PER_PART;
            size_t end   = std::min<size_t>(begin + LOWER_ROWS_PER_PART, nr_lower_rows());

            uncompressed.clear();
            for (size_t i = begin; i < end; ++i)
                append(&columns_.nr_by_pattern[lower_rows_in_release_order_[i] * NR_TOP_ROWS_PATTERNS],
                       nr_top_rows_patterns() * sizeof(columns_.nr_by_pattern[0]));
            for (size_t i = begin; i < end; ++i)
                for (size_t top_rows = 0; top_rows < nr_top_rows_patterns(); ++top_rows) {
                    Pattern pattern = lower_rows_in_release_order_[i] * NR_TOP_ROWS_PATTERNS + top_rows;
                    if (columns_.nr_by_pattern[pattern] == MANY_COLUMNS) {
                        size_t nr_pattern_columns = nr_columns(pattern);
                        append(&nr_pattern_columns, sizeof(nr_pattern_columns));
                    }
                }
            for (size_t i = begin; i < end; ++i) {
                size_t lower_rows = lower_rows_in_release_order_[i];
                size_t nr_lower_rows_columns = 0;
                for (size_t top_rows = 0; top_rows < nr_top_rows_patterns(); ++top_rows)
                    nr_lower_rows_columns += nr_columns(lower_rows * NR_TOP_ROWS_PATTERNS + top_rows);
                if (nr_lower_rows_columns)
                    append(columns_.by_lower_rows[lower_rows], nr_lower_rows_columns * column_bytes_);
            }

            auto& part = saved.parts[part_nr];
            part.nr_uncompressed_bytes = part.nr_bytes = uncompressed.size();
            char const* bytes = uncompressed.data();
#ifdef HAVE_ZSTD
            compressed.resize(ZSTD_compressBound(uncompressed.size()));
            size_t nr_compressed_bytes =
                ZSTD_compressCCtx(compressor.get(),
                                  compressed.data(), compressed.size(),
                                  uncompressed.data(), uncompressed.size(), 1);
            if (ZSTD_isError(nr_compressed_bytes))
                throw std::runtime_error(std::string{"Could not compress columns: "} + ZSTD_getErrorName(nr_compressed_bytes));
            if (nr_compressed_bytes < part.nr_bytes) {
                part.nr_bytes = nr_compressed_bytes;
                bytes = compressed.data();
            }
#endif /* HAVE_ZSTD */
            part.offset = end_offset_.fetch_add(part.nr_bytes);
            file_->write(bytes, part.nr_bytes, part.offset);
        }
    });
    peak_saved_bytes_ = std::max<size_t>(peak_saved_bytes_, end_offset_);
}

void CountChains::load_saved_columns(SavedColumnSet const& saved) {
    for (auto& columns: columns_.by_lower_rows) release_columns(columns);
    columns_.nr_if_many.clear();
    std::atomic<size_t> next_part{0}, nr_loaded{0};
    workers_.run([&](uint thread_nr) {
        auto& being_made = being_made_by_thread_[thread_nr];
        std::vector<char> uncompressed;
#ifdef HAVE_ZSTD
        std::vector<char> compressed;
        std::unique_ptr<ZSTD_DCtx, size_t (*)(ZSTD_DCtx*)> decompressor{ZSTD_createDCtx(), ZSTD_freeDCtx};
        if (!decompressor) throw std::bad_alloc();
#endif /* HAVE_ZSTD */
        while (true) {
            size_t part_nr = next_part++;
            if (part_nr >= saved.parts.size()) break;
            auto const& part = saved.parts[part_nr];
            size_t begin = part_nr * LOWER_ROWS_PER_PART;
            size_t end   = std::min<size_t>(begin + LOWER_ROWS_PER_PART, nr_lower_rows());

            uncompressed.resize(part.nr_uncompressed_bytes);
#ifdef HAVE_ZSTD
            if (part.nr_bytes != part.nr_uncompressed_bytes) {
                compressed.resize(part.nr_bytes);
                file_->read(compressed.data(), compressed.size(), part.offset);
                size_t nr_bytes =
                    ZSTD_decompressDCtx(decompressor.get(),
                                        uncompressed.data(), uncompressed.size(),
                                        compressed.data(), compressed.size());
                if (nr_bytes != uncompressed.size())
                    throw std::runtime_error("Saved columns are damaged");
            } else
#endif /* HAVE_ZSTD */
                file_->read(uncompressed.data(), uncompressed.size(), part.offset);

            char const* next_byte = uncompressed.data();
            auto extract = [&](void* bytes, size_t nr_bytes) {
                std::memcpy(bytes, next_byte, nr_bytes);
                next_byte += nr_bytes;
            };
            for (size_t i = begin; i < end; ++i)
                extract(&columns_.nr_by_pattern[lower_rows_in_release_order_[i] * NR_TOP_ROWS_PATTERNS],
                        nr_top_rows_patterns() * sizeof(columns_.nr_by_pattern[0]));
            // How many columns there are for each of the lower_rows
            std::array<size_t, LOWER_ROWS_PER_PART> nr_lower_rows_columns;
            for (size_t i = begin; i < end; ++i) {
                nr_lower_rows_columns[i-begin] = 0;
                for (size_t top_rows = 0; top_rows < nr_top_rows_patterns(); ++top_rows) {
                    Pattern pattern = lower_rows_in_release_order_[i] * NR_TOP_ROWS_PATTERNS + top_rows;
                    size_t nr_pattern_columns = columns_.nr_by_pattern[pattern];
                    if (nr_pattern_columns == MANY_COLUMNS) {
                        extract(&nr_pattern_columns, sizeof(nr_pattern_columns));
                        std::unique_lock<std::mutex> lock{mutex_};
                        columns_.nr_if_many[pattern] = nr_pattern_columns;
                    }
                    nr_lower_rows_columns[i-begin] += nr_pattern_columns;
                }
            }
            for (size_t i = begin; i < end; ++i) {
                size_t nr_bytes = nr_lower_rows_columns[i-begin] * column_bytes_;
                if (!nr_bytes) continue;
                char* columns = reserve_column_memory(being_made, nr_bytes);
                columns_.by_lower_rows[lower_rows_in_release_order_[i]] = columns;
                extract(columns, nr_bytes);
                nr_loaded += nr_lower_rows_columns[i-begin];
            }
        }
        stop_filling_column_memory(being_made);
    });
    nr_columns_ = nr_loaded;
    size_t pair_nr = saved.nr_steps % point_pairs_.size();
    // The width includes a board column that is not finished yet
    width_ = saved.nr_steps / point_pairs_.size() + 1;
    nr_points_done_ = 2 * pair_nr;
    reference_liberties_ = reference_liberties_after_[saved.nr_steps];
    min_shortfall_ = 0;
}

void CountChains::forget_last_saved_columns() {
    end_offset_ = saved_column_sets_.back().begin_offset;
    saved_column_sets_.pop_back();
}

/* ========================================================================= */

void CountChains::save_for_boards(std::string const& directory, uint width,
                                  std::vector<int> const& wanted_liberties) {
    if (width_) throw std::logic_error("There already are board columns");
    if (width > MAX_HEIGHT)
        throw std::out_of_range("Cannot make boards wider than " + std::to_string(MAX_HEIGHT));
    file_.reset(new NamelessFile{directory, disk_wait_nanoseconds_});
    save_width_ = width;
    size_t nr_steps = width * point_pairs_.size();
    save_interval_ = 1;
    while (save_interval_ * save_interval_ < nr_steps) ++save_interval_;
    saved_column_sets_.clear();
    end_offset_ = 0;
    peak_saved_bytes_ = 0;
    reference_liberties_after_.assign(1, reference_liberties_);
    wanted_liberties_ = wanted_liberties;
    right_edges_.clear();
    repeat_period_ = 0;
}

void CountChains::find_repeat() {
    auto const& last = right_edges_.back();
    if (last.maximum < 0) return;
    uint first_width = width_-1;
    while (first_width && (right_edges_[first_width-1].signature  != last.signature ||
                           right_edges_[first_width-1].nr_columns != last.nr_columns))
        --first_width;
    // Repeating is only useful if a whole period still fits
    if (!first_width || width_ + (width_ - first_width) > save_width_) return;

    first_repeated_width_ = first_width;
    repeat_period_ = width_ - first_width;
    // The wanted liberties must repeat too, otherwise other columns are needed at
    // the right edge
    for (uint width = last_calculated_width()+1; width <= wanted_liberties_.size(); ++width)
        if (wanted_liberties_[width-1] != wanted_liberties_[width-repeat_period_-1] + liberties_per_repeat()) {
            repeat_period_ = 0;
            return;
        }
    // The columns that will be saved now can be used for these
    size_t first_step = first_repeated_width_ * point_pairs_.size();
    while (saved_column_sets_.back().nr_steps >= first_step) forget_last_saved_columns();
}

void CountChains::check_repeat() const {
    for (uint width = first_repeated_width_; width <= first_repeated_width_ + repeat_period_; ++width) {
        auto const& first  = right_edges_[width-1];
        auto const& second = right_edges_[width-1 + repeat_period_];
        if (first.signature  != second.signature  ||
            first.nr_columns != second.nr_columns ||
            first.maximum + liberties_per_repeat() != second.maximum)
            throw std::logic_error("Width " + std::to_string(width + repeat_period_) +
                                   " does not have the same columns as width " + std::to_string(width));
    }
}

void CountChains::repeat_board_column() {
    ++width_;
    // Copies, since adding the result can move the originals
    auto right_edge = right_edges_[width_-1 - repeat_period_];
    right_edge.maximum += liberties_per_repeat();
    for (size_t i=0; i<point_pairs_.size(); ++i) {
        int reference_liberties = reference_liberties_after_[reference_liberties_after_.size() - repeat_period_ * point_pairs_.size()];
        reference_liberties_after_.emplace_back(reference_liberties + liberties_per_repeat());
    }
    reference_liberties_ = reference_liberties_after_.back();
    nr_columns_ = right_edge.nr_columns;
    signature_  = right_edge.signature;
    maximum_    = right_edge.maximum;

    // The maximum must really be there: a column with 1 chain and that many
    // liberties. With wanted liberties it is possible that there is none
    bool has_maximum = false;
    for (auto const& right_part: right_edge.right_parts)
        if (nr_chains_of(right_part.column) == 1 &&
            reference_liberties_ - static_cast<int>(shortfall(right_part.column)) == maximum_)
            has_maximum = true;
    if (!has_maximum && wanted_liberties_.empty())
        throw std::logic_error("Width " + std::to_string(width_) + " repeats width " +
                               std::to_string(repeated_width()) + " but that has no column with 1 chain and " +
                               std::to_string(maximum_) + " liberties");
    right_edges_.emplace_back(std::move(right_edge));
}

auto CountChains::right_edge_parts(int liberties) -> std::vector<RightPart> {
    std::vector<RightPart> right_parts;
    if (liberties < 0 || liberties > reference_liberties_) return right_parts;
    uint wanted_shortfall = reference_liberties_ - liberties;
    std::atomic<size_t> next_pattern{0};
    size_t const PATTERNS_AT_ONCE = 1024;
    workers_.run([&](uint) {
        PackedColumns columns;
        while (true) {
            size_t pattern = next_pattern.fetch_add(PATTERNS_AT_ONCE);
            if (pattern >= nr_patterns_) break;
            size_t end = std::min(pattern + PATTERNS_AT_ONCE, nr_patterns_);
            for (; pattern < end; ++pattern) {
                if (!columns_.nr_by_pattern[pattern]) continue;
                columns.clear();
                load_columns(pattern, columns);
                for (auto column: columns) {
                    if (nr_chains_of(column) != 1 || shortfall(column) != wanted_shortfall) continue;
                    RightPart right_part;
                    right_part.pattern = pattern;
                    right_part.column  = column;
                    right_part.board.fill(0);
                    // There is nothing at the right that connects stones
                    right_part.chain_nrs.fill(0);
                    uint8_t nr_chains = 0;
                    for (int row = 0; row < height_; ++row)
                        if (pattern >> row & 1) right_part.chain_nrs[row] = ++nr_chains;
                    std::unique_lock<std::mutex> lock{mutex_};
                    right_parts.emplace_back(right_part);
                }
            }
        }
    });
    return right_parts;
}

auto CountChains::upside_down_right_part(RightPart const& right_part) const -> RightPart {
    RightPart flipped = right_part;
    flipped.pattern = upside_down(right_part.pattern);
    flipped.column  = upside_down_column(right_part.column);
    std::reverse(flipped.chain_nrs.begin(), flipped.chain_nrs.begin() + height_);
    for (auto& stones: flipped.board) stones = upside_down(stones);
    return flipped;
}

bool CountChains::remove_point(Point const& point, bool has_stone, Pattern pattern,
                               std::array<uint8_t, MAX_HEIGHT>& chain_nrs) const {
    // Different from all numbers that are in use
    uint8_t const LEFT_STONE = MAX_HEIGHT+1, CONNECTED = MAX_HEIGHT+2;

    auto const removed_nr = chain_nrs[point.row];
    chain_nrs[point.row] = pattern & point.stone ? LEFT_STONE : 0;
    bool can_be_one_group = true;
    if (has_stone) {
        std::array<bool, MAX_HEIGHT+3> is_connected{};
        is_connected[removed_nr] = true;
        for (int row = std::max(point.row-1, 0); row <= std::min(point.row+1, height_-1); ++row)
            if (pattern & point.neighbours & static_cast<Pattern>(1) << row)
                is_connected[chain_nrs[row]] = true;
        bool has_connection = false;
        for (int row = 0; row < height_; ++row)
            if (chain_nrs[row] && is_connected[chain_nrs[row]]) {
                chain_nrs[row] = CONNECTED;
                has_connection = true;
            }
        can_be_one_group = has_connection || !pattern;
    }
    // Number the chains from top to bottom
    std::array<uint8_t, MAX_HEIGHT+3> new_nrs{};
    uint8_t nr_chains = 0;
    for (int row = 0; row < height_; ++row)
        if (chain_nrs[row]) {
            auto& new_nr = new_nrs[chain_nrs[row]];
            if (!new_nr) new_nr = ++nr_chains;
            chain_nrs[row] = new_nr;
        }
    return can_be_one_group;
}

void CountChains::find_previous(PointPair const& pair, uint board_column,
                                uint lost_shortfall, bool one_group,
                                RightPart const& right_part,
                                std::vector<RightPart>& previous) const {
    uint const nr_points = pair.points.size();
    Point const& first = pair.points[0];
    Point const& last  = pair.points[nr_points-1];
    PackedColumns columns, before, after_first, after_last;

    // What the points of the pair can't change
    PackedColumn same_bits = all_rows_;
    for (auto const& point: pair.points) same_bits &= ~static_cast<PackedColumn>(point.neighbours);

    auto add_point = [&](Point const& point, Pattern pattern, bool has_stone,
                         PackedColumns const& columns_before, PackedColumns& columns_after) {
        columns_after.clear();
        if (has_stone)
            add_stone(point, pattern, columns_before, columns_after);
        else
            add_empty(point, pattern, columns_before, columns_after);
    };

    RightPart const flipped = upside_down_right_part(right_part);
    for (auto wanted: {&right_part, &flipped}) {
        if (wanted == &flipped && flipped.has_same_front(right_part)) break;
        PackedColumn const wanted_column = wanted->column + pack(0, 0, 0, lost_shortfall);
        Pattern const new_stones = wanted->pattern & pair.stones;
        bool const first_stone = new_stones & first.stone;
        bool const last_stone  = new_stones & last.stone;
        for (uint pair_stones = 0; pair_stones < 1U << nr_points; ++pair_stones) {
            Pattern pattern = wanted->pattern & ~pair.stones;
            for (uint i=0; i<nr_points; ++i)
                if (pair_stones >> i & 1) pattern |= pair.points[i].stone;
            if (!is_stored(pattern) || !columns_.nr_by_pattern[pattern]) continue;
            Pattern const pattern_after_first = (pattern & ~first.stone) | (wanted->pattern & first.stone);

            // The connections do not depend on the column
            auto chain_nrs = wanted->chain_nrs;
            bool can_be_one_group = true;
            if (nr_points == 2)
                can_be_one_group = remove_point(last, last_stone, pattern_after_first, chain_nrs);
            can_be_one_group = remove_point(first, first_stone, pattern, chain_nrs) && can_be_one_group;
            if (one_group && !can_be_one_group) continue;

            columns.clear();
            load_columns(pattern, columns);
            for (auto column: columns) {
                if ((column ^ wanted_column) & same_bits ||
                    shortfall(column) > shortfall(wanted_column)) continue;
                before.assign(1, column);
                add_point(first, pattern, first_stone, before, after_first);
                if (nr_points == 2)
                    add_point(last, pattern_after_first, last_stone, after_first, after_last);
                else
                    std::swap(after_first, after_last);
                if (std::find(after_last.begin(), after_last.end(), wanted_column) == after_last.end()) continue;
                previous.emplace_back(*wanted);
                auto& found = previous.back();
                found.pattern   = pattern;
                found.column    = column;
                found.chain_nrs = chain_nrs;
                found.board[board_column] |= new_stones;
                if (!one_group) return;
            }
        }
    }
}

void CountChains::go_back(std::vector<BoardSearch>& searches, size_t step) {
    auto const& pair = point_pairs_[step % point_pairs_.size()];
    uint const board_column = step / point_pairs_.size();
    // The best column after a step has shortfall 0. This is how much was
    // subtracted for that
    int lost_shortfall = reference_liberties_after_[step] - reference_liberties_after_[step+1];
    for (auto const& point: pair.points) lost_shortfall += point.max_new_liberties;

    for (auto& search: searches) {
        if (search.right_parts.empty()) continue;
        std::vector<RightPart> all_previous;
        while (true) {
            std::atomic<size_t> next_right_part{0};
            workers_.run([&](uint) {
                std::vector<RightPart> previous;
                while (true) {
                    size_t i = next_right_part++;
                    if (i >= search.right_parts.size()) break;
                    find_previous(pair, board_column, lost_shortfall, search.one_group,
                                  search.right_parts[i], previous);
                }
                std::unique_lock<std::mutex> lock{mutex_};
                all_previous.insert(all_previous.end(), previous.begin(), previous.end());
            });
            if (!all_previous.empty()) break;
            if (!search.one_group)
                throw std::logic_error("Could not find a previous column at " + board_position());
            search.one_group = false;
            search.right_parts.resize(1);
        }
        // Sorted, so the result does not depend on the order of the threads
        std::sort(all_previous.begin(), all_previous.end());
        auto end = std::unique(all_previous.begin(), all_previous.end(),
                               [](RightPart const& a, RightPart const& b) { return a.has_same_front(b); });
        search.right_parts.assign(all_previous.begin(), end);
    }
}

// Make the columns after this many steps the current ones
void CountChains::make_columns_after(size_t nr_steps) {
    size_t nr_first_steps = first_repeated_width_ * point_pairs_.size();
    if (right_edges_.size() >= last_calculated_width() && nr_steps >= nr_first_steps) {
        // The last saved column sets are those of all steps of one period
        size_t nr_period_steps = repeat_period_ * point_pairs_.size();
        load_saved_columns(saved_column_sets_[saved_column_sets_.size() - nr_period_steps +
                                              (nr_steps - nr_first_steps) % nr_period_steps]);
        return;
    }
    while (saved_column_sets_.back().nr_steps > nr_steps) forget_last_saved_columns();
    if (current_nr_steps_ == nr_steps) return;
    load_saved_columns(saved_column_sets_.back());
    current_nr_steps_ = saved_column_sets_.back().nr_steps;
    while (current_nr_steps_ < nr_steps) {
        // Also save the ones in between since these are needed next
        if (current_nr_steps_ > saved_column_sets_.back().nr_steps)
            save_columns(current_nr_steps_);
        size_t pair_nr = current_nr_steps_ % point_pairs_.size();
        do_step(pair_nr);
        if (pair_nr == point_pairs_.size()-1) {
            ++width_;
            nr_points_done_ = 0;
        }
        ++current_nr_steps_;
    }
}

void CountChains::start_boards(std::vector<uint> const& widths) {
    uint max_width = 0;
    for (auto width: widths) {
        if (width < 1 || width > right_edges_.size())
            throw std::out_of_range("Nothing was saved for a board of width " + std::to_string(width));
        max_width = std::max(max_width, width);
    }
    clear();
    board_widths_ = widths;
    searches_.clear();
    nr_steps_to_do_ = max_width * point_pairs_.size();
    current_nr_steps_ = NOT_CURRENT;
}

uint CountChains::go_back_board_column() {
    if (!nr_steps_to_do_) throw std::logic_error("The search is already at the left edge");
    uint search_width = nr_steps_to_do_ / point_pairs_.size();
    for (auto width: board_widths_)
        if (width == search_width)
            searches_.emplace_back(BoardSearch{width, true, right_edges_[width-1].right_parts});
    for (size_t i=0; i<point_pairs_.size(); ++i) {
        --nr_steps_to_do_;
        make_columns_after(nr_steps_to_do_);
        go_back(searches_, nr_steps_to_do_);
    }
    return search_width - 1;
}

size_t CountChains::nr_followed_columns() const {
    size_t nr_followed = 0;
    for (auto const& search: searches_) nr_followed += search.right_parts.size();
    return nr_followed;
}

auto CountChains::boards() -> std::vector<Board> {
    if (nr_steps_to_do_) throw std::logic_error("The search is not at the left edge yet");
    saved_column_sets_.clear();
    file_.reset();
    clear();

    std::vector<Board> boards;
    for (auto width: board_widths_)
        for (auto const& search: searches_)
            if (search.width == width) {
                if (search.right_parts.empty()) {
                    boards.emplace_back(Board{false, {}});
                    break;
                }
                auto const& board = search.right_parts[0].board;
                boards.emplace_back(Board{search.one_group, std::vector<Pattern>(board.begin(), board.begin() + width)});
                break;
            }
    return boards;
}

/* ========================================================================= */

class je_malloc_stats {
  public:
    uint length;
    char buffer[65536];
};

void je_malloc_stats_cb(void *closure, const char *out) {
    je_malloc_stats* result = static_cast<je_malloc_stats*>(closure);
    size_t len = strlen(out);
    if (len > sizeof(result->buffer) - result->length)
        len = sizeof(result->buffer) - result->length;
    std::memcpy(result->buffer+result->length, out, len);
    result->length += len;
}

/* ========================================================================= */

/* Duplicate from perl source (since it's not exported unfortunately) */
STATIC bool my_isa_lookup(pTHX_ HV *stash, const char *name, HV* name_stash,
                          int len, int level) COLD;
STATIC bool my_isa_lookup(pTHX_ HV *stash, const char *name, HV* name_stash,
                          int len, int level) {
    AV* av;
    GV* gv;
    GV** gvp;
    HV* hv = Nullhv;
    SV* subgen = Nullsv;

    /* A stash/class can go by many names (ie. User == main::User), so
       we compare the stash itself just in case */
#pragma GCC diagnostic push
#pragma GCC diagnostic ignored "-Wnonnull"
    if ((name_stash && stash == name_stash) ||
        strEQ(HvENAME(stash), name) ||
        strEQ(name, "UNIVERSAL")) return TRUE;
#pragma GCC diagnostic pop

    if (level > 100) croak("Recursive inheritance detected in package '%s'",
                           HvENAME(stash));

    gvp = (GV**)hv_fetch(stash, "::ISA::CACHE::", 14, FALSE);

    if (gvp && (gv = *gvp) != (GV*)&PL_sv_undef && (subgen = GvSV(gv)) &&
        (hv = GvHV(gv))) {
        if (SvIV(subgen) == (IV)PL_sub_generation) {
            SV* sv;
            SV** svp = (SV**)hv_fetch(hv, name, len, FALSE);
            if (svp && (sv = *svp) != (SV*)&PL_sv_undef) {
                DEBUG_o( Perl_deb(aTHX_ "Using cached ISA %s for package %s\n",
                                  name, HvENAME(stash)) );
                return sv == &PL_sv_yes;
            }
        } else {
            DEBUG_o( Perl_deb(aTHX_ "ISA Cache in package %s is stale\n",
                              HvENAME(stash)) );
            hv_clear(hv);
            sv_setiv(subgen, PL_sub_generation);
        }
    }

    gvp = (GV**)hv_fetch(stash,"ISA",3,FALSE);

    if (gvp && (gv = *gvp) != (GV*)&PL_sv_undef && (av = GvAV(gv))) {
	if (!hv || !subgen) {
	    gvp = (GV**)hv_fetch(stash, "::ISA::CACHE::", 14, TRUE);

	    gv = *gvp;

	    if (SvTYPE(gv) != SVt_PVGV)
		gv_init(gv, stash, "::ISA::CACHE::", 14, TRUE);

	    if (!hv)
		hv = GvHVn(gv);
	    if (!subgen) {
		subgen = newSViv(PL_sub_generation);
		GvSV(gv) = subgen;
	    }
	}
	if (hv) {
	    SV** svp = AvARRAY(av);
	    /* NOTE: No support for tied ISA */
	    I32 items = AvFILLp(av) + 1;
	    while (items--) {
		SV* sv = *svp++;
		HV* basestash = gv_stashsv(sv, FALSE);
		if (!basestash) {
		    if (ckWARN(WARN_MISC))
			Perl_warner(aTHX_ packWARN(WARN_SYNTAX),
                                    "Can't locate package %" SVf " for @%s::ISA",
                                    sv, HvENAME(stash));
		    continue;
		}
		if (my_isa_lookup(aTHX_ basestash, name, name_stash,
                                  len, level + 1)) {
		    (void)hv_store(hv,name,len,&PL_sv_yes,0);
		    return TRUE;
		}
	    }
	    (void)hv_store(hv,name,len,&PL_sv_no,0);
	}
    }
    return FALSE;
}

#define C_COUNT_LIBERTIES(object, context) c_CountLiberties(aTHX_ object, context)

STATIC CountLiberties* c_CountLiberties(pTHX_ SV *object, const char *context);
STATIC CountLiberties* c_CountLiberties(pTHX_ SV *object, const char *context) {
    SV *sv;
    HV *stash, *class_stash;
    IV address;

    if (MAGIC) SvGETMAGIC(object);
    if (!SvROK(object)) {
        if (SvOK(object)) croak("%s is not a reference", context);
        croak("%s is undefined", context);
    }
    sv = SvRV(object);
    if (!SvOBJECT(sv)) croak("%s is not an object reference", context);
    stash = SvSTASH(sv);
    /* Is the next even possible ? */
    if (!stash) croak("%s is not a typed reference", context);
    class_stash = gv_stashpv("Go::CountLiberties", FALSE);
    if (!my_isa_lookup(aTHX_ stash, "Go::CountLiberties", class_stash, 18, 0))
        croak("%s is not a Go::CountLiberties reference", context);
    address = SvIV(sv);
    if (!address)
        croak("Go::CountLiberties object %s has a nullptr pointer", context);
    return INT2PTR(CountLiberties*, address);
}

MODULE = Go::CountLiberties		PACKAGE = Go::CountLiberties
PROTOTYPES: DISABLE

SV *
new(char *class_name, unsigned int height, unsigned int nr_threads = 1, bool save_thread = true)
  PREINIT:
    CountLiberties* counter;
  CODE:
    RETVAL = newSV(0);
    try {
        counter = new CountLiberties(height, nr_threads, save_thread);
    } catch(std::exception &e) {
        croak("new: %s", e.what());
    } catch(...) {
        croak("Unknown exception");
    }
    sv_setref_pv(RETVAL, class_name, counter);
  OUTPUT:
    RETVAL

void
CountLiberties::DESTROY()

void
CountLiberties::clear(bool keep_record = false)

void
CountLiberties::strict(bool strict)

void
CountLiberties::clear_filter()

unsigned int
CountLiberties::height()

int
CountLiberties::nr_classes()

unsigned int
CountLiberties::nr_classes_non_empty()

UV
CountLiberties::nr_entries_min()

UV
CountLiberties::nr_entries_max()

UV
CountLiberties::nr_entries(UV i=0)
  CODE:
    if( items > 1) {
        if (i >= THIS->nr_classes()) croak("class index too large");
        auto index = static_cast<CountLiberties::Stones::value_type>(i);
        RETVAL = THIS->nr_entries(CountLiberties::Stones{index});
    } else
        RETVAL = THIS->nr_entries();
  OUTPUT:
    RETVAL

bool
CountLiberties::valid_class(UV i)
  CODE:
    if (i >= THIS->nr_classes()) croak("class index too large");
    auto index = static_cast<CountLiberties::Stones::value_type>(i);
    CountLiberties::Stones stones{index};
    RETVAL = THIS->valid_class(stones);
  OUTPUT:
    RETVAL

SV*
CountLiberties::raw_class_bits(UV i)
  CODE:
    if (i >= THIS->nr_classes()) croak("class index too large");
    auto index = static_cast<CountLiberties::Stones::value_type>(i);
    CountLiberties::Stones stones{index};
    STRLEN nr_bytes = (THIS->nr_entries(stones) * THIS->raw_entry_bits() + (CHAR_BIT - 1)) / CHAR_BIT;
    if (nr_bytes == 0)
        RETVAL = newSVpvn("", 0);
    else {
        RETVAL = newSV(nr_bytes);
        SvUPGRADE(RETVAL, SVt_PV);
        SvPOK_on(RETVAL);
        SvCUR(RETVAL) = nr_bytes;
        char* ptr = SvPV_nolen(RETVAL);
        THIS->raw_class_bits(ptr, stones);
        ptr[nr_bytes] = 0;
    }
  OUTPUT:
    RETVAL

void
CountLiberties::keys()
  PPCODE:
    uint nr = THIS->nr_entries();
    if (GIMME_V == G_LIST) {
        uint height = THIS->height();
        EXTEND(SP, nr);
        for (auto const& entries: *THIS) {
            auto stones = THIS->index(entries);
            for (auto const& entry: entries) {
                SV* pv = newSV(height);
                sv_2mortal(pv);
                SvUPGRADE(pv, SVt_PV);
                SvPOK_on(pv);
                THIS->column_string(SvPVX(pv), entry, stones);
                SvCUR(pv) = height;
                PUSHs(pv);
            }
        }
    } else if (GIMME_V == G_SCALAR) {
        dXSTARG;
        PUSHu(nr);
    }

void
CountLiberties::values()
  PPCODE:
    try {
        uint nr = THIS->nr_entries();
        if (GIMME_V == G_LIST) {
            uint offset = THIS->_offset();
            EXTEND(SP, nr);
            for (auto const& entries: *THIS) {
                for (auto const& entry: entries) {
                    mPUSHu(entry.liberties(offset));
                }
            }
        } else if (GIMME_V == G_SCALAR) {
            dXSTARG;
            PUSHu(nr);
        }
    } catch(std::exception &e) {
        std::cout << std::flush;
        croak("entries: %s", e.what());
    } catch(...) {
        croak("Unknown exception");
    }

void
CountLiberties::entries(bool extended = 0)
  PPCODE:
    try {
        uint nr = THIS->nr_entries();
        if (GIMME_V == G_LIST) {
            uint height = THIS->height();
            uint offset = THIS->_offset();
            EXTEND(SP, nr);

            for (auto const& entries: *THIS) {
                auto stones = THIS->index(entries);
                for (auto const& entry: entries) {
                    AV* av = newAV();
                    SV* rv = newRV_noinc((SV *) av);
                    sv_2mortal(rv);
                    PUSHs(rv);

                    av_extend(av, extended ? 2 : 1);

                    SV* pv = newSV(height);
                    av_push(av, pv);
                    SvUPGRADE(pv, SVt_PV);
                    SvPOK_on(pv);
                    uint8_t unused = THIS->column_string(SvPVX(pv), entry, stones);
                    SvCUR(pv) = height;

                    av_push(av, newSVuv(entry.liberties(offset)));

                    if (extended) {
                        SV* pv = newSV(1);
                        av_push(av, pv);
                        SvUPGRADE(pv, SVt_PV);
                        SvPOK_on(pv);
                        SvPVX(pv)[0] = unused;
                        SvCUR(pv) = 1;
                    }
                }
            }
        } else if (GIMME_V == G_SCALAR) {
            dXSTARG;
            PUSHu(nr);
        }
    } catch(std::exception &e) {
        std::cout << std::flush;
        croak("entries: %s", e.what());
    } catch(...) {
        croak("Unknown exception");
    }

void
CountLiberties::key_values()
  PPCODE:
    try {
        uint nr = THIS->nr_entries();
        if (GIMME_V == G_LIST) {
            uint height = THIS->height();
            uint offset = THIS->_offset();
            EXTEND(SP, nr*2);

            for (auto const& entries: *THIS) {
                auto stones = THIS->index(entries);
                for (auto const& entry: entries) {
                    SV* pv = newSV(height);
                    sv_2mortal(pv);
                    SvUPGRADE(pv, SVt_PV);
                    SvPOK_on(pv);
                    THIS->column_string(SvPVX(pv), entry, stones);
                    SvCUR(pv) = height;

                    PUSHs(pv);
                    mPUSHu(entry.liberties(offset));
                }
            }
        } else if (GIMME_V == G_SCALAR) {
            dXSTARG;
            PUSHu(nr);
        }
    } catch(std::exception &e) {
        std::cout << std::flush;
        croak("key_values: %s", e.what());
    } catch(...) {
        croak("Unknown exception");
    }

UV
CountLiberties::signature()

IV
CountLiberties::target_width(int target_width = 0)
  CODE:
    try {
        RETVAL = THIS->target_width();
        if (items >= 2) THIS->target_width(target_width);
    } catch(std::exception &e) {
        croak("target_width: %s", e.what());
    } catch(...) {
        croak("Unknown exception");
    }
  OUTPUT:
    RETVAL

IV
CountLiberties::filter(int x, int y, int filter = 0)
  CODE:
    try {
        RETVAL = THIS->filter(x, y);
        if (items >= 4) THIS->filter(x, y, filter);
    } catch(std::exception &e) {
        croak("filter: %s", e.what());
    } catch(...) {
        croak("Unknown exception");
    }
  OUTPUT:
    RETVAL

UV
CountLiberties::record_need()

int
CountLiberties::record_map(int x, int y)
  CODE:
    try {
        RETVAL = THIS->record_map(x, y);
    } catch(std::exception &e) {
        croak("record_map: %s", e.what());
    } catch(...) {
        croak("Unknown exception");
    }
  OUTPUT:
    RETVAL

void
CountLiberties::record(int x, int y)
  PPCODE:
    try {
        THIS->record(x, y);
    } catch(std::exception &e) {
        croak("record: %s", e.what());
    } catch(...) {
        croak("Unknown exception");
    }

void
CountLiberties::record_by_cost()
  PPCODE:
    try {
        THIS->record_by_cost();
    } catch(std::exception &e) {
        croak("record_by_cost: %s", e.what());
    } catch(...) {
        croak("Unknown exception");
    }

void
CountLiberties::records()
  PPCODE:
    uint nr = THIS->record_size();
    if (GIMME_V == G_LIST) {
        EXTEND(SP, nr);
        int pos = 0;
        for (auto const& coord: THIS->records()) {
            AV* av = newAV();
            SV* rv = newRV_noinc((SV *) av);
            sv_2mortal(rv);
            PUSHs(rv);

            av_extend(av, 2);
            av_push(av, newSVuv(coord.x()));
            av_push(av, newSVuv(coord.y()));
            av_push(av, newSViv(THIS->maximum_history(pos) ? 1 : -1));

            ++pos;
        }
    } else if (GIMME_V == G_SCALAR) {
        dXSTARG;
        PUSHu(nr);
    }

void
CountLiberties::record_sort()

void
CountLiberties::record_flush()

UV
CountLiberties::record_size()

void
CountLiberties::record_last_column(int index)
  PPCODE:
    int y0[CountLiberties::EXPANDED_SIZE];
    uint nr = THIS->record_last_column(index, y0);
    if (GIMME_V == G_LIST) {
        EXTEND(SP, nr);
        for (uint i=0; i<nr; ++i)
            mPUSHi(y0[i]);
    } else if (GIMME_V == G_SCALAR) {
        dXSTARG;
        PUSHu(nr);
    }

NV
CountLiberties::cost(int pos, double cost = 0)
  CODE:
    try {
        RETVAL = THIS->cost(pos);
        if (items >= 3) THIS->cost(pos, cost);
    } catch(std::exception &e) {
        croak("cost: %s", e.what());
    } catch(...) {
        croak("Unknown exception");
    }
  OUTPUT:
    RETVAL

int
CountLiberties::run_round(int x, int y)
  CODE:
    try {
        RETVAL = THIS->run_round(x, y);
    } catch(std::exception &e) {
        croak("run_round: %s", e.what());
    } catch(...) {
        croak("Unknown exception");
    }
  OUTPUT:
    RETVAL

UV
CountLiberties::max_raw_max()

UV
CountLiberties::raw_max()

UV
CountLiberties::raw_min()

UV
CountLiberties::max_size()

int
CountLiberties::_offset()

int
CountLiberties::maximum()

bool
CountLiberties::no_solution()

bool
CountLiberties::no_entries()

bool
CountLiberties::reversed()

int
CountLiberties::maximum_history(int bit)

UV
CountLiberties::maximum_column()
  CODE:
    RETVAL = THIS->maximum_column().index();
  OUTPUT:
    RETVAL

static UV
CountLiberties::entry_set_size()
  CODE:
    PERL_UNUSED_VAR(CLASS);
    RETVAL = sizeof(CountLiberties::EntrySet);
  OUTPUT:
    RETVAL

static UV
CountLiberties::countliberties_size()
  CODE:
    PERL_UNUSED_VAR(CLASS);
    RETVAL = sizeof(CountLiberties);
  OUTPUT:
    RETVAL

static UV
CountLiberties::entry_size()
  CODE:
    PERL_UNUSED_VAR(CLASS);
    RETVAL = sizeof(CountLiberties::Entry);
  OUTPUT:
    RETVAL

static UV
CountLiberties::thread_data_size()
  CODE:
    PERL_UNUSED_VAR(CLASS);
    RETVAL = sizeof(CountLiberties::ThreadData);
  OUTPUT:
    RETVAL

static UV
CountLiberties::vector_size()
  CODE:
    PERL_UNUSED_VAR(CLASS);
    std::vector<int> dummy;
    RETVAL = sizeof(dummy);
  OUTPUT:
    RETVAL

static UV
CountLiberties::max_height()
  CODE:
    PERL_UNUSED_VAR(CLASS);
    RETVAL = CountLiberties::max_height();
  OUTPUT:
    RETVAL

static const char*
CountLiberties::malloc_library()
  PREINIT:
    // The file that has the malloc that is really used, for example because of
    // LD_PRELOAD. undef if that is not known
    Dl_info malloc_info;
  CODE:
    PERL_UNUSED_VAR(CLASS);
    void* malloc_address = dlsym(RTLD_DEFAULT, "malloc");
    RETVAL = malloc_address && dladdr(malloc_address, &malloc_info) ?
        malloc_info.dli_fname : nullptr;
  OUTPUT:
    RETVAL

static void
CountLiberties::malloc_stats(const char* opts = nullptr)
  PPCODE:
    PERL_UNUSED_VAR(CLASS);
#ifdef JEMALLOC
    je_malloc_stats result;
    result.length = 0;
    malloc_stats_print(je_malloc_stats_cb, &result, opts);
    SV* pv = newSVpvn(result.buffer, result.length);
    sv_2mortal(pv);
    PUSHs(pv);
#else  /* JEMALLOC */
    PERL_UNUSED_VAR(opts);
# ifdef TCMALLOC
    char buffer[4096];
    MallocExtension::instance()->GetStats(buffer, sizeof(buffer));
    SV* pv = newSVpv(buffer, 0);
    sv_2mortal(pv);
    PUSHs(pv);
# else  /* TCMALLOC */
    croak("jemalloc/tcmalloc not compiled in");
# endif /* TCMALLOC */
#endif /* JEMALLOC */

UV
get_memory(...)
  CODE:
    PERL_UNUSED_VAR(items);
    RETVAL = CountLiberties::get_memory();
  OUTPUT:
    RETVAL

UV
nr_threads_default(...)
  CODE:
    PERL_UNUSED_VAR(items);
    RETVAL = std::thread::hardware_concurrency();
  OUTPUT:
    RETVAL

UV nr_cpus(...)
  PREINIT:
    cpu_set_t cs;
  CODE:
    PERL_UNUSED_VAR(items);
    if (sched_getaffinity(0, sizeof(cs), &cs))
        croak("Could not determine number of CPUs: %s", strerror(errno));
    RETVAL = CPU_COUNT(&cs);
  OUTPUT:
    RETVAL

static void
CountLiberties::malloc_property(const char* property, UV new_value=0)
  PPCODE:
    PERL_UNUSED_VAR(CLASS);
#ifdef JEMALLOC
    dXSTARG;
    size_t len;
    int rc;
    SV *pv;
    // size_t len = sizeof(buffer);
    union {
        int int_value;
        uint uint_value;
        uint32_t uint32_value;
        uint64_t uint64_value;
        size_t size_value;
        ssize_t ssize_value;
        bool bool_value;
        char const* char_value;
    };
    switch(new_value) {
        case 0:
          len = sizeof(uint_value);
          rc = mallctl(property, &uint_value, &len, nullptr, 0);
          if (rc) croak("mallctl error %d", rc);
          PUSHu(uint_value);
          break;
        case 1:
          len = sizeof(uint32_value);
          rc = mallctl(property, &uint32_value, &len, nullptr, 0);
          if (rc) croak("mallctl error %d", rc);
          PUSHu(uint32_value);
          break;
        case 2:
          len = sizeof(uint64_value);
          rc = mallctl(property, &uint64_value, &len, nullptr, 0);
          if (rc) croak("mallctl error %d", rc);
          PUSHu(uint64_value);
          break;
        case 3:
          len = sizeof(bool_value);
          rc = mallctl(property, &bool_value, &len, nullptr, 0);
          if (rc) croak("mallctl error %d", rc);
          PUSHs(bool_value ? &PL_sv_yes : &PL_sv_no);
          break;
        case 4:
          len = sizeof(size_value);
          rc = mallctl(property, &size_value, &len, nullptr, 0);
          if (rc) croak("mallctl error %d", rc);
          PUSHu(size_value);
          break;
        case 5:
          len = sizeof(ssize_value);
          rc = mallctl(property, &ssize_value, &len, nullptr, 0);
          if (rc) croak("mallctl error %d", rc);
          PUSHi(ssize_value);
          break;
        case 6:
          len = sizeof(int_value);
          rc = mallctl(property, &int_value, &len, nullptr, 0);
          if (rc) croak("mallctl error %d", rc);
          PUSHi(int_value);
          break;
        case 7:
          len = sizeof(char_value);
          rc = mallctl(property, &char_value, &len, nullptr, 0);
          if (rc) croak("mallctl error %d", rc);
          pv = newSVpvn(char_value, 0);
          sv_2mortal(pv);
          PUSHs(pv);
          break;
        default:
          croak("Unknown property type");
    }
#else  /* JEMALLOC */
# ifdef TCMALLOC
    size_t value;
    if (items >= 3) {
        value = new_value;
        MallocExtension::instance()->SetNumericProperty(property, value);
    }
    MallocExtension::instance()->GetNumericProperty(property, &value);
    dXSTARG;
    PUSHu(value);
# else  /* TCMALLOC */
    croak("tcmalloc not compiled in");
# endif /* TCMALLOC */
#endif /* JEMALLOC */

UV
history_bits(...)
  CODE:
    PERL_UNUSED_VAR(items);
    RETVAL = CountLiberties::HISTORY_BITS;
  OUTPUT:
    RETVAL

void
CountLiberties::map_load_factor(float factor)

void
CountLiberties::topology_load_factor(float factor)

void
revision_system(...)
  PPCODE:
    PERL_UNUSED_VAR(items);
    mPUSHp(revision_system, strlen(revision_system));

void
parent_revision(...)
  PPCODE:
    PERL_UNUSED_VAR(items);
    mPUSHp(parent_revision, strlen(parent_revision));

void
current_revision(...)
  PPCODE:
    PERL_UNUSED_VAR(items);
    mPUSHp(current_revision, strlen(current_revision));

void
compile_date(...)
  PPCODE:
    PERL_UNUSED_VAR(items);
    mPUSHp(compile_date, strlen(compile_date));

void
compile_time(...)
  PPCODE:
    PERL_UNUSED_VAR(items);
    mPUSHp(compile_time, strlen(compile_time));

MODULE = Go::CountLiberties		PACKAGE = Go::CountLiberties::CountChains

# Methods that have the same name as a method of Go::CountLiberties do the same
# thing. Here a class is a pattern and an entry is a column

SV *
new(char *class_name, int height, unsigned int nr_threads = 1, bool save_thread = true)
  PREINIT:
    CountChains* counter;
  CODE:
    try {
        counter = new CountChains(height, nr_threads, save_thread);
    } catch(std::bad_alloc const&) {
        croak("new: Not enough memory for height %d", height);
    } catch(std::exception &e) {
        croak("new: %s", e.what());
    } catch(...) {
        croak("Unknown exception");
    }
    RETVAL = newSV(0);
    sv_setref_pv(RETVAL, class_name, counter);
  OUTPUT:
    RETVAL

void
CountChains::DESTROY()

void
CountChains::clear()

void
CountChains::add_board_column()
  CODE:
    try {
        THIS->add_board_column();
    } catch(std::exception &e) {
        croak("add_board_column: %s", e.what());
    } catch(...) {
        croak("Unknown exception");
    }

unsigned int
CountChains::height()

unsigned int
CountChains::width()

# 0 if the last board column was calculated, otherwise the calculated width that
# has the same columns
unsigned int
CountChains::repeated_width()

UV
CountChains::nr_classes()
  CODE:
    RETVAL = THIS->nr_patterns();
  OUTPUT:
    RETVAL

bool
CountChains::valid_class(UV pattern)
  CODE:
    if (pattern >= THIS->nr_patterns()) croak("pattern too large");
    RETVAL = THIS->is_stored(pattern);
  OUTPUT:
    RETVAL

UV
CountChains::nr_entries(UV pattern=0)
  CODE:
    if (items > 1) {
        if (pattern >= THIS->nr_patterns()) croak("pattern too large");
        if (THIS->repeated_width()) croak("These columns were not calculated");
        RETVAL = THIS->nr_columns(pattern);
    } else
        RETVAL = THIS->nr_columns();
  OUTPUT:
    RETVAL

bool
CountChains::no_entries()
  CODE:
    RETVAL = THIS->nr_columns() == 0;
  OUTPUT:
    RETVAL

SV*
CountChains::raw_class_bits(UV pattern)
  CODE:
    if (pattern >= THIS->nr_patterns()) croak("pattern too large");
    if (THIS->repeated_width()) croak("These columns were not calculated");
    STRLEN nr_bytes = THIS->nr_columns(pattern) * THIS->bytes_per_column();
    RETVAL = newSV(nr_bytes+1);
    SvPOK_on(RETVAL);
    SvCUR_set(RETVAL, nr_bytes);
    THIS->copy_columns(SvPVX(RETVAL), pattern);
    SvPVX(RETVAL)[nr_bytes] = 0;
  OUTPUT:
    RETVAL

bool
CountChains::no_solution()
  CODE:
    RETVAL = !THIS->has_maximum();
  OUTPUT:
    RETVAL

int
CountChains::maximum()

UV
CountChains::signature()

void
CountChains::extra_liberties(unsigned int extra_liberties)

# Arguments after the width are the wanted number of liberties for width 1, 2, ...
void
CountChains::save_for_boards(std::string directory, unsigned int width, ...)
  CODE:
    try {
        std::vector<int> wanted_liberties;
        for (I32 i = 3; i < items; ++i) wanted_liberties.emplace_back(SvIV(ST(i)));
        THIS->save_for_boards(directory, width, wanted_liberties);
    } catch(std::exception &e) {
        croak("save_for_boards: %s", e.what());
    } catch(...) {
        croak("Unknown exception");
    }

# Arguments are board widths
void
CountChains::start_boards(...)
  CODE:
    try {
        std::vector<uint> widths;
        for (I32 i = 1; i < items; ++i) widths.emplace_back(SvUV(ST(i)));
        THIS->start_boards(widths);
    } catch(std::exception &e) {
        croak("start_boards: %s", e.what());
    } catch(...) {
        croak("Unknown exception");
    }

unsigned int
CountChains::go_back_board_column()
  CODE:
    try {
        RETVAL = THIS->go_back_board_column();
    } catch(std::bad_alloc const&) {
        croak("go_back_board_column: Not enough memory");
    } catch(std::exception &e) {
        croak("go_back_board_column: %s", e.what());
    } catch(...) {
        croak("Unknown exception");
    }
  OUTPUT:
    RETVAL

UV
CountChains::nr_followed_columns()

# Returns for each width given to start_boards an array reference with first a
# boolean that is true if the board is one group, then for each board column a
# number with bit 0 set if there is a stone in the top row, and so on
void
CountChains::boards()
  PREINIT:
    std::vector<CountChains::Board> boards;
  PPCODE:
    try {
        boards = THIS->boards();
    } catch(std::exception &e) {
        croak("boards: %s", e.what());
    } catch(...) {
        croak("Unknown exception");
    }
    EXTEND(SP, static_cast<SSize_t>(boards.size()));
    for (auto const& board: boards) {
        AV* board_av = newAV();
        PUSHs(sv_2mortal(newRV_noinc(reinterpret_cast<SV *>(board_av))));
        av_push(board_av, newSViv(board.is_one_group));
        for (auto stones: board.columns) av_push(board_av, newSVuv(stones));
    }

UV
CountChains::peak_saved_bytes()

NV
CountChains::disk_wait_seconds()

static bool
CountChains::compresses_saved_columns()
  CODE:
    PERL_UNUSED_VAR(CLASS);
    RETVAL = CountChains::compresses_saved_columns();
  OUTPUT:
    RETVAL

static UV
CountChains::max_height()
  CODE:
    PERL_UNUSED_VAR(CLASS);
    RETVAL = CountChains::max_height();
  OUTPUT:
    RETVAL

static NV
CountChains::expected_memory(int height)
  CODE:
    PERL_UNUSED_VAR(CLASS);
    RETVAL = CountChains::expected_memory(height);
  OUTPUT:
    RETVAL

# The most memory (in bytes) the process has used so far
UV
get_memory(...)
  CODE:
    PERL_UNUSED_VAR(items);
    RETVAL = CountChains::peak_memory();
  OUTPUT:
    RETVAL
