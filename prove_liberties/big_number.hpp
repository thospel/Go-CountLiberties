// Whole numbers of any size, positive or negative

#ifndef BIG_NUMBER_HPP
#define BIG_NUMBER_HPP

#include <algorithm>
#include <cstddef>
#include <cstdint>
#include <string>
#include <utility>
#include <vector>

class BigNumber {
  public:
    BigNumber(int64_t value = 0) : words_(1, static_cast<uint64_t>(value)) {}
    // The lowest word first. If the highest bit is set the number is negative, in the same
    // way as for an int64_t (two's complement)
    explicit BigNumber(std::vector<uint64_t> words) : words_(std::move(words)) { shorten(); }

    bool is_negative() const { return words_.back() >> 63; }
    // All higher words only repeat the sign
    uint64_t word(size_t i) const { return i < words_.size() ? words_[i] : is_negative() ? ~UINT64_C(0) : 0; }
    // The number of bits without the sign
    int nr_bits() const {
        if (is_negative()) return (-*this).nr_bits();
        uint64_t const highest = words_.back();
        return 64 * static_cast<int>(words_.size()) - (highest ? __builtin_clzll(highest) : 64);
    }

    BigNumber operator-() const { return BigNumber(0) - *this; }
    friend BigNumber operator+(BigNumber const& a, BigNumber const& b) { return sum(a, b, 0); }
    // -b is the same as 1 more than b with all bits reversed
    friend BigNumber operator-(BigNumber const& a, BigNumber const& b) { return sum(a, b, ~UINT64_C(0)); }
    friend BigNumber operator*(BigNumber const& a, BigNumber const& b) {
        if (a.is_negative()) return -(-a * b);
        if (b.is_negative()) return -(a * -b);
        std::vector<uint64_t> words(a.words_.size() + b.words_.size(), 0);
        for (size_t i = 0; i < a.words_.size(); ++i) {
            uint64_t carry = 0;
            for (size_t j = 0; j < b.words_.size(); ++j) {
                unsigned __int128 const product = static_cast<unsigned __int128>(a.words_[i]) * b.words_[j] + words[i + j] + carry;
                words[i + j] = static_cast<uint64_t>(product);
                carry = product >> 64;
            }
            words[i + b.words_.size()] = carry;
        }
        return BigNumber(std::move(words));
    }
    friend bool operator==(BigNumber const& a, BigNumber const& b) { return a.words_ == b.words_; }
    friend bool operator!=(BigNumber const& a, BigNumber const& b) { return !(a == b); }

    // From 0 to divisor - 1, also for negative numbers
    uint64_t modulo(uint64_t divisor) const {
        uint64_t const highest = words_.back();
        uint64_t rest = is_negative() ? (divisor - (0 - highest) % divisor) % divisor : highest % divisor;
        for (size_t i = words_.size() - 1; i-- > 0; )
            rest = (static_cast<unsigned __int128>(rest) << 64 | words_[i]) % divisor;
        return rest;
    }

    std::string to_string() const {
        if (is_negative()) return "-" + (-*this).to_string();
        // As many digits at a time as fit in 32 bits, because dividing 64 bits is fast
        uint64_t const BILLION = 1000000000;
        int const NR_DIGITS = 9;
        std::string digits;
        std::vector<uint64_t> words(words_);
        do {
            uint64_t rest = 0;
            for (size_t i = words.size(); i-- > 0; ) {
                uint64_t const high = rest << 32 | words[i] >> 32;
                uint64_t const low = high % BILLION << 32 | (words[i] & UINT32_MAX);
                words[i] = high / BILLION << 32 | low / BILLION;
                rest = low % BILLION;
            }
            for (int i = 0; i < NR_DIGITS; ++i, rest /= 10) digits.push_back('0' + static_cast<int>(rest % 10));
            while (words.size() > 1 && words.back() == 0) words.pop_back();
        } while (words.back() != 0);
        while (digits.size() > 1 && digits.back() == '0') digits.pop_back();
        std::reverse(digits.begin(), digits.end());
        return digits;
    }

  private:
    // The bits of b that are set in reversed_bits are reversed. If these are all bits, 1 is added
    static BigNumber sum(BigNumber const& a, BigNumber const& b, uint64_t reversed_bits) {
        std::vector<uint64_t> words(std::max(a.words_.size(), b.words_.size()) + 1);
        uint64_t carry = reversed_bits & 1;
        for (size_t i = 0; i < words.size(); ++i) {
            unsigned __int128 const added = static_cast<unsigned __int128>(a.word(i)) + (b.word(i) ^ reversed_bits) + carry;
            words[i] = static_cast<uint64_t>(added);
            carry = added >> 64;
        }
        return BigNumber(std::move(words));
    }
    // Equal numbers always have the same words, because these are as few as possible
    void shorten() {
        while (words_.size() > 1 && words_.back() == ((words_[words_.size() - 2] >> 63) ? ~UINT64_C(0) : 0)) words_.pop_back();
    }

    std::vector<uint64_t> words_;
};

#endif /* BIG_NUMBER_HPP */
