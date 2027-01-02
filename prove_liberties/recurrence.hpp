// Finds the recurrence of a series of numbers: how each number follows from a fixed number
// of earlier ones. Also splits the polynomial of a recurrence into factors

#ifndef RECURRENCE_HPP
#define RECURRENCE_HPP

#include <algorithm>
#include <cmath>
#include <cstddef>
#include <cstdint>
#include <string>
#include <utility>
#include <vector>

#include "big_number.hpp"

// The coefficient of the highest power of x comes first, and is always 1 here. As a
// recurrence, x^2-3x+2 means: a number - 3 times the one before it + 2 times the one before
// that is 0
typedef std::vector<BigNumber> Polynomial;

inline size_t degree(Polynomial const& polynomial) { return polynomial.size() - 1; }

// What the recurrence gives for the numbers from series[first] on. It is 0 if the last of
// these numbers follows from the ones before it
inline BigNumber recurrence_error(Polynomial const& polynomial, std::vector<BigNumber> const& series, size_t first) {
    BigNumber error;
    for (size_t i = 0; i < polynomial.size(); ++i) error = error + polynomial[i] * series[first + degree(polynomial) - i];
    return error;
}

// Makes the series longer with numbers that follow from the recurrence
inline void extend_series(Polynomial const& polynomial, std::vector<BigNumber>& series, size_t wanted_size) {
    while (series.size() < wanted_size) {
        // The error is this much too low if the next number is 0
        series.push_back(0);
        series.back() = -recurrence_error(polynomial, series, series.size() - polynomial.size());
    }
}

/* ========================================================================= */

// Calculating with the remainders after division by a prime below 2 to the power 63
class PrimeField {
  public:
    explicit PrimeField(uint64_t prime) : prime_{prime} {}

    uint64_t subtract(uint64_t a, uint64_t b) const { return a >= b ? a - b : a + prime_ - b; }
    uint64_t multiply(uint64_t a, uint64_t b) const { return static_cast<unsigned __int128>(a) * b % prime_; }
    uint64_t power(uint64_t a, uint64_t exponent) const {
        uint64_t result = 1;
        for (; exponent; exponent /= 2, a = multiply(a, a))
            if (exponent % 2) result = multiply(result, a);
        return result;
    }
    uint64_t inverse(uint64_t a) const { return power(a, prime_ - 2); }

    // The shortest recurrence of a series of remainders, by the method of Berlekamp and
    // Massey. The coefficients are in the same order as in a Polynomial. The last ones are 0
    // if the first numbers of the series do not obey the recurrence
    std::vector<uint64_t> shortest_recurrence(std::vector<uint64_t> const& series) const {
        // earlier is the recurrence before the last time that it became longer. It gave
        // earlier_error instead of 0, nr_since numbers ago
        std::vector<uint64_t> present(1, 1), earlier(1, 1);
        uint64_t earlier_error = 1;
        size_t length = 0, nr_since = 1;
        for (size_t i = 0; i < series.size(); ++i, ++nr_since) {
            uint64_t error = 0;
            for (size_t j = 0; j < present.size() && j <= i; ++j)
                error = (error + static_cast<unsigned __int128>(present[j]) * series[i - j]) % prime_;
            if (!error) continue;
            std::vector<uint64_t> const before(present);
            uint64_t const ratio = multiply(error, inverse(earlier_error));
            present.resize(std::max(present.size(), earlier.size() + nr_since), 0);
            for (size_t j = 0; j < earlier.size(); ++j)
                present[j + nr_since] = subtract(present[j + nr_since], multiply(ratio, earlier[j]));
            if (2 * length > i) continue;
            length = i + 1 - length;
            earlier = before;
            earlier_error = error;
            nr_since = 0;
        }
        present.resize(length + 1, 0);
        return present;
    }

  private:
    uint64_t prime_;
};

// The highest prime below this odd number, which must be below 2 to the power 63
inline uint64_t prime_below(uint64_t number) {
    // The test of Miller and Rabin. With these bases it is never wrong below 2 to the power 64
    auto is_prime = [](uint64_t candidate) {
        PrimeField const field(candidate);
        for (uint64_t base: {2, 3, 5, 7, 11, 13, 17, 19, 23, 29, 31, 37}) {
            uint64_t exponent = candidate - 1;
            while (exponent % 2 == 0) exponent /= 2;
            uint64_t power = field.power(base, exponent);
            if (power == 1) continue;
            for (; power != candidate - 1; power = field.multiply(power, power), exponent *= 2)
                if (exponent == candidate - 1) return false;
        }
        return true;
    };
    do number -= 2; while (!is_prime(number));
    return number;
}

// The shortest recurrence of a series, or an empty polynomial if the series is too short to
// find it. This is calculated modulo a few primes, which does not prove that it is right. The
// last coefficients are 0 if the first numbers of the series do not obey the recurrence
inline Polynomial find_recurrence(std::vector<BigNumber> const& series) {
    // So many numbers must agree with a recurrence that they were not needed to find
    size_t const NR_EXTRA = 4;
    // For coefficients with many more digits than any recurrence here has
    int const MOST_PRIMES = 100;

    uint64_t prime = (UINT64_C(1) << 62) + 1;
    // The coefficients modulo the product of the primes so far, from 0 up
    std::vector<BigNumber> remainders;
    BigNumber product(1);
    Polynomial polynomial;
    for (int i = 0; i < MOST_PRIMES; ++i) {
        prime = prime_below(prime);
        PrimeField const field(prime);
        std::vector<uint64_t> numbers;
        for (BigNumber const& number: series) numbers.push_back(number.modulo(prime));
        std::vector<uint64_t> const found = field.shortest_recurrence(numbers);
        if (series.size() < 2 * (found.size() - 1) + NR_EXTRA) return Polynomial();
        // A few primes can give a recurrence that is too short
        if (found.size() < remainders.size()) continue;
        if (found.size() > remainders.size()) {
            remainders.assign(found.size(), 0);
            product = 1;
            polynomial.clear();
        }
        // Add a multiple of the product that gives the right remainder for this prime too
        uint64_t const inverse = field.inverse(product.modulo(prime));
        for (size_t j = 0; j < found.size(); ++j) {
            uint64_t const factor = field.multiply(field.subtract(found[j], remainders[j].modulo(prime)), inverse);
            remainders[j] = remainders[j] + product * BigNumber(factor);
        }
        product = product * BigNumber(prime);
        // The coefficients are the numbers closest to 0 with these remainders
        Polynomial next;
        for (BigNumber const& remainder: remainders)
            next.push_back((product - remainder - remainder).is_negative() ? remainder - product : remainder);
        if (next == polynomial) return polynomial;
        polynomial = next;
    }
    return Polynomial();
}

/* ========================================================================= */

// For example x^2+4x+8
inline std::string polynomial_text(Polynomial const& polynomial) {
    std::string text;
    for (size_t i = 0; i < polynomial.size(); ++i) {
        size_t const exponent = degree(polynomial) - i;
        if (polynomial[i] == 0) continue;
        std::string coefficient = polynomial[i].to_string();
        if (!text.empty() && !polynomial[i].is_negative()) coefficient.insert(0, "+");
        // The 1 of 1x is not shown
        if (exponent && (polynomial[i] == 1 || polynomial[i] == -1)) coefficient.pop_back();
        text += coefficient + (exponent ? "x" : "") + (exponent > 1 ? "^" + std::to_string(exponent) : "");
    }
    return text;
}

// Divides the polynomial if that leaves no remainder
inline bool divide_exactly(Polynomial& polynomial, Polynomial const& divisor) {
    if (degree(polynomial) < degree(divisor)) return false;
    Polynomial rest(polynomial);
    size_t const quotient_size = polynomial.size() - degree(divisor);
    for (size_t i = 0; i < quotient_size; ++i)
        for (size_t j = 1; j < divisor.size(); ++j) rest[i + j] = rest[i + j] - rest[i] * divisor[j];
    if (std::any_of(rest.begin() + quotient_size, rest.end(), [](BigNumber const& number) { return number != 0; })) return false;
    rest.resize(quotient_size);
    polynomial = rest;
    return true;
}

// Factors with whole coefficients that can be expected in the recurrence for the number of
// best groups. README.md explains the cosines
inline std::vector<Polynomial> expected_factors(int height) {
    std::vector<Polynomial> factors{ {1, -2}, {1, -1} };
    if (height % 3 != 2) return factors;
    int const nr_parts = 2 * (height / 3 + 1);
    auto greatest_common_divisor = [](int a, int b) {
        while (b) { int const rest = a % b; a = b; b = rest; }
        return a;
    };
    // The angles that belong together are the multiples of the same part of a circle
    for (int divisor = nr_parts; divisor >= 3; --divisor) {
        if (nr_parts % divisor) continue;
        std::vector<long double> product(1, 1);
        for (int i = 1; 2 * i < divisor; ++i) {
            if (greatest_common_divisor(i, divisor) != 1) continue;
            long double const c = 2 * std::cos(2 * std::acos(-1.0L) * i / divisor);
            long double const factor[] = { 1, -2 - 6 * c, (1 - c) * (1 - c) * (1 - c) };
            std::vector<long double> next(product.size() + 2, 0);
            for (size_t j = 0; j < product.size(); ++j)
                for (int k = 0; k < 3; ++k) next[j + k] += product[j] * factor[k];
            product.swap(next);
        }
        Polynomial factor;
        for (long double coefficient: product) factor.push_back(std::llround(coefficient));
        // A root 0 has no meaning in a recurrence
        while (factor.back() == 0) factor.pop_back();
        factors.push_back(factor);
    }
    std::stable_sort(factors.begin(), factors.end(), [](Polynomial const& a, Polynomial const& b) {
        if (a.size() != b.size()) return a.size() < b.size();
        // The highest root first
        return a.size() == 2 && (a[1] - b[1]).is_negative();
    });
    return factors;
}

// For example (x-2)^3 (x-1)^4. Every factor is divided out exactly. If something is left that
// has no expected factor, it is one factor in the text
inline std::string factors_text(Polynomial polynomial, int height) {
    std::string text;
    auto add_factor = [&](Polynomial const& factor, int power) {
        text += (text.empty() ? "(" : " (") + polynomial_text(factor) + ")" + (power > 1 ? "^" + std::to_string(power) : "");
    };
    for (Polynomial const& factor: expected_factors(height)) {
        int power = 0;
        while (divide_exactly(polynomial, factor)) ++power;
        if (power) add_factor(factor, power);
    }
    if (degree(polynomial)) add_factor(polynomial, 1);
    return text;
}

#endif /* RECURRENCE_HPP */
