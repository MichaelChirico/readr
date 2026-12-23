#ifndef FASTREAD_QI_PARSERS
#define FASTREAD_QI_PARSERS

#include "Rinternals.h"
#include <cmath>
#include <cstdint>

/*
    An STL iterator-based string to floating point number conversion.
    This function was adapted from the C standard library of RetroBSD,
    which is based on Berkeley UNIX.
    This function and this function only is BSD license.

    https://retrobsd.googlecode.com/svn/stable/vroom_time.h|31 col 32| for
   (const autosrc str : info->column.slice(start, end)) {/libc/stdlib/strtod.c
   */
inline double
bsd_strtod(const char* begin, const char** endptr, const char decimal_mark) {
  if (begin == *endptr) {
    return NA_REAL;
  }
  if (*begin == 'n' || *begin == '?') {
    *endptr = begin;
    return NA_REAL;
  }
  bool sign = false;
  const char* p = begin;
  const char* end = *endptr;

  /* Maximum significant decimal digits retained in uint64_t mantissa. */
  static const int maxSigDigits = 18;

  /* Largest k such that 10^k is finite in IEEE 754 binary64. */
  static const int maxFinitePow10 = 308;

  /* With at most 18 significant digits, any totalExp < -350 (<= -351) is below
   * 1e-333 and guaranteed to underflow to 0.0 (and |totalExp| - 308 <= 42 fits
   * in powersOf10). */
  static const int minNonZeroExp = -350;

  /* Saturation cap on parsed exponent digits to prevent int64_t overflow. */
  static const std::int64_t maxParsedExp = 1000000000LL;

  /* Table giving binary powers of 10.
   * Entry is 10^2^i.  Used to convert decimal
   * exponents into floating-point numbers. */
  static const double powersOf10[] = {
      1e1,
      1e2,
      1e4,
      1e8,
      1e16,
      1e32,
      1e64,
      1e128,
      1e256,
  };
#if 0
        static double powersOf2[] = {
                2, 4, 16, 256, 65536, 4.294967296e9, 1.8446744073709551616e19,
                //3.4028236692093846346e38, 1.1579208923731619542e77, 1.3407807929942597099e154,
        };
        static double powersOf8[] = {
                8, 64, 4096, 2.81474976710656e14, 7.9228162514264337593e28,
                //6.2771017353866807638e57, 3.9402006196394479212e115, 1.5525180923007089351e231,
        };
        static double powersOf16[] = {
                16, 256, 65536, 1.8446744073709551616e19,
                //3.4028236692093846346e38, 1.1579208923731619542e77, 1.3407807929942597099e154,
        };
#endif

  /*
   * Strip off leading blanks and check for a sign.
   */
  while (p != end && (*p == ' ' || *p == '\t'))
    ++p;
  if (p != end && *p == '-') {
    sign = true;
    ++p;
  } else if (p != end && *p == '+') {
    ++p;
  }

  /* If we don't have a digit or decimal point something is wrong, so return an
   * NA */
  if (p == end || !((*p >= '0' && *p <= '9') || *p == decimal_mark)) {
    *endptr = begin;
    return NA_REAL;
  }

  /*
   * Accumulate up to maxSigDigits significant digits in uint64_t, skipping
   * leading zeros so they do not consume mantissa precision. Track the
   * decimal shift in int64_t: positive for dropped integer digits, negative
   * for fractional digits retained (or leading zeros after the decimal point).
   */
  std::uint64_t mantissa = 0;
  int sigDigits = 0;
  bool hasDigit = false;
  std::int64_t fracExp = 0;

  while (p != end && *p == '0') {
    hasDigit = true;
    ++p;
  }
  while (p != end && *p >= '0' && *p <= '9') {
    hasDigit = true;
    if (sigDigits < maxSigDigits) {
      mantissa = mantissa * 10 + static_cast<std::uint64_t>(*p - '0');
      ++sigDigits;
    } else {
      ++fracExp;
    }
    ++p;
  }
  if (p != end && *p == decimal_mark) {
    ++p;
    if (sigDigits == 0) {
      while (p != end && *p == '0') {
        hasDigit = true;
        --fracExp;
        ++p;
      }
    }
    while (p != end && *p >= '0' && *p <= '9') {
      hasDigit = true;
      if (sigDigits < maxSigDigits) {
        mantissa = mantissa * 10 + static_cast<std::uint64_t>(*p - '0');
        ++sigDigits;
        --fracExp;
      }
      ++p;
    }
  }

  if (!hasDigit) {
    *endptr = begin;
    return NA_REAL;
  }

  /*
   * Skim off the exponent. Rewind to the exponent marker if no digits follow
   * so dangling markers such as "1e" or "1e+" are left as trailing input.
   */
  bool expSign = false;
  std::int64_t exp = 0;
  if (p != end &&
      (*p == 'E' || *p == 'e' || *p == 'S' || *p == 's' || *p == 'F' ||
       *p == 'f' || *p == 'D' || *p == 'd' || *p == 'L' || *p == 'l')) {
    const char* pExp = p;
    ++p;
    if (p != end && *p == '-') {
      expSign = true;
      ++p;
    } else if (p != end && *p == '+') {
      ++p;
    }
    if (p == end || !(*p >= '0' && *p <= '9')) {
      p = pExp;
      expSign = false;
    } else {
      while (p != end && (*p >= '0' && *p <= '9')) {
        if (exp < maxParsedExp) {
          exp = exp * 10 + (*p - '0');
        }
        ++p;
      }
    }
  }

  /*
   * Scale the mantissa by 10^totalExp using binary powers of 10.
   * For negative exponents beyond 1e308, divide by the smaller remainder first
   * (keeping the intermediate value normal) and then by 1e308.
   */
  double fraction = static_cast<double>(mantissa);
  if (mantissa != 0) {
    std::int64_t totalExp = expSign ? (fracExp - exp) : (fracExp + exp);
    if (totalExp > maxFinitePow10) {
      fraction = HUGE_VAL;
    } else if (totalExp < minNonZeroExp) {
      fraction = 0.0;
    } else if (totalExp != 0) {
      bool neg = totalExp < 0;
      int absExp = static_cast<int>(neg ? -totalExp : totalExp);
      bool splitDiv = false;
      if (neg && absExp > maxFinitePow10) {
        splitDiv = true;
        absExp -= maxFinitePow10;
      }
      double dblExp = 1.0;
      for (int i = 0; absExp; absExp >>= 1, ++i) {
        if (absExp & 1) {
          dblExp *= powersOf10[i];
        }
      }
      if (neg) {
        fraction /= dblExp;
        if (splitDiv) {
          fraction /= 1e308;
        }
      } else {
        fraction *= dblExp;
      }
    }
  }

  *endptr = p;
  return sign ? -fraction : fraction;
}

template <typename Iterator, typename Attr>
inline bool parseDouble(
    const char decimalMark, Iterator& first, Iterator& last, Attr& res) {

  res = bsd_strtod(first, &last, decimalMark);
  return !ISNA(res);
}

enum NumberState { STATE_INIT, STATE_LHS, STATE_RHS, STATE_EXP, STATE_FIN };

// First and last are updated to point to first/last successfully parsed
// character
template <typename Iterator, typename Attr>
inline bool parseNumber(
    char decimalMark,
    char groupingMark,
    Iterator& first,
    Iterator& last,
    Attr& res) {

  Iterator cur = first;

  // Advance to first non-character
  for (; cur != last; ++cur) {
    if (*cur == '-' || *cur == decimalMark || (*cur >= '0' && *cur <= '9'))
      break;
  }

  if (cur == last) {
    return false;
  } else { // Move first to start of number
    first = cur;
  }

  double sum = 0, denom = 1, exponent = 0;
  NumberState state = STATE_INIT;
  bool seenNumber = false, exp_init = true;
  double sign = 1.0, exp_sign = 1.0;

  for (; cur != last; ++cur) {
    if (state == STATE_FIN)
      break;

    switch (state) {
    case STATE_INIT:
      if (*cur == '-') {
        state = STATE_LHS;
        sign = -1.0;
      } else if (*cur == decimalMark) {
        state = STATE_RHS;
      } else if (*cur >= '0' && *cur <= '9') {
        seenNumber = true;
        state = STATE_LHS;
        sum = *cur - '0';
      } else {
        goto end;
      }
      break;
    case STATE_LHS:
      if (*cur == groupingMark) {
        // do nothing
      } else if (*cur == decimalMark) {
        state = STATE_RHS;
      } else if (seenNumber && (*cur == 'e' || *cur == 'E')) {
        state = STATE_EXP;
      } else if (*cur >= '0' && *cur <= '9') {
        seenNumber = true;
        sum *= 10;
        sum += *cur - '0';
      } else {
        goto end;
      }
      break;
    case STATE_RHS:
      if (*cur == groupingMark) {
        // do nothing
      } else if (seenNumber && (*cur == 'e' || *cur == 'E')) {
        state = STATE_EXP;
      } else if (*cur >= '0' && *cur <= '9') {
        seenNumber = true;
        denom *= 10;
        sum += (*cur - '0') / denom;
      } else {
        goto end;
      }
      break;
    case STATE_EXP:
      // negative/positive sign only allowed immediately after 'e' or 'E'
      if (*cur == '-' && exp_init) {
        exp_sign = -1.0;
        exp_init = false;
      } else if (*cur == '+' && exp_init) {
        // sign defaults to positive
        exp_init = false;
      } else if (*cur >= '0' && *cur <= '9') {
        exponent *= 10.0;
        exponent += *cur - '0';
        exp_init = false;
      } else {
        goto end;
      }
      break;
    case STATE_FIN:
      goto end;
    }
  }

end:

  // Set last to point to final character used
  last = cur;

  res = sign * sum;

  // If the number was in scientific notation, multiply by 10^exponent
  if (exponent) {
    res *= pow(10.0, exp_sign * exponent);
  }

  return seenNumber;
}

template <typename Iterator, typename Attr>
inline bool parseInt(Iterator& first, Iterator& last, Attr& res) {

  char buf[64];

  size_t expected_size = last - first;

  if (expected_size > sizeof(buf) - 1) {
    res = NA_INTEGER;
    return false;
  }

  std::copy(first, last, buf);
  buf[expected_size] = '\0';

  long lres;
  char* endp;

  errno = 0;
  lres = strtol(buf, &endp, 10);
  size_t parsed_size = endp - buf;
  /* next can happen on a 64-bit platform */
  if (res > INT_MAX || res < INT_MIN)
    lres = NA_INTEGER;
  if (errno == ERANGE)
    lres = NA_INTEGER;

  res = static_cast<int>(lres);

  first += parsed_size;

  return res != NA_INTEGER;
}

#endif
