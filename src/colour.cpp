// CIE Lab colours to "#RRGGBB" with the arithmetic of
// farver::encode_colour(from = "lab") (farver's ColorSpace conversion: L
// capped to [0, 100], Lab to XYZ against a white reference, XYZ to linear
// sRGB, the sRGB transfer function, each channel times 255 rounded half to
// even and capped to [0, 255]).
//
// The transfer function's power is the costly step. A channel byte is a
// step function of the linear value, so it is read from the values at which
// it steps up, found by bisection over doubles with the same power function.
// Values within a few thousand doubles of a step, and values outside the
// table's range, take the power function itself.
#include <Rcpp.h>
#include <algorithm>
#include <cmath>
#include <cstdint>
#include <cstring>
#include <unordered_map>
#include <vector>

namespace {

#ifdef WORDS_BIGENDIAN
inline int double2int(double d) { return static_cast<int>(std::round(d)); }
#else
// Round half to even through the double whose low 32 bits hold the integer.
inline int double2int(double d) {
  d += 6755399441055744.0;
  int out;
  std::memcpy(&out, &d, sizeof out);
  return out;
}
#endif

inline int cap0255(int x) { return x < 0 ? 0 : (x > 255 ? 255 : x); }

const double linear_knee = 0.0031308;

inline int srgb_byte_direct(double r) {
  r = ((r > linear_knee) ? (1.055 * std::pow(r, 1 / 2.4) - 0.055) : (12.92 * r)) * 255.0;
  return cap0255(double2int(r));
}

inline std::uint64_t bits_of(double x) {
  std::uint64_t b;
  std::memcpy(&b, &x, sizeof b);
  return b;
}

inline double double_of(std::uint64_t b) {
  double x;
  std::memcpy(&x, &b, sizeof x);
  return x;
}

// Above the knee and up to `top`, the byte is `base` plus the number of
// steps at or below the value.
struct TransferSteps {
  const double top = 4.0;
  const std::uint64_t margin = 4096;
  int base = 0;
  std::vector<double> steps;
  bool usable = false;

  TransferSteps() {
    const std::uint64_t first = bits_of(std::nextafter(linear_knee, top)), last = bits_of(top);
    base = srgb_byte_direct(double_of(first));
    if (srgb_byte_direct(top) != 255) return;
    for (int k = base + 1; k <= 255; ++k) {
      std::uint64_t lo = first, hi = last;
      while (lo < hi) {
        const std::uint64_t mid = lo + (hi - lo) / 2;
        if (srgb_byte_direct(double_of(mid)) >= k) hi = mid; else lo = mid + 1;
      }
      steps.push_back(double_of(lo));
    }
    usable = true;
  }

  int byte(double r) const {
    if (!usable || !(r > linear_knee && r <= top)) return srgb_byte_direct(r);
    const auto at = std::upper_bound(steps.begin(), steps.end(), r) - steps.begin();
    const std::uint64_t b = bits_of(r);
    if (at > 0 && b - bits_of(steps[at - 1]) < margin) return srgb_byte_direct(r);
    if (at < static_cast<std::ptrdiff_t>(steps.size()) && bits_of(steps[at]) - b <= margin) return srgb_byte_direct(r);
    return base + static_cast<int>(at);
  }
};

const TransferSteps& transfer_steps() {
  static const TransferSteps table;
  return table;
}

const char hex_digits[] = "0123456789ABCDEF";

// The sRGB bytes of a Lab colour packed as 0xRRGGBB, or -1 where a value is
// not finite.
inline std::int32_t lab_key(double l, double a, double b, double wx, double wy, double wz,
                            const TransferSteps& steps) {
  if (!(R_finite(l) && R_finite(a) && R_finite(b))) return -1;
  l = l < 0.0 ? 0.0 : (l > 100.0 ? 100.0 : l);
  double y = (l + 16.0) / 116.0;
  double x = a / 500.0 + y;
  double z = y - b / 200.0;
  const double x3 = x * x * x, y3 = y * y * y, z3 = z * z * z;
  x = ((x3 > 0.008856) ? x3 : ((x - 16.0 / 116.0) / 7.787)) * wx;
  y = ((y3 > 0.008856) ? y3 : ((y - 16.0 / 116.0) / 7.787)) * wy;
  z = ((z3 > 0.008856) ? z3 : ((z - 16.0 / 116.0) / 7.787)) * wz;
  if (!(R_finite(x) && R_finite(y) && R_finite(z))) return -1;
  x = x / 100.0; y = y / 100.0; z = z / 100.0;
  const double r = x * 3.2404542 + y * -1.5371385 + z * -0.4985314;
  const double g = x * -0.9692660 + y * 1.8760108 + z * 0.0415560;
  const double bl = x * 0.0556434 + y * -0.2040259 + z * 1.0572252;
  return (steps.byte(r) << 16) | (steps.byte(g) << 8) | steps.byte(bl);
}

SEXP key_hex(std::int32_t key) {
  char buffer[8] = "#000000";
  for (int k = 0; k < 3; ++k) {
    const int channel = (key >> (16 - 8 * k)) & 255;
    buffer[1 + 2 * k] = hex_digits[channel >> 4];
    buffer[2 + 2 * k] = hex_digits[channel & 15];
  }
  return Rf_mkChar(buffer);
}

}  // namespace

// Colours of Lab rows (l, a, b) as distinct "#RRGGBB" colours, in order of
// first occurrence, and per row the one-based position of its colour among
// them, NA where a value is not finite; `white` is the reference white
// (X, Y, Z) as farver takes it.
// [[Rcpp::export(rng = false)]]
Rcpp::List lab_codes_cpp(Rcpp::NumericVector l, Rcpp::NumericVector a, Rcpp::NumericVector b,
                         Rcpp::NumericVector white) {
  const R_xlen_t n = l.size();
  if (a.size() != n || b.size() != n || white.size() != 3) Rcpp::stop("Invalid Lab inputs.");
  const TransferSteps& steps = transfer_steps();
  const double wx = white[0], wy = white[1], wz = white[2];
  Rcpp::IntegerVector index(Rcpp::no_init(n));
  std::unordered_map<std::int32_t, int> seen;
  std::vector<std::int32_t> keys;
  for (R_xlen_t i = 0; i < n; ++i) {
    const std::int32_t key = lab_key(l[i], a[i], b[i], wx, wy, wz, steps);
    if (key < 0) { index[i] = NA_INTEGER; continue; }
    auto it = seen.emplace(key, static_cast<int>(keys.size()) + 1);
    if (it.second) keys.push_back(key);
    index[i] = it.first->second;
  }
  Rcpp::CharacterVector colours(keys.size());
  for (std::size_t k = 0; k < keys.size(); ++k) SET_STRING_ELT(colours, k, key_hex(keys[k]));
  return Rcpp::List::create(Rcpp::Named("colours") = colours, Rcpp::Named("index") = index);
}

// The sRGB byte of linear values r through the step table and through the
// power function, as two columns.
// [[Rcpp::export(rng = false)]]
Rcpp::IntegerMatrix srgb_bytes_cpp(Rcpp::NumericVector r) {
  const TransferSteps& steps = transfer_steps();
  Rcpp::IntegerMatrix out(r.size(), 2);
  for (R_xlen_t i = 0; i < r.size(); ++i) {
    out(i, 0) = steps.byte(r[i]);
    out(i, 1) = srgb_byte_direct(r[i]);
  }
  return out;
}

// The linear values at which the table's byte steps up.
// [[Rcpp::export(rng = false)]]
Rcpp::NumericVector srgb_steps_cpp() {
  const TransferSteps& steps = transfer_steps();
  return Rcpp::NumericVector(steps.steps.begin(), steps.steps.end());
}
