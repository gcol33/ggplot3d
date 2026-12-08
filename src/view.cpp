// Typed column encodings of the interactive viewer's payload: float32 and
// octahedral int16 bytes, byte planes before compression, and the tests that
// let a column travel as a constant or an arithmetic sequence.
#include <Rcpp.h>
#include <cmath>
#include <cstdint>
#include <cstring>

namespace {

void put_le(unsigned char* out, const void* value, int size) {
  const unsigned char* bytes = static_cast<const unsigned char*>(value);
  const std::uint16_t probe = 1;
  const bool little = *reinterpret_cast<const unsigned char*>(&probe) == 1;
  for (int k = 0; k < size; ++k) out[k] = bytes[little ? k : size - 1 - k];
}

// Sum of three doubles in long double, rounded to double, as rowSums() sums.
double row_sum(double a, double b, double c) {
  long double sum = 0;
  sum += a; sum += b; sum += c;
  return static_cast<double>(sum);
}

// x rounded to the nearest integer, halves to even, as round() rounds, for
// |x| below 2^62: the truncation and the remainder it leaves are exact.
double round_half_even(double x) {
  const long long whole = static_cast<long long>(x);
  const double rest = x - static_cast<double>(whole);
  const bool odd = whole % 2 != 0;
  if (rest > 0.5 || (rest == 0.5 && odd)) return static_cast<double>(whole + 1);
  if (rest < -0.5 || (rest == -0.5 && odd)) return static_cast<double>(whole - 1);
  return static_cast<double>(whole);
}

}  // namespace

// Little-endian float32 bytes of the rows of a column-major matrix of `ncol`
// columns (a vector when `ncol` is 1), row after row, each value rounded to
// float as writeBin(size = 4) rounds it.
// [[Rcpp::export(rng = false)]]
Rcpp::RawVector view_f32_bytes_cpp(Rcpp::NumericVector x, int ncol) {
  const R_xlen_t total = x.size();
  if (ncol < 1 || total % ncol) Rcpp::stop("Invalid float32 column.");
  const R_xlen_t n = total / ncol;
  Rcpp::RawVector out(total * 4);
  unsigned char* bytes = RAW(out);
  for (R_xlen_t i = 0; i < n; ++i)
    for (int j = 0; j < ncol; ++j) {
      const float value = static_cast<float>(x[i + j * n]);
      put_le(bytes + 4 * (i * ncol + j), &value, 4);
    }
  return out;
}

// The k-th byte of every element together, element size `size`: plane k
// holds bytes k, k + size, k + 2 size, ...
// [[Rcpp::export(rng = false)]]
Rcpp::RawVector view_byte_planes_cpp(Rcpp::RawVector bytes, int size) {
  const R_xlen_t total = bytes.size();
  if (size < 1 || total % size) Rcpp::stop("Invalid byte planes.");
  const R_xlen_t n = total / size;
  Rcpp::RawVector out(total);
  const unsigned char* in = RAW(bytes);
  unsigned char* planes = RAW(out);
  for (R_xlen_t i = 0; i < n; ++i)
    for (int k = 0; k < size; ++k) planes[k * n + i] = in[i * size + k];
  return out;
}

// The byte planes (view_byte_planes_cpp()) of the differences of elements of
// `size` bytes (2 or 4, little-endian) from the element `stride` before
// them, modulo 2^(8 size); the first `stride` elements stay as they are.
// [[Rcpp::export(rng = false)]]
Rcpp::RawVector view_delta_planes_cpp(Rcpp::RawVector bytes, int size, int stride) {
  const R_xlen_t total = bytes.size();
  if ((size != 2 && size != 4) || stride < 1 || total % size) Rcpp::stop("Invalid delta planes.");
  const R_xlen_t n = total / size;
  const unsigned char* in = RAW(bytes);
  auto element = [&](R_xlen_t i) {
    std::uint32_t v = 0;
    for (int k = size - 1; k >= 0; --k) v = (v << 8) | in[i * size + k];
    return v;
  };
  Rcpp::RawVector out(total);
  unsigned char* planes = RAW(out);
  for (R_xlen_t i = 0; i < n; ++i) {
    const std::uint32_t d = i < stride ? element(i) : element(i) - element(i - stride);
    for (int k = 0; k < size; ++k) planes[k * n + i] = static_cast<unsigned char>(d >> (8 * k));
  }
  return out;
}

// Rows of an n x 3 matrix of normals with the rows that are not finite or of
// length zero set to NA.
// [[Rcpp::export(rng = false)]]
Rcpp::NumericMatrix view_normal_rows_cpp(Rcpp::NumericMatrix m) {
  if (m.ncol() != 3) Rcpp::stop("Normals need three columns.");
  const int n = m.nrow();
  Rcpp::NumericMatrix out(n, 3);
  for (int i = 0; i < n; ++i) {
    const double x = m(i, 0), y = m(i, 1), z = m(i, 2);
    volatile double x2 = x * x, y2 = y * y, z2 = z * z;
    const bool undefined = !std::isfinite(row_sum(x, y, z)) || row_sum(x2, y2, z2) == 0;
    out(i, 0) = undefined ? NA_REAL : x;
    out(i, 1) = undefined ? NA_REAL : y;
    out(i, 2) = undefined ? NA_REAL : z;
  }
  return out;
}

// Unit vectors (rows of a finite n x 3 matrix) in octahedral coordinates
// (Cigolle, Donow, Evangelakos, Mara, McGuire and Meyer 2014) quantised to
// int16: the vector over its L1 norm, the lower hemisphere folded over the
// diagonals of the upper one, each coordinate times 32767 rounded half to
// even. Little-endian bytes, x then y per row.
// [[Rcpp::export(rng = false)]]
Rcpp::RawVector view_oct16_bytes_cpp(Rcpp::NumericMatrix m) {
  if (m.ncol() != 3) Rcpp::stop("Normals need three columns.");
  const int n = m.nrow();
  Rcpp::RawVector out(static_cast<R_xlen_t>(n) * 4);
  unsigned char* bytes = RAW(out);
  auto sign1 = [](double v) { return v >= 0 ? 1.0 : -1.0; };
  for (int i = 0; i < n; ++i) {
    const double l1 = row_sum(std::fabs(m(i, 0)), std::fabs(m(i, 1)), std::fabs(m(i, 2)));
    const double px = m(i, 0) / l1, py = m(i, 1) / l1, pz = m(i, 2) / l1;
    double x = px, y = py;
    if (pz < 0) {
      x = (1 - std::fabs(py)) * sign1(px);
      y = (1 - std::fabs(px)) * sign1(py);
    }
    const std::int16_t qx = static_cast<std::int16_t>(round_half_even(x * 32767));
    const std::int16_t qy = static_cast<std::int16_t>(round_half_even(y * 32767));
    put_le(bytes + 4 * static_cast<R_xlen_t>(i), &qx, 2);
    put_le(bytes + 4 * static_cast<R_xlen_t>(i) + 2, &qy, 2);
  }
  return out;
}

// How a typed column of more than one element travels: 1 when every element
// equals the first, 2 when an integer column is an arithmetic sequence, 0
// otherwise and for columns with NA or non-finite values.
// [[Rcpp::export(rng = false)]]
int view_column_kind_cpp(SEXP x) {
  const R_xlen_t n = XLENGTH(x);
  if (n < 2) return 0;
  switch (TYPEOF(x)) {
  case LGLSXP: case INTSXP: {
    const int* v = TYPEOF(x) == LGLSXP ? LOGICAL(x) : INTEGER(x);
    for (R_xlen_t i = 0; i < n; ++i) if (v[i] == NA_INTEGER) return 0;
    bool constant = true;
    for (R_xlen_t i = 1; i < n && constant; ++i) constant = v[i] == v[0];
    if (constant) return 1;
    if (TYPEOF(x) == LGLSXP) return 0;
    const long long step = static_cast<long long>(v[1]) - v[0];
    for (R_xlen_t i = 1; i < n; ++i)
      if (static_cast<long long>(v[i]) - v[i - 1] != step) return 0;
    return 2;
  }
  case REALSXP: {
    const double* v = REAL(x);
    for (R_xlen_t i = 0; i < n; ++i) if (!std::isfinite(v[i])) return 0;
    for (R_xlen_t i = 1; i < n; ++i) if (v[i] != v[0]) return 0;
    return 1;
  }
  default:
    Rcpp::stop("Typed columns are logical, integer or double.");
  }
}
