// Tight loops of scene packet assembly: positions normalised to the panel
// box, face normals from vertex normals, compaction of the vertex rows that
// corners use, codes of repeated values and groups of identical rows.
#include <Rcpp.h>
#include <cmath>
#include <cstdint>
#include <cstring>
#include <string>
#include <unordered_map>
#include <vector>
#if defined(__SSE2__)
#include <emmintrin.h>
#endif

namespace {

// Open-addressing map from 64-bit keys to dense codes 0, 1, 2, ... in order of
// first insertion.
class DenseCodes {
public:
  explicit DenseCodes(R_xlen_t expected) {
    std::size_t capacity = 16;
    while (capacity < static_cast<std::size_t>(expected) * 2) capacity <<= 1;
    keys_.resize(capacity);
    slots_.assign(capacity, -1);
    mask_ = capacity - 1;
  }
  // Code of `key`, adding it when new.
  int code(std::uint64_t key) {
    std::size_t i = mix(key) & mask_;
    while (slots_[i] >= 0) {
      if (keys_[i] == key) return slots_[i];
      i = (i + 1) & mask_;
    }
    if (static_cast<std::size_t>(size_ + 1) * 2 > keys_.size()) {
      grow();
      return code(key);
    }
    keys_[i] = key;
    slots_[i] = size_;
    return size_++;
  }
  int size() const { return size_; }

private:
  static std::uint64_t mix(std::uint64_t x) {
    x ^= x >> 30; x *= 0xbf58476d1ce4e5b9ULL;
    x ^= x >> 27; x *= 0x94d049bb133111ebULL;
    return x ^ (x >> 31);
  }
  void grow() {
    std::vector<std::uint64_t> keys(keys_.size() * 2);
    std::vector<int> slots(keys_.size() * 2, -1);
    const std::size_t mask = keys.size() - 1;
    for (std::size_t j = 0; j < keys_.size(); ++j) {
      if (slots_[j] < 0) continue;
      std::size_t i = mix(keys_[j]) & mask;
      while (slots[i] >= 0) i = (i + 1) & mask;
      keys[i] = keys_[j]; slots[i] = slots_[j];
    }
    keys_.swap(keys); slots_.swap(slots); mask_ = mask;
  }
  std::vector<std::uint64_t> keys_;
  std::vector<int> slots_;
  std::size_t mask_ = 0;
  int size_ = 0;
};

// Key of a double under match(): NA and NaN are distinct values, every NaN
// other than NA is one value, and -0 equals 0.
std::uint64_t double_key(double v) {
  if (std::isnan(v)) return R_IsNA(v) ? 0x7ff00000000007a2ULL : 0x7ff8000000000000ULL;
  if (v == 0) v = 0;
  std::uint64_t bits;
  std::memcpy(&bits, &v, sizeof bits);
  return bits;
}

bool ascii(const char* s) {
  for (; *s; ++s) if (static_cast<unsigned char>(*s) >= 0x80) return false;
  return true;
}

// Codes (0-based, in order of first occurrence) of the strings of `x`, which
// compare as match() compares them: by their characters in UTF-8.
int string_codes(SEXP x, std::vector<int>& out) {
  const R_xlen_t n = XLENGTH(x);
  out.resize(n);
  DenseCodes pointers(n);
  std::vector<int> pointer_code;
  std::unordered_map<std::string, int> translated;
  int distinct = 0;
  for (R_xlen_t i = 0; i < n; ++i) {
    SEXP s = STRING_ELT(x, i);
    const int slot = pointers.code(reinterpret_cast<std::uintptr_t>(s));
    if (slot == static_cast<int>(pointer_code.size())) {
      int code;
      if (s != NA_STRING && !ascii(CHAR(s))) {
        auto found = translated.emplace(Rf_translateCharUTF8(s), distinct);
        code = found.first->second;
        if (found.second) ++distinct;
      } else code = distinct++;
      pointer_code.push_back(code);
    }
    out[i] = pointer_code[slot];
  }
  return distinct;
}

// Whether every element of an atomic column equals the first under match().
// Strings that differ only in encoding count as different here, so that such
// a column goes on to be coded.
bool constant_column(SEXP x) {
  const R_xlen_t n = XLENGTH(x);
  if (n < 2) return true;
  switch (TYPEOF(x)) {
  case INTSXP: case LGLSXP: {
    const int* v = INTEGER(x);
    for (R_xlen_t i = 1; i < n; ++i) if (v[i] != v[0]) return false;
    return true;
  }
  case REALSXP: {
    const double* v = REAL(x);
    const std::uint64_t first = double_key(v[0]);
    for (R_xlen_t i = 1; i < n; ++i) if (double_key(v[i]) != first) return false;
    return true;
  }
  case STRSXP: {
    const SEXP first = STRING_ELT(x, 0);
    for (R_xlen_t i = 1; i < n; ++i) if (STRING_ELT(x, i) != first) return false;
    return true;
  }
  default:
    return false;
  }
}

// Codes (0-based, in order of first occurrence) of an atomic column.
int column_codes(SEXP x, std::vector<int>& out) {
  const R_xlen_t n = XLENGTH(x);
  if (TYPEOF(x) == STRSXP) return string_codes(x, out);
  out.resize(n);
  DenseCodes codes(n);
  switch (TYPEOF(x)) {
  case INTSXP: case LGLSXP: {
    const int* v = INTEGER(x);
    for (R_xlen_t i = 0; i < n; ++i) out[i] = codes.code(static_cast<std::uint32_t>(v[i]));
    break;
  }
  case REALSXP: {
    const double* v = REAL(x);
    for (R_xlen_t i = 0; i < n; ++i) out[i] = codes.code(double_key(v[i]));
    break;
  }
  default:
    Rcpp::stop("Grouping needs logical, integer, double or character columns.");
  }
  return codes.size();
}

// Correctly rounded square root, as R's sqrt() takes it. Without
// optimisation some x86 libraries take it on the x87 unit, rounding twice.
double correct_sqrt(double x) {
#if defined(__SSE2__)
  return _mm_cvtsd_f64(_mm_sqrt_sd(_mm_set_sd(x), _mm_set_sd(x)));
#else
  return std::sqrt(x);
#endif
}

// Length of a 3-vector as unit_rows_3d() takes it: the squares rounded to
// double, summed in long double as rowSums() sums, and the square root of
// that sum rounded to double. The squares are stored as doubles so that the
// compiler cannot carry them into the long double sum unrounded.
double row_length(double x, double y, double z) {
  volatile double x2 = x * x, y2 = y * y, z2 = z * z;
  long double sum = 0;
  sum += x2; sum += y2; sum += z2;
  return correct_sqrt(static_cast<double>(sum));
}

double finite_or_na(double v) { return std::isfinite(v) ? v : NA_REAL; }

}  // namespace

// Flat normal of each face primitive: the mean of its corners' unit vertex
// normals, renormalised. A corner normal of length zero is undefined and makes
// its face's normal NA, as does a mean of length zero; other primitives get NA.
// `primitives` holds the one-based vertex row of each corner, `counts` the
// corners of each primitive and `face` whether it is a face.
// [[Rcpp::export(rng = false)]]
Rcpp::List face_normals_cpp(Rcpp::NumericVector nx, Rcpp::NumericVector ny, Rcpp::NumericVector nz,
                            Rcpp::IntegerVector primitives, Rcpp::IntegerVector counts, Rcpp::LogicalVector face) {
  const R_xlen_t np = counts.size(), rows = nx.size();
  if (face.size() != np || ny.size() != rows || nz.size() != rows) Rcpp::stop("Invalid face normal inputs.");
  Rcpp::NumericVector ox(np, NA_REAL), oy(np, NA_REAL), oz(np, NA_REAL);
  R_xlen_t offset = 0;
  for (R_xlen_t f = 0; f < np; ++f) {
    const int count = counts[f];
    if (count < 0 || offset + count > primitives.size()) Rcpp::stop("Invalid primitive counts.");
    if (face[f] == TRUE) {
      double sx = 0, sy = 0, sz = 0;
      for (int k = 0; k < count; ++k) {
        const int row = primitives[offset + k];
        if (row < 1 || row > rows) Rcpp::stop("Corners reference missing rows.");
        const double x = nx[row - 1], y = ny[row - 1], z = nz[row - 1];
        const double length = row_length(x, y, z);
        if (length == 0) { sx += R_NaN; sy += R_NaN; sz += R_NaN; }
        else { sx += x / length; sy += y / length; sz += z / length; }
      }
      sx /= count; sy /= count; sz /= count;
      const double length = row_length(sx, sy, sz);
      if (length != 0) {
        ox[f] = finite_or_na(sx / length); oy[f] = finite_or_na(sy / length); oz[f] = finite_or_na(sz / length);
      }
    }
    offset += count;
  }
  return Rcpp::List::create(ox, oy, oz);
}

// The rows of 1..n that `index` uses, increasing, and the position of each
// element of `index` among them (NA for elements outside 1..n).
// [[Rcpp::export(rng = false)]]
Rcpp::List compact_rows_cpp(Rcpp::IntegerVector index, int n) {
  std::vector<int> position(static_cast<std::size_t>(n) + 1, 0);
  for (R_xlen_t i = 0; i < index.size(); ++i) {
    const int v = index[i];
    if (v >= 1 && v <= n) position[v] = 1;
  }
  int used = 0;
  for (int v = 1; v <= n; ++v) if (position[v]) position[v] = ++used;
  Rcpp::IntegerVector rows(used), remapped(index.size());
  for (int v = 1; v <= n; ++v) if (position[v]) rows[position[v] - 1] = v;
  for (R_xlen_t i = 0; i < index.size(); ++i) {
    const int v = index[i];
    remapped[i] = (v >= 1 && v <= n) ? position[v] : NA_INTEGER;
  }
  return Rcpp::List::create(Rcpp::Named("rows") = rows, Rcpp::Named("index") = remapped);
}

// The positions of the first occurrences of the distinct values of a
// logical, integer, double or character vector, increasing, those values
// without attributes, and per element the one-based code of its value:
// unique(x) is x[first] and match(x, unique(x)) is index.
// [[Rcpp::export(rng = false)]]
Rcpp::List value_codes_cpp(SEXP x) {
  std::vector<int> codes;
  const int distinct = column_codes(x, codes);
  Rcpp::IntegerVector first(distinct), index(codes.size());
  int seen = 0;
  for (std::size_t i = 0; i < codes.size(); ++i) {
    index[i] = codes[i] + 1;
    if (codes[i] == seen) first[seen++] = static_cast<int>(i) + 1;
  }
  Rcpp::Shield<SEXP> values(Rf_allocVector(TYPEOF(x), distinct));
  for (int k = 0; k < distinct; ++k) {
    const R_xlen_t i = first[k] - 1;
    switch (TYPEOF(x)) {
    case LGLSXP: LOGICAL(values)[k] = LOGICAL(x)[i]; break;
    case INTSXP: INTEGER(values)[k] = INTEGER(x)[i]; break;
    case REALSXP: REAL(values)[k] = REAL(x)[i]; break;
    default: SET_STRING_ELT(values, k, STRING_ELT(x, i));
    }
  }
  return Rcpp::List::create(Rcpp::Named("first") = first, Rcpp::Named("values") = SEXP(values),
                            Rcpp::Named("index") = index);
}

// Groups of identical rows over `n` rows of atomic columns: per row its
// group, numbered in order of first occurrence, and the first row of each
// group, increasing. Values compare as match() compares them.
// [[Rcpp::export(rng = false)]]
Rcpp::List row_groups_cpp(Rcpp::List columns, int n) {
  std::vector<int> id(n, 0), codes;
  int groups = n ? 1 : 0;
  for (R_xlen_t j = 0; j < columns.size(); ++j) {
    SEXP column = columns[j];
    if (XLENGTH(column) != n) Rcpp::stop("Grouping columns must have equal lengths.");
    if (constant_column(column)) continue;
    const int distinct = column_codes(column, codes);
    if (distinct < 2) continue;
    if (groups == 1) { id.swap(codes); groups = distinct; continue; }
    DenseCodes pairs(n);
    for (int i = 0; i < n; ++i)
      id[i] = pairs.code((static_cast<std::uint64_t>(id[i]) << 32) | static_cast<std::uint32_t>(codes[i]));
    groups = pairs.size();
  }
  Rcpp::IntegerVector out(n), first(groups);
  int seen = 0;
  for (int i = 0; i < n; ++i) {
    out[i] = id[i] + 1;
    if (id[i] == seen) first[seen++] = i + 1;
  }
  return Rcpp::List::create(Rcpp::Named("id") = out, Rcpp::Named("first") = first);
}

// Distinct fills of faces given as encoded sRGB channels in [0, 1]: each
// channel as the byte floor(255 x + 0.5), alpha 255 where absent or NA. Per
// face the one-based code of its colour in order of first occurrence (NA for
// faces without fill, red NA) and per code the first face that has it.
// [[Rcpp::export(rng = false)]]
Rcpp::List face_colour_codes_cpp(Rcpp::NumericVector red, Rcpp::NumericVector green, Rcpp::NumericVector blue,
                                 Rcpp::Nullable<Rcpp::NumericVector> alpha) {
  const R_xlen_t n = red.size();
  Rcpp::NumericVector a;
  if (alpha.isNotNull()) a = Rcpp::NumericVector(alpha);
  if (green.size() != n || blue.size() != n || (a.size() && a.size() != n)) Rcpp::stop("Invalid face colour columns.");
  auto byte = [](double x) { return std::floor(x * 255 + 0.5); };
  DenseCodes codes(n);
  Rcpp::IntegerVector index(n);
  std::vector<int> first;
  for (R_xlen_t i = 0; i < n; ++i) {
    const double r = byte(red[i]);
    if (std::isnan(r)) { index[i] = NA_INTEGER; continue; }
    double alpha_byte = a.size() ? byte(a[i]) : 255;
    if (std::isnan(alpha_byte)) alpha_byte = 255;
    const double key = ((alpha_byte * 256 + r) * 256 + byte(green[i])) * 256 + byte(blue[i]);
    const int code = codes.code(double_key(key));
    if (code == static_cast<int>(first.size())) first.push_back(static_cast<int>(i) + 1);
    index[i] = code + 1;
  }
  return Rcpp::List::create(Rcpp::Named("index") = index, Rcpp::Named("first") = Rcpp::wrap(first));
}

// (x - lo) / span with -Inf taken as lo and Inf as hi, as positions in the
// panel box.
// [[Rcpp::export(rng = false)]]
Rcpp::NumericVector normalise_column_cpp(Rcpp::NumericVector x, double lo, double hi, double span) {
  const R_xlen_t n = x.size();
  Rcpp::NumericVector out(Rcpp::no_init(n));
  for (R_xlen_t k = 0; k < n; ++k) {
    const double v = x[k] == R_NegInf ? lo : x[k] == R_PosInf ? hi : x[k];
    out[k] = (v - lo) / span;
  }
  return out;
}

// rowMeans(matrix(x[faces], ncol = ncol(faces))): per row of `faces` the mean
// of x at its entries (1-based, NA giving NA), summed and divided in long
// double as rowMeans() does.
// [[Rcpp::export(rng = false)]]
Rcpp::NumericVector face_means_cpp(Rcpp::NumericVector x, Rcpp::IntegerMatrix faces) {
  const int n = faces.nrow(), k = faces.ncol();
  const R_xlen_t size = x.size();
  Rcpp::NumericVector out(Rcpp::no_init(n));
  for (int f = 0; f < n; ++f) {
    long double sum = 0;
    for (int c = 0; c < k; ++c) {
      const int row = faces(f, c);
      sum += row == NA_INTEGER || row < 1 || row > size ? NA_REAL : x[row - 1];
    }
    sum /= k;
    out[f] = static_cast<double>(sum);
  }
  return out;
}

// c(as.vector(t(faces[[1]])), ..., as.vector(t(edges))): the rows of each
// face matrix and then of the edge matrix, corner after corner.
// [[Rcpp::export(rng = false)]]
Rcpp::IntegerVector corner_rows_cpp(Rcpp::List faces, Rcpp::IntegerMatrix edges) {
  std::vector<Rcpp::IntegerMatrix> parts;
  for (R_xlen_t m = 0; m < faces.size(); ++m) parts.emplace_back(faces[m]);
  parts.push_back(edges);
  R_xlen_t total = 0;
  for (const auto& p : parts) total += static_cast<R_xlen_t>(p.nrow()) * p.ncol();
  Rcpp::IntegerVector out(Rcpp::no_init(total));
  R_xlen_t at = 0;
  for (const auto& p : parts)
    for (int r = 0; r < p.nrow(); ++r)
      for (int c = 0; c < p.ncol(); ++c) out[at++] = p(r, c);
  return out;
}
