// Tight loops of scene packet assembly: positions normalised to the panel
// box, face normals from vertex normals, compaction of the vertex rows that
// corners use, codes of repeated values and groups of identical rows.
#include <Rcpp.h>
#include <algorithm>
#include <climits>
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

// The flat normal of a face from the unit normals of its corners: the mean of
// the normals of rows row(0), ..., row(count - 1) (0-based) after each is
// scaled to unit length, renormalised. A normal of length zero is undefined
// and makes the result NA, as does a mean of length zero.
template <class Row>
inline void mean_unit_normal(const double* nx, const double* ny, const double* nz, int count, Row row,
                             double& ox, double& oy, double& oz) {
  double sx = 0, sy = 0, sz = 0;
  for (int k = 0; k < count; ++k) {
    const R_xlen_t r = row(k);
    const double x = nx[r], y = ny[r], z = nz[r];
    const double length = row_length(x, y, z);
    if (length == 0) { sx += R_NaN; sy += R_NaN; sz += R_NaN; }
    else { sx += x / length; sy += y / length; sz += z / length; }
  }
  sx /= count; sy /= count; sz /= count;
  const double length = row_length(sx, sy, sz);
  ox = oy = oz = NA_REAL;
  if (length != 0) { ox = finite_or_na(sx / length); oy = finite_or_na(sy / length); oz = finite_or_na(sz / length); }
}

// The lattice points (a * columns + b, 0-based) of the corners of face `code`
// of a lattice with `columns` points per row. Cell code / 2 has its corner at
// row a and column b of the cells; an even code is its triangle (a, b),
// (a + 1, b), (a, b + 1), an odd code its triangle (a + 1, b),
// (a + 1, b + 1), (a, b + 1).
inline void lattice_corners(int code, int columns, int out[3]) {
  const int cell = code / 2, a = cell / (columns - 1), b = cell % (columns - 1);
  const int p = a * columns + b;
  if (code % 2 == 0) { out[0] = p; out[1] = p + columns; out[2] = p + 1; }
  else { out[0] = p + columns; out[1] = p + columns + 1; out[2] = p + 1; }
}

// The lattice tables of a packet: one row per lattice, then the points of the
// lattices one after another (lattice k's points are the rows of vertices
// vertex_offset[k], ..., in increasing order of their point), then their
// cells likewise.
struct Lattices {
  Rcpp::IntegerVector primitive_id, layer_id, style_id, partition, rows, columns, vertex_offset, vertex_count, cell_count;
  Rcpp::NumericVector opacity;
  Rcpp::IntegerVector point, source_row, cell;
  std::vector<Rcpp::NumericVector> normal, colour;
  std::vector<std::string> colour_names;
  std::vector<R_xlen_t> point_start, cell_start;

  Lattices(Rcpp::List grids, Rcpp::List points, Rcpp::List cells)
    : primitive_id(grids["primitive_id"]), layer_id(grids["layer_id"]), style_id(grids["style_id"]),
      partition(grids["partition"]), rows(grids["rows"]), columns(grids["columns"]),
      vertex_offset(grids["vertex_offset"]), vertex_count(grids["vertex_count"]), cell_count(grids["cell_count"]),
      opacity(grids["opacity"]), point(points["point"]), source_row(points["source_row"]), cell(cells["cell"]) {
    if (points.containsElementNamed("normal_x"))
      for (const char* name : {"normal_x", "normal_y", "normal_z"}) normal.emplace_back(points[name]);
    for (const char* name : {"red", "green", "blue", "alpha"})
      if (cells.containsElementNamed(name)) { colour.emplace_back(cells[name]); colour_names.emplace_back(name); }
    point_start.assign(1, 0); cell_start.assign(1, 0);
    for (R_xlen_t k = 0; k < size(); ++k) {
      point_start.push_back(point_start.back() + std::max(0, vertex_count[k]));
      cell_start.push_back(cell_start.back() + std::max(0, cell_count[k]));
    }
  }
  R_xlen_t size() const { return primitive_id.size(); }
};

// Position of each point of lattice k among its points: a dense table where
// the lattice is at most four times larger than its points, else a binary
// search; -1 for a point it lacks.
class LatticePoints {
public:
  LatticePoints(const Lattices& t, R_xlen_t k)
    : first_(t.point.begin() + t.point_start[k]), n_(t.point_start[k + 1] - t.point_start[k]) {
    const double size = static_cast<double>(t.rows[k]) * t.columns[k];
    if (size <= 4.0 * n_ + 16) {
      dense_.assign(static_cast<std::size_t>(size), -1);
      for (R_xlen_t i = 0; i < n_; ++i)
        if (first_[i] >= 0 && first_[i] < size) dense_[first_[i]] = static_cast<int>(i);
    }
  }
  int find(int p) const {
    if (!dense_.empty()) return p >= 0 && p < static_cast<int>(dense_.size()) ? dense_[p] : -1;
    const int* at = std::lower_bound(first_, first_ + n_, p);
    return at != first_ + n_ && *at == p ? static_cast<int>(at - first_) : -1;
  }
private:
  const int* first_;
  R_xlen_t n_;
  std::vector<int> dense_;
};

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
      for (int k = 0; k < count; ++k) {
        const int row = primitives[offset + k];
        if (row < 1 || row > rows) Rcpp::stop("Corners reference missing rows.");
      }
      mean_unit_normal(nx.begin(), ny.begin(), nz.begin(), count,
                       [&](int k) { return static_cast<R_xlen_t>(primitives[offset + k] - 1); }, ox[f], oy[f], oz[f]);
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

// Lattices of triangles `faces` (one-based rows of n rows) whose rows lie at
// lattice row i and column j (zero-based) of their block: the rows the
// triangles use, increasing; per used row its point i * columns + j; per
// block of used rows, in order, the rows and columns of its lattice (one
// more than its largest i and j) and its vertex and cell counts; per
// triangle its face code (see lattice_corners()). NULL unless the blocks
// run in order over the used rows and over the triangles, points and codes
// increase within a block, and every triangle is a lattice triangle of
// rows of one block.
// [[Rcpp::export(rng = false)]]
SEXP lattice_layout_cpp(Rcpp::IntegerMatrix faces, Rcpp::IntegerVector block, Rcpp::IntegerVector i,
                        Rcpp::IntegerVector j) {
  const int n = block.size(), m = faces.nrow();
  if (faces.ncol() != 3 || i.size() != n || j.size() != n) Rcpp::stop("Invalid lattice faces.");
  std::vector<int> slot(n, -1);
  for (R_xlen_t k = 0; k < static_cast<R_xlen_t>(m) * 3; ++k) {
    const int r = faces[k];
    if (r < 1 || r > n) Rcpp::stop("Invalid lattice faces.");
    slot[r - 1] = 0;
  }
  std::vector<int> used, blocks, rows, columns, vertex_count;
  for (int r = 0; r < n; ++r) {
    if (slot[r] < 0) continue;
    if (i[r] == NA_INTEGER || j[r] == NA_INTEGER || i[r] < 0 || j[r] < 0) return R_NilValue;
    if (blocks.empty() || block[r] != blocks.back()) {
      if (!blocks.empty() && block[r] < blocks.back()) return R_NilValue;
      blocks.push_back(block[r]); rows.push_back(0); columns.push_back(0); vertex_count.push_back(0);
    }
    slot[r] = static_cast<int>(blocks.size()) - 1;
    rows.back() = std::max(rows.back(), i[r] + 1);
    columns.back() = std::max(columns.back(), j[r] + 1);
    ++vertex_count.back();
    used.push_back(r);
  }
  const R_xlen_t nu = static_cast<R_xlen_t>(used.size());
  Rcpp::IntegerVector point(Rcpp::no_init(nu)), used_rows(Rcpp::no_init(nu));
  for (R_xlen_t k = 0; k < nu; ++k) {
    const int r = used[k];
    const double p = static_cast<double>(i[r]) * columns[slot[r]] + j[r];
    if (p > INT_MAX || (k > 0 && slot[used[k - 1]] == slot[r] && p <= point[k - 1])) return R_NilValue;
    point[k] = static_cast<int>(p);
    used_rows[k] = r + 1;
  }
  Rcpp::IntegerVector code(Rcpp::no_init(m));
  std::vector<int> cell_count(blocks.size(), 0);
  for (int f = 0; f < m; ++f) {
    const int r[3] = {faces(f, 0) - 1, faces(f, 1) - 1, faces(f, 2) - 1};
    const int s = slot[r[0]];
    if (slot[r[1]] != s || slot[r[2]] != s) return R_NilValue;
    const bool same = f > 0 && slot[faces(f - 1, 0) - 1] == s;
    if (f > 0 && block[r[0]] < block[faces(f - 1, 0) - 1]) return R_NilValue;
    const int c = columns[s], a = i[r[0]], b = j[r[0]];
    int value;
    if (i[r[1]] == a + 1 && j[r[1]] == b && i[r[2]] == a && j[r[2]] == b + 1) value = 2 * (a * (c - 1) + b);
    else if (i[r[1]] == a && j[r[1]] == b + 1 && i[r[2]] == a - 1 && j[r[2]] == b + 1) value = 2 * ((a - 1) * (c - 1) + b) + 1;
    else return R_NilValue;
    if (b + 1 >= c || (same && value <= code[f - 1])) return R_NilValue;
    code[f] = value;
    ++cell_count[s];
  }
  return Rcpp::List::create(Rcpp::Named("used") = used_rows, Rcpp::Named("point") = point,
                            Rcpp::Named("rows") = Rcpp::wrap(rows), Rcpp::Named("columns") = Rcpp::wrap(columns),
                            Rcpp::Named("vertex_count") = Rcpp::wrap(vertex_count),
                            Rcpp::Named("cell_count") = Rcpp::wrap(cell_count), Rcpp::Named("code") = code);
}

// "" when the lattice tables are consistent with a packet of nv vertices
// whose corners refer to vertices `corner_vertex` and whose other primitives
// carry ids `ids`, else the first problem found.
// [[Rcpp::export(rng = false)]]
std::string lattice_check_cpp(Rcpp::List grids, Rcpp::List points, Rcpp::List cells, int nv,
                              Rcpp::IntegerVector corner_vertex, Rcpp::IntegerVector ids) {
  const Lattices t(grids, points, cells);
  const R_xlen_t n = t.size();
  if (t.point_start.back() != t.point.size()) return "lattice points must follow their lattices' vertex counts";
  if (t.cell_start.back() != t.cell.size()) return "lattice cells must follow their lattices' cell counts";
  std::vector<int> owner(static_cast<std::size_t>(nv) + 1, 0);
  std::vector<std::pair<double, double>> ranges;
  for (R_xlen_t k = 0; k < n; ++k) {
    const double size = static_cast<double>(t.rows[k]) * t.columns[k];
    if (t.rows[k] < 2 || t.columns[k] < 2 || size > INT_MAX || 2.0 * (t.rows[k] - 1) * (t.columns[k] - 1) > INT_MAX)
      return "lattices need at least two rows and two columns and at most .Machine$integer.max points";
    if (t.vertex_count[k] < 0 || t.cell_count[k] < 0 || t.vertex_offset[k] < 1 ||
        static_cast<double>(t.vertex_offset[k]) + t.vertex_count[k] - 1 > nv)
      return "lattices refer to missing vertices";
    for (int v = t.vertex_offset[k]; v < t.vertex_offset[k] + t.vertex_count[k]; ++v) {
      if (owner[v]) return "lattices must not share vertices";
      owner[v] = static_cast<int>(k) + 1;
    }
    if (t.primitive_id[k] < 1 || static_cast<double>(t.primitive_id[k]) + t.cell_count[k] - 1 > INT_MAX)
      return "primitive_id must be positive and unique across the panel";
    if (t.cell_count[k] > 0) ranges.emplace_back(t.primitive_id[k], static_cast<double>(t.primitive_id[k]) + t.cell_count[k] - 1);
    for (R_xlen_t p = t.point_start[k]; p < t.point_start[k + 1]; ++p)
      if (t.point[p] < 0 || t.point[p] >= size || (p > t.point_start[k] && t.point[p] <= t.point[p - 1]))
        return "lattice points must increase within the lattice";
    const double cells_in = 2.0 * (t.rows[k] - 1) * (t.columns[k] - 1);
    for (R_xlen_t c = t.cell_start[k]; c < t.cell_start[k + 1]; ++c)
      if (t.cell[c] < 0 || t.cell[c] >= cells_in || (c > t.cell_start[k] && t.cell[c] <= t.cell[c - 1]))
        return "lattice cells must increase within the lattice";
    // Increasing points and cells that fill their ranges are every point and
    // every cell of the lattice, so each cell has its corners and each point
    // is a corner.
    if (t.vertex_count[k] == size && t.cell_count[k] == cells_in) continue;
    const LatticePoints found(t, k);
    std::vector<char> used(static_cast<std::size_t>(t.vertex_count[k]), 0);
    for (R_xlen_t c = t.cell_start[k]; c < t.cell_start[k + 1]; ++c) {
      int corner[3];
      lattice_corners(t.cell[c], t.columns[k], corner);
      for (int q : corner) {
        const int at = found.find(q);
        if (at < 0) return "lattice cells need their three corner points";
        used[at] = 1;
      }
    }
    for (char u : used) if (!u) return "every lattice point must be a corner of one of its cells";
  }
  for (R_xlen_t c = 0; c < corner_vertex.size(); ++c) {
    const int v = corner_vertex[c];
    if (v >= 1 && v <= nv && owner[v]) return "corners must not refer to lattice vertices";
  }
  std::sort(ranges.begin(), ranges.end());
  for (std::size_t r = 1; r < ranges.size(); ++r)
    if (ranges[r].first <= ranges[r - 1].second) return "primitive_id must be positive and unique across the panel";
  std::vector<int> other(ids.begin(), ids.end());
  std::sort(other.begin(), other.end());
  for (const auto& range : ranges) {
    const auto at = std::lower_bound(other.begin(), other.end(), range.first);
    if (at != other.end() && *at <= range.second) return "primitive_id must be positive and unique across the panel";
  }
  for (R_xlen_t p = 0; p < t.source_row.size(); ++p)
    if (t.source_row[p] < 0) return "lattice points must have nonnegative source rows";
  return "";
}

// The corners and faces of the lattice triangles, after `corner_count`
// corners: three corners per cell at its lattice points' vertices, in the
// order of lattice_corners(), each with its point's source row; per face its
// lattice's id (counted from primitive_id), layer, style, partition and
// opacity, the source row of its first corner, the flat normal of its
// corners' point normals (mean_unit_normal()) and the cell's colour.
// [[Rcpp::export(rng = false)]]
Rcpp::List lattice_expand_cpp(Rcpp::List grids, Rcpp::List points, Rcpp::List cells, int corner_count) {
  const Lattices t(grids, points, cells);
  const R_xlen_t nf = t.cell.size();
  Rcpp::IntegerVector vertex(Rcpp::no_init(3 * nf)), corner_source(Rcpp::no_init(3 * nf));
  Rcpp::IntegerVector primitive_id(Rcpp::no_init(nf)), layer_id(Rcpp::no_init(nf)), source_row(Rcpp::no_init(nf)),
    style_id(Rcpp::no_init(nf)), offset(Rcpp::no_init(nf)), count(nf, 3), role(nf, 0), partition(Rcpp::no_init(nf));
  Rcpp::NumericVector opacity(Rcpp::no_init(nf));
  const bool normals = t.normal.size() == 3;
  Rcpp::NumericVector nx(normals ? nf : 0), ny(normals ? nf : 0), nz(normals ? nf : 0);
  for (R_xlen_t k = 0; k < t.size(); ++k) {
    const LatticePoints found(t, k);
    const R_xlen_t p0 = t.point_start[k];
    for (R_xlen_t c = t.cell_start[k]; c < t.cell_start[k + 1]; ++c) {
      int corner[3], at[3];
      lattice_corners(t.cell[c], t.columns[k], corner);
      for (int q = 0; q < 3; ++q) {
        at[q] = found.find(corner[q]);
        if (at[q] < 0) Rcpp::stop("Lattice cells need their three corner points.");
        vertex[3 * c + q] = t.vertex_offset[k] + at[q];
        corner_source[3 * c + q] = t.source_row[p0 + at[q]];
      }
      primitive_id[c] = t.primitive_id[k] + static_cast<int>(c - t.cell_start[k]);
      layer_id[c] = t.layer_id[k]; style_id[c] = t.style_id[k]; partition[c] = t.partition[k];
      opacity[c] = t.opacity[k];
      source_row[c] = corner_source[3 * c];
      offset[c] = corner_count + 3 * static_cast<int>(c) + 1;
      if (normals)
        mean_unit_normal(t.normal[0].begin(), t.normal[1].begin(), t.normal[2].begin(), 3,
                         [&](int q) { return p0 + at[q]; }, nx[c], ny[c], nz[c]);
    }
  }
  Rcpp::List faces = Rcpp::List::create(Rcpp::Named("primitive_id") = primitive_id, Rcpp::Named("layer_id") = layer_id,
    Rcpp::Named("source_row") = source_row, Rcpp::Named("style_id") = style_id, Rcpp::Named("offset") = offset,
    Rcpp::Named("count") = count, Rcpp::Named("role") = role, Rcpp::Named("partition") = partition,
    Rcpp::Named("opacity") = opacity);
  if (normals) { faces["normal_x"] = nx; faces["normal_y"] = ny; faces["normal_z"] = nz; }
  for (std::size_t q = 0; q < t.colour.size(); ++q) faces[t.colour_names[q]] = t.colour[q];
  return Rcpp::List::create(Rcpp::Named("corners") = Rcpp::List::create(Rcpp::Named("vertex") = vertex,
                              Rcpp::Named("source_row") = corner_source),
                            Rcpp::Named("faces") = faces);
}

// The smallest and largest finite values of x, or an empty vector when none
// is finite.
// [[Rcpp::export(rng = false)]]
Rcpp::NumericVector finite_range_cpp(Rcpp::NumericVector x) {
  double lo = R_PosInf, hi = R_NegInf;
  for (R_xlen_t i = 0; i < x.size(); ++i) {
    const double v = x[i];
    if (!std::isfinite(v)) continue;
    if (v < lo) lo = v;
    if (v > hi) hi = v;
  }
  if (lo > hi) return Rcpp::NumericVector(0);
  return Rcpp::NumericVector::create(lo, hi);
}

// x with finite values outside [lo, hi] and missing values (NA, NaN) set to
// na_value: scales::censor() followed by the missing-value fill of a
// position scale's map().
// [[Rcpp::export(rng = false)]]
Rcpp::NumericVector censor_map_cpp(Rcpp::NumericVector x, double lo, double hi, double na_value) {
  const R_xlen_t n = x.size();
  Rcpp::NumericVector out(Rcpp::no_init(n));
  for (R_xlen_t i = 0; i < n; ++i) {
    const double v = x[i];
    out[i] = std::isnan(v) || (std::isfinite(v) && (v < lo || v > hi)) ? na_value : v;
  }
  return out;
}
