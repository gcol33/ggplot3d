// Surfaces on a grid: lattice positions i, j (1-based) per data row.
#include <Rcpp.h>
#include <algorithm>
#include <cmath>
#include <cstdint>
#include <utility>
#include <vector>

namespace {

// Row (0-based) at each grid position, -1 where none; a later row at the same
// position replaces an earlier one.
struct Lattice {
  int ni = 0, nj = 0;
  std::vector<int> row;
  Lattice(const Rcpp::IntegerVector& i, const Rcpp::IntegerVector& j) {
    const R_xlen_t n = i.size();
    for (R_xlen_t k = 0; k < n; ++k) { ni = std::max(ni, i[k]); nj = std::max(nj, j[k]); }
    row.assign(static_cast<size_t>(ni) * nj, -1);
    for (R_xlen_t k = 0; k < n; ++k) row[at(i[k], j[k])] = static_cast<int>(k);
  }
  size_t at(int a, int b) const { return static_cast<size_t>(a - 1) + static_cast<size_t>(b - 1) * ni; }
};

}  // namespace

// Triangles of the grid cells whose four corners have finite z, two per cell
// (corners 1 2 4 and 2 3 4, counterclockwise from (i, j)), cells in order of
// i, then j; 1-based row indices.
// [[Rcpp::export]]
Rcpp::IntegerMatrix lattice_triangles_cpp(Rcpp::IntegerVector i, Rcpp::IntegerVector j, Rcpp::NumericVector z) {
  const Lattice grid(i, j);
  std::vector<int> out;
  if (grid.ni >= 2 && grid.nj >= 2) {
    out.reserve(static_cast<size_t>(grid.ni - 1) * (grid.nj - 1) * 6);
    for (int a = 1; a < grid.ni; ++a) {
      for (int b = 1; b < grid.nj; ++b) {
        const int c[4] = {grid.row[grid.at(a, b)], grid.row[grid.at(a + 1, b)],
                          grid.row[grid.at(a + 1, b + 1)], grid.row[grid.at(a, b + 1)]};
        bool good = true;
        for (int k : c) good = good && k >= 0 && std::isfinite(z[k]);
        if (!good) continue;
        for (int k : {c[0], c[1], c[3], c[1], c[2], c[3]}) out.push_back(k + 1);
      }
    }
  }
  const int count = static_cast<int>(out.size() / 3);
  Rcpp::IntegerMatrix triangles(count, 3);
  for (int t = 0; t < count; ++t)
    for (int k = 0; k < 3; ++k) triangles(t, k) = out[3 * t + k];
  return triangles;
}

// Unit normals per row from central differences along the grid lines (one
// sided at the edges), oriented to nonnegative z; NA where a neighbour is
// missing, NaN where the tangents are parallel. Sums of squares accumulate in
// long double, as rowSums() does.
// [[Rcpp::export]]
Rcpp::NumericMatrix surface_normals_cpp(Rcpp::IntegerVector i, Rcpp::IntegerVector j, Rcpp::NumericVector x,
                                        Rcpp::NumericVector y, Rcpp::NumericVector z) {
  const Lattice grid(i, j);
  const R_xlen_t n = i.size();
  const double* column[3] = {x.begin(), y.begin(), z.begin()};
  auto value = [&](int a, int b, int axis) {
    const int r = grid.row[grid.at(a, b)];
    return r < 0 ? NA_REAL : column[axis][r];
  };
  Rcpp::NumericMatrix out(n, 3);
  for (R_xlen_t k = 0; k < n; ++k) {
    const int a = i[k], b = j[k];
    const int a0 = std::max(1, a - 1), a1 = std::min(grid.ni, a + 1);
    const int b0 = std::max(1, b - 1), b1 = std::min(grid.nj, b + 1);
    double u[3], v[3];
    for (int axis = 0; axis < 3; ++axis) {
      u[axis] = value(a1, b, axis) - value(a0, b, axis);
      v[axis] = value(a, b1, axis) - value(a, b0, axis);
    }
    double m[3] = {u[1] * v[2] - u[2] * v[1], u[2] * v[0] - u[0] * v[2], u[0] * v[1] - u[1] * v[0]};
    const double sign = std::isnan(m[2]) ? NA_REAL : (m[2] < 0 ? -1.0 : 1.0);
    long double sum = 0;
    for (double& c : m) { c *= sign; sum += c * c; }
    const double length = std::sqrt(static_cast<double>(sum));
    for (int axis = 0; axis < 3; ++axis) out(k, axis) = length == 0 ? R_NaN : m[axis] / length;
  }
  return out;
}

// Faces of surface vertex rows. `block` numbers the panel and group of each
// row, `vertex` its .vertex id; face_ids and the corner columns hold the two
// faces a row starts (.face1, .face1_2, .face1_3, .face2, ...). Returns the
// rows of each face's three corners (1-based) and its id, ordered by block
// and id; an error when ids repeat within a block or a corner is not found.
// [[Rcpp::export]]
Rcpp::List surface_vertex_faces_cpp(Rcpp::IntegerVector block, Rcpp::IntegerVector vertex, Rcpp::List columns) {
  const R_xlen_t n = vertex.size();
  std::vector<std::pair<int64_t, int>> keys(n);
  auto key = [](int b, int v) { return (static_cast<int64_t>(b) << 32) + static_cast<uint32_t>(v); };
  for (R_xlen_t r = 0; r < n; ++r) {
    if (vertex[r] == NA_INTEGER) Rcpp::stop("Surface vertex rows require unique .vertex ids within each group.");
    keys[r] = {key(block[r], vertex[r]), static_cast<int>(r)};
  }
  std::sort(keys.begin(), keys.end());
  for (R_xlen_t r = 1; r < n; ++r)
    if (keys[r].first == keys[r - 1].first) Rcpp::stop("Surface vertex rows require unique .vertex ids within each group.");
  auto find = [&](int b, int v) {
    if (v == NA_INTEGER) return -1;
    const int64_t k = key(b, v);
    auto it = std::lower_bound(keys.begin(), keys.end(), std::make_pair(k, -1));
    return it != keys.end() && it->first == k ? it->second : -1;
  };
  struct Face { int block, id, a, b, c; };
  std::vector<Face> faces;
  faces.reserve(2 * n);
  for (int part = 0; part < 2; ++part) {
    const Rcpp::IntegerVector id = columns[3 * part], second = columns[3 * part + 1], third = columns[3 * part + 2];
    for (R_xlen_t r = 0; r < n; ++r) {
      if (id[r] == NA_INTEGER) continue;
      const int b = find(block[r], second[r]), c = find(block[r], third[r]);
      if (b < 0 || c < 0) Rcpp::stop("Surface faces require three keyed corners.");
      faces.push_back({block[r], id[r], static_cast<int>(r), b, c});
    }
  }
  std::stable_sort(faces.begin(), faces.end(), [](const Face& p, const Face& q) {
    return p.block != q.block ? p.block < q.block : p.id < q.id;
  });
  const int m = static_cast<int>(faces.size());
  Rcpp::IntegerMatrix corners(m, 3);
  Rcpp::IntegerVector ids(m);
  for (int f = 0; f < m; ++f) {
    corners(f, 0) = faces[f].a + 1; corners(f, 1) = faces[f].b + 1; corners(f, 2) = faces[f].c + 1;
    ids[f] = faces[f].id;
  }
  return Rcpp::List::create(Rcpp::Named("faces") = corners, Rcpp::Named("id") = ids);
}

// The face columns of surface vertex rows from triangles (rows of the full
// table, 1-based) and the .vertex id of each full-table row: each triangle,
// in order, is the first or second face started by the vertex of its first
// corner, given by its index and the ids of its other two corners. `n` is the
// number of vertex rows; an error when a vertex starts more than two faces.
// [[Rcpp::export]]
Rcpp::List vertex_face_columns_cpp(Rcpp::IntegerMatrix triangles, Rcpp::IntegerVector vertex, int n) {
  const R_xlen_t m = triangles.nrow();
  Rcpp::IntegerVector columns[6];
  for (int k = 0; k < 6; ++k) columns[k] = Rcpp::IntegerVector(n, NA_INTEGER);
  std::vector<unsigned char> started(n, 0);
  for (R_xlen_t t = 0; t < m; ++t) {
    const int first = vertex[triangles(t, 0) - 1] - 1;
    if (started[first] == 2) Rcpp::stop("A surface vertex starts at most two triangles.");
    const int part = started[first]++;
    columns[3 * part][first] = static_cast<int>(t + 1);
    columns[3 * part + 1][first] = vertex[triangles(t, 1) - 1];
    columns[3 * part + 2][first] = vertex[triangles(t, 2) - 1];
  }
  return Rcpp::List::create(columns[0], columns[1], columns[2], columns[3], columns[4], columns[5]);
}
