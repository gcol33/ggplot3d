// Single-pass column checks of scene packet validation. Each returns TRUE when
// every element passes, with the semantics of the R expression it replaces.
#include <Rcpp.h>
#include <algorithm>
#include <climits>
#include <cmath>
#include <vector>

// all(is.finite(x)), or with `allow_na` all(is.finite(x) | (is.na(x) & !is.nan(x))).
// [[Rcpp::export]]
bool scene_finite_cpp(Rcpp::NumericVector x, bool allow_na) {
  for (R_xlen_t i = 0; i < x.size(); ++i) {
    const double v = x[i];
    if (std::isfinite(v)) continue;
    if (allow_na && R_IsNA(v)) continue;
    return false;
  }
  return true;
}

// One packet column in one pass: 1 unless it is a vector of typeof `type`
// without dim or class whose values are finite (doubles; NA allowed with
// `allow_na`) or not NA (integers, logicals); otherwise 2 when some value
// lies outside [lo, hi] (NA doubles excepted), else 0.
// [[Rcpp::export]]
int scene_column_cpp(SEXP x, std::string type, bool allow_na, double lo, double hi) {
  const int expected = type == "double" ? REALSXP : type == "integer" ? INTSXP : type == "logical" ? LGLSXP : -1;
  if (TYPEOF(x) != expected || Rf_isObject(x) || Rf_getAttrib(x, R_DimSymbol) != R_NilValue) return 1;
  const R_xlen_t n = XLENGTH(x);
  bool outside = false;
  if (expected == REALSXP) {
    const double* v = REAL(x);
    for (R_xlen_t i = 0; i < n; ++i) {
      if (!std::isfinite(v[i])) {
        if (allow_na && R_IsNA(v[i])) continue;
        return 1;
      }
      if (v[i] < lo || v[i] > hi) outside = true;
    }
  } else {
    const int* v = expected == INTSXP ? INTEGER(x) : LOGICAL(x);
    for (R_xlen_t i = 0; i < n; ++i) {
      if (v[i] == NA_INTEGER) return 1;
      if (v[i] < lo || v[i] > hi) outside = true;
    }
  }
  return outside ? 2 : 0;
}

// Whether some face has a style with a fill (`filled` per style) but neither
// its own red channel nor that of its first corner: the faces table, not the
// style, carries a face's fill. Styles and corners outside the tables count
// as unfilled and as NA.
// [[Rcpp::export]]
bool scene_unfilled_faces_cpp(Rcpp::LogicalVector filled, Rcpp::IntegerVector style_id, SEXP face_red,
                              SEXP corner_red, Rcpp::IntegerVector offset) {
  const R_xlen_t n = style_id.size();
  const double* own = face_red == R_NilValue ? nullptr : REAL(face_red);
  const double* corner = corner_red == R_NilValue ? nullptr : REAL(corner_red);
  const R_xlen_t corners = corner ? XLENGTH(corner_red) : 0;
  for (R_xlen_t i = 0; i < n; ++i) {
    const int s = style_id[i];
    if (s == NA_INTEGER || s < 1 || s > filled.size() || filled[s - 1] != TRUE) continue;
    if (own && !std::isnan(own[i])) continue;
    if (corner) {
      const int o = offset[i];
      if (o != NA_INTEGER && o >= 1 && o <= corners && !std::isnan(corner[o - 1])) continue;
    }
    return true;
  }
  return false;
}

// is.numeric(x) && all(is.finite(x)) && all(x == trunc(x)) &&
// all(abs(x) <= .Machine$integer.max).
// [[Rcpp::export]]
bool scene_integral_cpp(SEXP x) {
  const R_xlen_t n = XLENGTH(x);
  if (TYPEOF(x) == INTSXP) {
    if (Rf_inherits(x, "factor")) return false;
    const int* v = INTEGER(x);
    for (R_xlen_t i = 0; i < n; ++i) if (v[i] == NA_INTEGER) return false;
    return true;
  }
  if (TYPEOF(x) != REALSXP) return false;
  const double* v = REAL(x);
  for (R_xlen_t i = 0; i < n; ++i)
    if (!std::isfinite(v[i]) || v[i] != std::trunc(v[i]) || std::fabs(v[i]) > INT_MAX) return false;
  return true;
}

// all(x >= lo & x <= hi) for an integer vector; NA fails.
// [[Rcpp::export]]
bool scene_int_range_cpp(Rcpp::IntegerVector x, double lo, double hi) {
  for (R_xlen_t i = 0; i < x.size(); ++i) {
    const int v = x[i];
    if (v == NA_INTEGER || v < lo || v > hi) return false;
  }
  return true;
}

// all(count >= minimum & offset >= 1 & offset + count - 1 <= corners).
// [[Rcpp::export]]
bool scene_ranges_cpp(Rcpp::IntegerVector offset, Rcpp::IntegerVector count, int minimum, double corners) {
  if (offset.size() != count.size()) return false;
  for (R_xlen_t i = 0; i < offset.size(); ++i) {
    const int o = offset[i], c = count[i];
    if (o == NA_INTEGER || c == NA_INTEGER || c < minimum || o < 1) return false;
    if (static_cast<double>(o) + c - 1 > corners) return false;
  }
  return true;
}

// all(w != 0 | x != 0 | y != 0 | z != 0).
// [[Rcpp::export]]
bool scene_nonzero_cpp(Rcpp::NumericVector x, Rcpp::NumericVector y, Rcpp::NumericVector z, Rcpp::NumericVector w) {
  const R_xlen_t n = x.size();
  if (y.size() != n || z.size() != n || w.size() != n) return false;
  for (R_xlen_t i = 0; i < n; ++i)
    if (w[i] == 0 && x[i] == 0 && y[i] == 0 && z[i] == 0) return false;
  return true;
}

// all(ids >= 1) && !anyDuplicated(ids). Strictly increasing ids are unique
// without sorting.
// [[Rcpp::export]]
bool scene_unique_ids_cpp(Rcpp::IntegerVector ids) {
  const R_xlen_t n = ids.size();
  bool increasing = true;
  for (R_xlen_t i = 0; i < n; ++i) {
    if (ids[i] == NA_INTEGER || ids[i] < 1) return false;
    if (i && ids[i] <= ids[i - 1]) increasing = false;
  }
  if (increasing) return true;
  std::vector<int> sorted(ids.begin(), ids.end());
  std::sort(sorted.begin(), sorted.end());
  return std::adjacent_find(sorted.begin(), sorted.end()) == sorted.end();
}
