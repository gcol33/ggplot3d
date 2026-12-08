// Single-pass column checks of scene packet validation. Each returns TRUE when
// every element passes, with the semantics of the R expression it replaces.
#include <Rcpp.h>
#include <algorithm>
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

// all(x >= lo & x <= hi) for an integer vector; NA fails.
// [[Rcpp::export]]
bool scene_int_range_cpp(Rcpp::IntegerVector x, double lo, double hi) {
  for (R_xlen_t i = 0; i < x.size(); ++i) {
    const int v = x[i];
    if (v == NA_INTEGER || v < lo || v > hi) return false;
  }
  return true;
}

// all(x >= lo & x <= hi) for a double vector; NA fails unless `allow_na`.
// [[Rcpp::export]]
bool scene_dbl_range_cpp(Rcpp::NumericVector x, double lo, double hi, bool allow_na) {
  for (R_xlen_t i = 0; i < x.size(); ++i) {
    const double v = x[i];
    if (std::isnan(v)) {
      if (allow_na) continue;
      return false;
    }
    if (v < lo || v > hi) return false;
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
