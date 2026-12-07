#include <Rcpp.h>
#include "clipper2/clipper.h"
#include "shade/read.h"
#include <unordered_map>
#include <algorithm>
#include <array>
#include <cmath>
#include <cstdint>
#include <cstring>
#include <limits>
#include <vector>

namespace {
struct GridPaint {
  std::vector<Clipper2Lib::PathsD> groups;
  bool supported = true;
};

Clipper2Lib::PathsD grid_paths(const Rcpp::NumericVector& x, const Rcpp::NumericVector& y,
                             const Rcpp::IntegerVector& id) {
  if (x.size() != y.size() || x.size() != id.size()) Rcpp::stop("Invalid path arrays.");
  Clipper2Lib::PathsD paths;
  std::unordered_map<int, size_t> index;
  for (R_xlen_t i = 0; i < x.size(); ++i) {
    if (!R_finite(x[i]) || !R_finite(y[i]) || id[i] == NA_INTEGER) Rcpp::stop("Invalid path coordinates.");
    auto found = index.emplace(id[i], paths.size());
    if (found.second) paths.emplace_back();
    auto& path = paths[found.first->second];
    Clipper2Lib::PointD point(x[i], y[i]);
    if (path.empty() || path.back() != point) path.push_back(point);
  }
  return paths;
}

// The nonzero union of rings equals that of the closed cycles left after
// cancelling each directed edge against an equal reversed one, since the
// two add nothing to the winding number anywhere. Counter-clockwise faces
// of a triangulated region share their interior edges in opposite
// directions, so the union is left with the region's outline and folds.
// Cycles follow the input order of the remaining edges.
Clipper2Lib::PathsD cancel_shared_edges(const Clipper2Lib::PathsD& rings) {
  struct PointHash {
    std::size_t operator()(const std::pair<std::uint64_t, std::uint64_t>& k) const {
      return std::hash<std::uint64_t>()(k.first * 0x9E3779B97F4A7C15ULL ^ k.second);
    }
  };
  std::unordered_map<std::pair<std::uint64_t, std::uint64_t>, std::uint32_t, PointHash> index;
  std::vector<Clipper2Lib::PointD> points;
  auto vertex = [&](const Clipper2Lib::PointD& p) {
    std::pair<std::uint64_t, std::uint64_t> key;
    double x = p.x == 0 ? 0 : p.x, y = p.y == 0 ? 0 : p.y;
    std::memcpy(&key.first, &x, sizeof x); std::memcpy(&key.second, &y, sizeof y);
    auto found = index.emplace(key, static_cast<std::uint32_t>(points.size()));
    if (found.second) points.push_back(p);
    return found.first->second;
  };
  std::vector<std::pair<std::uint32_t, std::uint32_t>> order;
  for (const auto& ring : rings) {
    for (std::size_t i = 0; i < ring.size(); ++i) {
      std::uint32_t u = vertex(ring[i]), v = vertex(ring[(i + 1) % ring.size()]);
      if (u != v) order.emplace_back(u, v);
    }
  }
  auto key = [](std::uint32_t u, std::uint32_t v) { return (static_cast<std::uint64_t>(u) << 32) | v; };
  std::unordered_map<std::uint64_t, std::int64_t> count;
  count.reserve(order.size());
  for (const auto& e : order) {
    auto reverse = count.find(key(e.second, e.first));
    if (reverse != count.end() && reverse->second > 0) --reverse->second;
    else ++count[key(e.first, e.second)];
  }
  std::vector<std::vector<std::uint32_t>> next(points.size());
  for (const auto& e : order) {
    auto left = count.find(key(e.first, e.second));
    if (left != count.end() && left->second > 0) { --left->second; next[e.first].push_back(e.second); }
  }
  for (auto& out : next) std::reverse(out.begin(), out.end());
  Clipper2Lib::PathsD cycles;
  for (std::uint32_t start = 0; start < next.size(); ++start) {
    while (!next[start].empty()) {
      Clipper2Lib::PathD cycle;
      std::uint32_t at = start;
      do {
        cycle.push_back(points[at]);
        std::uint32_t to = next[at].back();
        next[at].pop_back();
        at = to;
      } while (at != start);
      if (cycle.size() >= 3) cycles.push_back(std::move(cycle));
    }
  }
  return cycles;
}

bool stroke_supported(const Clipper2Lib::PathD& path, double radius) {
  for (size_t i = 1; i + 1 < path.size(); ++i) {
    double ax = path[i].x - path[i - 1].x, ay = path[i].y - path[i - 1].y;
    double bx = path[i + 1].x - path[i].x, by = path[i + 1].y - path[i].y;
    double first = std::hypot(ax, ay), second = std::hypot(bx, by);
    ax /= first; ay /= first; bx /= second; by /= second;
    double denominator = 1 + ax * bx + ay * by;
    if (denominator <= 0 || radius * std::abs(ax * by - ay * bx) / denominator > std::min(first, second))
      return false;
  }
  return true;
}

static inline Clipper2Lib::PathD arc_path(const Clipper2Lib::PointD& p, double radius,
                                         double start, double sweep, double tolerance) {
  Clipper2Lib::PathD ring;
  if (radius <= 0) return ring;
  double pi = std::acos(-1.0);
  double steps = std::ceil(std::abs(sweep) / (2 * std::acos(std::max(-1.0, 1 - tolerance / radius))));
  if (!R_finite(steps) || steps > std::numeric_limits<int>::max())
    Rcpp::stop("Circular outline exceeds path index capacity.");
  int n = std::max(static_cast<int>(std::ceil(std::abs(sweep) * 8 / pi)), static_cast<int>(steps));
  n = std::max(1, n);
  ring.reserve(n + 1);
  for (int i = 0; i <= n; ++i) {
    double angle = start + sweep * i / n;
    ring.emplace_back(p.x + radius * std::cos(angle), p.y + radius * std::sin(angle));
  }
  return ring;
}

static inline Clipper2Lib::PathD circle_path(const Clipper2Lib::PointD& p, double radius, double tolerance) {
  auto ring = arc_path(p, radius, 0, 2 * std::acos(-1.0), tolerance);
  if (!ring.empty()) ring.pop_back();
  return ring;
}

// Corner of a stroke end cut along direction (dx, dy): where the stroke edge
// on side `side` (+1 left, -1 right of u) meets the line through p along the
// cut, moved at most `mitre` radii along u and at most `inward` into the
// stroke.
static inline Clipper2Lib::PointD cut_corner(const Clipper2Lib::PointD& p, const Clipper2Lib::PointD& u,
                                            double dx, double dy, int side, double radius, double mitre,
                                            double inward) {
  double along = u.x * dx + u.y * dy, across = -u.y * dx + u.x * dy;
  double reach = mitre * radius;
  double t = across != 0 ? side * radius * along / across : (along * side >= 0 ? reach : -reach);
  t = std::max(-reach, std::min(reach, t));
  if (inward > 0) t = std::min(t, inward); else t = std::max(t, inward);
  return Clipper2Lib::PointD(p.x + t * u.x - side * u.y * radius, p.y + t * u.y + side * u.x * radius);
}

// Outline of each path stroked at `radius`. cut holds, per path, the
// directions (start x, start y, end x, end y) along which its ends are cut
// instead of capped, NaN for a capped end.
Clipper2Lib::PathsD stroke_paths(const Clipper2Lib::PathsD& input, double radius,
                                int cap, int join, double mitre, double tolerance,
                                const std::vector<std::array<double, 4>>& cut = {}) {
  using namespace Clipper2Lib;
  PathsD parts;
  auto append = [&](PathD ring) {
    if (!IsPositive(ring)) std::reverse(ring.begin(), ring.end());
    parts.push_back(std::move(ring));
  };
  for (size_t k = 0; k < input.size(); ++k) {
    const auto& path = input[k];
    if (path.size() < 2) continue;
    const double nan = std::numeric_limits<double>::quiet_NaN();
    const std::array<double, 4> ends = k < cut.size() ? cut[k] : std::array<double, 4>{nan, nan, nan, nan};
    const bool cut_start = R_finite(ends[0]) && R_finite(ends[1]), cut_end = R_finite(ends[2]) && R_finite(ends[3]);
    std::vector<PointD> direction;
    for (size_t i = 1; i < path.size(); ++i) {
      const auto& a = path[i - 1]; const auto& b = path[i];
      double dx = b.x - a.x, dy = b.y - a.y, length = std::hypot(dx, dy);
      PointD u(dx / length, dy / length); direction.push_back(u);
      PointD n(-u.y * radius, u.x * radius);
      PointD a_right(a.x - n.x, a.y - n.y), a_left(a.x + n.x, a.y + n.y);
      PointD b_right(b.x - n.x, b.y - n.y), b_left(b.x + n.x, b.y + n.y);
      if (i == 1 && cut_start) {
        a_right = cut_corner(a, u, ends[0], ends[1], -1, radius, mitre, length);
        a_left = cut_corner(a, u, ends[0], ends[1], 1, radius, mitre, length);
      }
      if (i + 1 == path.size() && cut_end) {
        b_right = cut_corner(b, u, ends[2], ends[3], -1, radius, mitre, -length);
        b_left = cut_corner(b, u, ends[2], ends[3], 1, radius, mitre, -length);
      }
      append({a_right, b_right, b_left, a_left});
    }
    for (size_t i = 0; i < path.size(); ++i) {
      const auto& p = path[i];
      if (i == 0 || i + 1 == path.size()) {
        if (cap == 0 || (i == 0 && cut_start) || (i > 0 && cut_end)) continue;
        const auto& u = direction[i == 0 ? 0 : direction.size() - 1];
        if (cap == 1) {
          double start = std::atan2(u.y, u.x) + (i == 0 ? 0.5 : -0.5) * std::acos(-1.0);
          append(arc_path(p, radius, start, std::acos(-1.0), tolerance));
          continue;
        }
        double sign = i == 0 ? -1 : 1;
        PointD n(-u.y * radius, u.x * radius), d(u.x * radius * sign, u.y * radius * sign);
        append({{p.x - n.x, p.y - n.y}, {p.x + d.x - n.x, p.y + d.y - n.y},
                {p.x + d.x + n.x, p.y + d.y + n.y}, {p.x + n.x, p.y + n.y}});
      } else {
        const auto& a = direction[i - 1]; const auto& b = direction[i];
        double turn = a.x * b.y - a.y * b.x;
        double dot = a.x * b.x + a.y * b.y;
        if (turn == 0) {
          if (join == 0 && dot < 0)
            append(arc_path(p, radius, std::atan2(a.y, a.x) - 0.5 * std::acos(-1.0), std::acos(-1.0), tolerance));
          continue;
        }
        double sign = turn > 0 ? 1 : -1;
        if (join == 0) {
          PathD ring{p};
          auto arc = arc_path(p, radius, std::atan2(-sign * a.x, sign * a.y), std::atan2(turn, dot), tolerance);
          ring.insert(ring.end(), arc.begin(), arc.end());
          append(std::move(ring));
          continue;
        }
        PathD ring{p, {p.x + sign * a.y * radius, p.y - sign * a.x * radius}};
        double denominator = 1 + dot;
        if (join == 1 && denominator > 0) {
          PointD tip(p.x + sign * (a.y + b.y) * radius / denominator,
                     p.y - sign * (a.x + b.x) * radius / denominator);
          if (std::hypot(tip.x - p.x, tip.y - p.y) <= radius * mitre) ring.push_back(tip);
        }
        ring.emplace_back(p.x + sign * b.y * radius, p.y - sign * b.x * radius);
        append(std::move(ring));
      }
    }
  }
  return Union(parts, FillRule::NonZero, 8);
}
}

// Painted outlines intersected with a visible footprint, in the units of the
// coordinates. `mask_rule` reads the footprint rings even-odd (0), by nonzero
// winding (1), or as the union of the rings whatever their orientation (2).
// `cuts`, one row per path in the order of their first point, holds the
// directions along which path ends are cut (see stroke_paths()).
// [[Rcpp::export(rng = false)]]
Rcpp::List grid_clip_paths_cpp(Rcpp::NumericVector x, Rcpp::NumericVector y, Rcpp::IntegerVector id,
                              Rcpp::NumericVector mask_x, Rcpp::NumericVector mask_y, Rcpp::IntegerVector mask_id,
                              double width, int cap, int join, double mitre, double tolerance,
                              SEXP outline = R_NilValue, Rcpp::Nullable<Rcpp::NumericVector> radii = R_NilValue,
                              double simplify = 0, int mask_rule = 0,
                              Rcpp::Nullable<Rcpp::NumericMatrix> cuts = R_NilValue) {
  using namespace Clipper2Lib;
  if (!R_finite(simplify) || simplify < 0) Rcpp::stop("Invalid path simplification tolerance.");
  if (mask_rule < 0 || mask_rule > 2) Rcpp::stop("Invalid footprint fill rule.");
  Rcpp::XPtr<GridPaint> paint(outline == R_NilValue ? Rcpp::XPtr<GridPaint>(new GridPaint(), true) : Rcpp::XPtr<GridPaint>(outline));
  PathsD mask = grid_paths(mask_x, mask_y, mask_id);
  if (mask_rule == 2) for (auto& ring : mask) if (!IsPositive(ring)) std::reverse(ring.begin(), ring.end());
  mask = Union(mask, mask_rule == 0 ? FillRule::EvenOdd : FillRule::NonZero, 8);
  if (outline == R_NilValue) {
    PathsD input = grid_paths(x, y, id);
    if (radii.isNotNull()) {
      Rcpp::NumericVector r(radii);
      if (r.size() != 2 || !R_finite(r[0]) || !R_finite(r[1]) || r[0] < r[1] || r[1] < 0 ||
          input.size() != 1 || input.front().size() != 1 || !R_finite(tolerance) || tolerance <= 0)
        Rcpp::stop("Invalid circular outline parameters.");
      PointD centre = input.front().front();
      PathsD rings{circle_path(centre, r[0], tolerance)};
      if (r[1] > 0) rings.push_back(circle_path(centre, r[1], tolerance));
      paint->groups.push_back(Union(rings, FillRule::EvenOdd, 8));
    } else if (width > 0) {
      if (cap < 0 || cap > 2 || join < 0 || join > 2 || !R_finite(width) || !R_finite(tolerance) || tolerance <= 0)
        Rcpp::stop("Invalid stroke outline parameters.");
      std::vector<std::array<double, 4>> ends;
      if (cuts.isNotNull()) {
        Rcpp::NumericMatrix c(cuts);
        if (c.ncol() != 4 || c.nrow() != static_cast<int>(input.size())) Rcpp::stop("Invalid stroke cut directions.");
        for (int k = 0; k < c.nrow(); ++k) ends.push_back({c(k, 0), c(k, 1), c(k, 2), c(k, 3)});
      }
      for (const auto& path : input) if (!stroke_supported(path, width / 2)) paint->supported = false;
      for (size_t k = 0; k < input.size(); ++k) if (paint->supported)
        paint->groups.push_back(stroke_paths({input[k]}, width / 2, cap, join, mitre, tolerance,
          k < ends.size() ? std::vector<std::array<double, 4>>{ends[k]} : std::vector<std::array<double, 4>>{}));
    } else paint->groups.push_back(Union(input, FillRule::EvenOdd, 8));
  }
  std::vector<double> xx, yy;
  std::vector<int> rings, path_id;
  int ring_id = 0, paint_id = 0;
  for (const auto& group : paint->groups) {
    PathsD clipped = Intersect(group, mask, FillRule::NonZero, 8);
    if (clipped.empty()) continue;
    ++paint_id;
    for (const auto& clipped_ring : clipped) {
      const auto ring = simplify > 0 ? SimplifyPath(clipped_ring, simplify) : clipped_ring;
      if (ring.size() < 3) continue;
      ++ring_id;
      for (const auto& p : ring) {
        xx.push_back(p.x); yy.push_back(p.y); rings.push_back(ring_id); path_id.push_back(paint_id);
      }
    }
  }
  return Rcpp::List::create(Rcpp::Named("x") = xx, Rcpp::Named("y") = yy, Rcpp::Named("id") = rings,
                            Rcpp::Named("path_id") = path_id, Rcpp::Named("outline") = paint,
                            Rcpp::Named("supported") = paint->supported);
}

// Boundary rings of the union of filled faces, with internal edges removed.
// [[Rcpp::export(rng = false)]]
Rcpp::List grid_union_paths_cpp(Rcpp::NumericVector x, Rcpp::NumericVector y, Rcpp::IntegerVector id) {
  using namespace Clipper2Lib;
  PathsD paths = grid_paths(x, y, id);
  for (auto& ring : paths) if (!IsPositive(ring)) std::reverse(ring.begin(), ring.end());
  paths = Union(cancel_shared_edges(paths), FillRule::NonZero, 8);
  std::vector<double> xx, yy;
  std::vector<int> ring_id;
  for (std::size_t k = 0; k < paths.size(); ++k) for (const auto& p : paths[k]) {
    xx.push_back(p.x); yy.push_back(p.y); ring_id.push_back(k + 1);
  }
  return Rcpp::List::create(Rcpp::Named("x") = xx, Rcpp::Named("y") = yy, Rcpp::Named("id") = ring_id);
}

// Coalesce opaque paints of the same style without changing their visible
// coverage. Moving a later paint into its first run subtracts that paint
// from every intervening style. Ring orientation carries holes.
// [[Rcpp::export(rng = false)]]
Rcpp::List grid_coalesce_paths_cpp(Rcpp::List paths, Rcpp::IntegerVector style) {
  using namespace Clipper2Lib;
  if (paths.size() != style.size()) Rcpp::stop("Invalid path style count.");
  std::vector<PathsD> paints;
  std::vector<int> styles;
  for (R_xlen_t i = 0; i < paths.size(); ++i) {
    Rcpp::List path = paths[i];
    PathsD added = Union(grid_paths(path["x"], path["y"], path["id"]), FillRule::NonZero, 8);
    auto found = std::find(styles.begin(), styles.end(), style[i]);
    if (found == styles.end()) {
      styles.push_back(style[i]); paints.push_back(std::move(added));
    } else {
      const std::size_t at = found-styles.begin();
      for (std::size_t j = at+1; j < paints.size(); ++j)
        paints[j] = Difference(paints[j], added, FillRule::NonZero, 8);
      paints[at].insert(paints[at].end(), added.begin(), added.end());
      paints[at] = Union(paints[at], FillRule::NonZero, 8);
    }
  }
  Rcpp::List out(paints.size());
  for (std::size_t k = 0; k < paints.size(); ++k) {
    std::vector<double> x, y;
    std::vector<int> id;
    for (std::size_t j = 0; j < paints[k].size(); ++j) for (const auto& p : paints[k][j]) {
      x.push_back(p.x); y.push_back(p.y); id.push_back(j+1);
    }
    out[k] = Rcpp::List::create(Rcpp::Named("x")=x, Rcpp::Named("y")=y,
      Rcpp::Named("id")=id, Rcpp::Named("style")=styles[k]);
  }
  return out;
}

namespace {
inline double srgb_encode_unit(double v) {
  v = std::min(1.0, std::max(0.0, v));
  return v <= 0.0031308 ? 12.92 * v : 1.055 * std::pow(v, 1 / 2.4) - 0.055;
}
}

// Image of faces with per-vertex linear-light colours, painted in order:
// each face is fan-triangulated and the sixteen samples per pixel it covers
// take the linear-light interpolation of its corner colours at the centroid
// of the covered samples, composited over the
// earlier faces with the face's alpha and averaged in linear light. Samples
// outside every face but within `reach` pixels of one take that face's
// colour at the nearest point of its triangle, so an image clipped to the
// faces' outline keeps their colours under its antialiased edge. x and y
// are in pixels from the image's bottom-left corner; id numbers faces 1..n
// over consecutive vertices. Returns a nativeRaster (straight alpha).
// [[Rcpp::export(rng = false)]]
Rcpp::IntegerMatrix smooth_faces_raster_cpp(Rcpp::NumericVector x, Rcpp::NumericVector y, Rcpp::IntegerVector id,
                                            Rcpp::NumericMatrix linear, Rcpp::NumericVector alpha,
                                            int width, int height, double reach, Rcpp::Nullable<Rcpp::List> shading = R_NilValue) {
  using namespace ggplot3d::shade;
  const R_xlen_t n = x.size();
  if (y.size() != n || id.size() != n || linear.nrow() != n || linear.ncol() != 3 || width <= 0 || height <= 0 ||
      !R_finite(reach) || reach < 0)
    Rcpp::stop("Invalid smooth face raster arrays.");
  Rcpp::NumericMatrix base = linear, normals, positions, accessibility;
  Rcpp::NumericVector depth(n, 1.0), material;
  Rcpp::LogicalVector lit(alpha.size(), false);
  std::vector<Material> materials;
  Lights lights;
  View view;
  if (shading.isNotNull()) {
    Rcpp::List s(shading);
    base = Rcpp::as<Rcpp::NumericMatrix>(s["base"]);
    normals = Rcpp::as<Rcpp::NumericMatrix>(s["normal"]);
    positions = Rcpp::as<Rcpp::NumericMatrix>(s["position"]);
    if (!Rf_isNull(s["accessibility"])) accessibility = Rcpp::as<Rcpp::NumericMatrix>(s["accessibility"]);
    depth = Rcpp::as<Rcpp::NumericVector>(s["depth"]);
    lit = Rcpp::as<Rcpp::LogicalVector>(s["lit"]);
    material = Rcpp::as<Rcpp::NumericVector>(s["material"]);
    materials = read_materials(s["materials"]);
    view = read_view(s["view"]);
    if (Rcpp::is_true(Rcpp::any(lit))) lights = read_lights(s["lights"]);
    if (base.nrow() != n || base.ncol() != 3 || normals.nrow() != n || normals.ncol() != 3 ||
        positions.nrow() != n || positions.ncol() != 3 || depth.size() != n ||
        lit.size() != alpha.size() || material.size() != alpha.size())
      Rcpp::stop("Invalid smooth face shading arrays.");
    if (accessibility.size() && (accessibility.nrow() != n || accessibility.ncol() != 2))
      Rcpp::stop("Invalid smooth face accessibility arrays.");
  }
  const std::size_t pixels = static_cast<std::size_t>(width) * height;
  std::vector<double> total(3 * pixels, 0.0), alpha_sum(pixels, 0.0);
  struct Triangle { R_xlen_t v[3]; int face; };
  std::vector<Triangle> triangles;
  for (R_xlen_t start = 0; start < n;) {
    R_xlen_t end = start;
    while (end < n && id[end] == id[start]) ++end;
    if (id[start] < 1 || id[start] > alpha.size()) Rcpp::stop("Invalid smooth face raster ids.");
    for (R_xlen_t k = start + 1; k + 1 < end; ++k) triangles.push_back({{start, k, k + 1}, id[start]});
    start = end;
  }
  // Colour of triangle t at (px, py), with the barycentric weights clamped to
  // the triangle. As in multisample antialiasing, coverage is sampled sixteen
  // times per pixel and shading runs once per pixel and triangle, at the
  // centroid of the samples the triangle covers there, which lies inside the
  // triangle and gives linear attributes their mean over those samples.
  auto colour_at = [&](const Triangle& t, double area, double px, double py, double* src) {
    const double x0 = x[t.v[0]], y0 = y[t.v[0]], x1 = x[t.v[1]], y1 = y[t.v[1]], x2 = x[t.v[2]], y2 = y[t.v[2]];
    double b[3] = {((x1 - px) * (y2 - py) - (x2 - px) * (y1 - py)) / area,
                   ((x2 - px) * (y0 - py) - (x0 - px) * (y2 - py)) / area,
                   ((x0 - px) * (y1 - py) - (x1 - px) * (y0 - py)) / area};
    double sum = 0;
    for (int k = 0; k < 3; ++k) { b[k] = std::max(0.0, b[k]) / depth[t.v[k]]; sum += b[k]; }
    for (double& w : b) w /= sum;
    for (int ch = 0; ch < 3; ++ch) {
      double v = 0;
      for (int k = 0; k < 3; ++k) v += b[k] * base(t.v[k], ch);
      src[ch] = v;
    }
    if (lit[t.face - 1]) {
      vec3 normal{0, 0, 0}, position{0, 0, 0};
      for (int k = 0; k < 3; ++k) {
        normal = normal + row3(normals, t.v[k]) * b[k];
        position = position + row3(positions, t.v[k]) * b[k];
      }
      normal = normalize(normal);
      const vec3 toward = view.at(position);
      const int side = dot(normal, toward) < 0 ? 1 : 0;
      double visibility = accessibility.size() ? 0 : 1;
      if (accessibility.size()) for (int k = 0; k < 3; ++k) visibility += b[k] * accessibility(t.v[k], side);
      const vec3 lit_colour = shade(normal, position, toward, vec3(src[0], src[1], src[2]),
        materials[material[t.face - 1]], lights, -2, visibility);
      src[0] = lit_colour.x; src[1] = lit_colour.y; src[2] = lit_colour.z;
    }
    for (int ch = 0; ch < 3; ++ch) src[ch] = std::min(1.0, std::max(0.0, src[ch]));
  };
  // A lit triangle whose corner normals face the viewer on different sides
  // holds the turn of two-sided lighting, a jump in colour inside it, and is
  // shaded at every sample instead.
  struct Geometry { double x[3], y[3], area, edge[3]; int c0, c1, r0, r1; bool per_sample; };
  std::vector<Geometry> geometry(triangles.size());
  for (std::size_t i = 0; i < triangles.size(); ++i) {
    Geometry& g = geometry[i];
    for (int k = 0; k < 3; ++k) { g.x[k] = x[triangles[i].v[k]]; g.y[k] = y[triangles[i].v[k]]; }
    g.area = (g.x[1] - g.x[0]) * (g.y[2] - g.y[0]) - (g.x[2] - g.x[0]) * (g.y[1] - g.y[0]);
    for (int k = 0; k < 3; ++k) g.edge[k] = std::hypot(g.x[(k + 2) % 3] - g.x[(k + 1) % 3], g.y[(k + 2) % 3] - g.y[(k + 1) % 3]);
    g.c0 = std::max(0, static_cast<int>(std::floor(std::min({g.x[0], g.x[1], g.x[2]}) - reach - 0.5)));
    g.c1 = std::min(width - 1, static_cast<int>(std::ceil(std::max({g.x[0], g.x[1], g.x[2]}) + reach - 0.5)));
    g.r0 = std::max(0, static_cast<int>(std::floor(std::min({g.y[0], g.y[1], g.y[2]}) - reach - 0.5)));
    g.r1 = std::min(height - 1, static_cast<int>(std::ceil(std::max({g.y[0], g.y[1], g.y[2]}) + reach - 0.5)));
    g.per_sample = false;
    if (lit[triangles[i].face - 1]) {
      int front = 0;
      for (int k = 0; k < 3; ++k) {
        const R_xlen_t v = triangles[i].v[k];
        front += dot(row3(normals, v), view.at(row3(positions, v))) < 0 ? 0 : 1;
      }
      g.per_sample = front % 3 != 0;
    }
  }
  // Barycentric weight k of (px, py), the signed area opposite corner k over
  // the triangle's.
  auto weight = [](const Geometry& g, int k, double px, double py) {
    const int j = (k + 1) % 3, l = (k + 2) % 3;
    return ((g.x[j] - px) * (g.y[l] - py) - (g.x[l] - px) * (g.y[j] - py)) / g.area;
  };
  constexpr int samples = 4, count = samples * samples, band = 32;
  // Sample s sits at (c + offset_x[s], r + offset_y[s]) in pixel (c, r), rows
  // before columns.
  double offset_x[count], offset_y[count];
  for (int qy = 0; qy < samples; ++qy) for (int qx = 0; qx < samples; ++qx) {
    offset_x[qy * samples + qx] = (qx + 0.5) / samples;
    offset_y[qy * samples + qx] = (qy + 0.5) / samples;
  }
  std::vector<int> hits(pixels, 0);
  // Each band of rows is painted on its own: every pixel's samples are
  // composited in face order, and the samples outside every face take, at
  // their pixel's centre, the colour and alpha of the nearest face within
  // `reach` pixels (of equally near faces the later one). Coverage of a pixel
  // by a triangle is tested once per sample; a sample counts for the
  // composite only within its row span, the columns that the three edge
  // functions, linear in x along the row, leave inside, widened by a column.
  struct Scratch {
    std::vector<double> colour, cover;
    std::vector<int> state, owner;
  };
  Scratch scratch;
  auto paint_band = [&](int r_begin, int r_end, Scratch& s) {
    const std::size_t band_pixels = static_cast<std::size_t>(r_end - r_begin) * width;
    s.colour.assign(3 * count * band_pixels, 0.0); s.cover.assign(count * band_pixels, 0.0);
    s.state.assign(count * band_pixels, 0); s.owner.assign(count * band_pixels, 0);
    double span_lo[count], span_hi[count];
    bool inside[count];
    for (std::size_t i = 0; i < triangles.size(); ++i) {
      const Triangle& t = triangles[i]; const Geometry& g = geometry[i];
      if (!(std::fabs(g.area) > 1e-12) || g.r1 < r_begin || g.r0 >= r_end) continue;
      const double a = alpha[t.face - 1];
      for (int r = std::max(g.r0, r_begin); r <= std::min(g.r1, r_end - 1); ++r) {
        double lo_all = std::numeric_limits<double>::infinity(), hi_all = -lo_all;
        for (int q = 0; q < count; ++q) {
          const double sx = offset_x[q], py = r + offset_y[q];
          double lo = g.c0, hi = g.c1;
          for (int k = 0; k < 3 && lo <= hi; ++k) {
            const int j = (k + 1) % 3, l = (k + 2) % 3;
            const double slope = (g.y[j] - g.y[l]) / g.area;
            const double at = (g.x[j] * (g.y[l] - py) - g.x[l] * (g.y[j] - py)) / g.area;
            if (slope > 0) lo = std::max(lo, std::floor(-at / slope - sx) - 1);
            else if (slope < 0) hi = std::min(hi, std::ceil(-at / slope - sx) + 1);
            else if (at < -1e-9) hi = lo - 1;
          }
          span_lo[q] = lo; span_hi[q] = hi;
          if (lo <= hi) { lo_all = std::min(lo_all, lo); hi_all = std::max(hi_all, hi); }
        }
        if (!(lo_all <= hi_all)) continue;
        for (int c = static_cast<int>(lo_all); c <= static_cast<int>(hi_all); ++c) {
          double cx = 0, cy = 0; int covered = 0; bool any = false;
          for (int q = 0; q < count; ++q) {
            const double ux = c + offset_x[q], uy = r + offset_y[q];
            const bool in = !(weight(g, 0, ux, uy) < -1e-12 || weight(g, 1, ux, uy) < -1e-12 || weight(g, 2, ux, uy) < -1e-12);
            if (in) { cx += ux; cy += uy; ++covered; }
            inside[q] = in && c >= span_lo[q] && c <= span_hi[q];
            any = any || inside[q];
          }
          if (!any) continue;
          const std::size_t local = static_cast<std::size_t>(r - r_begin) * width + c;
          double shaded[3]; bool have = false;
          for (int q = 0; q < count; ++q) {
            if (!inside[q]) continue;
            const std::size_t at = static_cast<std::size_t>(q) * band_pixels + local;
            if (s.state[at] && s.owner[at] == t.face) continue;
            double src[3];
            if (g.per_sample) colour_at(t, g.area, c + offset_x[q], r + offset_y[q], src);
            else {
              if (!have) {
                if (covered) colour_at(t, g.area, cx / covered, cy / covered, shaded);
                else colour_at(t, g.area, c + offset_x[q], r + offset_y[q], shaded);
                have = true;
              }
              for (int ch = 0; ch < 3; ++ch) src[ch] = shaded[ch];
            }
            double* dst = &s.colour[3 * at];
            if (!s.state[at]) {
              for (int ch = 0; ch < 3; ++ch) dst[ch] = src[ch];
              s.cover[at] = a;
            } else {
              const double out = a + s.cover[at] * (1 - a);
              for (int ch = 0; ch < 3; ++ch) dst[ch] = (a * src[ch] + s.cover[at] * (1 - a) * dst[ch]) / out;
              s.cover[at] = out;
            }
            s.state[at] = 1; s.owner[at] = t.face;
          }
        }
      }
    }
    for (int q = 0; q < count; ++q) for (int r = r_begin; r < r_end; ++r) for (int c = 0; c < width; ++c) {
      const std::size_t local = static_cast<std::size_t>(r - r_begin) * width + c;
      const std::size_t at = static_cast<std::size_t>(q) * band_pixels + local;
      if (!s.state[at]) continue;
      const std::size_t pixel = static_cast<std::size_t>(height - 1 - r) * width + c;
      ++hits[pixel];
      alpha_sum[pixel] += s.cover[at];
      for (int ch = 0; ch < 3; ++ch) total[3 * pixel + ch] += s.colour[3 * at + ch] * s.cover[at];
    }
    std::vector<double> nearest(band_pixels, std::numeric_limits<double>::infinity());
    std::vector<int> owner(band_pixels, -1);
    for (std::size_t i = 0; i < triangles.size(); ++i) {
      const Geometry& g = geometry[i];
      if (!(std::fabs(g.area) > 1e-12) || g.r1 < r_begin || g.r0 >= r_end) continue;
      for (int r = std::max(g.r0, r_begin); r <= std::min(g.r1, r_end - 1); ++r) for (int c = g.c0; c <= g.c1; ++c) {
        const std::size_t pixel = static_cast<std::size_t>(height - 1 - r) * width + c;
        if (hits[pixel] == count) continue;
        const std::size_t local = static_cast<std::size_t>(r - r_begin) * width + c;
        double outside = 0;
        for (int k = 0; k < 3; ++k) outside = std::max(outside, -weight(g, k, c + 0.5, r + 0.5) * std::fabs(g.area) / g.edge[k]);
        if (outside <= reach && outside <= nearest[local]) { nearest[local] = outside; owner[local] = static_cast<int>(i); }
      }
    }
    for (int r = r_begin; r < r_end; ++r) for (int c = 0; c < width; ++c) {
      const int i = owner[static_cast<std::size_t>(r - r_begin) * width + c];
      if (i < 0) continue;
      const std::size_t pixel = static_cast<std::size_t>(height - 1 - r) * width + c;
      double src[3];
      colour_at(triangles[i], geometry[i].area, c + 0.5, r + 0.5, src);
      const double m = (count - hits[pixel]) * alpha[triangles[i].face - 1];
      alpha_sum[pixel] += m;
      for (int ch = 0; ch < 3; ++ch) total[3 * pixel + ch] += src[ch] * m;
    }
  };
  for (int r_begin = 0; r_begin < height; r_begin += band) paint_band(r_begin, std::min(height, r_begin + band), scratch);
  Rcpp::IntegerMatrix raster(height, width);
  std::uint32_t* packed = reinterpret_cast<std::uint32_t*>(INTEGER(raster));
  auto byte = [](double v) { return static_cast<std::uint32_t>(std::lround(std::min(1.0, std::max(0.0, v)) * 255)); };
  for (std::size_t pixel = 0; pixel < pixels; ++pixel) {
    const double a = alpha_sum[pixel];
    const double* c = &total[3 * pixel];
    packed[pixel] = a > 0 ? byte(srgb_encode_unit(c[0] / a)) | byte(srgb_encode_unit(c[1] / a)) << 8 |
      byte(srgb_encode_unit(c[2] / a)) << 16 | byte(a / (samples * samples)) << 24 : 0u;
  }
  raster.attr("class") = "nativeRaster";
  return raster;
}

namespace {
struct MaskEdge { Clipper2Lib::PointD a, b; };

std::vector<MaskEdge> mask_edges(const Clipper2Lib::PathsD& rings) {
  std::vector<MaskEdge> edges;
  for (const auto& ring : rings) {
    size_t n = ring.size();
    if (n > 1 && ring.front() == ring.back()) --n;
    if (n < 3) continue;
    for (size_t i = 0; i < n; ++i) {
      const auto& a = ring[i]; const auto& b = ring[(i + 1) % n];
      if (a != b) edges.push_back({a, b});
    }
  }
  return edges;
}

bool even_odd_inside(const std::vector<MaskEdge>& edges, double x, double y) {
  bool inside = false;
  for (const auto& e : edges)
    if ((e.a.y > y) != (e.b.y > y) && x < e.a.x + (y - e.a.y) * (e.b.x - e.a.x) / (e.b.y - e.a.y)) inside = !inside;
  return inside;
}

double point_segment_distance(const Clipper2Lib::PointD& p, const Clipper2Lib::PointD& a, const Clipper2Lib::PointD& b) {
  double dx = b.x - a.x, dy = b.y - a.y, length2 = dx * dx + dy * dy;
  double t = length2 > 0 ? std::max(0.0, std::min(1.0, ((p.x - a.x) * dx + (p.y - a.y) * dy) / length2)) : 0;
  return std::hypot(p.x - a.x - t * dx, p.y - a.y - t * dy);
}

double segment_distance(const Clipper2Lib::PointD& a, const Clipper2Lib::PointD& b,
                        const Clipper2Lib::PointD& c, const Clipper2Lib::PointD& d) {
  double ux = b.x - a.x, uy = b.y - a.y, vx = d.x - c.x, vy = d.y - c.y;
  double cross = ux * vy - uy * vx;
  if (cross != 0) {
    double s = ((c.x - a.x) * vy - (c.y - a.y) * vx) / cross, t = ((c.x - a.x) * uy - (c.y - a.y) * ux) / cross;
    if (s >= 0 && s <= 1 && t >= 0 && t <= 1) return 0;
  }
  return std::min(std::min(point_segment_distance(a, c, d), point_segment_distance(b, c, d)),
                  std::min(point_segment_distance(c, a, b), point_segment_distance(d, a, b)));
}

// Whether a segment enters the interior of a triangle, shrunk by a relative
// margin towards its centroid so that segments along its sides do not count.
bool crosses_triangle(const MaskEdge& edge, Clipper2Lib::PointD p, Clipper2Lib::PointD q, Clipper2Lib::PointD r) {
  using Clipper2Lib::PointD;
  PointD centre((p.x + q.x + r.x) / 3, (p.y + q.y + r.y) / 3);
  auto shrink = [&](const PointD& v) { return PointD(centre.x + (v.x - centre.x) * (1 - 1e-6), centre.y + (v.y - centre.y) * (1 - 1e-6)); };
  p = shrink(p); q = shrink(q); r = shrink(r);
  auto side = [](const PointD& a, const PointD& b, const PointD& c) { return (b.x - a.x) * (c.y - a.y) - (b.y - a.y) * (c.x - a.x); };
  auto inside = [&](const PointD& v) {
    double d1 = side(p, q, v), d2 = side(q, r, v), d3 = side(r, p, v);
    return (d1 > 0 && d2 > 0 && d3 > 0) || (d1 < 0 && d2 < 0 && d3 < 0);
  };
  if (inside(edge.a) || inside(edge.b)) return true;
  const PointD corners[3] = {p, q, r};
  for (int i = 0; i < 3; ++i) {
    const PointD& c = corners[i]; const PointD& d = corners[(i + 1) % 3];
    if ((side(c, d, edge.a) > 0) != (side(c, d, edge.b) > 0) && (side(edge.a, edge.b, c) > 0) != (side(edge.a, edge.b, d) > 0)) return true;
  }
  return false;
}


// Distance by which a stroke drawn up to a cut point, with the given line
// end, departs from the same stroke cut along the mask edge through that
// point at an angle with this sine and cosine: the Hausdorff distance
// between the two ends.
double cut_deviation(double radius, int cap, double sine, double cosine) {
  if (sine <= 0) return R_PosInf;
  double cot = cosine / sine;
  if (cap == 1) return radius * std::max(1.0, 1 / sine - 1);
  if (cap == 2) return radius * (1 + cot);
  return radius * cot;
}
}

// Visible intervals of polylines inside an even-odd footprint, in
// millimetres, for drawing a masked stroke as ordinary stroke segments
// (object-space hidden-line removal, Appel 1967). Each interval ends at an
// end of its input path (kind 0) or where it leaves the footprint (kind 1).
// Deviations bound how far a stroke of that width and line end drawn along
// the interval departs from the stroke clipped to the footprint: at each cut
// end (`start_deviation`, `end_deviation`, zero at a path end), and along the
// interval where the footprint boundary passes closer than the stroke's
// reach to its sides, mitre joins or square caps (`lateral`), and by
// footprint that no interval paints: a ring that no interval meets, or
// footprint within the half width of a hidden part of the centreline away
// from its cuts (`uncovered`). With `pieces`, the footprint is one piece of
// a stroke whose other pieces are drawn elsewhere, and `lateral` reports
// only a piece boundary that runs along the centreline. `reach` retains
// centrelines within that distance of visible paint, including smooth-normal
// contours whose finite-width strokes extend beyond the faceted surface.
// [[Rcpp::export(rng = false)]]
Rcpp::List grid_stroke_intervals_cpp(Rcpp::NumericVector x, Rcpp::NumericVector y, Rcpp::IntegerVector id,
                                     Rcpp::NumericVector mask_x, Rcpp::NumericVector mask_y, Rcpp::IntegerVector mask_id,
                                     double width, int cap, int join, double mitre, bool pieces = false, double reach = 0) {
  using namespace Clipper2Lib;
  if (!R_finite(width) || width < 0 || !R_finite(reach) || reach < 0 || cap < 0 || cap > 2 || join < 0 || join > 2)
    Rcpp::stop("Invalid stroke interval parameters.");
  const double radius = width / 2;
  PathsD paths = grid_paths(x, y, id);
  PathsD rings = Union(grid_paths(mask_x, mask_y, mask_id), FillRule::EvenOdd, 8);
  if (reach > 0) rings = InflatePaths(rings, reach, JoinType::Miter, EndType::Polygon, 2, 8);
  std::vector<MaskEdge> edges = mask_edges(rings);
  std::vector<double> xx, yy, lateral, start_deviation, end_deviation;
  std::vector<int> interval, path_index, start_kind, end_kind;
  int count = 0;
  double beside = 0;
  for (size_t k = 0; k < paths.size(); ++k) {
    const PathD& path = paths[k];
    if (path.size() < 2) continue;
    PathD points; std::vector<size_t> segment_of;
    int opened_kind = 0; double worst = 0, opened = 0, ended = 0;
    std::vector<std::pair<size_t, size_t>> exempt;
    auto close = [&](int kind) {
      double drawn = 0;
      for (size_t s = 1; s < points.size(); ++s) drawn += std::hypot(points[s].x - points[s - 1].x, points[s].y - points[s - 1].y);
      if (points.size() < 2 || drawn <= 1e-9 * (1 + radius)) { points.clear(); segment_of.clear(); exempt.clear(); return; }
      const size_t last = points.size() - 2;
      const double scale = 1e-7;
      for (size_t e = 0; e < edges.size(); ++e) {
        const auto& edge = edges[e];
        // An edge through a path end cuts the stroke there, at its angle to
        // the end segment: the footprint's own square end is a cut at a right
        // angle, an edge along the centreline is no cut at all.
        // Between two pieces of one stroke, such an edge only moves which
        // piece paints the corner beside it, unless it runs along the
        // centreline for half the interval or more.
        auto end_cut = [&](const PointD& p, const PointD& q) {
          double ux = q.x - p.x, uy = q.y - p.y, vx = edge.b.x - edge.a.x, vy = edge.b.y - edge.a.y;
          double norm = std::hypot(ux, uy) * std::hypot(vx, vy);
          if (norm <= 0) return R_PosInf;
          double sine = std::abs(ux * vy - uy * vx) / norm, cosine = std::abs(ux * vx + uy * vy) / norm;
          if (pieces) return radius >= sine * drawn / 2 ? radius : 0.0;
          return cut_deviation(radius, cap, sine, cosine);
        };
        bool through_start = opened_kind == 0 && point_segment_distance(points.front(), edge.a, edge.b) <= scale;
        bool through_end = kind == 0 && point_segment_distance(points.back(), edge.a, edge.b) <= scale;
        if (through_start) worst = std::max(worst, end_cut(points[0], points[1]));
        if (through_end) worst = std::max(worst, end_cut(points[last + 1], points[last]));
        for (size_t s = 0; s <= last; ++s) {
          bool skip = (s == 0 && through_start) || (s == last && through_end);
          for (const auto& ex : exempt) if (ex.first == e && ex.second == segment_of[s]) skip = true;
          if (!skip) worst = std::max(worst, radius - segment_distance(points[s], points[s + 1], edge.a, edge.b));
        }
        if (join == 1) for (size_t s = 1; s <= last; ++s) {
          const auto& a = points[s - 1]; const auto& p = points[s]; const auto& b = points[s + 1];
          double ax = p.x - a.x, ay = p.y - a.y, bx = b.x - p.x, by = b.y - p.y;
          double la = std::hypot(ax, ay), lb = std::hypot(bx, by);
          double half = std::sqrt(std::max(0.0, (1 + (ax * bx + ay * by) / (la * lb)) / 2));
          if (half <= 0 || radius / half > radius * mitre) continue;
          double tip = radius / half;
          if (tip - radius <= scale) continue;
          double sign = ax * by - ay * bx > 0 ? 1 : -1;
          PointD corner(p.x + sign * (ay / la + by / lb) * radius / (2 * half * half), p.y - sign * (ax / la + bx / lb) * radius / (2 * half * half));
          PointD left(p.x + sign * ay / la * radius, p.y - sign * ax / la * radius);
          PointD right(p.x + sign * by / lb * radius, p.y - sign * bx / lb * radius);
          if (crosses_triangle(edge, left, corner, right)) worst = std::max(worst, tip - radius);
        }
      }
      if (cap == 2 && (opened_kind == 0 || kind == 0)) worst = std::max(worst, radius * (std::sqrt(2.0) - 1));
      ++count;
      for (const auto& p : points) { xx.push_back(p.x); yy.push_back(p.y); interval.push_back(count); }
      path_index.push_back(static_cast<int>(k) + 1); start_kind.push_back(opened_kind); end_kind.push_back(kind);
      lateral.push_back(worst); start_deviation.push_back(opened); end_deviation.push_back(ended);
      points.clear(); segment_of.clear(); exempt.clear();
    };
    struct Hidden { PointD a, b; double from, to; size_t segment; };
    struct Window { double at, reach; size_t segment; };
    std::vector<Hidden> hidden; std::vector<Window> windows;
    double travelled = 0;
    for (size_t j = 0; j + 1 < path.size(); ++j) {
      const PointD& a = path[j]; const PointD& b = path[j + 1];
      double ux = b.x - a.x, uy = b.y - a.y, length = std::hypot(ux, uy);
      std::vector<double> crossings;
      for (size_t e = 0; e < edges.size(); ++e) {
        const auto& edge = edges[e];
        double vx = edge.b.x - edge.a.x, vy = edge.b.y - edge.a.y;
        double cross = ux * vy - uy * vx;
        if (cross == 0) continue;
        double t = ((edge.a.x - a.x) * vy - (edge.a.y - a.y) * vx) / cross;
        double s = ((edge.a.x - a.x) * uy - (edge.a.y - a.y) * ux) / cross;
        const double snap = 1e-9;
        if (t < -snap || t > 1 + snap || s < -snap || s > 1 + snap) continue;
        t = t < snap ? 0 : t > 1 - snap ? 1 : t;
        crossings.push_back(t);
      }
      std::sort(crossings.begin(), crossings.end());
      // Crossings closer than the footprint's coordinate precision are one
      // cut: the corner of two footprint edges on the centreline.
      const double merge = 1e-7 / length;
      std::vector<double> cuts{0};
      for (double t : crossings) if (t > cuts.back() + merge) cuts.push_back(t);
      if (cuts.back() < 1 - merge) cuts.push_back(1); else cuts.back() = 1;
      auto at = [&](double t) { return PointD(a.x + t * ux, a.y + t * uy); };
      // The footprint edges through a cut point, within the footprint's
      // coordinate precision, make the cut.
      auto cut_end = [&](double t) {
        double d = 0, reach = 0; bool found = false;
        const PointD point = at(t);
        for (size_t e = 0; e < edges.size(); ++e) {
          const auto& edge = edges[e];
          if (point_segment_distance(point, edge.a, edge.b) > 1e-7) continue;
          double vx = edge.b.x - edge.a.x, vy = edge.b.y - edge.a.y, norm = length * std::hypot(vx, vy);
          double sine = std::abs(ux * vy - uy * vx) / norm, cosine = std::abs(ux * vx + uy * vy) / norm;
          found = true; d = std::max(d, cut_deviation(radius, cap, sine, cosine));
          reach = std::max(reach, sine > 0 ? radius / sine : R_PosInf);
          exempt.emplace_back(e, j);
        }
        windows.push_back({travelled + t * length, found ? reach : R_PosInf, j});
        return found ? d : R_PosInf;
      };
      for (size_t i = 0; i + 1 < cuts.size(); ++i) {
        double lo = cuts[i], hi = cuts[i + 1];
        // A centreline along a boundary between two footprint pieces of one
        // stroke belongs to the piece on its left, so exactly one draws it.
        PointD middle = at((lo + hi) / 2);
        bool boundary = !pieces && std::any_of(edges.begin(), edges.end(), [&](const MaskEdge& edge) {
          return point_segment_distance(middle, edge.a, edge.b) <= 1e-7;
        });
        middle.x -= 1e-6 * uy / length; middle.y += 1e-6 * ux / length;
        bool inside = boundary || even_odd_inside(edges, middle.x, middle.y);
        if (inside && points.empty()) {
          bool path_start = j == 0 && lo == 0;
          opened_kind = path_start ? 0 : 1;
          worst = 0; ended = 0;
          opened = path_start ? 0 : cut_end(lo);
          points.push_back(at(lo));
        }
        if (inside) {
          points.push_back(at(hi)); segment_of.push_back(j);
          if (j + 2 == path.size() && hi == 1) close(0);
        } else {
          if (!points.empty()) { ended = cut_end(lo); close(1); }
          hidden.push_back({at(lo), at(hi), travelled + lo * length, travelled + hi * length, j});
        }
      }
      travelled += length;
    }
    // Paint of the hidden centreline lies in the footprint only within the
    // reach of a cut along the same straight segment, r / sin(angle), which
    // the cut's own deviation covers; elsewhere the footprint boundary has to
    // keep the stroke's half width from the hidden centreline.
    for (const auto& h : hidden) {
      std::vector<std::pair<double, double>> keep{{h.from, h.to}};
      for (const auto& w : windows) {
        if (w.segment != h.segment) continue;
        std::vector<std::pair<double, double>> next;
        for (const auto& k : keep) {
          if (w.at - w.reach > k.first) next.emplace_back(k.first, std::min(k.second, w.at - w.reach));
          if (w.at + w.reach < k.second) next.emplace_back(std::max(k.first, w.at + w.reach), k.second);
        }
        keep.swap(next);
      }
      double span = h.to - h.from;
      for (const auto& k : keep) {
        if (k.second <= k.first || span <= 0) continue;
        PointD p(h.a.x + (h.b.x - h.a.x) * (k.first - h.from) / span, h.a.y + (h.b.y - h.a.y) * (k.first - h.from) / span);
        PointD q(h.a.x + (h.b.x - h.a.x) * (k.second - h.from) / span, h.a.y + (h.b.y - h.a.y) * (k.second - h.from) / span);
        for (const auto& e : edges) beside = std::max(beside, radius - segment_distance(p, q, e.a, e.b));
      }
    }
  }
  // A footprint ring met by no interval paints a sliver of the stroke beside
  // a hidden centreline, up to the stroke's half width.
  double uncovered = 0;
  for (const auto& ring : rings) {
    std::vector<MaskEdge> own = mask_edges({ring});
    if (own.empty()) continue;
    bool met = false;
    for (size_t i = 0; i < xx.size() && !met; ++i) {
      if (even_odd_inside(own, xx[i], yy[i])) met = true;
      if (i + 1 < xx.size() && interval[i] == interval[i + 1]) {
        PointD a(xx[i], yy[i]), b(xx[i + 1], yy[i + 1]);
        for (const auto& e : own) if (segment_distance(a, b, e.a, e.b) == 0) { met = true; break; }
      }
    }
    if (!met) uncovered = radius;
  }
  uncovered = std::max(uncovered, beside);
  return Rcpp::List::create(Rcpp::Named("x") = xx, Rcpp::Named("y") = yy, Rcpp::Named("id") = interval,
                            Rcpp::Named("uncovered") = uncovered, Rcpp::Named("path") = path_index, Rcpp::Named("start_kind") = start_kind,
                            Rcpp::Named("end_kind") = end_kind, Rcpp::Named("start_deviation") = start_deviation,
                            Rcpp::Named("end_deviation") = end_deviation, Rcpp::Named("lateral") = lateral);
}
