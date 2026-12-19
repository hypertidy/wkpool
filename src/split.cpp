// Split segments at the pool vertices lying inside them, for
// split_at_vertices(). A vertex is inside a segment when it is exactly
// collinear with the segment's ends (exact orientation sign, orient.h) and
// strictly between them. Candidates come from the vertices sorted on the
// axis along which the segment's bounding box is narrower, so a long
// horizontal or vertical segment scans only its own thin slab.
//
// Collinear points are ordered along a segment exactly by comparing the
// coordinate on the segment's longer axis, so no parameter is computed.

#include <cpp11.hpp>
#include <algorithm>
#include <vector>

#include "orient.h"

using namespace cpp11;
using wkpool_orient::orient_sign;

// x, y: vertex coordinates (one row per distinct vertex); i0, i1: 1-based
// vertex rows of each segment's ends. Returns, for each output segment,
// its parent segment and its two vertex rows (all 1-based), in input order
// with each split segment's pieces in order from its start to its end.
[[cpp11::register]]
list split_at_vertices_cpp(doubles x, doubles y, integers i0, integers i1) {
  const R_xlen_t nv = x.size();
  const R_xlen_t ns = i0.size();

  std::vector<int> ox(nv), oy(nv);
  for (R_xlen_t i = 0; i < nv; i++) { ox[i] = (int) i; oy[i] = (int) i; }
  std::vector<double> xs(x.begin(), x.end()), ys(y.begin(), y.end());
  std::sort(ox.begin(), ox.end(), [&](int a, int b) { return xs[a] < xs[b]; });
  std::sort(oy.begin(), oy.end(), [&](int a, int b) { return ys[a] < ys[b]; });
  std::vector<double> sx(nv), sy(nv);
  for (R_xlen_t i = 0; i < nv; i++) { sx[i] = xs[ox[i]]; sy[i] = ys[oy[i]]; }

  std::vector<int> out_seg, out_a, out_b;
  out_seg.reserve(ns); out_a.reserve(ns); out_b.reserve(ns);
  std::vector<int> hits;

  for (R_xlen_t s = 0; s < ns; s++) {
    const int a = i0[s] - 1, b = i1[s] - 1;
    const double ax = xs[a], ay = ys[a], bx = xs[b], by = ys[b];
    hits.clear();
    if (!(ax == bx && ay == by)) {
      const double xmin = std::min(ax, bx), xmax = std::max(ax, bx);
      const double ymin = std::min(ay, by), ymax = std::max(ay, by);
      const bool use_x = (xmax - xmin) <= (ymax - ymin);
      const std::vector<double>& key = use_x ? sx : sy;
      const std::vector<int>& ord = use_x ? ox : oy;
      const double lo = use_x ? xmin : ymin, hi = use_x ? xmax : ymax;
      auto first = std::lower_bound(key.begin(), key.end(), lo);
      for (auto it = first; it != key.end() && *it <= hi; ++it) {
        const int v = ord[it - key.begin()];
        if (v == a || v == b) continue;
        const double vx = xs[v], vy = ys[v];
        if (vx < xmin || vx > xmax || vy < ymin || vy > ymax) continue;
        if ((vx == ax && vy == ay) || (vx == bx && vy == by)) continue;
        if (orient_sign(ax, ay, bx, by, vx, vy) != 0) continue;
        hits.push_back(v);
      }
    }
    if (hits.empty()) {
      out_seg.push_back((int) s + 1); out_a.push_back(a + 1); out_b.push_back(b + 1);
      continue;
    }
    // order along the segment from a to b, on its longer axis
    const bool along_x = std::abs(bx - ax) >= std::abs(by - ay);
    const bool up = along_x ? (bx > ax) : (by > ay);
    std::sort(hits.begin(), hits.end(), [&](int p, int q) {
      const double kp = along_x ? xs[p] : ys[p], kq = along_x ? xs[q] : ys[q];
      return up ? kp < kq : kp > kq;
    });
    // one piece per distinct position: vertices with equal x and y (which
    // differ in z) split the segment once, at the first of them
    hits.erase(std::unique(hits.begin(), hits.end(), [&](int p, int q) {
      return xs[p] == xs[q] && ys[p] == ys[q];
    }), hits.end());
    int prev = a;
    for (int v : hits) {
      out_seg.push_back((int) s + 1); out_a.push_back(prev + 1); out_b.push_back(v + 1);
      prev = v;
    }
    out_seg.push_back((int) s + 1); out_a.push_back(prev + 1); out_b.push_back(b + 1);
  }

  writable::integers seg(out_seg.begin(), out_seg.end());
  writable::integers va(out_a.begin(), out_a.end());
  writable::integers vb(out_b.begin(), out_b.end());
  return writable::list({"segment"_nm = seg, "vx0"_nm = va, "vx1"_nm = vb});
}
