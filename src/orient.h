// Exact orientation sign for 2D points, shared by locate.cpp and
// split.cpp. A floating point determinant with an error bound (Shewchuk
// 1997, orient2d stage A), and when that cannot decide, the determinant
// expanded into six products of input coordinates, each split exactly into
// two doubles with fma(), summed exactly as a nonoverlapping expansion
// (two-sum), whose largest component has the sign of the sum.

#ifndef WKPOOL_ORIENT_H
#define WKPOOL_ORIENT_H

#include <cmath>
#include <limits>
#include <vector>

namespace wkpool_orient {

inline void two_sum(double a, double b, double& s, double& e) {
  s = a + b;
  double bv = s - a;
  double av = s - bv;
  e = (a - av) + (b - bv);
}

// add one double to a nonoverlapping expansion (increasing magnitude,
// zeros dropped)
inline void grow_expansion(std::vector<double>& e, double b) {
  std::vector<double> out;
  out.reserve(e.size() + 1);
  double q = b;
  for (double ei : e) {
    double s, h;
    two_sum(q, ei, s, h);
    if (h != 0.0) out.push_back(h);
    q = s;
  }
  if (q != 0.0) out.push_back(q);
  e.swap(out);
}

inline int orient_exact(double ax, double ay, double bx, double by, double cx, double cy) {
  // ax*by - ax*cy + bx*cy - bx*ay + cx*ay - cx*by
  const double f[6][2] = {{ax, by}, {-ax, cy}, {bx, cy}, {-bx, ay}, {cx, ay}, {-cx, by}};
  std::vector<double> e;
  e.reserve(12);
  for (int i = 0; i < 6; i++) {
    double p = f[i][0] * f[i][1];
    double r = std::fma(f[i][0], f[i][1], -p);
    grow_expansion(e, r);
    grow_expansion(e, p);
  }
  if (e.empty()) return 0;
  double top = e.back();
  return (top > 0) - (top < 0);
}

// sign of the area of a, b, c: 1 counter-clockwise, -1 clockwise, 0
// collinear
inline int orient_sign(double ax, double ay, double bx, double by, double cx, double cy) {
  const double detleft = (ax - cx) * (by - cy);
  const double detright = (ay - cy) * (bx - cx);
  const double det = detleft - detright;
  const double eps = std::numeric_limits<double>::epsilon() / 2;
  const double errbound = (3.0 + 16.0 * eps) * eps;
  double detsum;
  if (detleft > 0) {
    if (detright <= 0) return (det > 0) - (det < 0);
    detsum = detleft + detright;
  } else if (detleft < 0) {
    if (detright >= 0) return (det > 0) - (det < 0);
    detsum = -detleft - detright;
  } else {
    return (det > 0) - (det < 0);
  }
  if (det >= errbound * detsum || -det >= errbound * detsum) {
    return (det > 0) - (det < 0);
  }
  return orient_exact(ax, ay, bx, by, cx, cy);
}

}  // namespace wkpool_orient

#endif
