// Compiled core of the DR-learner: fold assignment, pseudo-outcomes, clipping,
// score aggregation (plain / weighted / clustered) and fold diagnostics.
// Plain Rcpp, single-threaded, C++11, no use of R's RNG. All functions are
// deterministic and O(n).
#include <Rcpp.h>
#include <stdint.h>
#include <vector>
#include <cmath>
#include <algorithm>
using namespace Rcpp;

namespace {

inline uint64_t splitmix64(uint64_t &state) {
  uint64_t z = (state += 0x9E3779B97F4A7C15ULL);
  z = (z ^ (z >> 30)) * 0xBF58476D1CE4E5B9ULL;
  z = (z ^ (z >> 27)) * 0x94D049BB133111EBULL;
  return z ^ (z >> 31);
}

inline uint64_t rotl64(const uint64_t x, int k) {
  return (x << k) | (x >> (64 - k));
}

struct Xoshiro256ss {
  uint64_t s[4];
  explicit Xoshiro256ss(uint64_t seed) {
    uint64_t sm = seed;
    for (int i = 0; i < 4; ++i) s[i] = splitmix64(sm);
  }
  uint64_t next() {
    const uint64_t result = rotl64(s[1] * 5, 7) * 9;
    const uint64_t t = s[1] << 17;
    s[2] ^= s[0];
    s[3] ^= s[1];
    s[1] ^= s[2];
    s[0] ^= s[3];
    s[2] ^= t;
    s[3] = rotl64(s[3], 45);
    return result;
  }
  // Uniform integer in [0, range) by Lemire's multiply-shift method (32-bit).
  uint32_t bounded(uint32_t range) {
    uint32_t x = static_cast<uint32_t>(next() >> 32);
    uint64_t m = static_cast<uint64_t>(x) * static_cast<uint64_t>(range);
    uint32_t l = static_cast<uint32_t>(m);
    if (l < range) {
      const uint32_t t = (0u - range) % range;
      while (l < t) {
        x = static_cast<uint32_t>(next() >> 32);
        m = static_cast<uint64_t>(x) * static_cast<uint64_t>(range);
        l = static_cast<uint32_t>(m);
      }
    }
    return static_cast<uint32_t>(m >> 32);
  }
};

inline uint64_t seed_to_u64(double seed) {
  if (!std::isfinite(seed) || std::floor(seed) != seed ||
      std::fabs(seed) > 9007199254740992.0)
    Rcpp::stop("seed must be a single finite whole number with |seed| <= 2^53");
  return static_cast<uint64_t>(static_cast<int64_t>(seed));
}

// Number of clusters from dense 0-based codes; validates range.
int n_codes(const IntegerVector &codes, int n) {
  if (codes.size() != n) Rcpp::stop("cluster codes must have length n");
  int H = 0;
  for (int i = 0; i < n; ++i) {
    if (codes[i] == NA_INTEGER || codes[i] < 0)
      Rcpp::stop("cluster codes must be non-negative integers without NA");
    if (codes[i] + 1 > H) H = codes[i] + 1;
  }
  return H;
}

}  // namespace

// [[Rcpp::export(rng = false)]]
IntegerVector dr_cpp_folds(int n, int K, Nullable<IntegerVector> cluster_codes,
                           double seed) {
  if (n < 1) Rcpp::stop("n must be positive");
  if (K < 2) Rcpp::stop("K must be at least 2");
  const uint64_t s = seed_to_u64(seed);
  int units = n;
  IntegerVector cc;
  const bool clustered = cluster_codes.isNotNull();
  if (clustered) {
    cc = IntegerVector(cluster_codes.get());
    units = n_codes(cc, n);
  }
  if (K > units) Rcpp::stop("K exceeds the number of units");
  std::vector<int> perm(units);
  for (int i = 0; i < units; ++i) perm[i] = i;
  Xoshiro256ss rng(s);
  for (int i = units - 1; i > 0; --i) {
    const int j = static_cast<int>(rng.bounded(static_cast<uint32_t>(i + 1)));
    const int tmp = perm[i];
    perm[i] = perm[j];
    perm[j] = tmp;
  }
  std::vector<int> unit_fold(units);
  for (int p = 0; p < units; ++p) unit_fold[perm[p]] = p % K + 1;
  IntegerVector out(n);
  for (int i = 0; i < n; ++i) out[i] = clustered ? unit_fold[cc[i]] : unit_fold[i];
  return out;
}

// [[Rcpp::export(rng = false)]]
NumericVector dr_cpp_pseudo(NumericVector Y, NumericVector W, NumericVector e,
                            NumericVector mu0, NumericVector mu1) {
  // W arrives as double (logical/integer are coerced by Rcpp, NA preserved);
  // e may be a scalar (length 1) or length n. All validation happens here in
  // two O(n) passes: W first, then e, so error precedence is W before e.
  const R_xlen_t n = Y.size();
  const bool e_scalar = (e.size() == 1);
  if (W.size() != n || (e.size() != n && !e_scalar) || mu0.size() != n ||
      mu1.size() != n)
    Rcpp::stop("Y, W, e, mu0 and mu1 must have the same length");
  const double *pY = REAL(Y), *pW = REAL(W), *pe = REAL(e);
  const double *p0 = REAL(mu0), *p1 = REAL(mu1);
  for (R_xlen_t i = 0; i < n; ++i) {
    const double w = pW[i];
    if (!std::isnan(w) && w != 0.0 && w != 1.0) Rcpp::stop("W must be 0 or 1");
  }
  for (R_xlen_t i = 0; i < (e_scalar ? 1 : n); ++i) {
    const double ei = pe[i];
    if (std::isfinite(ei) && !(ei > 0.0 && ei < 1.0))
      Rcpp::stop("e must lie strictly inside (0, 1)");
  }
  NumericVector phi(n);
  double *out = REAL(phi);
  for (R_xlen_t i = 0; i < n; ++i) {
    const double w = pW[i];
    if (std::isnan(w)) {
      out[i] = NA_REAL;
      continue;
    }
    const double ei = e_scalar ? pe[0] : pe[i];
    const double y = pY[i], m0 = p0[i], m1 = p1[i];
    // phi = mu1 - mu0 + W (Y - mu1) / e - (1 - W) (Y - mu0) / (1 - e)
    if (w == 1.0) {
      out[i] = m1 - m0 + (y - m1) / ei;
    } else {
      out[i] = m1 - m0 - (y - m0) / (1.0 - ei);
    }
  }
  return phi;
}

// [[Rcpp::export(rng = false)]]
List dr_cpp_clip(NumericVector e, double lo, double hi) {
  const R_xlen_t n = e.size();
  NumericVector out(n);
  int n_lo = 0, n_hi = 0;
  for (R_xlen_t i = 0; i < n; ++i) {
    const double v = e[i];
    if (std::isnan(v)) {
      out[i] = v;
    } else if (v < lo) {
      out[i] = lo;
      ++n_lo;
    } else if (v > hi) {
      out[i] = hi;
      ++n_hi;
    } else {
      out[i] = v;
    }
  }
  return List::create(_["e"] = out, _["n_lo"] = n_lo, _["n_hi"] = n_hi);
}

// [[Rcpp::export(rng = false)]]
List dr_cpp_ate(NumericVector phi, Nullable<NumericVector> weights,
                Nullable<IntegerVector> cluster_codes) {
  const int n = static_cast<int>(phi.size());
  if (n < 1) Rcpp::stop("scores must have positive length");
  NumericVector w;
  const bool weighted = weights.isNotNull();
  if (weighted) {
    w = NumericVector(weights.get());
    if (w.size() != n) Rcpp::stop("weights must have the same length as scores");
  }
  int H = n;
  IntegerVector cc;
  const bool clustered = cluster_codes.isNotNull();
  if (clustered) {
    cc = IntegerVector(cluster_codes.get());
    H = n_codes(cc, n);
  }
  long double sw = 0.0L, swp = 0.0L;
  for (int i = 0; i < n; ++i) {
    const long double wi = weighted ? static_cast<long double>(w[i]) : 1.0L;
    sw += wi;
    swp += wi * static_cast<long double>(phi[i]);
  }
  if (!(sw > 0.0L)) Rcpp::stop("sum of weights must be positive");
  const long double tau = swp / sw;
  double se = NA_REAL;
  if (H >= 2) {
    std::vector<long double> s(H, 0.0L);
    for (int i = 0; i < n; ++i) {
      const long double wi = weighted ? static_cast<long double>(w[i]) : 1.0L;
      const long double vt = static_cast<long double>(n) * wi / sw;
      const long double r = static_cast<long double>(phi[i]) - tau;
      s[clustered ? cc[i] : i] += vt * r;
    }
    long double ss = 0.0L;
    for (int h = 0; h < H; ++h) ss += s[h] * s[h];
    const long double nn = static_cast<long double>(n);
    const long double var =
        ss / (nn * nn) * static_cast<long double>(H) / static_cast<long double>(H - 1);
    se = std::sqrt(static_cast<double>(var));
  }
  return List::create(_["estimate"] = static_cast<double>(tau), _["se"] = se,
                      _["n"] = n, _["n_clusters"] = H,
                      _["sum_w"] = static_cast<double>(sw));
}

// [[Rcpp::export(rng = false)]]
List dr_cpp_check_folds(IntegerVector folds, int K, IntegerVector W,
                        Nullable<IntegerVector> cluster_codes) {
  const int n = static_cast<int>(folds.size());
  if (W.size() != n) Rcpp::stop("folds and W must have the same length");
  IntegerMatrix counts(K, 2);
  IntegerVector sizes(K);
  for (int i = 0; i < n; ++i) {
    const int f = folds[i];
    if (f == NA_INTEGER || f < 1 || f > K) Rcpp::stop("folds must be in 1..K");
    if (W[i] != 0 && W[i] != 1) Rcpp::stop("W must be 0 or 1");
    counts(f - 1, W[i]) += 1;
    sizes[f - 1] += 1;
  }
  int n_split = 0;
  if (cluster_codes.isNotNull()) {
    IntegerVector cc(cluster_codes.get());
    const int H = n_codes(cc, n);
    std::vector<int> first(H, 0);  // 0 = unseen, else fold id
    std::vector<char> split(H, 0);
    for (int i = 0; i < n; ++i) {
      const int h = cc[i];
      if (first[h] == 0) first[h] = folds[i];
      else if (first[h] != folds[i]) split[h] = 1;
    }
    for (int h = 0; h < H; ++h) n_split += split[h];
  }
  return List::create(_["counts"] = counts, _["sizes"] = sizes,
                      _["n_split_clusters"] = n_split);
}

// First-appearance dense 0-based codes for an integer vector (the same result as
// match(x, unique(x)) - 1L) via a direct-address table. Returns NULL when x has
// NA or its range is too wide for a table (caller falls back to match()).
// [[Rcpp::export(rng = false)]]
SEXP dr_cpp_dense_codes(IntegerVector x) {
  const R_xlen_t n = x.size();
  if (n == 0) return R_NilValue;
  int lo = x[0], hi = x[0];
  for (R_xlen_t i = 0; i < n; ++i) {
    const int v = x[i];
    if (v == NA_INTEGER) return R_NilValue;
    if (v < lo) lo = v;
    if (v > hi) hi = v;
  }
  const double width = static_cast<double>(hi) - static_cast<double>(lo) + 1.0;
  if (width > 4.0 * static_cast<double>(n) + 1024.0) return R_NilValue;
  std::vector<int> table(static_cast<size_t>(width), -1);
  IntegerVector out(n);
  int next = 0;
  for (R_xlen_t i = 0; i < n; ++i) {
    int &slot = table[static_cast<size_t>(static_cast<double>(x[i]) - lo)];
    if (slot < 0) slot = next++;
    out[i] = slot;
  }
  return out;
}

// ---------------------------------------------------------------------------
// Post-estimation core: group means, local polynomial smoothing, RATE.
// ---------------------------------------------------------------------------

namespace {

// Weights as a plain vector (all ones when NULL); validates length and sign.
std::vector<double> post_weights(const Nullable<NumericVector> &weights, int n) {
  std::vector<double> w(n, 1.0);
  if (weights.isNotNull()) {
    NumericVector wv(weights.get());
    if (wv.size() != n) Rcpp::stop("weights must have the same length as the data");
    for (int i = 0; i < n; ++i) {
      if (!std::isfinite(wv[i]) || wv[i] < 0.0) Rcpp::stop("weights must be finite and non-negative");
      w[i] = wv[i];
    }
  }
  return w;
}

// Cluster code of each row (each row its own cluster when NULL) and their number.
std::vector<int> post_clusters(const Nullable<IntegerVector> &cluster_codes, int n, int &H) {
  std::vector<int> cl(n);
  if (cluster_codes.isNotNull()) {
    IntegerVector cc(cluster_codes.get());
    H = n_codes(cc, n);
    for (int i = 0; i < n; ++i) cl[i] = cc[i];
  } else {
    H = n;
    for (int i = 0; i < n; ++i) cl[i] = i;
  }
  return cl;
}

inline double epan(double u) {
  const double a = 1.0 - u * u;
  return a > 0.0 ? 0.75 * a : 0.0;
}

// Local polynomial of degree 1 or 2 at x0 over the sorted sample `xs`
// (ascending), with bandwidth h and kernel*weight Kw. Returns false when the
// design is singular. Fills the fit, the smoother weights l_i, the residuals
// and the leverages of the window rows [lo, hi).
struct LocPoly {
  double est, inv00;
  int lo, hi;
  std::vector<double> l, r, lev;
};

bool locpoly_at(const std::vector<double> &xs, const std::vector<double> &ps,
                const std::vector<double> &ws, double x0, double h, int degree,
                bool residuals, LocPoly &out) {
  const int n = static_cast<int>(xs.size());
  // window: x0 - h < x < x0 + h
  int lo = static_cast<int>(std::upper_bound(xs.begin(), xs.end(), x0 - h) - xs.begin());
  int hi = static_cast<int>(std::lower_bound(xs.begin(), xs.end(), x0 + h) - xs.begin());
  if (lo < 0) lo = 0;
  if (hi > n) hi = n;
  out.lo = lo; out.hi = hi;
  const int m = hi - lo;
  if (m < degree + 1) return false;
  long double s[5] = {0, 0, 0, 0, 0}, t[3] = {0, 0, 0};
  int distinct = 0;
  double prev = 0.0;
  for (int a = 0; a < m; ++a) {
    const int i = lo + a;
    const double u = (xs[i] - x0) / h;
    const double K = ws[i] * epan(u);
    if (K > 0.0) {
      if (distinct == 0 || xs[i] != prev) ++distinct;
      prev = xs[i];
    }
    long double up = 1.0L;
    const int top = 2 * degree;
    for (int q = 0; q <= top; ++q) {
      s[q] += K * up;
      if (q <= degree) t[q] += K * up * ps[i];
      up *= u;
    }
  }
  if (distinct < degree + 1) return false;
  // inverse of the (degree+1) x (degree+1) moment matrix
  double inv[3][3];
  if (degree == 1) {
    const long double det = s[0] * s[2] - s[1] * s[1];
    if (!(std::fabs(static_cast<double>(det)) > 1e-300)) return false;
    inv[0][0] = static_cast<double>(s[2] / det); inv[0][1] = static_cast<double>(-s[1] / det);
    inv[1][0] = inv[0][1]; inv[1][1] = static_cast<double>(s[0] / det);
  } else {
    const long double a00 = s[0], a01 = s[1], a02 = s[2], a11 = s[2], a12 = s[3], a22 = s[4];
    const long double c00 = a11 * a22 - a12 * a12, c01 = a02 * a12 - a01 * a22,
                      c02 = a01 * a12 - a02 * a11;
    const long double det = a00 * c00 + a01 * c01 + a02 * c02;
    if (!(std::fabs(static_cast<double>(det)) > 1e-300)) return false;
    inv[0][0] = static_cast<double>(c00 / det);
    inv[0][1] = inv[1][0] = static_cast<double>(c01 / det);
    inv[0][2] = inv[2][0] = static_cast<double>(c02 / det);
    inv[1][1] = static_cast<double>((a00 * a22 - a02 * a02) / det);
    inv[1][2] = inv[2][1] = static_cast<double>((a02 * a01 - a00 * a12) / det);
    inv[2][2] = static_cast<double>((a00 * a11 - a01 * a01) / det);
  }
  const int q1 = degree + 1;
  double beta[3] = {0, 0, 0};
  for (int a = 0; a < q1; ++a)
    for (int b = 0; b < q1; ++b) beta[a] += inv[a][b] * static_cast<double>(t[b]);
  out.est = beta[0];
  out.inv00 = inv[0][0];
  if (residuals) {
    std::vector<double> uv(m), Kv(m);
    for (int a = 0; a < m; ++a) {
      uv[a] = (xs[lo + a] - x0) / h;
      Kv[a] = ws[lo + a] * epan(uv[a]);
    }
    out.l.assign(m, 0.0); out.r.assign(m, 0.0); out.lev.assign(m, 0.0);
    for (int a = 0; a < m; ++a) {
      const double u = uv[a], K = Kv[a];
      const double z[3] = {1.0, u, u * u};
      double l = 0.0, lev = 0.0, fit = 0.0;
      for (int p = 0; p < q1; ++p) {
        double iz = 0.0;
        for (int b = 0; b < q1; ++b) iz += inv[p][b] * z[b];
        if (p == 0) l = iz * K;
        lev += z[p] * iz;
        fit += z[p] * beta[p];
      }
      out.l[a] = l; out.lev[a] = K * lev; out.r[a] = ps[lo + a] - fit;
    }
  }
  return true;
}

}  // namespace

// Weighted means by group with the linearised (cluster-robust) standard error
//   se^2 = H_g / (H_g - 1) * sum_h (sum_{i in h, g} w_i (x_i - theta_g))^2 / (sum_g w)^2.
// `group_codes` are 0-based dense codes (NA or negative = row excluded).
// [[Rcpp::export(rng = false)]]
List dr_cpp_group_means(NumericVector phi, Nullable<NumericVector> weights,
                        IntegerVector group_codes,
                        Nullable<IntegerVector> cluster_codes, bool want_if) {
  const int n = static_cast<int>(phi.size());
  if (group_codes.size() != n) Rcpp::stop("group codes must have the same length as the scores");
  const std::vector<double> w = post_weights(weights, n);
  int H = 0;
  const std::vector<int> cl = post_clusters(cluster_codes, n, H);
  int G = 0;
  for (int i = 0; i < n; ++i) {
    if (group_codes[i] != NA_INTEGER && group_codes[i] + 1 > G) G = group_codes[i] + 1;
  }
  std::vector<std::vector<int> > rows(G);
  for (int i = 0; i < n; ++i) {
    if (group_codes[i] != NA_INTEGER && group_codes[i] >= 0) rows[group_codes[i]].push_back(i);
  }
  NumericVector est(G, NA_REAL), se(G, NA_REAL), sumw(G, 0.0);
  IntegerVector cnt(G, 0), ncl(G, 0);
  NumericMatrix infl;
  if (want_if) infl = NumericMatrix(H, G);
  std::vector<long double> acc(H, 0.0L);
  std::vector<char> seen(H, 0);
  std::vector<int> touched;
  for (int g = 0; g < G; ++g) {
    const std::vector<int> &r = rows[g];
    cnt[g] = static_cast<int>(r.size());
    long double sw = 0.0L, swp = 0.0L;
    for (size_t a = 0; a < r.size(); ++a) {
      sw += w[r[a]];
      swp += static_cast<long double>(w[r[a]]) * phi[r[a]];
    }
    sumw[g] = static_cast<double>(sw);
    if (!(sw > 0.0L)) continue;
    const long double theta = swp / sw;
    est[g] = static_cast<double>(theta);
    touched.clear();
    for (size_t a = 0; a < r.size(); ++a) {
      const int i = r[a];
      const int h = cl[i];
      if (!seen[h]) { seen[h] = 1; touched.push_back(h); acc[h] = 0.0L; }
      acc[h] += static_cast<long double>(w[i]) * (static_cast<long double>(phi[i]) - theta);
    }
    const int Hg = static_cast<int>(touched.size());
    ncl[g] = Hg;
    long double ss = 0.0L;
    for (size_t a = 0; a < touched.size(); ++a) {
      const int h = touched[a];
      ss += acc[h] * acc[h];
      if (want_if) infl(h, g) = static_cast<double>(acc[h] / sw);
      seen[h] = 0;
    }
    if (Hg >= 2) {
      const long double var = ss / (sw * sw) * static_cast<long double>(Hg) /
                              static_cast<long double>(Hg - 1);
      se[g] = std::sqrt(static_cast<double>(var));
    }
  }
  List out = List::create(_["estimate"] = est, _["se"] = se, _["n"] = cnt,
                          _["n_clusters"] = ncl, _["sum_w"] = sumw);
  if (want_if) out["influence"] = infl;
  return out;
}

// Local quadratic regression (Epanechnikov kernel, bandwidth h) at each grid
// point, with the cluster-robust HC3-type standard error
//   se^2 = H_x/(H_x - 1) * sum_h (sum_{i in h} l_i r_i / sqrt(1 - lev_i))^2.
// Optionally the cluster-by-grid influence matrix and the local-linear fit
// and hat diagonal at the data points.
// [[Rcpp::export(rng = false)]]
List dr_cpp_locpoly(NumericVector x, NumericVector phi, Nullable<NumericVector> weights,
                    Nullable<IntegerVector> cluster_codes, NumericVector grid, double h,
                    bool want_if, bool want_ll) {
  const int n = static_cast<int>(x.size());
  if (phi.size() != n) Rcpp::stop("x and phi must have the same length");
  if (!(h > 0.0) || !std::isfinite(h)) Rcpp::stop("bandwidth must be positive and finite");
  const std::vector<double> w = post_weights(weights, n);
  int H = 0;
  const std::vector<int> cl = post_clusters(cluster_codes, n, H);
  std::vector<int> ord(n);
  for (int i = 0; i < n; ++i) {
    if (!std::isfinite(x[i]) || !std::isfinite(phi[i])) Rcpp::stop("x and phi must be finite");
    ord[i] = i;
  }
  std::sort(ord.begin(), ord.end(), [&](int a, int b) {
    return x[a] < x[b] || (x[a] == x[b] && a < b);
  });
  std::vector<double> xs(n), ps(n), ws(n);
  std::vector<int> cs(n);
  for (int a = 0; a < n; ++a) {
    xs[a] = x[ord[a]]; ps[a] = phi[ord[a]]; ws[a] = w[ord[a]]; cs[a] = cl[ord[a]];
  }
  const int ng = static_cast<int>(grid.size());
  NumericVector est(ng, NA_REAL), se(ng, NA_REAL);
  IntegerVector nrow(ng, 0), ndist(ng, 0), ncl(ng, 0);
  NumericMatrix infl;
  if (want_if) infl = NumericMatrix(H, ng);
  std::vector<long double> acc(H, 0.0L);
  std::vector<char> seen(H, 0);
  std::vector<int> touched;
  LocPoly lp;
  for (int g = 0; g < ng; ++g) {
    if (!locpoly_at(xs, ps, ws, grid[g], h, 2, true, lp)) continue;
    est[g] = lp.est;
    const int m = lp.hi - lp.lo;
    touched.clear();
    int cntK = 0, dist = 0;
    double prev = 0.0;
    for (int a = 0; a < m; ++a) {
      const int i = lp.lo + a;
      const double K = ws[i] * epan((xs[i] - grid[g]) / h);
      if (!(K > 0.0)) continue;
      ++cntK;
      if (dist == 0 || xs[i] != prev) ++dist;
      prev = xs[i];
      double d = 1.0 - lp.lev[a];
      if (d < 1e-10) d = 1e-10;
      const int hh = cs[i];
      if (!seen[hh]) { seen[hh] = 1; touched.push_back(hh); acc[hh] = 0.0L; }
      acc[hh] += static_cast<long double>(lp.l[a]) * lp.r[a] / std::sqrt(d);
    }
    nrow[g] = cntK; ndist[g] = dist;
    const int Hx = static_cast<int>(touched.size());
    ncl[g] = Hx;
    long double ss = 0.0L;
    for (size_t a = 0; a < touched.size(); ++a) {
      const int hh = touched[a];
      ss += acc[hh] * acc[hh];
      if (want_if) infl(hh, g) = static_cast<double>(acc[hh]);
      seen[hh] = 0;
    }
    if (Hx >= 2) {
      se[g] = std::sqrt(static_cast<double>(ss * static_cast<long double>(Hx) /
                                           static_cast<long double>(Hx - 1)));
    }
  }
  List out = List::create(_["estimate"] = est, _["se"] = se, _["n"] = nrow,
                          _["n_distinct"] = ndist, _["n_clusters"] = ncl);
  if (want_if) out["influence"] = infl;
  if (want_ll) {
    NumericVector fit(n, NA_REAL), hat(n, NA_REAL);
    for (int i = 0; i < n; ++i) {
      if (locpoly_at(xs, ps, ws, x[i], h, 1, true, lp)) {
        // the row with the own x value: locate it in the window by index
        int a_own = -1;
        for (int a = 0; a < lp.hi - lp.lo; ++a) {
          if (ord[lp.lo + a] == i) { a_own = a; break; }
        }
        fit[i] = lp.est;
        if (a_own >= 0) hat[i] = lp.l[a_own];
      }
    }
    out["ll_fit"] = fit; out["ll_hat"] = hat;
  }
  return out;
}

// Weighted leave-one-out cross-validation contributions of the local-linear
// fit (Epanechnikov kernel) at every data point for each candidate bandwidth:
// w_i * ((phi_i - m_i) / (1 - S_ii))^2, NA where the local design is singular.
// [[Rcpp::export(rng = false)]]
NumericMatrix dr_cpp_loclin_cv(NumericVector x, NumericVector phi,
                               Nullable<NumericVector> weights, NumericVector hgrid) {
  const int n = static_cast<int>(x.size());
  if (phi.size() != n) Rcpp::stop("x and phi must have the same length");
  const std::vector<double> w = post_weights(weights, n);
  std::vector<int> ord(n);
  for (int i = 0; i < n; ++i) {
    if (!std::isfinite(x[i]) || !std::isfinite(phi[i])) Rcpp::stop("x and phi must be finite");
    ord[i] = i;
  }
  std::sort(ord.begin(), ord.end(), [&](int a, int b) {
    return x[a] < x[b] || (x[a] == x[b] && a < b);
  });
  std::vector<double> xs(n), ps(n), ws(n);
  for (int a = 0; a < n; ++a) { xs[a] = x[ord[a]]; ps[a] = phi[ord[a]]; ws[a] = w[ord[a]]; }
  const int nh = static_cast<int>(hgrid.size());
  NumericMatrix out(n, nh);
  std::fill(out.begin(), out.end(), NA_REAL);
  LocPoly lp;
  for (int k = 0; k < nh; ++k) {
    const double h = hgrid[k];
    if (!(h > 0.0) || !std::isfinite(h)) Rcpp::stop("bandwidths must be positive and finite");
    for (int a = 0; a < n; ++a) {
      if (!locpoly_at(xs, ps, ws, xs[a], h, 1, false, lp)) continue;
      // hat diagonal: own kernel weight (u = 0) times the (1,1) element of the inverse
      const double d = 1.0 - 0.75 * ws[a] * lp.inv00;
      if (!(d > 1e-10)) continue;
      const double r = ps[a] - lp.est;
      out(ord[a], k) = ws[a] * (r / d) * (r / d);
    }
  }
  return out;
}

// RATE (AUTOC: target 0, QINI: target 1) of the scores `phi` ranked by
// `priority` (descending; ties are averaged within the tied block as grf does),
// its linear-form coefficients and the cluster-robust standard error
// conditional on the ranking.
// [[Rcpp::export(rng = false)]]
List dr_cpp_rate(NumericVector phi, NumericVector priority, Nullable<NumericVector> weights,
                 Nullable<IntegerVector> cluster_codes, int target) {
  const int n = static_cast<int>(phi.size());
  if (priority.size() != n) Rcpp::stop("phi and priority must have the same length");
  if (target != 0 && target != 1) Rcpp::stop("target must be 0 (AUTOC) or 1 (QINI)");
  const std::vector<double> w = post_weights(weights, n);
  int H = 0;
  const std::vector<int> cl = post_clusters(cluster_codes, n, H);
  std::vector<int> ord(n);
  for (int i = 0; i < n; ++i) {
    if (!std::isfinite(phi[i]) || !std::isfinite(priority[i]))
      Rcpp::stop("phi and priority must be finite");
    ord[i] = i;
  }
  std::stable_sort(ord.begin(), ord.end(), [&](int a, int b) { return priority[a] > priority[b]; });
  // tie blocks and block-averaged scores (weighted averages as in grf)
  std::vector<double> ps(n), ws(n);
  std::vector<int> blk(n);
  int nb = 0;
  for (int a = 0; a < n; ++a) {
    if (a > 0 && priority[ord[a]] != priority[ord[a - 1]]) ++nb;
    blk[a] = nb;
    ws[a] = w[ord[a]];
  }
  ++nb;
  std::vector<long double> bsw(nb, 0.0L), bsp(nb, 0.0L);
  for (int a = 0; a < n; ++a) {
    bsw[blk[a]] += ws[a];
    bsp[blk[a]] += static_cast<long double>(ws[a]) * phi[ord[a]];
  }
  for (int a = 0; a < n; ++a) {
    ps[a] = bsw[blk[a]] > 0.0L ? static_cast<double>(bsp[blk[a]] / bsw[blk[a]]) : phi[ord[a]];
  }
  std::vector<long double> C(n);
  long double cum = 0.0L, cumwp = 0.0L;
  for (int a = 0; a < n; ++a) { cum += ws[a]; C[a] = cum; }
  const long double W = cum;
  if (!(W > 0.0L)) Rcpp::stop("sum of weights must be positive");
  long double ate = 0.0L;
  for (int a = 0; a < n; ++a) ate += static_cast<long double>(ws[a]) * ps[a];
  ate /= W;
  long double rate = 0.0L;
  std::vector<long double> g(n);
  for (int a = 0; a < n; ++a) {
    cumwp += static_cast<long double>(ws[a]) * ps[a];
    const long double toc = (C[a] > 0.0L ? cumwp / C[a] : 0.0L) - ate;
    g[a] = target == 0 ? 1.0L : C[a] / W;
    rate += static_cast<long double>(ws[a]) * g[a] * toc;
  }
  rate /= W;
  // linear form: RATE = sum_j w_j c_j phi_j with c_j = sum_{i>=j} w_i g_i / (W C_i) - G / W
  long double G = 0.0L;
  for (int a = 0; a < n; ++a) G += ws[a] * g[a];
  G /= W;
  std::vector<long double> c(n);
  long double tail = 0.0L;
  for (int a = n - 1; a >= 0; --a) {
    if (C[a] > 0.0L) tail += ws[a] * g[a] / (W * C[a]);
    c[a] = tail - G / W;
  }
  // average c over tied blocks (weighted by w) so the form is invariant to the tie order
  std::vector<long double> bsc(nb, 0.0L);
  for (int a = 0; a < n; ++a) bsc[blk[a]] += ws[a] * c[a];
  std::vector<long double> cb(n);
  for (int a = 0; a < n; ++a)
    cb[a] = bsw[blk[a]] > 0.0L ? bsc[blk[a]] / bsw[blk[a]] : c[a];
  // cluster sums of w_i c_i (phi_i - mean_w(phi))
  std::vector<long double> acc(H, 0.0L);
  long double pbar = 0.0L;
  for (int i = 0; i < n; ++i) pbar += static_cast<long double>(w[i]) * phi[i];
  pbar /= W;
  // c is expressed in sorted positions; map back to rows
  std::vector<long double> crow(n);
  for (int a = 0; a < n; ++a) crow[ord[a]] = cb[a];
  for (int i = 0; i < n; ++i)
    acc[cl[i]] += static_cast<long double>(w[i]) * crow[i] * (static_cast<long double>(phi[i]) - pbar);
  long double ss = 0.0L;
  int Hn = 0;
  std::vector<char> present(H, 0);
  for (int i = 0; i < n; ++i) present[cl[i]] = 1;
  for (int h = 0; h < H; ++h) { if (present[h]) { ++Hn; ss += acc[h] * acc[h]; } }
  double se = NA_REAL;
  if (Hn >= 2) se = std::sqrt(static_cast<double>(ss * static_cast<long double>(Hn) /
                                                   static_cast<long double>(Hn - 1)));
  return List::create(_["estimate"] = static_cast<double>(rate), _["se"] = se,
                      _["n"] = n, _["n_clusters"] = Hn);
}
