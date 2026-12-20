// Compiled core of the DR-learner: fold assignment, pseudo-outcomes, clipping,
// score aggregation (plain / weighted / clustered) and fold diagnostics.
// Plain Rcpp, single-threaded, C++11, no use of R's RNG. All functions are
// deterministic and O(n).
#include <Rcpp.h>
#include <stdint.h>
#include <vector>
#include <cmath>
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
