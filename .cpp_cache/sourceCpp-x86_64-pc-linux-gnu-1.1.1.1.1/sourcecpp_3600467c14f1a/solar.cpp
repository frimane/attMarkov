// Hot loops of the forecasting experiment. Everything is stateless and single-threaded:
// parallelism lives at job level in R, so there is no oversubscription.
// Bins are 1-based integers (as in R) at the interface and 0-based inside.

#include <Rcpp.h>
#include <algorithm>
#include <cmath>
#include <cstdint>
#include <unordered_map>
#include <vector>
using namespace Rcpp;

// ---- sky regimes -------------------------------------------------------------------

// mean, sd and mean absolute one-step change of the L minutes ending at row i (0-based)
static void window_feats(const double* kc, int i, int L, double* f) {
  long double s = 0;
  for (int t = i - L + 1; t <= i; ++t) s += kc[t];
  double mu = (double)(s / L);
  long double ss = 0, ab = 0;
  for (int t = i - L + 1; t <= i; ++t) ss += (long double)(kc[t] - mu) * (kc[t] - mu);
  for (int t = i - L + 2; t <= i; ++t) ab += std::fabs(kc[t] - kc[t - 1]);
  f[0] = mu;
  f[1] = std::sqrt((double)(ss / std::max(1, L - 1)));
  f[2] = (double)(ab / (L - 1));
}

// [[Rcpp::export]]
NumericMatrix regime_feats(NumericVector kc, IntegerVector idx, int L) {
  int n = idx.size();
  NumericMatrix F(n, 3);
  double f[3];
  for (int r = 0; r < n; ++r) {
    window_feats(kc.begin(), idx[r] - 1, L, f);
    for (int c = 0; c < 3; ++c) F(r, c) = f[c];
  }
  return F;
}

// nearest standardised centre (first one wins ties, as max.col(-d2, "first"))
// [[Rcpp::export]]
IntegerVector regime_assign(NumericVector kc, IntegerVector idx, int L, NumericVector centre,
                            NumericVector spread, NumericMatrix centres) {
  int n = idx.size(), R = centres.nrow();
  IntegerVector out(n);
  double f[3];
  for (int r = 0; r < n; ++r) {
    window_feats(kc.begin(), idx[r] - 1, L, f);
    double best = INFINITY;
    int arg = 0;
    for (int g = 0; g < R; ++g) {
      double d2 = 0;
      for (int c = 0; c < 3; ++c) {
        double z = (f[c] - centre[c]) / spread[c] - centres(g, c);
        d2 += z * z;
      }
      if (d2 < best) { best = d2; arg = g; }
    }
    out[r] = arg + 1;
  }
  return out;
}

// ---- shared helpers ----------------------------------------------------------------

// Closed-form CRPS of a discrete forecast with sorted atoms a: sum_j p_j |a_j - y| minus
// half of E|X - X'|, which for sorted atoms is 2 sum_i p_i a_i (2 F_i - p_i - 1) with F the cdf.
static inline double pair_term(const double* P, const double* a, int K) {
  double F = 0, s = 0;
  for (int i = 0; i < K; ++i) { F += P[i]; s += P[i] * a[i] * (2 * F - P[i] - 1); }
  return 2 * s;
}
static inline double crps_one(const double* P, const double* a, int K, double y, double pair) {
  double t = 0;
  for (int j = 0; j < K; ++j) t += P[j] * std::fabs(a[j] - y);
  return t - 0.5 * pair;
}
static void check_sorted(const double* a, int K) {
  for (int j = 1; j < K; ++j)
    if (a[j] < a[j - 1]) stop("bin atoms must be sorted increasingly");
}
// code of m consecutive bins, oldest bin has weight 1 (same convention as R's ctx_code).
// Exact in double for the Markov orders used here (K^m < 2^53 is checked in R).
static inline double ctx_code(const int* c, int m, int K) {
  double code = 0, w = 1;
  for (int i = 0; i < m; ++i) { code += (c[i] - 1) * w; w *= K; }
  return code;
}
// exact 64-bit code of m consecutive bins (oldest bin has weight 1)
static inline uint64_t ctx_code64(const int* c, int m, int K) {
  uint64_t code = 0, w = 1;
  for (int i = 0; i < m; ++i) { code += (uint64_t)(c[i] - 1) * w; w *= (uint64_t)K; }
  return code;
}
static void check_code64(int m, int K) {
  if (m * std::log2((double)K) > 63.0) stop("K^m exceeds 2^63; reduce K or the window length m");
}

// Group the rows of a context matrix (rows = windows, columns = bins, oldest first) by exact
// equality. Group ids are 1-based and numbered in order of first appearance, exactly as
// match(code, code[!duplicated(code)]) with an exact code.
// [[Rcpp::export]]
IntegerVector ctx_group(IntegerMatrix ctx, int K) {
  int n = ctx.nrow(), m = ctx.ncol();
  check_code64(m, K);
  IntegerVector g(n);
  std::unordered_map<uint64_t, int> seen;
  seen.reserve((size_t)n);
  std::vector<int> c(m);
  int next = 0;
  for (int r = 0; r < n; ++r) {
    for (int t = 0; t < m; ++t) c[t] = ctx(r, t);
    uint64_t code = ctx_code64(c.data(), m, K);
    auto it = seen.find(code);
    if (it == seen.end()) { seen.emplace(code, ++next); g[r] = next; }
    else g[r] = it->second;
  }
  return g;
}

// ---- Markov chains stored sparsely: observed contexts only --------------------------
// A context never seen in training backs off to the next lower order stored in `backoff`
// (orders m-1, ..., 1); if no level knows it, the row is uniform.

struct MarkovLevel {
  int m;
  NumericVector code;
  IntegerVector ptr, bin, cnt;
  explicit MarkovLevel(List L) {
    m = as<int>(L["m"]);
    code = L["code"]; ptr = L["ptr"]; bin = L["bin"]; cnt = L["cnt"];
  }
};

struct MarkovTab {
  int K, m;
  double a;
  std::vector<MarkovLevel> lv;
  MarkovTab(List mod, int K_) : K(K_) {
    m = as<int>(mod["m"]);
    a = as<double>(mod["a"]);
    lv.emplace_back(mod);
    if (mod.containsElementNamed("backoff")) {
      List b = mod["backoff"];
      for (int i = 0; i < b.size(); ++i) lv.emplace_back(as<List>(b[i]));
    }
  }
  // ctx points to the last m bins, oldest first
  void row(const int* ctx, double a_, double* P) const {
    for (const MarkovLevel& L : lv) {
      double c = ctx_code(ctx + (m - L.m), L.m, K);
      const double* e = L.code.end();
      const double* it = std::lower_bound(L.code.begin(), e, c);
      if (it == e || *it != c) continue;
      int r = (int)(it - L.code.begin());
      double n = 0;
      for (int z = L.ptr[r]; z < L.ptr[r + 1]; ++z) n += L.cnt[z];
      double den = n + K * a_;
      for (int j = 0; j < K; ++j) P[j] = a_ / den;
      for (int z = L.ptr[r]; z < L.ptr[r + 1]; ++z) P[L.bin[z] - 1] = (L.cnt[z] + a_) / den;
      return;
    }
    for (int j = 0; j < K; ++j) P[j] = 1.0 / K;
  }
};

// mean validation CRPS of one Markov model (with its backoff levels) for every smoothing value;
// qctx holds the last m bins of each validation window (oldest first)
// [[Rcpp::export]]
NumericVector markov_val(List mod, IntegerMatrix qctx, NumericVector y, NumericVector atoms,
                         NumericVector a) {
  int K = atoms.size();
  check_sorted(atoms.begin(), K);
  MarkovTab T(mod, K);
  int nq = qctx.nrow(), m = qctx.ncol(), na = a.size();
  if (m != T.m) stop("validation context width differs from the Markov order");
  NumericVector tot(na);
  std::vector<double> P(K);
  std::vector<int> c(m);
  for (int w = 0; w < nq; ++w) {
    for (int t = 0; t < m; ++t) c[t] = qctx(w, t);
    for (int i = 0; i < na; ++i) {
      T.row(c.data(), a[i], P.data());
      tot[i] += crps_one(P.data(), atoms.begin(), K, y[w], pair_term(P.data(), atoms.begin(), K));
    }
  }
  for (int i = 0; i < na; ++i) tot[i] /= nq;
  return tot;
}

// ---- closed-form kernel over merged training contexts -------------------------------
// weight of key k for a query: exp(-d / (2 tau^2)), d = mean squared difference of the bin
// numbers rescaled by 1/(K-1). The bin differences are integers, so the weight is read from a
// table indexed by the integer sum of squares (one table per tau).

struct Keys {
  int nk, m, K;
  std::vector<uint8_t> kb;          // column-major copy of the keys, 1-based class numbers
  IntegerVector ptr, bin, cnt;
  Keys(IntegerMatrix keys_, IntegerVector ptr_, IntegerVector bin_, IntegerVector cnt_, int K_)
      : nk(keys_.nrow()), m(keys_.ncol()), K(K_), kb((size_t)keys_.nrow() * keys_.ncol()),
        ptr(ptr_), bin(bin_), cnt(cnt_) {
    if (K > 255) stop("K > 255 is not supported");
    const int* src = keys_.begin();
    for (size_t i = 0; i < kb.size(); ++i) kb[i] = (uint8_t)src[i];
  }
};

static std::vector<double> weight_table(int m, int K, double tau) {
  int maxsd = m * (K - 1) * (K - 1);
  std::vector<double> tab(maxsd + 1);
  double scale = (double)(K - 1) * (K - 1) * m;
  for (int s = 0; s <= maxsd; ++s) tab[s] = std::exp(-((double)s / scale) / (2 * tau * tau));
  return tab;
}

// S[t*K + j] = sum_k w_t(k) * count(k, j) for every weight table t
static void kernel_sums(const Keys& M, const int* q, const std::vector<std::vector<double>>& tabs,
                        double* S) {
  const int B = 512;
  int nt = tabs.size(), K = M.K, nk = M.nk, m = M.m;
  std::fill(S, S + nt * K, 0.0);
  int sd[B];
  for (int k0 = 0; k0 < nk; k0 += B) {
    int nb = std::min(B, nk - k0);
    for (int b = 0; b < nb; ++b) sd[b] = 0;
    for (int t = 0; t < m; ++t) {
      const uint8_t* kt = &M.kb[(size_t)t * nk + k0];
      int qt = q[t];
      for (int b = 0; b < nb; ++b) { int d = (int)kt[b] - qt; sd[b] += d * d; }
    }
    for (int b = 0; b < nb; ++b) {
      int k = k0 + b;
      for (int ti = 0; ti < nt; ++ti) {
        double w = tabs[ti][sd[b]];
        if (w == 0.0) continue;
        double* St = S + ti * K;
        for (int z = M.ptr[k]; z < M.ptr[k + 1]; ++z) St[M.bin[z] - 1] += w * M.cnt[z];
      }
    }
  }
}

// P(j) = (alpha * prior(j) + S(j)) / (alpha + sum S); sum S is the total weight of all windows
static inline void blend(const double* S, const double* prior, double alpha, int K, double* P) {
  double tot = 0;
  for (int j = 0; j < K; ++j) tot += S[j];
  double den = alpha + tot;
  for (int j = 0; j < K; ++j) P[j] = (alpha * prior[j] + S[j]) / den;
}


// Summed validation CRPS for every (tau, alpha). Queries are the distinct validation contexts
// (qctx, the last max(m, prior order) bins); qid maps each validation window to its context. The
// kernel reads the last m bins and the prior chain its own last bins (with backoff). One pass over
// the keys serves all taus, and alpha only enters in the final blend.
// [[Rcpp::export]]
NumericMatrix kernel_grid(IntegerMatrix qctx, IntegerVector qid, NumericVector y, IntegerMatrix keys,
                          IntegerVector kptr, IntegerVector kbin, IntegerVector kcnt,
                          List prior_mod, NumericVector atoms, NumericVector tau,
                          NumericVector alpha) {
  int nu = qctx.nrow(), wq = qctx.ncol(), K = atoms.size(), nt = tau.size(), na = alpha.size();
  int nw = y.size();
  check_sorted(atoms.begin(), K);
  Keys M(keys, kptr, kbin, kcnt, K);
  int m = M.m;
  MarkovTab T(prior_mod, K);
  if (m > wq || T.m > wq) stop("query context shorter than the kernel window or the prior order");
  std::vector<std::vector<double>> tabs;
  for (int t = 0; t < nt; ++t) tabs.push_back(weight_table(m, K, tau[t]));
  std::vector<double> prow(K);
  std::vector<int> start(nu + 1, 0), order(nw);      // windows grouped by context (counting sort)
  for (int w = 0; w < nw; ++w) start[qid[w]]++;        // qid is 1-based: slot u + 1 counts context u
  for (int u = 0; u < nu; ++u) start[u + 1] += start[u];
  { std::vector<int> fill(start.begin(), start.end() - 1);
    for (int w = 0; w < nw; ++w) order[fill[qid[w] - 1]++] = w; }
  NumericMatrix tot(nt, na);
  std::vector<double> S(nt * K), P(K);
  std::vector<int> q(wq);
  for (int u = 0; u < nu; ++u) {
    for (int t = 0; t < wq; ++t) q[t] = qctx(u, t);
    kernel_sums(M, q.data() + (wq - m), tabs, S.data());
    T.row(q.data() + (wq - T.m), T.a, prow.data());
    const double* prior_row = prow.data();
    for (int ti = 0; ti < nt; ++ti)
      for (int ai = 0; ai < na; ++ai) {
        blend(&S[ti * K], prior_row, alpha[ai], K, P.data());
        double pair = pair_term(P.data(), atoms.begin(), K), s = 0;
        for (int z = start[u]; z < start[u + 1]; ++z)
          s += crps_one(P.data(), atoms.begin(), K, y[order[z]], pair);
        tot(ti, ai) += s;
      }
  }
  return tot;
}

// ---- path sampler ---------------------------------------------------------------------

struct MarkovPred {
  MarkovTab T;
  std::vector<double> buf;
  MarkovPred(List mod, int K) : T(mod, K), buf(K) {}
  int m() const { return T.m; }
  const double* probs(const int* ctx) {
    T.row(ctx, T.a, buf.data());
    return buf.data();
  }
};

// Kernel probabilities are cached by exact context code (they do not depend on the step);
// the cache stops growing at about 4 million doubles. The context is the last max(m, prior order)
// bins: the kernel reads the last m of them and the prior chain its own last bins (with backoff).
struct KernelPred {
  Keys M;
  MarkovTab T;
  int mm, K, width;
  double alpha;
  std::vector<std::vector<double>> tab;
  std::vector<double> store, S, buf, prow;
  std::unordered_map<uint64_t, size_t> cache;
  size_t cap;
  KernelPred(List mod, List prior_mod, int K_)
      : M(mod["keys"], mod["ptr"], mod["bin"], mod["cnt"], K_), T(prior_mod, K_), mm(as<int>(mod["m"])), K(K_),
        width(std::max(as<int>(mod["m"]), T.m)), alpha(as<double>(mod["alpha"])), S(K_), buf(K_), prow(K_),
        cap(std::max<size_t>(1, 4000000 / K_)) {
    check_code64(width, K);
    tab.push_back(weight_table(mm, K, as<double>(mod["tau"])));
  }
  int m() const { return width; }
  const double* probs(const int* ctx) {
    uint64_t code = ctx_code64(ctx, width, K);
    auto it = cache.find(code);
    if (it != cache.end()) return &store[it->second * K];
    kernel_sums(M, ctx + (width - mm), tab, S.data());
    T.row(ctx + (width - T.m), T.a, prow.data());
    double* out = buf.data();
    bool keep = store.size() / K < cap;
    if (keep) { store.resize(store.size() + K); out = &store[store.size() - K]; }
    blend(S.data(), prow.data(), alpha, K, out);
    if (keep) cache[code] = store.size() / K - 1;
    return keep ? &store[store.size() - K] : buf.data();
  }
};

// Simulate H steps for S paths per origin. For step h, u picks the next bin by inverse cdf and u2
// picks the one-minute change from the training transitions (current bin -> next bin), clipped to
// the next bin; a never-seen transition draws any training value of that bin instead.
// Path p belongs to origin p / S. Uniforms come from R so that all models share them.
template <class Pred>
static NumericMatrix run_sim(Pred& pr, List dat, IntegerMatrix W0, NumericVector kc0, int S,
                             NumericMatrix U1, NumericMatrix U2) {
  int K = as<int>(dat["K"]), O = W0.nrow(), Lw = W0.ncol(), N = O * S, H = U1.ncol(), m = pr.m();
  IntegerVector step_ptr = dat["step_ptr"], pool_ptr = dat["pool_ptr"];
  NumericVector step_val = dat["step_val"], pool_val = dat["pool_val"];
  NumericMatrix bounds = dat["bounds"];
  if (m > Lw) stop("context length exceeds the stored window");
  std::vector<int> W((size_t)N * Lw);
  std::vector<double> prev(N);
  for (int p = 0; p < N; ++p) {
    for (int c = 0; c < Lw; ++c) W[(size_t)p * Lw + c] = W0(p / S, c);
    prev[p] = kc0[p / S];
  }
  NumericMatrix X(N, H);
  for (int h = 0; h < H; ++h)
    for (int p = 0; p < N; ++p) {
      int* w = &W[(size_t)p * Lw];
      const double* P = pr.probs(w + Lw - m);
      double u = U1(p, h), cum = 0;
      int b = 0;
      for (int j = 0; j < K - 1; ++j) { cum += P[j]; b += (u > cum); }
      size_t cell = (size_t)(w[Lw - 1] - 1) * K + b;
      int ns = step_ptr[cell + 1] - step_ptr[cell];
      double x;
      if (ns > 0) {
        int i = std::min((int)std::floor(U2(p, h) * ns), ns - 1);
        x = std::min(std::max(prev[p] + step_val[step_ptr[cell] + i], bounds(b, 0)), bounds(b, 1));
      } else {
        int np = pool_ptr[b + 1] - pool_ptr[b];
        x = pool_val[pool_ptr[b] + std::min((int)std::floor(U2(p, h) * np), np - 1)];
      }
      X(p, h) = x;
      prev[p] = x;
      for (int c = 0; c + 1 < Lw; ++c) w[c] = w[c + 1];
      w[Lw - 1] = b + 1;
    }
  return X;
}

// mod is a Markov or kernel candidate (field `type`), dat holds the bins of the month
// [[Rcpp::export]]
NumericMatrix sim_paths(List mod, List dat, IntegerMatrix W0, NumericVector kc0, int S,
                        NumericMatrix U1, NumericMatrix U2) {
  int K = as<int>(dat["K"]);
  if (as<std::string>(mod["type"]) == "kernel") {
    KernelPred pr(mod, dat["prior_mod"], K);
    return run_sim(pr, dat, W0, kc0, S, U1, U2);
  }
  MarkovPred pr(mod, K);
  return run_sim(pr, dat, W0, kc0, S, U1, U2);
}

// ---- scoring of simulated ensembles ----------------------------------------------------

// R's quantile(type = 7) on a sorted vector
static double quant7(const double* s, int S, double p) {
  double idx = 1 + (S - 1) * p, eps = 4 * 2.220446049250313e-16;
  int lo = (int)std::floor(idx + eps), hi = (int)std::ceil(idx - eps);
  double q = s[lo - 1];
  if (idx > lo && s[hi - 1] != q) { double h = idx - lo; q = (1 - h) * q + h * s[hi - 1]; }
  return q;
}

// X is (origins * S) x H, path p of origin o at row o * S + s. Per origin and horizon: fair CRPS,
// randomised PIT (v are the uniforms), point errors of the mean and median, 80% and 95% interval
// coverage and width. Every column is sorted once.
// [[Rcpp::export]]
List score_paths(NumericMatrix X, int S, NumericMatrix Y, NumericMatrix V) {
  int O = Y.nrow(), H = Y.ncol();
  if (S < 2) stop("at least two ensemble members are required for CRPS");
  NumericMatrix crps(O, H), pit(O, H), ae(O, H), se(O, H), e(O, H), c80(O, H), c95(O, H),
      w80(O, H), w95(O, H);
  std::vector<double> s(S);
  for (int h = 0; h < H; ++h)
    for (int o = 0; o < O; ++o) {
      double y = Y(o, h), sum = 0, ad = 0;
      int below = 0, tie = 0;
      for (int i = 0; i < S; ++i) {
        double x = X(o * S + i, h);
        s[i] = x; sum += x; ad += std::fabs(x - y);
        below += (x < y); tie += (x == y);
      }
      std::sort(s.begin(), s.end());
      double wsum = 0;
      for (int i = 0; i < S; ++i) wsum += s[i] * (2.0 * (i + 1) - S - 1);
      double mean = sum / S;
      double med = 0.5 * (s[(S + 1) / 2 - 1] + s[(S + 2) / 2 - 1]);
      double q025 = quant7(s.data(), S, 0.025), q10 = quant7(s.data(), S, 0.10),
             q90 = quant7(s.data(), S, 0.90), q975 = quant7(s.data(), S, 0.975);
      crps(o, h) = ad / S - wsum / ((double)S * (S - 1));
      pit(o, h) = (below + V(o, h) * tie) / S;
      ae(o, h) = std::fabs(med - y);
      se(o, h) = (mean - y) * (mean - y);
      e(o, h) = mean - y;
      c80(o, h) = (y >= q10 && y <= q90);
      c95(o, h) = (y >= q025 && y <= q975);
      w80(o, h) = q90 - q10;
      w95(o, h) = q975 - q025;
    }
  return List::create(_["crps"] = crps, _["pit"] = pit, _["ae"] = ae, _["se"] = se, _["e"] = e,
                      _["coverage80"] = c80, _["coverage95"] = c95, _["width80"] = w80,
                      _["width95"] = w95);
}


#include <Rcpp.h>
#ifdef RCPP_USE_GLOBAL_ROSTREAM
Rcpp::Rostream<true>&  Rcpp::Rcout = Rcpp::Rcpp_cout_get();
Rcpp::Rostream<false>& Rcpp::Rcerr = Rcpp::Rcpp_cerr_get();
#endif

// regime_feats
NumericMatrix regime_feats(NumericVector kc, IntegerVector idx, int L);
RcppExport SEXP sourceCpp_1_regime_feats(SEXP kcSEXP, SEXP idxSEXP, SEXP LSEXP) {
BEGIN_RCPP
    Rcpp::RObject rcpp_result_gen;
    Rcpp::RNGScope rcpp_rngScope_gen;
    Rcpp::traits::input_parameter< NumericVector >::type kc(kcSEXP);
    Rcpp::traits::input_parameter< IntegerVector >::type idx(idxSEXP);
    Rcpp::traits::input_parameter< int >::type L(LSEXP);
    rcpp_result_gen = Rcpp::wrap(regime_feats(kc, idx, L));
    return rcpp_result_gen;
END_RCPP
}
// regime_assign
IntegerVector regime_assign(NumericVector kc, IntegerVector idx, int L, NumericVector centre, NumericVector spread, NumericMatrix centres);
RcppExport SEXP sourceCpp_1_regime_assign(SEXP kcSEXP, SEXP idxSEXP, SEXP LSEXP, SEXP centreSEXP, SEXP spreadSEXP, SEXP centresSEXP) {
BEGIN_RCPP
    Rcpp::RObject rcpp_result_gen;
    Rcpp::RNGScope rcpp_rngScope_gen;
    Rcpp::traits::input_parameter< NumericVector >::type kc(kcSEXP);
    Rcpp::traits::input_parameter< IntegerVector >::type idx(idxSEXP);
    Rcpp::traits::input_parameter< int >::type L(LSEXP);
    Rcpp::traits::input_parameter< NumericVector >::type centre(centreSEXP);
    Rcpp::traits::input_parameter< NumericVector >::type spread(spreadSEXP);
    Rcpp::traits::input_parameter< NumericMatrix >::type centres(centresSEXP);
    rcpp_result_gen = Rcpp::wrap(regime_assign(kc, idx, L, centre, spread, centres));
    return rcpp_result_gen;
END_RCPP
}
// ctx_group
IntegerVector ctx_group(IntegerMatrix ctx, int K);
RcppExport SEXP sourceCpp_1_ctx_group(SEXP ctxSEXP, SEXP KSEXP) {
BEGIN_RCPP
    Rcpp::RObject rcpp_result_gen;
    Rcpp::RNGScope rcpp_rngScope_gen;
    Rcpp::traits::input_parameter< IntegerMatrix >::type ctx(ctxSEXP);
    Rcpp::traits::input_parameter< int >::type K(KSEXP);
    rcpp_result_gen = Rcpp::wrap(ctx_group(ctx, K));
    return rcpp_result_gen;
END_RCPP
}
// markov_val
NumericVector markov_val(List mod, IntegerMatrix qctx, NumericVector y, NumericVector atoms, NumericVector a);
RcppExport SEXP sourceCpp_1_markov_val(SEXP modSEXP, SEXP qctxSEXP, SEXP ySEXP, SEXP atomsSEXP, SEXP aSEXP) {
BEGIN_RCPP
    Rcpp::RObject rcpp_result_gen;
    Rcpp::RNGScope rcpp_rngScope_gen;
    Rcpp::traits::input_parameter< List >::type mod(modSEXP);
    Rcpp::traits::input_parameter< IntegerMatrix >::type qctx(qctxSEXP);
    Rcpp::traits::input_parameter< NumericVector >::type y(ySEXP);
    Rcpp::traits::input_parameter< NumericVector >::type atoms(atomsSEXP);
    Rcpp::traits::input_parameter< NumericVector >::type a(aSEXP);
    rcpp_result_gen = Rcpp::wrap(markov_val(mod, qctx, y, atoms, a));
    return rcpp_result_gen;
END_RCPP
}
// kernel_grid
NumericMatrix kernel_grid(IntegerMatrix qctx, IntegerVector qid, NumericVector y, IntegerMatrix keys, IntegerVector kptr, IntegerVector kbin, IntegerVector kcnt, List prior_mod, NumericVector atoms, NumericVector tau, NumericVector alpha);
RcppExport SEXP sourceCpp_1_kernel_grid(SEXP qctxSEXP, SEXP qidSEXP, SEXP ySEXP, SEXP keysSEXP, SEXP kptrSEXP, SEXP kbinSEXP, SEXP kcntSEXP, SEXP prior_modSEXP, SEXP atomsSEXP, SEXP tauSEXP, SEXP alphaSEXP) {
BEGIN_RCPP
    Rcpp::RObject rcpp_result_gen;
    Rcpp::RNGScope rcpp_rngScope_gen;
    Rcpp::traits::input_parameter< IntegerMatrix >::type qctx(qctxSEXP);
    Rcpp::traits::input_parameter< IntegerVector >::type qid(qidSEXP);
    Rcpp::traits::input_parameter< NumericVector >::type y(ySEXP);
    Rcpp::traits::input_parameter< IntegerMatrix >::type keys(keysSEXP);
    Rcpp::traits::input_parameter< IntegerVector >::type kptr(kptrSEXP);
    Rcpp::traits::input_parameter< IntegerVector >::type kbin(kbinSEXP);
    Rcpp::traits::input_parameter< IntegerVector >::type kcnt(kcntSEXP);
    Rcpp::traits::input_parameter< List >::type prior_mod(prior_modSEXP);
    Rcpp::traits::input_parameter< NumericVector >::type atoms(atomsSEXP);
    Rcpp::traits::input_parameter< NumericVector >::type tau(tauSEXP);
    Rcpp::traits::input_parameter< NumericVector >::type alpha(alphaSEXP);
    rcpp_result_gen = Rcpp::wrap(kernel_grid(qctx, qid, y, keys, kptr, kbin, kcnt, prior_mod, atoms, tau, alpha));
    return rcpp_result_gen;
END_RCPP
}
// sim_paths
NumericMatrix sim_paths(List mod, List dat, IntegerMatrix W0, NumericVector kc0, int S, NumericMatrix U1, NumericMatrix U2);
RcppExport SEXP sourceCpp_1_sim_paths(SEXP modSEXP, SEXP datSEXP, SEXP W0SEXP, SEXP kc0SEXP, SEXP SSEXP, SEXP U1SEXP, SEXP U2SEXP) {
BEGIN_RCPP
    Rcpp::RObject rcpp_result_gen;
    Rcpp::RNGScope rcpp_rngScope_gen;
    Rcpp::traits::input_parameter< List >::type mod(modSEXP);
    Rcpp::traits::input_parameter< List >::type dat(datSEXP);
    Rcpp::traits::input_parameter< IntegerMatrix >::type W0(W0SEXP);
    Rcpp::traits::input_parameter< NumericVector >::type kc0(kc0SEXP);
    Rcpp::traits::input_parameter< int >::type S(SSEXP);
    Rcpp::traits::input_parameter< NumericMatrix >::type U1(U1SEXP);
    Rcpp::traits::input_parameter< NumericMatrix >::type U2(U2SEXP);
    rcpp_result_gen = Rcpp::wrap(sim_paths(mod, dat, W0, kc0, S, U1, U2));
    return rcpp_result_gen;
END_RCPP
}
// score_paths
List score_paths(NumericMatrix X, int S, NumericMatrix Y, NumericMatrix V);
RcppExport SEXP sourceCpp_1_score_paths(SEXP XSEXP, SEXP SSEXP, SEXP YSEXP, SEXP VSEXP) {
BEGIN_RCPP
    Rcpp::RObject rcpp_result_gen;
    Rcpp::RNGScope rcpp_rngScope_gen;
    Rcpp::traits::input_parameter< NumericMatrix >::type X(XSEXP);
    Rcpp::traits::input_parameter< int >::type S(SSEXP);
    Rcpp::traits::input_parameter< NumericMatrix >::type Y(YSEXP);
    Rcpp::traits::input_parameter< NumericMatrix >::type V(VSEXP);
    rcpp_result_gen = Rcpp::wrap(score_paths(X, S, Y, V));
    return rcpp_result_gen;
END_RCPP
}
