#ifdef __clang__
#pragma clang fp contract(off)
#endif

#include <Rcpp.h>

#include <algorithm>
#include <cmath>
#include <vector>

using Rcpp::List;
using Rcpp::LogicalVector;
using Rcpp::NumericMatrix;
using Rcpp::NumericVector;

namespace {

double sum_ld(const std::vector<double>& v) {
  long double s = 0.0L;
  for (double x : v) s += x;
  return static_cast<double>(s);
}

double max_of(const std::vector<double>& v) {
  double m = v[0];
  for (double x : v) m = std::max(m, x);
  return m;
}

struct Rates {
  std::vector<double> gen, cons, dec, evap, evap_liquids;
  double release = 0;
};

struct Layers {
  std::vector<double> reactive, meet, kappa;
};

class Vessel {
 public:
  explicit Vessel(const List& par) {
    n = Rcpp::as<int>(par["n"]);
    prev = Rcpp::as<std::vector<int>>(par["prev"]);
    nxt = Rcpp::as<std::vector<int>>(par["nxt"]);
    set_temp = Rcpp::as<double>(par["set_temp"]);
    ceiling_temp = Rcpp::as<double>(par["ceiling_temp"]);
    open = Rcpp::as<bool>(par["open"]);
    open_atm = Rcpp::as<double>(par["open_atm"]);
    alpha = Rcpp::as<double>(par["alpha"]);
    pressure_per_kelvin = Rcpp::as<double>(par["pressure_per_kelvin"]);
    generation = Rcpp::as<bool>(par["generation"]);
    g0 = Rcpp::as<std::vector<double>>(par["g0"]);
    e_gen = Rcpp::as<std::vector<double>>(par["e_gen"]);
    h0 = Rcpp::as<std::vector<double>>(par["h0"]);
    e_cons = Rcpp::as<std::vector<double>>(par["e_cons"]);
    kb0 = Rcpp::as<double>(par["kb0"]);
    e_bind = Rcpp::as<double>(par["e_bind"]);
    k_dec = Rcpp::as<double>(par["k_dec"]);
    decomposes = Rcpp::as<std::vector<double>>(par["decomposes"]);
    dec_width = Rcpp::as<double>(par["dec_width"]);
    k_evap = Rcpp::as<double>(par["k_evap"]);
    boils = Rcpp::as<std::vector<double>>(par["boils"]);
    evap_width = Rcpp::as<double>(par["evap_width"]);
    liquid_bp = Rcpp::as<std::vector<double>>(par["liquid_bp"]);
    LogicalVector pres = par["present"];
    density = Rcpp::as<std::vector<double>>(par["density"]);
    NumericMatrix aff_all = par["aff"];
    std::vector<double> conducts_all = Rcpp::as<std::vector<double>>(par["conducts"]);
    galv = Rcpp::as<double>(par["galv"]);
    bath = Rcpp::as<double>(par["bath"]);
    gate = Rcpp::as<std::vector<double>>(par["gate"]);
    heat = Rcpp::as<std::vector<double>>(par["heat"]);
    rho = Rcpp::as<double>(par["rho"]);
    dry_slow = Rcpp::as<double>(par["dry_slow"]);
    dry_ml = Rcpp::as<double>(par["dry_ml"]);

    for (int l = 0; l < 3; ++l) {
      present[l] = pres[l];
      if (present[l]) {
        present_idx.push_back(l);
        conducts.push_back(conducts_all[l]);
      }
    }
    np = static_cast<int>(present_idx.size());
    aff.resize(static_cast<size_t>(n) * np);
    for (int j = 0; j < n; ++j) {
      for (int k = 0; k < np; ++k) aff[j * np + k] = aff_all(j, present_idx[k]);
    }
    several = np > 1;
    single = np == 1;
    i_free = 0;
    i_bound = n;
    i_res = 2 * n;
    i_evap = 2 * n + 1;
    i_liq = 3 * n + 1;
    i_temp = 3 * n + 4;
    if (single) {
      i_single = i_liq + present_idx[0];
      density_single = density[present_idx[0]];
    }
    size = 3 * n + 5;

    rates_.gen.assign(n, 0);
    rates_.cons.assign(n, 0);
    rates_.dec.assign(n, 0);
    rates_.evap.assign(n, 0);
    rates_.evap_liquids.assign(3, 0);
    lay_.reactive.assign(n, 0);
    lay_.meet.assign(n, 0);
    lay_.kappa.assign(n, 0);
    lay0_ = lay_;
    dry_.reactive.assign(n, dry_slow * (0.1 + 0.1 * 0.9));
    dry_.meet.assign(n, 0.1 / dry_slow);
    dry_.kappa.assign(n, 0);
    back0.assign(n, 0);
    no_back.assign(n, 0);
    e.assign(n, 0);
    united.assign(n, 0);
    released.assign(n, 0);
    evaporated.assign(n, 0);
    decomposed.assign(n, 0);
    forward.assign(n, 0);
    backward.assign(n, 0);
    back.assign(n, 0);
    weight.assign(static_cast<size_t>(n) * np, 0);
    share.assign(static_cast<size_t>(n) * np, 0);
  }

  int size;
  int i_temp, i_liq;
  double set_temp, ceiling_temp, bath;

  const Rates& rates(double temp) {
    temp = std::min(std::max(temp, -50.0), 600.0);
    if (has_cached && std::fabs(temp - cached_temp) < 0.01) return rates_;
    has_cached = true;
    cached_temp = temp;
    double temp_k = temp + 273.15;
    for (int j = 0; j < n; ++j) {
      if (generation) {
        double p = std::isnan(pressure_per_kelvin) ? R_pow(open_atm, alpha)
                                                   : R_pow(pressure_per_kelvin * temp_k, alpha);
        rates_.gen[j] = g0[j] * std::exp(-e_gen[j] / temp_k) * p;
      } else {
        rates_.gen[j] = 0;
      }
      rates_.cons[j] = h0[j] * std::exp(-e_cons[j] / temp_k);
      rates_.dec[j] = k_dec / (1 + std::exp((decomposes[j] - temp) / dec_width));
      rates_.evap[j] = open ? k_evap / (1 + std::exp((boils[j] - temp) / evap_width)) : 0;
    }
    rates_.release = kb0 * std::exp(-e_bind / temp_k);
    for (int l = 0; l < 3; ++l) {
      rates_.evap_liquids[l] =
          open ? (present[l] ? k_evap : 0.0) / (1 + std::exp((liquid_bp[l] - temp) / evap_width)) : 0;
    }
    return rates_;
  }

  void layers(const double* liquids, Layers& out) {
    double volumes[3], inv_volume[3];
    long double total_volume = 0.0L;
    for (int k = 0; k < np; ++k) {
      int l = present_idx[k];
      double mass = liquids ? liquids[l] : liquids0_[l];
      volumes[k] = mass / density[l];
      inv_volume[k] = 1 / std::max(volumes[k], 10.0);
      total_volume += volumes[k];
    }
    if (static_cast<double>(total_volume) < dry_ml) {
      out = dry_;
      return;
    }
    for (int j = 0; j < n; ++j) {
      long double total = 0.0L;
      for (int k = 0; k < np; ++k) {
        weight[j * np + k] = aff[j * np + k] * volumes[k];
        total += weight[j * np + k];
      }
      double t = static_cast<double>(total);
      double denom = t > 0 ? t : 1;
      long double s = 0.0L;
      double kappa = 0;
      for (int k = 0; k < np; ++k) {
        double p = weight[j * np + k] / denom;
        share[j * np + k] = p;
        s += p * aff[j * np + k];
        kappa += conducts[k] * p;
      }
      double sd = static_cast<double>(s);
      out.reactive[j] = sd + 0.1 * (1 - sd);
      out.kappa[j] = kappa;
    }
    for (int j = 0; j < n; ++j) {
      double meet = 0;
      for (int k = 0; k < np; ++k) {
        meet += inv_volume[k] * (share[prev[j] * np + k] * share[nxt[j] * np + k]);
      }
      out.meet[j] = meet;
    }
  }

  void set_start(const double* x) {
    for (int l = 0; l < 3; ++l) liquids0_[l] = x[i_liq + l];
    layers(nullptr, lay0_);
    for (int j = 0; j < n; ++j) back0[j] = galv * gate[j] * lay0_.kappa[nxt[j]];
  }

  void deriv(const double* x, double* dx) {
    const Rates& r = rates(x[i_temp]);
    const std::vector<double>* reactive;
    const std::vector<double>* meet_v = nullptr;
    double meet_s = 0;
    const std::vector<double>* bk;
    if (several) {
      layers(x + i_liq, lay_);
      reactive = &lay_.reactive;
      meet_v = &lay_.meet;
      for (int j = 0; j < n; ++j) back[j] = galv * gate[j] * lay_.kappa[nxt[j]];
      bk = &back;
    } else if (single && x[i_single] / density_single >= dry_ml) {
      reactive = &lay0_.reactive;
      meet_s = 1 / std::max(x[i_single] / density_single, 10.0);
      bk = &back0;
    } else {
      reactive = &dry_.reactive;
      meet_s = dry_.meet[0];
      bk = &no_back;
    }
    for (int j = 0; j < n; ++j) e[j] = x[i_free + j] * (*reactive)[j];
    for (int j = 0; j < n; ++j) {
      double meet = meet_v ? (*meet_v)[j] : meet_s;
      united[j] = r.cons[j] * e[prev[j]] * e[nxt[j]] * meet;
      released[j] = r.release * x[i_bound + j];
      evaporated[j] = r.evap[j] * x[i_free + j];
      decomposed[j] = r.dec[j] * e[j];
      forward[j] = r.gen[nxt[j]] * gate[j] * e[j];
      backward[j] = (*bk)[j] * e[nxt[j]];
    }
    double two_kept = 2 * (1 - rho);
    long double heat_sum = 0.0L;
    for (int j = 0; j < n; ++j) {
      dx[i_free + j] = forward[prev[j]] - forward[j] + backward[j] - backward[prev[j]] +
                       two_kept * united[j] - united[nxt[j]] - united[prev[j]] + released[j] -
                       evaporated[j] - decomposed[j];
      heat_sum += heat[j] * 2 * (1 - rho) * united[j];
      dx[i_bound + j] = -released[j];
      dx[i_evap + j] = evaporated[j];
    }
    double d_temp = bath * (set_temp - x[i_temp]) + static_cast<double>(heat_sum);
    if (x[i_temp] >= ceiling_temp && d_temp > 0) d_temp = 0;
    dx[i_res] = 2 * rho * sum_ld(united) + sum_ld(decomposed);
    for (int l = 0; l < 3; ++l) dx[i_liq + l] = -r.evap_liquids[l] * x[i_liq + l];
    dx[i_temp] = d_temp;
  }

  double lambda(const double* x, double bound_temp) {
    const Rates& r0 = rates(bound_temp);
    layers(x + i_liq, lay_);
    for (int j = 0; j < n; ++j) e[j] = x[i_free + j] * lay_.reactive[j];
    double conj = max_of(r0.cons) * 2 * max_of(e) * max_of(lay_.meet);
    long double fb = 0.0L;
    for (int j = 0; j < n; ++j) {
      double u = r0.cons[j] * e[prev[j]] * e[nxt[j]] * lay_.meet[j];
      fb += std::fabs(heat[j]) * 2 * u * e_cons[j];
    }
    double tk = bound_temp + 273.15;
    double feedback = static_cast<double>(fb) / (tk * tk);
    return 2 * max_of(r0.gen) + conj + 2 * galv * max_of(lay_.kappa) + r0.release + max_of(r0.evap) +
           max_of(r0.dec) + max_of(r0.evap_liquids) + feedback;
  }

 private:
  int n, np;
  std::vector<int> prev, nxt, present_idx;
  bool present[3];
  bool open, generation, several, single;
  double open_atm, alpha, pressure_per_kelvin;
  std::vector<double> g0, e_gen, h0, e_cons, decomposes, boils, liquid_bp, density, aff, conducts, gate,
      heat;
  double kb0, e_bind, k_dec, dec_width, k_evap, evap_width, galv, rho, dry_slow, dry_ml;
  double density_single = 1;
  int i_free, i_bound, i_res, i_evap, i_single = 0;
  double liquids0_[3] = {0, 0, 0};

  bool has_cached = false;
  double cached_temp = 0;
  Rates rates_;
  Layers lay_, lay0_, dry_;
  std::vector<double> back0, no_back, back, e, united, released, evaporated, decomposed, forward, backward, weight,
      share;
};

}

//' Integrate the kinetics of a vessel with fixed-step RK4
//'
//' @param x The state: free essence (n), bound essence (n), residue,
//'   evaporated essence (n), liquid masses (water, oil, mercury) and
//'   temperature.
//' @param minutes Duration.
//' @param par The constants of the integration (see `integrate_vessel()`).
//' @param record Whether to return the state after every step.
//' @returns A list: `x`, the final state; `peak`, the highest temperature;
//'   with `record`, `times` (minutes elapsed after each step) and `path`, a
//'   matrix with the state after each step in its rows.
//' @noRd
// [[Rcpp::export]]
List rk4_vessel(NumericVector x, double minutes, List par, bool record) {
  Vessel v(par);
  const int size = v.size;
  if (x.size() != size) Rcpp::stop("The state has the wrong length.");
  std::vector<double> s(x.begin(), x.end());
  v.set_start(s.data());
  std::vector<double> k1(size), k2(size), k3(size), k4(size), xt(size);
  std::vector<double> times, path;
  double peak = v.set_temp;
  double remaining = minutes;
  const int it = v.i_temp;
  while (remaining > 0) {
    double bound_temp = std::min(std::max(s[it], v.set_temp) + 15, v.ceiling_temp + 5);
    double lambda = v.lambda(s.data(), bound_temp);
    double steps = std::max(std::max(1.0, std::ceil(remaining * lambda / 0.5)), std::ceil(remaining * v.bath));
    double h = remaining / steps;
    double h2 = h / 2;
    double h6 = h / 6;
    double todo = std::min(steps, 25.0);
    for (int step = 0; step < todo; ++step) {
      v.deriv(s.data(), k1.data());
      for (int i = 0; i < size; ++i) xt[i] = s[i] + h2 * k1[i];
      v.deriv(xt.data(), k2.data());
      for (int i = 0; i < size; ++i) xt[i] = s[i] + h2 * k2[i];
      v.deriv(xt.data(), k3.data());
      for (int i = 0; i < size; ++i) xt[i] = s[i] + h * k3[i];
      v.deriv(xt.data(), k4.data());
      for (int i = 0; i < size; ++i) s[i] = s[i] + h6 * (k1[i] + 2 * k2[i] + 2 * k3[i] + k4[i]);
      remaining = remaining - h;
      s[it] = std::min(s[it], v.ceiling_temp);
      peak = std::max(peak, s[it]);
      if (record) {
        times.push_back(minutes - remaining);
        path.insert(path.end(), s.begin(), s.end());
      }
      if (s[it] > bound_temp) break;
      if (step + 1 < todo && v.lambda(s.data(), bound_temp) * h > 0.75) break;
    }
    if (remaining < 1e-9 * minutes) remaining = 0;
  }
  List out = List::create(Rcpp::Named("x") = NumericVector(s.begin(), s.end()), Rcpp::Named("peak") = peak);
  if (record) {
    const int m = static_cast<int>(times.size());
    NumericMatrix p(m, size);
    for (int r = 0; r < m; ++r) {
      for (int i = 0; i < size; ++i) p(r, i) = path[static_cast<size_t>(r) * size + i];
    }
    out["times"] = NumericVector(times.begin(), times.end());
    out["path"] = p;
  }
  return out;
}
