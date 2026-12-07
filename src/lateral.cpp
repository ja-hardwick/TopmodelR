#include <Rcpp.h>
#include <cmath>
using namespace Rcpp;

// Profile codes, as passed from R: 0 exponential, 1 power, 2 bounded, 3 double

// Exact exponential solution for one unit (same maths as lateral_kw()).
// Returns the deficit at the end of the step.
static double kw_exact(double S, double r, double a, double m, double dt) {
  double rate = r / dt;
  double u0   = std::exp(S / m);
  double u1;
  if (rate > 0) {
    double x = rate * dt / m;
    u1 = u0 * std::exp(-x) + a * (-std::expm1(-x)) / rate;
  } else {
    u1 = u0 + a * dt / m;
  }
  double S1 = m * std::log(u1);
  if (S1 < 0) {                                      // filled during the step:
    double A     = a / rate;                         // drain at the saturated rate
    double tstar = -(m / rate) * std::log((1 - A) / (u0 - A));
    S1 = -(rate - a) * (dt - tstar);
  }
  return S1;
}

// Relative transmissivity f = T / T0 and its slope df/dD (same as tr_fd()).
static void tr_fd(double D, int prof, double m, double n, double Dmax,
                  double m2, double share, double &f, double &df) {
  if (D < 0) D = 0;
  if (prof == 0) {                                   // exponential
    f  = std::exp(-D / m);
    df = -f / m;
  } else if (prof == 1) {                            // power
    double x = 1 - D / Dmax;
    if (x < 0) x = 0;
    f  = std::pow(x, n);
    df = -n / Dmax * std::pow(x, n - 1);
  } else if (prof == 2) {                            // bounded
    double b = -std::expm1(-Dmax / m);
    double e = std::exp(-D / m);
    f  = (e - std::exp(-Dmax / m)) / b;
    if (f < 0) f = 0;
    df = (D < Dmax) ? -e / (m * b) : 0;
  } else {                                           // double
    double e1 = std::exp(-D / m), e2 = std::exp(-D / m2);
    f  = share * e1 + (1 - share) * e2;
    df = -share / m * e1 - (1 - share) / m2 * e2;
  }
}

// Implicit sub-steps solved by Newton inside a bracket (same as lateral_step()).
static double newton_steps(double S, double r, double a, double dt, int n_sub,
                           int prof, double m, double n, double Dmax,
                           double m2, double share, double tol) {
  double ah = a * dt / n_sub;                        // most that can drain in a sub-step
  double rs = r / n_sub;                             // water arriving in a sub-step
  for (int k = 0; k < n_sub; k++) {
    double lo = S - rs, hi = lo + ah;
    double x  = std::min(std::max(S, lo), hi);
    for (int i = 0; i < 50; i++) {
      double f, df;
      tr_fd(x, prof, m, n, Dmax, m2, share, f, df);
      double g    = x - S + rs - ah * f;             // zero at the answer
      double step = g / (1 - ah * df);               // Newton step
      if (std::fabs(step) <= tol) break;
      if (g > 0) hi = x; else lo = x;                // shrink the bracket
      double xn = x - step;
      if (xn < lo || xn > hi) xn = (lo + hi) / 2;    // outside: bisect instead
      x = xn;
    }
    S = x;
  }
  return S;
}

// Lateral subsurface flow for all units for one time step, top of the
// hillslope down. `ord` is 0-based. Returns the deficit at the end of the
// step and the lateral outflow of each unit.
// [[Rcpp::export]]
List lateral_cpp(NumericVector S, NumericVector quz, IntegerVector ord,
                 NumericVector tanb, NumericVector L, NumericVector lnTe,
                 NumericVector m, NumericVector n, NumericVector Dmax,
                 NumericVector m2, NumericVector share,
                 NumericMatrix W, NumericVector area,
                 double dt, int profile, int n_sub, double tol = 1e-12) {
  int n_u = S.size();
  NumericVector Snew = clone(S);                     // don't change R's copy of S
  NumericVector qin(n_u), qout(n_u);

  for (int k = 0; k < ord.size(); k++) {
    int i    = ord[k];
    double r = quz[i] + qin[i];                      // everything arriving at unit i
    double a = std::exp(lnTe[i]) * tanb[i] / L[i];   // drainage rate when saturated
    double S1;

    if (profile == 0) {
      S1 = kw_exact(Snew[i], r, a, m[i], dt);
    } else if (profile == 2) {                       // bounded: exponential with
      double b     = -std::expm1(-Dmax[i] / m[i]);   // larger rate, extra inflow
      double extra = a * std::exp(-Dmax[i] / m[i]) / b * dt;
      S1 = kw_exact(Snew[i], r + extra, a / b, m[i], dt);
    } else {
      S1 = newton_steps(Snew[i], r, a, dt, n_sub, profile,
                        m[i], n[i], Dmax[i], m2[i], share[i], tol);
    }

    qout[i] = S1 - Snew[i] + r;                      // change in deficit plus what arrived
    Snew[i] = S1;

    // Send unit i's outflow to the units below it
    double vol = qout[i] * area[i];
    for (int j = 0; j < n_u; j++) {
      if (W(i, j) > 0) qin[j] += vol * W(i, j) / area[j];
    }
  }

  return List::create(_["S"] = Snew, _["qout"] = qout);
}
