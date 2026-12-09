#include <Rcpp.h>
#include <cmath>
using namespace Rcpp;

// Exact linear store over one step: start S0, inflow I spread evenly over the
// step, emptying at rate k; x = k * dt. Returns the store at the end.
static double lin_res(double S0, double I, double x) {
  if (std::isinf(x)) return 0.0;
  return S0 * std::exp(-x) + I * (-std::expm1(-x)) / x;
}

// Surface stores for all units for one time step, top of the hillslope down
// (same maths as surface_step()). `ord` is 0-based; `vsf` has one value per unit.
// [[Rcpp::export]]
List surface_cpp(NumericVector Sl, NumericVector St, NumericVector I,
                 IntegerVector ord, NumericMatrix W, NumericVector W_river,
                 NumericVector area, NumericVector L, NumericVector vsf,
                 double dt) {
  int n_u = Sl.size();
  NumericVector Sl1 = clone(Sl), St1 = clone(St);    // don't change R's copies
  NumericVector qin(n_u), qout(n_u);
  double q_river = 0.0;

  for (int k = 0; k < ord.size(); k++) {
    int i     = ord[k];
    double xt = vsf[i] * dt / L[i];                  // through water: a full crossing
    double xl = 2.0 * xt;                            // local water: half a crossing
    double a  = lin_res(Sl1[i], I[i],   xl);
    double b  = lin_res(St1[i], qin[i], xt);
    qout[i]   = (Sl1[i] + I[i] - a) + (St1[i] + qin[i] - b);
    Sl1[i]    = a;
    St1[i]    = b;

    // Send it to the river and to the units below, in this same step
    double vol = qout[i] * area[i];
    q_river   += vol * W_river[i];
    for (int j = 0; j < n_u; j++) {
      if (W(i, j) > 0) qin[j] += vol * W(i, j) / area[j];
    }
  }

  return List::create(_["Sl"] = Sl1, _["St"] = St1,
                      _["qout"] = qout, _["q_river"] = q_river);
}
