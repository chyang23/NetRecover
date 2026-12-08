
#include <RcppArmadillo.h>
#include <cmath>
#include <algorithm>

// [[Rcpp::depends(RcppArmadillo)]]

// Internal LASSO coordinate descent solver for glasso_cd().
// [[Rcpp::export]]
arma::vec lasso_cd_cpp(
    const arma::mat& W11,
    const arma::vec& s12,
    double lambda,
    double inner_tol,
    int inner_maxit
) {
  int q = s12.n_elem;

  arma::vec beta(q, arma::fill::zeros);
  arma::vec r = s12;

  // Inner coordinate descent
  for (int inner = 0; inner < inner_maxit; ++inner) {
    double max_change = 0.0;

    for (int k = 0; k < q; ++k) {
      double z = r(k) + W11(k, k) * beta(k);

      // Soft-thresholding update
      double beta_new =
        std::copysign(
          std::max(std::abs(z) - lambda, 0.0), z
        ) / W11(k, k);

      double delta = beta_new - beta(k);
      beta(k) = beta_new;

      // Efficient residual update
      r -= W11.col(k) * delta;

      max_change = std::max(max_change, std::abs(delta));
    }

    if (max_change < inner_tol) {
      break;
    }
  }

  return beta;
}
