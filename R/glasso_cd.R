#' Graphical LASSO Using Coordinate Descent; the function is
#' not finished yet

#' @param X
#' @param lambda
#' @param tol
#' @param inner_tol
#' @param maxit
#' @param inner_maxit
#'
#' @return
#' @export


glasso_cd <- function(X, lambda,
                      tol = 1e-6,
                      inner_tol = 1e-8,
                      maxit = 100,
                      inner_maxit = 1000) {

  # Check inputs
  X <- as.matrix(X)

  if (!is.numeric(X) || any(!is.finite(X))) {
    stop("X must be a finite numeric matrix.")
  }

  if (nrow(X) < 2 || ncol(X) < 2) {
    stop("X must have at least 2 rows and 2 columns.")
  }

  if (length(lambda) != 1 || !is.finite(lambda) || lambda <= 0) {
    stop("lambda must be a positive scalar.")
  }

  if (any(!is.finite(c(tol, inner_tol))) ||
      tol <= 0 || inner_tol <= 0) {
    stop("Tolerances must be positive.")
  }

  if (any(!is.finite(c(maxit, inner_maxit))) ||
      maxit < 1 || inner_maxit < 1 ||
      maxit != floor(maxit) ||
      inner_maxit != floor(inner_maxit)) {
    stop("Iteration limits must be positive integers.")
  }

  n <- nrow(X)
  p <- ncol(X)



  X_centered <- scale(X, center = TRUE, scale = FALSE)

  S <- crossprod(X_centered) / n

  if (any(diag(S) <= 0)) {
    stop("X cannot contain constant columns.")
  }

  # Soft-thresholding
  softthresh <- function(z, lambda) {
    sign(z) * pmax(abs(z) - lambda, 0)
  }

  S_off <- S
  diag(S_off) <- 0

  max_off <- max(abs(S_off))

  alpha <- if (max_off == 0) {
    1
  } else {
    min(1, lambda / max_off)
  }

  W <- (1 - alpha) * S + alpha * diag(diag(S))
  converged <- FALSE


  # Outer block coordinate descent
  for (iter in seq_len(maxit)) {

    W_old <- W

    for (j in seq_len(p)) {

      idx <- seq_len(p)[-j]

      W11 <- W[idx, idx, drop = FALSE]
      s12 <- S[idx, j]

      beta <- rep(0, p - 1)
      r <- as.vector(s12 - W11 %*% beta)

      # Inner LASSO coordinate descent
      for (inner in seq_len(inner_maxit)) {

        max_change <- 0

        for (k in seq_len(p - 1)) {

          z <- r[k] + W11[k, k] * beta[k]

          beta_new <- softthresh(z, lambda) / W11[k, k]

          delta <- beta_new - beta[k]
          beta[k] <- beta_new

          r <- r - W11[, k] * delta

          max_change <- max(max_change, abs(delta))
        }

        if (max_change < inner_tol) {
          break
        }
      }

      # Update covariance matrix
      w12 <- as.vector(W11 %*% beta)

      W[idx, j] <- w12
      W[j, idx] <- w12
    }

    # Check outer convergence
    if (max(abs(W - W_old)) < tol) {
      converged <- TRUE
      break
    }
  }

  # Estimate precision matrix
  Omega_hat <- solve(W)
  Omega_hat <- (Omega_hat + t(Omega_hat)) / 2

  # Estimated adjacency matrix
  A_hat <- (abs(Omega_hat) > 1e-6) * 1
  diag(A_hat) <- 0

  return(list(
    Omega_hat = Omega_hat,
    Sigma_hat = W,
    A_hat = A_hat,
    niter = iter,
    converged = converged
  ))
}

