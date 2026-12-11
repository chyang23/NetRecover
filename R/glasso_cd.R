#' Graphical LASSO Using Coordinate Descent
#' Estimate a sparse precision matrix using Graphical LASSO
#' with an RcppArmadillo implementation of inner coordinate descent.

#' @param X numeric data matrix or data frame with rows = samples,
#' cols = variables(genes).
#' @param lambda Positive L1 regularization parameter.
#' @param tol Convergence tolerance for outer coordinate descent.
#' @param inner_tol Convergence tolerance for inner coordinate descent.
#' @param maxit Maximum number of outer iterations. Default = 100.
#' @param inner_maxit Maximum number of inner iterations. Default = 1000.
#'
#' @return A list containing estimated precision matrix (Omega_hat),
#'   estimated covariance matrix (Sigma_hat), estimated adjacency
#'   matrix (A_hat), number of outer iterations (niter),
#'   and convergence status (converged).
#'
#' @examples
#' set.seed(123)
#' sim <- simdata(n = 30, p = 10)
#' fit <- glasso_cd(sim$X, lambda = 0.3)
#' fit$converged
#' fit$Omega_hat
#'
#' @export
#'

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

  if (length(tol) != 1 || length(inner_tol) != 1 ||
      !is.numeric(tol) || !is.numeric(inner_tol) ||
      any(!is.finite(c(tol, inner_tol))) ||
      tol <= 0 || inner_tol <= 0) {
    stop("Tolerances must be positive numeric scalars.")
  }

  if (any(!is.finite(c(maxit, inner_maxit))) ||
      maxit < 1 || inner_maxit < 1 ||
      maxit != floor(maxit) ||
      inner_maxit != floor(inner_maxit)) {
    stop("Iteration limits must be positive integers.")
  }

  # number of rows and cols
  n <- nrow(X)
  p <- ncol(X)


  # centering the data
  X_centered <- scale(X, center = TRUE, scale = FALSE)

  # calculate the sample cov
  S <- crossprod(X_centered) / n

  # check
  if (any(diag(S) <= 0)) {
    stop("X cannot contain constant columns.")
  }

  # find the largest abs off-diagonal s
  S_off <- S
  diag(S_off) <- 0
  max_off <- max(abs(S_off))

  # initialize W as a pd, dual-feasible matrix.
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

      # Inner LASSO coordinate descent (C++)
      beta <- lasso_cd_cpp(
        W11, s12, lambda, inner_tol, inner_maxit
      )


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

