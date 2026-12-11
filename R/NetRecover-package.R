#' NetRecover: Gaussian Graphical Model Estimation
#'
#' NetRecover provides tools for simulating Gaussian graphical models,
#' estimating sparse precision matrices using Graphical LASSO,
#' evaluating network recovery, and visualizing estimated networks.
#'
#' The Graphical LASSO algorithm uses block coordinate descent,
#' with an inner LASSO solver implemented in C++ using RcppArmadillo.
#'
#' Main functions:
#' \itemize{
#'   \item \code{simdata()}: Simulate Gaussian observations from scale-free networks.
#'   \item \code{glasso_cd()}: Estimate sparse precision matrices.
#'   \item \code{eval_graph()}: Evaluate network recovery performance.
#'   \item \code{plot_network()}: Visualize network structures.
#'   \item \code{run_sim()}: Conduct repeated simulation studies.
#'   \item \code{plot_sim_results()}: Plot simulation performance metrics.
#' }
#'
#' @useDynLib NetRecover, .registration = TRUE
#' @importFrom Rcpp evalCpp
#' @keywords internal
"_PACKAGE"
#' @useDynLib NetRecover, .registration = TRUE
#' @importFrom Rcpp evalCpp
#' @keywords internal
"_PACKAGE"
