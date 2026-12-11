#' Plot Simulation Results
#'
#' @param results Output from run_sim().
#' @param metric Performance metric to plot: TPR, FPR, FDP, etc.
#'
#' @return Invisibly returns the simulation summary data frame.
#'
#' @examples
#' set.seed(123)
#' results <- run_sim(
#'   n = 30,
#'   p = 10,
#'   lambda_seq = c(0.1, 0.3, 0.5),
#'   n_sim = 3
#' )
#' plot_sim_results(results, metric = "TPR")
#'
#' @export

plot_sim_results <- function(results, metric = "TPR") {
  # Extract simulation summary
  df <- results$summary

  # Check input
  if (!is.data.frame(df)) {
    stop("results must contain a summary data frame.")
  }

  if (length(metric) != 1 ||
      !is.character(metric) ||
      !metric %in% c("TPR", "FPR", "FDP")) {
    stop("metric must be TPR, FPR, FDP.")
  }

  # Select performance metric
  y_col <- paste0("Mean_", metric)

  if (!all(c("lambda", y_col) %in% names(df))) {
    stop("Required columns are missing from the summary.")
  }

  # Sort by lambda
  df <- df[order(df$lambda), ]

  # Plot simulation performance
  plot(
    df$lambda,
    df[[y_col]],
    type = "b",
    pch = 19,
    col = "blue",
    xlab = expression(lambda),
    ylab = paste("Mean", metric),
    main = paste("Simulation Results:", metric)
  )

  invisible(df)
  }
