#' Plot Network Graphs
#'
#' @param data An adjacency matrix or a list of adjacency matrices.
#' @param title A title or a vector of plot titles.
#' @return The network graph.
#'
#' @examples
#' set.seed(123)
#' sim <- simdata(n = 30, p = 10)
#' fit <- glasso_cd(sim$X, lambda = 0.3)
#' plot_network(
#'   data = list(sim$A_true, fit$A_hat),
#'   title = c("True Network", "Estimated Network")
#' )
#'
#' @export
#'
#'
plot_network <- function(data, title = "Network") {

  # Convert a single matrix to a list
  if (!is.list(data)) {
    data <- list(data)
  }

  if (length(title) != length(data)) {
    stop("Number of titles must match number of networks.")
  }

  # Convert adjacency matrix to graph
  graphs <- lapply(data, function(A) {
     igraph::graph_from_adjacency_matrix(
    A, mode = "undirected", diag = FALSE
  ) } )

  shared_layout <- igraph::layout_with_fr(graphs[[1]])

  # Set plotting layout
  old_par <- graphics::par(no.readonly = TRUE)
  on.exit(graphics::par(old_par), add = TRUE)

  graphics::par(mfrow = c(1, length(data)))

  # Plot all graphs with the same coordinates
  for (i in seq_along(graphs)) {

    igraph::plot.igraph(
      graphs[[i]],
      layout = shared_layout,
      main = if (length(title) >= i) title[i] else "Network",
      vertex.size = 7,
      vertex.label = NA,
      edge.arrow.size = 0
    )
  }

  invisible(graphs)
}
