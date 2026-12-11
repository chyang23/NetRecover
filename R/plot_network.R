#' Plot Network Graphs
#'
#' @param data An adjacency matrix or a list of adjacency matrices.
#' @param title A title or a vector of plot titles.
#' @return The network graph.
#' @export

plot_network <- function(data, title = "Network") {

  # Convert a single matrix to a list
  if (!is.list(data)) {
    data <- list(data)
  }

  if (length(title) != length(data)) {
    stop("Number of titles must match number of networks.")
  }

  # Set plotting layout
  old_par <- graphics::par(no.readonly = TRUE)
  on.exit(graphics::par(old_par))

  graphics::par(mfrow = c(1, length(data)))

  graphs <- vector("list", length(data))

  for (i in seq_along(data)) {

    A <- as.matrix(data[[i]])

    # Check input
    if (!is.numeric(A) ||
        nrow(A) != ncol(A) ||
        any(!is.finite(A)) ||
        any(!A %in% c(0, 1)) ||
        !isTRUE(all.equal(A, t(A))) ||
        any(diag(A) != 0)) {
      stop("Each adjacency matrix must be symmetric, binary, and have zero diagonal.")
    }

    # Convert adjacency matrix to graph
    g <- igraph::graph_from_adjacency_matrix(
      A, mode = "undirected", diag = FALSE
    )

    # Plot network
    plot(
      g,
      vertex.size = 6,
      vertex.label = NA,
      vertex.color = "skyblue",
      edge.color = "gray70",
      main = title[i]
    )

    graphs[[i]] <- g
  }

  invisible(graphs)
}
