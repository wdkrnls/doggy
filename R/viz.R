


#' Compute a index vector for assigning nodes to layers.
#' @param graph Graph.
#' @param layers List(Character).
#' @return Integer.
#' @importFrom igraph V
#' @export
dg_layout_layer_index = function(graph, layers) {
  v = V(graph)
  stopifnot(is.list(layers),
            all(unlist(layers) %in% v$name | unlist(layers) %in% seq_along(v)),
            all(v$name %in% unlist(layers) | seq_along(v$name) %in% unlist(layers)))
  memb = sapply(layers, function(x) v$name %in% x)
  apply(memb, 1, which)
}

#' Make a simple DAG layout.
#' @param graph igraph object.
#' @param layers List of vertex references.
#' @param horizontal Logical(1) whether to layout graph horizontally.
#' @param horizontal_gap Numeric(1) minimum horizontal gap between vertices.
#' @param vertical_gap Numeric(1) minimal vertical gap between vertices.
#' @param weightings Numeric.
#' @param max_iterations Integer(1) maximum number of iterations for convergence in Sugiyama algorithm.
#' @param attribute_strategy Character(1).
#' @return Matrix
#' @importFrom igraph layout_with_sugiyama is_dag vcount
#' @export
dg_layout = function(graph, layers = NULL, horizontal = TRUE,
                     horizontal_gap = 1, vertical_gap = 1, max_iterations = 100L,
                     weightings = NULL,
                     attribute_strategy = c("default", "all", "none")) {
  stopifnot(is_dag(graph))
  if(!is.null(layers)) {
    stopifnot(length(layers) == vcount(graph), is.numeric(layers))
  }
  if(horizontal) {
    x = horizontal_gap
    horizontal_gap <- vertical_gap
    vertical_gap <- x
  }
  lay = layout_with_sugiyama(graph = graph, layers = layers, hgap = horizontal_gap, vgap = vertical_gap,
                             attributes = attribute_strategy, maxiter = max_iterations,
                             weights = weightings)
  if(horizontal) {
    -lay$layout[,c(2, 1)]
  } else {
    lay$layout
  }
}
