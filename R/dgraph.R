

#' Test whether a character string is a dependency.
#'
#' A dependency must have a single bridge and at least one vertex reference.
#' @param x Character.
#' @return Logical.
#' @export
is_dependency = function(x) {
  stopifnot(is.character(x))
  has_one_bridge(x) & vapply(dg_ins(x), length, 1L) > 0 & vapply(dg_outs(x), length, 1L) > 0
}

#' We define a comment line as something starting with two hyphens
#' @param x Character statement
#' @return Logical
#' @examples
#' is_comment(c("-- foo", "-- bar", " --baz"))
is_comment <- function(x) {
  x |> trimws() |> substr(start = 0, stop = 2) == "--"
}

#' Test for definition
#' @param x Character
#' @return Logical
#' @examples
#' is_definition(c("a: foo", "b : blah", "c -> b*", "-- a: d"))
#' is_definition("a: foo::bar") # => TRUE
is_definition <- function(x) {
  ! is_comment(x) & sub_count(x, ":") >= 1 & sub_count(x, "~") == 0 & sub_count(x, "->") == 0 & sub_count(x, "^[ ]*[a-zA-Z][a-zA-Z0-9_-]*[*]?[ ]*:", FALSE) == 1
}

#' Default test predicate for invalid vector elements.
#'
#' This default assumes vectors are characters, but other
#' invalid predicates can do otherwise.
#' @param x Character.
#' @return Logical.
is_default_invalid = function(x) {
  x %in% c("", NA)
}

#' Remove invalid entries from a vector.
#' @param x Vector.
#' @param invalid Vector.
#' @return Vector.
remove_invalid = function(x, invalid = is_default_invalid) {
  x[!is_default_invalid(x)]
}

#' Directed graph inputs.
#' @param x Character.
#' @return Character.
#' @importFrom stringr str_extract str_trim str_split str_remove
dg_ins = function(x) {
  stopifnot(is.character(x))
  y = str_extract(x, "^[^<>]+")
  y <- str_remove(y, "[-]+$")
  y <- str_trim(y)
  y <- str_split(y, pattern = " ")
  lapply(y, remove_invalid)
}

#' Return the kind of relationship.
#'
#' Use this function to handle
#' @param x Character.
#' @return Character.
#' @importFrom stringr str_extract
dg_bridge = function(x) {
  stopifnot(all(has_one_bridge(x)))
  str_extract(x, "[<>-]{2,3}")
}

#' Test whether a string has one and only one bridge.
#' @param x Character dependency.
#' @return Logical.
#' @importFrom stringr str_extract_all
has_one_bridge = function(x) {
  stopifnot(is.character(x))
  bs = str_extract_all(x, "[<>-]{2,3}")
  vapply(bs, length, 1L) == 1L
}

#' Directed graph outputs
#' @param x Character.
#' @return Character.
#' @importFrom stringr str_extract str_trim str_split str_remove
dg_outs = function(x) {
  x <- as.character(x)
  y = str_extract(x, "(?<=[<>-])[^<>]+$")
  y <- str_remove(y, "^[-]+")
  y <- str_trim(y)
  y <- str_split(y, pattern = " ")
  lapply(y, remove_invalid)
}

#' Build a data frame version of an edgelist.
#'
#' This is a wrapper around tidyr::expand_grid.
#'
#' @param x Character reference.
#' @param y Character reference.
#' @importFrom stringr str_detect
#' @importFrom tidyr expand_grid
from_to = function(x, y) {
  stopifnot(!any(x %in% y),
            !any(y %in% x),
            all(!is.na(x)),
            all(!is.na(y)),
            all(!str_detect(x, "[<>]")),
            all(!str_detect(y, "[<>]")))
  expand_grid(from = x, to = y)
}

#' Given a list of dependencies, produce a an edge list.
#' @param x Character dependency.
#' @return Matrix.
#' @importFrom tibble tibble
#' @importFrom dplyr bind_rows distinct
#' @export
dg_edgelist = function(x) {
  ins = dg_ins(x)
  outs = dg_outs(x)
  bs = dg_bridge(x)
  n = length(ins)
  m = length(outs)
  stopifnot(n == m)
  cmbs = lapply(seq_len(n), function(j) {
    i = ins[[j]]
    o = outs[[j]]
    b = bs[[j]]
    if(b %in% c("->", "--")) {
      return(from_to(i, o))
    }
    if(b == "<-") {
      return(from_to(o, i))
    }
    if(b == "<->") {
      return(bind_rows(from_to(i, o), from_to(o, i)))
    }
    tibble()
  })
  cmbs <- bind_rows(cmbs)
  as.matrix(distinct(cmbs))
}

#' Test if something could be in dg format
#' @param x Character
#' @return Logical
is_dg_valid <- function(x) {
  is_comment(x) | is_dg_definition(x) | (sub_count(x, "->") == 1 & sub_count(x, "[^ ]+", FALSE) == 3)
}


#' Test for definition
#' @param x Character
#' @return Logical
#' @examples
#' is_dg_definition(c("a: foo", "b : blah", "c -> b", "-- a: d"))
#' is_dg_definition("a*: foo::bar") # => FALSE
is_dg_definition <- function(x) {
  ! is_comment(x) & sub_count(x, ":") >= 1 & sub_count(x, "^[ ]*[*][ ]*:") == 0 & sub_count(x, "^[ ]*[a-zA-Z][a-zA-Z0-9_-]*[ ]*:", FALSE) == 1
}

#' Compute the definition metadata as a data frame
#' @param statement Character
#' @return Data Frame
#' @importFrom tibble tibble
#' @importFrom dplyr bind_rows
#' @export
dg_definition <- function(statement) {
  stopifnot(all(is_definition(statement)))
  bind_rows(lapply(statement, function(x) {
    y = x |> strsplit(split = ":", fixed = TRUE) |> unlist() |> trimws()
    tibble(statement = x, symbol = y[1], hint = y[2])
  }))
}

#' Read in directed graph data format
#'
#' @family Network Format
#' @param path Character
#' @return Graph object
#' @export
#' @importFrom igraph graph_from_edgelist
#' @examples
#' read_dg(c("A -> B", "-- this is a test", "B -> C"))
#'
read_dg <- function(path) {
  # TODO: This should also include the definitions capability that exists for bg networks
  # TODO: in addition to comments.
  rpath = if(length(path) == 1 && file.exists(path)) {
    readLines(path)
  } else {
    stopifnot(all(is_dg_valid(path)))
    path
  }
  is_def = is_dg_definition(rpath)
  rdefs <- rpath[is_def]
  rpath <- rpath[! (is_comment(rpath) | is_def)]
  EL = dg_edgelist(rpath)
  g = graph_from_edgelist(EL)
  if(length(rdefs) > 0) {
    def = dg_definition(rdefs) |> filter(symbol %in% V(g)$name)
    dups = duplicated(def$symbol)
    if(any(dups)) {
      warning("The following symbols have duplicate definitions from which only the last was saved:\n",
              paste(def$symbol[which(dups)], collapse = ", "))
    }
    if(nrow(def) > 0) {
      g <- g |> set_vertex_attr(name = "hint", index = def$symbol, value = def$hint)
    }
  }
  g
}

is_node_frame = function(x) {
  if(!is.data.frame(x)) {
    return(FALSE)
  }
  nm = names(x)
  "reference" %in% nm
}

is_edge_frame = function(x) {
  if(!is.data.frame(x)) {
    return(FALSE)
  }
  all(c("from", "to") %in% names(x))
}

#' Extract the names of the data frame which aren't from a node frame or an edge frame.
#' @param x Data Frame.
#' @return Character.
dec_attributes = function(x) {
  nm = names(x)
  nm[! nm %in% c("from", "to", "index", "reference")]
}

#' Convert an igraph into a family edge list.
#' @param x Graph.
#' @return Data Frame
#' @importFrom tibble as_tibble
#' @importFrom igraph as_edgelist
#' @importFrom dplyr select mutate row_number
#' @export
dg_edge_census = function(x, index = FALSE) {
  y = as_edgelist(x)
  colnames(y) <- c("from", "to")
  y <- as_tibble(y)
  if(!index) {
    return(y)
  }
  y <- mutate(y, index = row_number())
  select(y, index, from, to)
}

#' Get a table of nodes.
#' @param x Graph.
#' @param index Logical(1).
#' @return Data Frame.
#' @importFrom igraph V
#' @importFrom tibble tibble
#' @export
dg_node_census = function(x, index = FALSE) {
  v = V(x)
  if(index) {
    tibble(index = seq_along(v), reference = names(v))
  } else {
    tibble(reference = names(v))
  }
}

#' Decorate a graph with attributes taken from a data frame.
#'
#' @param x Graph igraph object.
#' @param data Data Frame with attributes.
#' @return Graph tree.
#' @importFrom dplyr inner_join
#' @importFrom igraph set_vertex_attr set_edge_attr is_igraph
#' @export
dg_decorate = function(x, data) {
  stopifnot(is_igraph(x))
  if(is_node_frame(data)) {
    ncens = dg_node_census(x, index = TRUE)
    y = inner_join(ncens, data, by = "reference")
    idx = y$index
    atts = dec_attributes(data)
    for(att in atts) {
      z = y[[att]]
      stopifnot(is.vector(z))
      x <- set_vertex_attr(graph = x, name = att, index = idx, value = z)
    }
  }
  if(is_edge_frame(data)) {
    stopifnot(! "index" %in% names(data))
    ecens = dg_edge_census(x, index = TRUE)
    y = inner_join(ecens, data, by = c("from", "to"))
    idx = y$index
    atts = dec_attributes(data)
    for(att in atts) {
      z = y[[att]]
      stopifnot(is.vector(z))
      x <- set_edge_attr(graph = x, name = att, index = idx, value = z)
    }
  }
  x
}

#' Generate all permutations of length 2.
#' @param x Vector.
#' @return Matrix[2,K(K-1)]
perm2 = function(x) {
  y = combn(x, 2)
  z = rbind(y[2,,drop=FALSE], y[1,,drop=FALSE])
  cbind(y, z)
}

#' Expand details of a network by filling them in from a variable node.
#'
#' This creates a way of moving between different levels of abstraction.
#'
#' There are two cases: one where there are no predefined outputs and the other more
#' general case where there are both predefined inputs and outputs.
#'
#' TODO:
#'
#' Verify that attributes can also be joined as expected.
#' @param abstract Graph which should give the high level picture.
#' @param specific Graph which should give the low level picture of one particular piece of the pie.
#' @return Graph which has more detail but is also therefore more cluttered.
#' @importFrom igraph V intersection union difference graph_from_edgelist is_named
#' @export
expand_detail = function(abstract, specific) {
  stopifnot(is_named(abstract), is_named(specific))
  input_output = names(V(intersection(abstract, specific, keep.all.vertices = FALSE)))
  n_shared_vertices = length(input_output)
  stopifnot(n_shared_vertices > 0)
  if(n_shared_vertices == 1) {
    union(abstract, specific, byname = TRUE)
  } else {
    edges_to_delete = graph_from_edgelist(t(perm2(input_output)))
    sans_abstract = difference(abstract, edges_to_delete)
    union(sans_abstract, specific, byname = TRUE)
  }
}

#' Build an edge list for a bipartite graph
#' @param x Character[m]
#' @importFrom stringr str_extract str_trim str_sub str_split
#' @return Matrix[n,2]
dg_bipartite_edgelist <- function(x) {
  # TODO:
  # Needs error checking
  xs <- x
  rm(x)
  parts = lapply(xs, function(x) {
    tag = x |>
      str_extract(pattern = "^[^:]+") |>
      str_trim()
    frm = x |>
      str_extract(pattern = ":[^>]+") |>
      str_sub(start= 2, end = -2) |>
      str_trim() |>
      str_split(pattern = " ", simplify = TRUE) |>
      as.vector()
    to  = x |>
      str_extract(">.*$") |>
      str_sub(start = 2, end = -1) |>
      str_trim() |>
      str_split(pattern = " ", simplify = TRUE) |>
      as.vector()

    A = cbind(frm, tag)
    B = cbind(tag, to)
    rbind(A, B)
  })
  do.call(rbind, parts)
}

#' Get tag names from graphs
#' @param x Character[N]
#' @return Character[N]
#' @importFrom stringr str_extract
tag_names <- function(x) {
  str_extract(x, pattern = "^[^:]+")
}

#' Assign type with TRUE for tag and FALSE otherwise
#' @param name[N] Character attribute of network
#' @param tag Character[K] where K is the number of tags.
#' @return Logical[N]
#' @seealso tag_names
assign_type <- function(name, tag) {
  name %in% tag
}

# Original

#' Form a bipartite network from a bunch of "tagged" "transformations"
#'
#' The assumption is that looks something like "tag: R1 R2 -> P1 P2".
#' @seealso \code{read_bg} which is a simpler format with a bit less concision
#' @param x Character
#' @return IGraph
#' @importFrom igraph graph_from_edgelist V<-
#' @export
dg_bipartite_graph <- function(x) {
  y = dg_bipartite_edgelist(x)
  net = graph_from_edgelist(y)
  V(net)$type <- assign_type(V(net)$name, tag_names(x))
  net
}

#' Test if valid tagged bipartite graph notation
#' @param x Character
#' @return Logical
is_tbg_valid <- function(x) {
  is_comment(x) | is_definition(x) | sub_count(x, ":") == 1 & sub_count(x, "->") == 1
}

#' Read in network data notated in tagged bipartite graph format
#' @param path Character
#' @return Graph
#' @importFrom stringr str_replace_all fixed
#' @examples
#' g = read_tbg("foo: A + B + C -> D + E")
#' @export
read_tbg <- function(path) {
  rpath = if(length(path) == 1 && file.exists(path)) {
    readLines(path)
  } else {
    stopifnot(all(is_tbg_valid(path)))
    path
  }
  rpath <- rpath[! (is_comment(rpath) | is_definition(rpath))]
  rpath <- str_replace_all(rpath, fixed(" + "), " ")
  dg_bipartite_graph(rpath)
}
