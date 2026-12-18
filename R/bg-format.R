

#' We define a comment line as something starting with two hyphens
#' @param x Character statement
#' @return Logical
#' @examples
#' \dontrun{
#' is_bg_comment(c("-- foo", "-- bar", " --baz"))
#' }
is_bg_comment <- function(x) {
  x |> trimws() |> substr(start = 0, stop = 2) == "--"
}

#' Count the number of substring patterns in the string
#' @param x Character
#' @param pattern Character(1)
#' @param fixed Logical(1)
#' @return Integer
#' @examples
#' sub_count(c("a -> b -> c", "a - b"), "- ")
sub_count <- function(x, pattern, fixed = TRUE) {
  stopifnot(length(pattern) == 1, length(fixed) == 1, is.logical(fixed))
  if(length(x) == 0) {
    return(integer())
  }
  vapply(x, function(y) {
    matches <- gregexpr(pattern, text = y, fixed = fixed)
    sum(unlist(matches) > 0)
  }, 1L, USE.NAMES = FALSE)
}

#' Test whether the line could plausibly be a statement
#'
#' This is not a definitive test yet.
#' @param x Character
#' @return Logical
#' @examples
#' \dontrun{
#' is_bg_statement(c("a -> b*", "a -> b -> c", "foo --> bar", "-- foo", "a* -> b"))
#' # => T F F F T
#' }
is_bg_statement <- function(x) {
  ! is_bg_comment(x) & sub_count(x, "-") == 1 & sub_count(x, "->") == 1 & sub_count(x, "*") == 1 & sub_count(x, "[a-zA-Z0-9_-]+", fixed = FALSE) == 3
}

is_bg_statement_undirected <- function(x) {
  ! is_comment(x) & sub_count(x, "~") == 1 & sub_count(x, "*") == 1 & sub_count(x, "[a-zA-Z0-9_~-]+", fixed = FALSE) == 3
}

#' Test whether things look valid
#' @param x Character
#' @return Logical
#' @examples
#' \dontrun{
#' is_bg_valid(c(" a -- b", "-- a -- b", "a -> b*", "a* -> b", "a: b"))
#' }
is_bg_valid <- function(x) {
  is_bg_comment(x) | is_bg_definition(x) | is_bg_statement(x)
}

#' Test whether things look valid
#' @param x Character
#' @return Logical
#' @examples
#' is_bg_valid(c(" a -- b", "-- a -- b", "a -> b*", "a* ~ b", "a: b"))
is_bg_valid_undirected <- function(x) {
  is_bg_comment(x) | is_bg_definition(x) | is_bg_statement_undirected(x)
}

#' Test for operator
#' @param x Character string of symbols
#' @return Logical
is_bg_operand <- function(x) {
  grepl("*", x, fixed = TRUE)
}

#' Test for definition
#' @param x Character
#' @return Logical
#' @examples
#' \dontrun{
#' is_bg_definition(c("a: foo", "b : blah", "c -> b*", "-- a: d"))
#' is_bg_definition("a: foo::bar") # => TRUE
#' }
is_bg_definition <- function(x) {
  ! is_bg_comment(x) & sub_count(x, ":") >= 1 & sub_count(x, "^[ ]*[a-zA-Z][a-zA-Z0-9_-]*[*]?[ ]*:", FALSE) == 1
}

#' Compute the definition metadata as a data frame
#' @param statement Character
#' @return Data Frame
#' @importFrom tibble tibble
#' @export
bg_definition <- function(statement) {
  stopifnot(all(is_bg_definition(statement)))
  bind_rows(lapply(statement, function(x) {
    y = x |> strsplit(split = ":", fixed = TRUE) |> unlist() |> trimws()
    o = is_bg_operand(y[1])
    tibble(statement = x, symbol = y[1], hint = y[2], is_operand = o)
  }))
}

#' Generate the symbol
#' @param x Character
#' @return Data Frame with columns statement, operation, operand, operand_first
#' @importFrom dplyr bind_rows
#' @importFrom tibble tibble
#' @export
bg_symbol <- function(statement) {
  bind_rows(lapply(statement, function(x) {
    y = x |> strsplit(split = "->", fixed = TRUE) |> unlist() |> trimws()
    o = is_bg_operand(y)
    tibble(statement = x, operation = y[!o], operand = y[o], operand_first = which(o) == 1)
  }))
}

#' Read a file in bg format
#'
#' The \code{".bg"} format takes another direction towards reading
#' in a bipartite graph. Instead of tagging multi-operand lines to indicate
#' operations (an approach which imitates certain legacy notations), we stick with
#' the simplest possible notation and extend it with the notion of a bipartite
#' network through the use of a suffix like in \code{foo*} which indicates an
#' operand instead of an operator.
#' @param path Character
#' @param rename_type Logical(1)
#' @return Graph
#' @importFrom dplyr filter
#' @importFrom stringr str_replace
#' @importFrom igraph graph_from_edgelist set_vertex_attr vertex_attr V
#' @family Network Format
#' @examples
#' read_bg("A -> B")
#' \dontrun{
#' # Demonstrate the current limitation that we can only handle one definition for now
#' # This could be fixed by saving a list with all of them, or by being clever and concatenating
#' # sentences.
#' read_bg(c("A*: a thing", "B: another thing", "B: another thing but twice", "A* -> B"))
#' # Show a nice error message giving line or statement which is broken
#' read_bg(c("A* -- B", "B -> C*"))
#' }
#' @export
read_bg <- function(path, rename_type = FALSE, alternate = "*") {
  # TODO: should also add in definitions for each node which are reused
  # TODO: whether in the operand or operator context. The definition line
  # TODO: specifies a default for how to think about the object. If it
  # TODO: can be used as an operation or not. If it cannot, then give it
  # TODO: a suffix*. Otherwise, don't. For those without, we must consider
  # TODO: those as either, so we should augment the graph with edges
  # TODO: between those objects which are used in both contexts.
  rpath = if(length(path) == 1) {
    if(file.exists(path)) {
      readLines(path)
    } else {
      if(is_bg_statement(path |> str_replace_all(fixed(alternate), "*"))) {
        warning("The input is being interpretted as a single statement network. This is unusual!")
        path

      } else {
        stop("The input path does not exist or is an invalid statement!\n", path)
      }
    }
  } else {
    path
  }
  # Allow a special symbol other than *
  rpath <- str_replace_all(rpath, fixed(alternate), "*")
  # remove empty lines from consideration
  rpath <- rpath[nchar(trimws(rpath)) > 0]
  # remove duplicate entries
  rpath <- unique(rpath)
  valid = is_bg_valid(rpath) | is_bg_valid_undirected(rpath)
  if(! (all(valid))) {
    stop("Atleast one statement in your network specification is invalid!\n",
         paste("Line:", which(!valid),
               collapse = ", "))
  }

  rpath <- trimws(rpath)
  is_def = is_bg_definition(rpath)
  rdefs <- rpath[is_def]
  rpath <- rpath[! (is_comment(rpath) | is_definition(rpath))]
  stopifnot(length(rpath) > 0)
  is_undirected = is_bg_statement_undirected(rpath)
  if(any(is_undirected)) {
    stopifnot(all(is_undirected))
    rpath <- str_replace(rpath, "~", "->")
  }
  elpath = dg_edgelist(rpath)
  g = graph_from_edgelist(elpath, directed = ! any(is_undirected))
  if(length(rdefs) > 0) {
    def = bg_definition(rdefs) |> filter(symbol %in% V(g)$name)
    dups = duplicated(def$symbol)
    if(any(dups)) {
      warning("The following symbols have duplicate definitions from which only the last was saved:\n",
              paste(def$symbol[which(dups)], collapse = ", "))
    }
    if(nrow(def) > 0) {
      g <- g |> set_vertex_attr(name = "hint", index = def$symbol, value = def$hint)
    }
  }
  vertex_attr(g, "type") <- ifelse(grepl("[*]$", V(g)$name), "*", "")
  if(rename_type) {
    V(g)$name <- gsub("[*]$", "", V(g)$name)
  }
  g
}
