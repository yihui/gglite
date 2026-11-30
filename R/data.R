#' Inline Data for a Mark
#'
#' Construct a G2 inline data source from a value or named fields. Use `.array`
#' to wrap the value in an array, for example when providing a single record.
#'
#' @param ... One unnamed value, or named fields of an object.
#' @param .array Whether to wrap the value in an array.
#' @return A G2 inline data specification.
#' @export
#' @examples
#' p = g2(mtcars, hp ~ mpg)
#' p |> mark_line_y(data = inline_data(y = 150, .array = TRUE)) |>
#'   encode(y = ~ y) |> style_mark(stroke = 'red')
inline_data = function(..., .array = FALSE) {
  args = list(...)
  nms = names(args)
  if (!length(args) || (length(args) > 1 && is.null(nms)) ||
      (!is.null(nms) && any(!nzchar(nms))))
    stop("Supply one unnamed value or named fields")
  if (!is.logical(.array) || length(.array) != 1L || is.na(.array))
    stop("'.array' must be TRUE or FALSE")
  value = if (is.null(nms)) args[[1]] else args
  if (is.data.frame(value))
    stop('Pass data frames directly to the mark')
  list(type = 'inline', value = if (.array) list(value) else value)
}

#' Inline Graph Data
#'
#' Construct inline graph data from a character vector of node IDs or a node
#' data frame, and a data frame of links.
#'
#' @param nodes A character vector of node IDs or a data frame.
#' @param links A data frame of links.
#' @return A G2 inline data specification.
#' @export
#' @examples
#' nodes = c('A', 'B', 'C')
#' links = data.frame(source = c('A', 'B'), target = c('B', 'C'))
#' g2() |> mark_force_graph(data = graph_data(nodes, links))
graph_data = function(nodes, links) {
  if (is.character(nodes)) nodes = data.frame(id = nodes)
  if (!is.data.frame(nodes) || !is.data.frame(links))
    stop(
      "'nodes' must be a character vector or data frame and 'links' a data frame"
    )
  rows = function(x) {
    if (!nrow(x)) return(character())
    lapply(seq_len(nrow(x)), function(i) as.list(x[i, , drop = FALSE]))
  }
  inline_data(nodes = rows(nodes), links = rows(links))
}
