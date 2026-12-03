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
  list(type = 'inline', value = list(nodes = rows(nodes), links = rows(links)))
}
