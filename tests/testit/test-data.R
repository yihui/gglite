library(testit)

assert('inline_data() creates single records and nested data', {
  data = inline_data(x = c(1, 2), .array = TRUE)
  (data$value[[1]]$x %==% c(1, 2))
  tree = list(name = 'root', children = list(list(name = 'leaf')))
  (inline_data(tree)$value %==% tree)
  (inline_data(tree, .array = TRUE)$value[[1]] %==% tree)
  (has_error(inline_data(1, 2)))
})

assert('graph data and node labels are usable by graph marks', {
  edges = data.frame(source = 'A', target = 'B')
  chart = g2() |> mark_force_graph(data = graph_data(c('A', 'B'), edges)) |>
    labels_node(text = ~ id)
  mark = build_config(chart)$children[[1]]
  (mark$data$value$nodes[[1]]$id %==% 'A')
  (mark$data$value$links[[1]]$target %==% 'B')
  (mark$nodeLabels[[1]]$text %==% 'id')
  empty = graph_data(character(), edges[FALSE, ])
  json = xfun::tojson(empty)
  (grepl('"nodes": \\[\\]', json))
  (grepl('"links": \\[\\]', json))
})
