library(testit)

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
