library(testit)

assert('mark_point() and mark_line() add layers', {
  chart = g2() |> mark_point() |> mark_line()
  (length(chart$layers) %==% 2L)
  (chart$layers[[1]]$type %==% 'point')
  (chart$layers[[2]]$type %==% 'line')
})

assert('mark_point() defaults to solid shape and respects user override', {
  chart = g2(mtcars, x = 'mpg', y = 'hp') |> mark_point()
  (chart$layers[[1]]$style$shape %==% 'point')
  chart2 = g2(mtcars, x = 'mpg', y = 'hp') |>
    mark_point(style = list(shape = 'hollow'))
  (chart2$layers[[1]]$style$shape %==% 'hollow')
  chart3 = g2(mtcars, x = 'mpg', y = 'hp') |>
    mark_point(style = list(opacity = 0.5))
  (chart3$layers[[1]]$style$shape %==% 'point')
  (chart3$layers[[1]]$style$opacity %==% 0.5)
})

assert('interval color maps mark data and overrides chart color', {
  df = data.frame(
    rating = c('G', 'EX'), n = c(1504, 520),
    bar_fill = c('black', 'grey'), other = c('a', 'b')
  )
  p = g2(df, n ~ rating, color = ~ other)
  chart = p |>
    mark_interval(color = 'bar_fill') |>
    scale_color(domain = c('black', 'grey'), range = c('#000000', '#BEBEBE'))
  config = build_config(chart)
  (config$children[[1]]$encode$color %==% 'bar_fill')
  (config$data$value$bar_fill %==% df$bar_fill)
  (config$children[[1]]$scale$color$range %==% c('#000000', '#BEBEBE'))
  deferred = p + mark_interval(color = ~ bar_fill)
  (build_config(deferred)$children[[1]]$encode$color %==% 'bar_fill')
})

assert('interval color respects mark data and explicit encoding', {
  df = data.frame(x = c('a', 'b'), y = c(1, 2), group = c('u', 'v'))
  chart = g2() |> mark_interval(
    data = df, encode = list(x = 'x', y = 'y'), color = ~ group
  )
  config = build_config(chart)
  (config$children[[1]]$encode %==% list(x = 'x', y = 'y', color = 'group'))
  (config$children[[1]]$data$value$group %==% df$group)
  (has_error(mark_interval(color = 'group', encode = list(color = 'x'))))
  (has_error(mark_interval(color = ~ x + y)))
})
