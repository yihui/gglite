library(testit)

assert('component functions set chart options', {
  chart = g2(mtcars, x = 'mpg', y = 'hp') |>
    mark_point() |>
    theme_('dark') |>
    axis_('x', title = 'MPG') |>
    legend_('color', position = 'right') |>
    titles('Cars')
  (chart$theme$type %==% 'dark')
  # axis after mark goes to mark level
  (chart$layers[[1]]$axis$x$title %==% 'MPG')
  (chart$legends$color$position %==% 'right')
  (chart$chart_title %==% 'Cars')
})

assert('titles() with subtitle works', {
  chart = g2(mtcars, hp ~ mpg) |>
    titles('Motor Trend Cars', subtitle = 'mpg vs hp')
  (chart$chart_title$title %==% 'Motor Trend Cars')
  (chart$chart_title$subtitle %==% 'mpg vs hp')
})

assert('labels.g2() adds labels to last mark', {
  df = data.frame(x = c('A', 'B'), y = c(1, 2))
  chart = g2(df, y ~ x) |> mark_interval() |> labels(text = ~ y)
  (length(chart$layers[[1]]$labels) %==% 1L)
  (chart$layers[[1]]$labels[[1]]$text %==% 'y')
})

assert('labels() still dispatches to base R for non-g2 objects', {
  result = labels(lm(hp ~ mpg, data = mtcars))
  (is.character(result))
})

assert('axis_x() and axis_y() are shortcuts', {
  chart = g2() |> mark_point() |>
    axis_x(title = 'X') |> axis_y(title = 'Y')
  # after mark, axis goes to mark level
  (chart$layers[[1]]$axis$x$title %==% 'X')
  (chart$layers[[1]]$axis$y$title %==% 'Y')
})

assert('legend_color() is shortcut for legend_(color)', {
  chart = g2() |> mark_point() |> legend_color(position = 'right')
  (chart$legends$color$position %==% 'right')
})

assert('slider_x() and scroll_y() are shortcuts', {
  chart = g2() |> mark_point() |> slider_x() |> scroll_y()
  (isTRUE(chart$sliders$x))
  (isTRUE(chart$scrollbars$y))
})

assert('mark tooltip and layout verbs configure only the latest mark', {
  chart = g2(mtcars, hp ~ mpg) |>
    mark_point() |> tooltip_mark(FALSE) |>
    mark_line() |> tooltip_mark(channel = 'y', name = 'Power') |>
    layout_mark(nodeAlign = 'center') |>
    tooltip(shared = TRUE)
  cfg = build_config(chart)
  (isFALSE(cfg$children[[1]]$tooltip))
  (cfg$children[[2]]$tooltip %==% list(channel = 'y', name = 'Power'))
  (cfg$children[[2]]$layout$nodeAlign %==% 'center')
  (isTRUE(cfg$interaction$tooltip$shared))
  deferred = g2(mtcars, hp ~ mpg) + mark_point() + tooltip_mark(FALSE)
  (isFALSE(build_config(deferred)$children[[1]]$tooltip))
})

assert('mark tooltip fields are retained in mark-level data', {
  df = data.frame(x = 1:3, y = 4:6, label = letters[1:3], unused = 1:3)
  chart = g2() |> mark_point(data = df) |>
    encode(x = ~ x, y = ~ y) |> tooltip_mark(field = 'label')
  data = build_config(chart)$children[[1]]$data$value
  (data$label %==% df$label)
  (!('unused' %in% names(data)))
})

assert('tooltip title and items compose with an existing mark tooltip', {
  chart = g2(mtcars, hp ~ mpg) |> mark_point() |>
    tooltip_mark(channel = 'y', name = 'Power') |>
    tooltip_title(channel = 'x') |>
    tooltip_item(field = 'wt', name = 'Weight')
  cfg = build_config(chart)
  tip = cfg$children[[1]]$tooltip
  (tip$title$channel %==% 'x')
  (tip$items[[1]] %==% list(channel = 'y', name = 'Power'))
  (tip$items[[2]] %==% list(field = 'wt', name = 'Weight'))
  ('wt' %in% names(cfg$data$value))
})
