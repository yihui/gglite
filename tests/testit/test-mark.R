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

assert('mark formulas set layer encodings with pipes and deferred modifiers', {
  p = g2(mtcars, wt ~ cyl)
  point = p |> mark_point(hp ~ mpg, data = mtcars,
                           encode = list(color = 'gear'))
  layer = point$layers[[1]]
  (layer$encode %==% list(color = 'gear', y = 'hp', x = 'mpg'))
  (point$aesthetics %==% p$aesthetics)
  ((p + mark_point(hp ~ mpg, color = ~ gear))$layers[[1]] %==%
     (p |> mark_point(hp ~ mpg) |> encode(color = ~ gear))$layers[[1]])
  ((p |> mark_line(~ mpg))$layers[[1]]$encode %==% list(x = 'mpg'))
  (has_error(p + mark_line(hp ~ mpg, encode = list(x = 'wt'))))
  (has_error(p |> mark_point(hp ~ mpg, x = ~ wt)))
  (has_error(p |> mark_point(data = ~ mpg)))
  (has_error(p |> mark_point(encode = ~ mpg)))
  ((p + mark_('point', hp ~ mpg))$layers[[1]]$encode %==%
     list(y = 'hp', x = 'mpg'))
  ((p |> mark_line_x(~ mpg, data = mtcars))$layers[[1]]$encode %==%
     list(x = 'mpg'))
  ((p + mark_sunburst(hp ~ mpg))$layers[[1]]$encode %==%
     list(y = 'hp', x = 'mpg'))
  ((p + mark_beeswarm(hp ~ mpg))$layers[[1]]$encode %==%
     list(y = 'hp', x = 'mpg'))
  (has_error(p |> mark_point(hp ~ mpg | cyl)))
  (has_error(p |> mark_point(hp ~ mpg | 0)))
})

assert('named formula mappings coexist with ordinary mark options', {
  p = g2(mtcars)
  chart = p |> mark_point(x = ~ mpg, color = ~ cyl, y = 10, key = 'points')
  layer = chart$layers[[1]]
  (layer$encode %==% list(x = 'mpg', color = 'cyl'))
  (layer$y %==% 10)
  (layer$key %==% 'points')
  (sort(names(build_config(chart)$data$value)) %==% c('cyl', 'mpg'))
})

assert('link endpoints can use multi-field formulas', {
  df = data.frame(x = 1:3, x1 = 2:4, y = 3:5, y1 = 4:6, unused = 0)
  p = g2(df)
  explicit = p |> mark_link() |>
    encode(x = c('x', 'x1'), y = c('y', 'y1'))
  piped = p |> mark_link() |> encode(x = ~ x + x1, y = ~ y + y1)
  inline = p + mark_link(x = ~ x + x1, y = ~ y + y1)
  (build_config(piped) %==% build_config(explicit))
  (build_config(inline) %==% build_config(explicit))
  (sort(names(build_config(inline)$data$value)) %==% c('x', 'x1', 'y', 'y1'))
})

assert('link marks get a default stroke unless color is mapped', {
  df = data.frame(
    x = 1:3, y = 3:5, xend = 2:4, yend = 4:6, group = c('a', 'b', 'a')
  )
  p = g2(df, y ~ x) |> mark_link(x = ~ x + xend, y = ~ y + yend)
  (build_config(p)$children[[1]]$style$stroke %==% '#1783FF')
  (build_config(p |> style_mark(lineWidth = 2))$children[[1]]$style$stroke %==%
    '#1783FF')
  (build_config(p |> style_mark(stroke = 'red'))$children[[1]]$style$stroke %==%
    'red')
  mapped = g2(df, y ~ x, color = ~ group) |>
    mark_link(x = ~ x + xend, y = ~ y + yend)
  (is.null(build_config(mapped)$children[[1]]$style$stroke))
})

assert('density formula mappings behave like encode()', {
  p = g2(iris)
  expected = p |> mark_density() |>
    encode(x = ~ Sepal.Width, color = ~ Species)
  (build_config(p |> mark_density(~ Sepal.Width, color = ~ Species)) %==%
     build_config(expected))
  (build_config(p + mark_density(x = ~ Sepal.Width, color = ~ Species)) %==%
     build_config(expected))
  p = g2(iris, ~ Sepal.Length)
  (build_config(p |> mark_density(~ Sepal.Width)) %==%
     build_config(p |> mark_density() |> encode(x = ~ Sepal.Width)))
})

assert('reference positions work with pipes and deferred modifiers', {
  p = g2(mtcars, hp ~ mpg) |> mark_point()
  line = p |> mark_line_y(150, y = 10, width = 300)
  layer = line$layers[[2]]
  (layer$data$value[[1]]$y %==% 150)
  (layer$encode$y %==% 'y')
  (layer$y %==% 10)
  (layer$width %==% 300)
  ((p + mark_line_y(150))$layers[[2]] %==% (p |> mark_line_y(150))$layers[[2]])
  ((p + mark_line_x(20))$layers[[2]] %==% (p |> mark_line_x(20))$layers[[2]])
  rect = p + mark_range(c(15, 25), c(100, 200))
  (rect$layers[[2]]$data$value[[1]] %==%
     list(x = c(15, 25), y = c(100, 200)))
  (rect$layers[[2]]$encode %==% list(x = 'x', y = 'y'))
  ((p + mark_range_x(c(15, 25)))$layers[[2]] %==%
     (p |> mark_range_x(c(15, 25)))$layers[[2]])
  ((p + mark_range_y(c(100, 200)))$layers[[2]] %==%
     (p |> mark_range_y(c(100, 200)))$layers[[2]])
})

assert('reference shortcuts preserve named mark options and reject conflicts', {
  p = g2(mtcars, hp ~ mpg)
  layer = (p |> mark_line_y(150, size = 5, x = 20,
                            encode = list(color = 'cyl')))$layers[[1]]
  (layer$size %==% 5)
  (layer$x %==% 20)
  (layer$encode %==% list(color = 'cyl', y = 'y'))
  data = data.frame(y = 150)
  layer = (p |> mark_line_y(data = data, encode = list(y = 'y')))$layers[[1]]
  (layer$data %==% data)
  (layer$encode %==% list(y = 'y'))
  (has_error(p |> mark_line_y(150, data = data)))
  (has_error(p |> mark_line_y(150, encode = list(y = 'hp'))))
  (has_error(p |> mark_range(c(1, 2))))
  (has_error(p |> mark_range_y(c(1, 2, 3))))
})

assert('gauge data can be supplied as an unnamed number or object', {
  p = g2()
  value = list(target = 120, total = 400, name = 'score',
               thresholds = c(100, 200, 400))
  gauge = p |> mark_gauge(value, width = 300)
  (gauge$layers[[1]]$data$value %==% value)
  (gauge$layers[[1]]$width %==% 300)
  ((p + mark_gauge(value))$layers[[1]] %==% (p |> mark_gauge(value))$layers[[1]])
  ((p + mark_gauge(0.6))$layers[[1]]$data %==% 0.6)
  ((p |> mark_gauge(data = 0.6))$layers[[1]]$data %==% 0.6)
  (has_error(p |> mark_gauge(0.6, data = 0.3)))
  (has_error(p |> mark_gauge(c(0.2, 0.6))))
  (has_error(p |> mark_gauge(list(0.6))))
})

assert('connector endpoints work with pipes and deferred modifiers', {
  p = g2(data.frame(x = c('A', 'B'), y = c(3, 7)), y ~ x)
  connector = p |> mark_connector(c('A', 'B'), c(3, 7), x = 20)
  mark = connector$layers[[1]]
  (mark$data$value[[1]] %==% list(x = 'A', x1 = 'B', y = 3, y1 = 7))
  (mark$encode %==% list(x = 'x', x1 = 'x1', y = 'y', y1 = 'y1'))
  (mark$x %==% 20)
  ((p + mark_connector(c('A', 'B'), c(3, 7)))$layers[[1]] %==%
     (p |> mark_connector(c('A', 'B'), c(3, 7)))$layers[[1]])
  (has_error(p |> mark_connector(c('A', 'B'))))
  (has_error(p |> mark_connector(c('A', 'B'), c(3, 7), data = mtcars)))
  (has_error(p |> mark_connector(c('A', 'B'), c(3, 7),
                                 encode = list(y1 = 'y'))))
})
