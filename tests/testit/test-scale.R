library(testit)

assert('scale_x() is shortcut for scale_(x)', {
  chart = g2() |> mark_point() |> scale_x(type = 'log')
  # scale after mark goes to mark level
  (chart$layers[[1]]$scale$x$type %==% 'log')
})

assert('domain = levels uses the mapped factor from the source data', {
  d = data.frame(
    x = 1:3,
    group = factor(
      c('second', 'third', 'first'),
      levels = c('third', 'first', 'second', 'unused')
    )
  )
  expected = I(levels(d$group))
  p = g2(d, ~ x, color = ~ group)
  chart = p |> scale_color(domain = levels)
  (chart$scales$color$domain %==% expected)
  chart = p |> mark_density() |>
    scale_x(domain = levels) |> scale_color(domain = levels)
  (chart$layers[[1]]$scale$x$domain %==% expected)
  (chart$layers[[1]]$scale$color$domain %==% expected)
  chart = p |> mark_density() |>
    scale_color(palette = 'category10') |> scale_levels()
  (chart$layers[[1]]$scale$x$domain %==% expected)
  (chart$layers[[1]]$scale$color$domain %==% expected)
  (chart$layers[[1]]$scale$color$palette %==% 'category10')
  chart = p + mark_point() + scale_color(domain = levels)
  (chart$layers[[1]]$scale$color$domain %==% expected)
  chart = p + mark_density() + scale_levels()
  (chart$layers[[1]]$scale$x$domain %==% expected)
  (chart$layers[[1]]$scale$color$domain %==% expected)
  chart = p |> scale_levels()
  (chart$scales$color$domain %==% expected)
  (is.null(chart$scales$x))

  other = data.frame(
    x = 1:2, category = factor(c('b', 'a'), levels = c('b', 'a'))
  )
  chart = p |> mark_point(data = other, color = ~ category) |>
    scale_color(domain = levels)
  (chart$layers[[1]]$scale$color$domain %==% I(c('b', 'a')))
  chart = p |> mark_point(data = other, color = ~ category) |> scale_levels()
  (chart$layers[[1]]$scale$color$domain %==% I(c('b', 'a')))

  single = data.frame(group = factor('only'))
  chart = g2(single, color = ~ group) |> scale_color(domain = levels)
  (has_match(xfun::tojson(build_config(chart)), I('"domain": ["only"]')))

  chart = p |> scale_color(domain = 'levels')
  (chart$scales$color$domain %==% 'levels')
  (is.null(build_config(p |> mark_point())$scale$color))
  domain_error = "'domain = levels' requires a mapped factor column"
  levels_error = "'scale_levels()' requires a mapped factor column"
  (has_error(g2(d, color = ~ x) |> scale_color(domain = levels),
             domain_error, fixed = TRUE))
  (has_error(g2(d) |> scale_color(domain = levels), domain_error, fixed = TRUE))
  (has_error(g2(d, ~ x) |> scale_levels(), levels_error, fixed = TRUE))
  (has_error(p |> mark_point(data = 'https://example.com/data.json') |>
    scale_color(domain = levels), domain_error, fixed = TRUE))
  (has_error(p |> mark_point(data = 'https://example.com/data.json') |>
    scale_levels(), levels_error, fixed = TRUE))
})
