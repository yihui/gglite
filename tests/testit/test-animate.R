library(testit)

assert('animation phase verbs compose and preserve existing phases', {
  chart = g2(mtcars, hp ~ mpg) |>
    animate('enter', type = 'fadeIn', duration = 1000) |>
    animate('exit', type = 'fadeOut') |>
    animate('enter', delay = 200)
  cfg = build_config(chart)$children[[1]]$animate
  (cfg$enter %==% list(type = 'fadeIn', duration = 1000, delay = 200))
  (cfg$exit %==% list(type = 'fadeOut'))
  chart = g2(mtcars, hp ~ mpg) + animate('enter', type = 'fadeIn')
  (build_config(chart)$children[[1]]$animate$enter$type %==% 'fadeIn')
  (has_error(g2(mtcars, hp ~ mpg) |> animate('invalid')))
})

assert('animate() sets animation options', {
  chart = g2() |> mark_interval() |>
    animate(enter = list(type = 'fadeIn'))
  (chart$layers[[1]]$animate$enter$type %==% 'fadeIn')
})
