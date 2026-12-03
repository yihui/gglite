#' Configure an Axis
#'
#' Customize the axis for a positional channel (`'x'` or `'y'`). Set to
#' `FALSE` to hide the axis. When called immediately after a `mark_*()`
#' function (or `style_mark()`, `labels()`, etc.), the axis is applied to
#' that mark only, enabling per-mark axis customization for dual-axis charts.
#' Otherwise it applies at the chart level.
#'
#' @param chart A `g2` object.
#' @param channel Positional channel: `'x'` or `'y'`.
#' @param ... Axis options such as `title`, `labelFormatter`, `tickCount`,
#'   `grid`, `position`, etc., or `FALSE` to hide.
#' @return The modified `g2` object.
#' @examples
#' # Chart-level axis titles
#' g2(mtcars, hp ~ mpg) |>
#'   axis_x(title = 'Miles per Gallon') |>
#'   axis_y(title = 'Horsepower')
#'
#' # Dual-axis chart: each mark gets its own axis immediately after mark_*()
#' air = aggregate(cbind(Temp, Wind) ~ Month, data = airquality, FUN = mean)
#' air$Month = month.abb[air$Month]
#' g2(air, x = 'Month') |>
#'   mark_interval() |> encode(y = ~ Temp) |>
#'   scale_y(independent = TRUE) |>
#'   axis_y(title = 'Temperature (°F)') |>
#'   mark_line() |> encode(y = ~ Wind) |>
#'   scale_y(independent = TRUE) |>
#'   axis_y(position = 'right', grid = FALSE, title = 'Wind Speed (mph)')
axis_ = function(chart = NULL, channel, ...) {
  mod = check_chart(axis_, chart, c(if (!missing(channel)) list(channel), list(...)))
  if (!is.null(mod)) return(mod)
  args = list(...)
  is_hide = length(args) == 1 && is.logical(args[[1]])
  val = if (is_hide) args[[1]] else args
  if (mark_ctx(chart)) {
    chart$layers[[length(chart$layers)]]$axis[[channel]] = val
  } else {
    chart$axes[[channel]] = val
  }
  chart
}

#' @rdname axis_
#' @export
axis_x = function(chart = NULL, ...) axis_(chart, 'x', ...)

#' @rdname axis_
#' @export
axis_y = function(chart = NULL, ...) axis_(chart, 'y', ...)

#' Configure a Legend
#'
#' Customize the legend for a visual channel (`'color'`, `'size'`, `'shape'`,
#' `'opacity'`). Set to `FALSE` to hide.
#'
#' @param chart A `g2` object.
#' @param channel Visual channel name.
#' @param ... Legend options such as `position` (`'top'`, `'bottom'`, `'left'`,
#'   `'right'`), `layout`, `title`, etc., or `FALSE` to hide.
#' @return The modified `g2` object.
#' @examples
#' p = g2(iris, Sepal.Length ~ Sepal.Width, color = ~ Species)
#' p |> legend_color(position = 'right')
#'
#' g2(mtcars, hp ~ mpg, size = ~ wt) |>
#'   legend_size(position = 'bottom')
legend_ = function(chart = NULL, channel, ...) {
  mod = check_chart(legend_, chart, c(if (!missing(channel)) list(channel), list(...)))
  if (!is.null(mod)) return(mod)
  args = list(...)
  if (length(args) == 1 && is.logical(args[[1]])) {
    chart$legends[[channel]] = args[[1]]
  } else {
    # G2's default theme hides legend title (title: false). When the user
    # provides a title string, translate it into the underlying component
    # props so the title becomes visible.
    if (is.character(args$title)) {
      args$titleText = args$title
      args$title = NULL
      args$showTitle = TRUE
    }
    chart$legends[[channel]] = args
  }
  chart
}

#' @rdname legend_
#' @export
legend_color = function(chart = NULL, ...) legend_(chart, 'color', ...)

#' @rdname legend_
#' @export
legend_size = function(chart = NULL, ...) legend_(chart, 'size', ...)

#' @rdname legend_
#' @export
legend_shape = function(chart = NULL, ...) legend_(chart, 'shape', ...)

#' @rdname legend_
#' @export
legend_opacity = function(chart = NULL, ...) legend_(chart, 'opacity', ...)

#' Set the Chart Title
#'
#' Set the chart title and subtitle, as well as their styles.
#'
#' @param chart A `g2` object passed via `|>`, or `NULL` when using `+`.
#' @param main Title text string.
#' @param ... Additional title options such as `subtitle`, `align`, `style`.
#' @return The modified `g2` object.
#' @export
#' @examples
#' g2(mtcars, hp ~ mpg) |>
#'   titles('Motor Trend Cars', subtitle = 'mpg vs hp')
titles = function(chart = NULL, main, ...) {
  mod = check_chart(titles, chart, c(if (!missing(main)) list(main), list(...)))
  if (!is.null(mod)) return(mod)
  dots = list(...)
  if (length(dots)) {
    chart$chart_title = c(list(title = main), dots)
  } else {
    chart$chart_title = main
  }
  chart
}

#' Add Labels to the Last Mark
#'
#' Append a label configuration to the most recently added mark. Can be called
#' multiple times to add several label layers.
#'
#' Use `text` (a column name as a formula `~col` or a string `'col'`) to map
#' a data column to label text. G2 also supports `innerHTML`, which overrides
#' `text` when provided.
#'
#' **Caution when using `+`:** S3 dispatch requires that the first argument is
#' unnamed. Use `p + labels(~col)` or `p + labels('col')` (not
#' `p + labels(text = 'col')`). To use `innerHTML`, pass a dummy first
#' argument: `p + labels('', innerHTML = ~col)`. See `?labels.g2` for the full
#' API.
#'
#' @param object A `g2` object, a formula `~col`, or a character string (the
#'   text channel) for deferred use with `+`.
#' @param text Label text channel: a column name as `~col` or `'col'`.
#' @param ... Additional label options such as `position`, `formatter`,
#'   `style`, or `innerHTML`.
#' @return The modified `g2` object (or a `g2_mod` when `object` is not a
#'   `g2`).
#' @export
#' @examples
#' df = data.frame(x = c('A', 'B', 'C'), y = c(3, 7, 2))
#' g2(df, y ~ x) |>
#'   labels(text = ~ y, position = 'inside')
#'
#' # With + operator (first argument must be unnamed)
#' g2(df, y ~ x) + labels(~ y)
#' g2(df, y ~ x) + labels('y', position = 'inside')
labels.g2 = function(object, text, ...) {
  was_empty = !length(object$layers)
  if (was_empty) object = ensure_mark(object)
  n = if (was_empty) 1L else length(object$layers)
  label = as_vars(c(
    if (!missing(text)) list(text = text),
    list(...)
  ))
  object$layers[[n]]$labels = c(object$layers[[n]]$labels, list(label))
  object
}

#' @rdname labels.g2
#' @export
labels.character = function(object, ...) {
  g2_mod(labels.g2, c(list(text = object), list(...)))
}

#' @rdname labels.g2
#' @export
labels.formula = function(object, ...) {
  g2_mod(labels.g2, c(list(text = object), list(...)))
}

#' Configure the Tooltip
#'
#' Configure tooltip interaction behavior. All options are applied to
#' `interaction.tooltip` in the G2 spec: pass `FALSE` to disable the tooltip,
#' or pass named options such as `crosshairs`, `shared`, `marker`, and any
#' `crosshairs*`/`marker*` style properties. To configure the data displayed in
#' a tooltip for a specific mark (e.g., `channel`, `valueFormatter`, `items`),
#' use [tooltip_mark()].
#'
#' @param chart A `g2` object.
#' @param ... Tooltip interaction options such as `shared`, `crosshairs`,
#'   `marker`, `series`, `crosshairsStroke`, `crosshairsLineWidth`,
#'   `crosshairsStrokeOpacity`, or `FALSE` to disable the tooltip.
#'   Series marks (`mark_line()`, `mark_area()`) show a vertical crosshair by
#'   default (`crosshairsY = TRUE`); pass `crosshairs = FALSE` to suppress it.
#' @return The modified `g2` object.
#' @export
#' @examples
#' # Enable crosshairs (works best with line/area marks which use series tooltip)
#' df = data.frame(x = 1:6, y = c(3, 1, 4, 1, 5, 2))
#' g2(df, y ~ x) |>
#'   mark_line() |>
#'   tooltip(crosshairs = TRUE)
#'
#' # Shared tooltip for multi-series line chart
#' df2 = data.frame(
#'   x = rep(1:5, 2), y = c(3, 1, 4, 1, 5, 2, 7, 1, 8, 3),
#'   group = rep(c('A', 'B'), each = 5)
#' )
#' g2(df2, y ~ x, color = ~ group) |>
#'   mark_line() |>
#'   tooltip(shared = TRUE)
#'
#' # Disable tooltip
#' g2(mtcars, hp ~ mpg) |>
#'   tooltip(FALSE)
tooltip = function(chart = NULL, ...) {
  mod = check_chart(tooltip, chart, list(...))
  if (!is.null(mod)) return(mod)
  args = list(...)
  if (length(args) == 1 && is.null(names(args)) && is.logical(args[[1]])) {
    chart$interactions[['tooltip']] = args[[1]]
    return(chart)
  }
  cur = if (is.list(chart$interactions[['tooltip']])) chart$interactions[['tooltip']] else list()
  chart$interactions[['tooltip']] = modifyList(cur, args)
  chart
}

#' Configure Mark Layout or Tooltip
#'
#' Configure the most recently added mark. If no mark exists, one is inferred
#' from the chart data. [tooltip()] instead configures chart-wide interaction.
#'
#' @param chart A `g2` object.
#' @param ... Layout or tooltip options passed to G2. For `tooltip_mark()`,
#'   pass `FALSE` to disable the tooltip for the mark.
#' @return The modified `g2` object.
#' @examples
#' df = data.frame(x = c('A', 'B'), y = c(3, 7))
#' g2(df, y ~ x) |>
#'   mark_interval() |> tooltip_mark(channel = 'y', name = 'Count')
#' @export
tooltip_mark = function(chart = NULL, ...) {
  mod = check_chart(tooltip_mark, chart, list(...))
  if (!is.null(mod)) return(mod)
  args = list(...)
  value = if (length(args) == 1 && is.null(names(args)) &&
              is.logical(args[[1]])) args[[1]] else args
  mark_option(chart, 'tooltip', value)
}

#' @rdname tooltip_mark
#' @export
layout_mark = function(chart = NULL, ...) {
  mod = check_chart(layout_mark, chart, list(...))
  if (!is.null(mod)) return(mod)
  mark_option(chart, 'layout', list(...))
}

#' Add a Mark Tooltip Title or Item
#'
#' Configure a tooltip title or append an item to the most recently added
#' mark. Each call accepts a G2 field or channel specification, or a single
#' JavaScript callback.
#'
#' @param chart A `g2` object.
#' @param ... Tooltip title or item options, such as `channel`, `field`,
#'   `name`, and `valueFormatter`.
#' @return The modified `g2` object.
#' @export
#' @examples
#' g2(mtcars, hp ~ mpg) |>
#'   mark_point() |>
#'   tooltip_title(channel = 'x') |>
#'   tooltip_item(channel = 'y', name = 'Horsepower')
tooltip_title = function(chart = NULL, ...) {
  mod = check_chart(tooltip_title, chart, list(...))
  if (!is.null(mod)) return(mod)
  tooltip_part(chart, 'title', list(...))
}

#' @rdname tooltip_title
#' @export
tooltip_item = function(chart = NULL, ...) {
  mod = check_chart(tooltip_item, chart, list(...))
  if (!is.null(mod)) return(mod)
  tooltip_part(chart, 'items', list(...))
}

tooltip_part = function(chart, part, args) {
  if (!length(chart$layers)) chart = ensure_mark(chart)
  n = length(chart$layers)
  cur = chart$layers[[n]]$tooltip
  if (is.null(cur) || identical(cur, FALSE)) {
    cur = list()
  } else if (!is.list(cur)) {
    cur = list(items = list(cur))
  } else if (is.null(names(cur))) {
    cur = list(items = cur)
  } else if (length(cur) && !any(c('title', 'items') %in% names(cur))) {
    cur = list(items = list(cur))
  }
  value = if (length(args) == 1 && is.null(names(args))) args[[1]] else args
  if (part == 'items') cur$items = c(cur$items, list(value)) else cur$title = value
  chart$layers[[n]]$tooltip = cur
  chart$last_op = 'mark'
  chart
}

#' Add a Label to Graph Nodes
#'
#' Append a node label to the most recently added mark.
#'
#' @param chart A `g2` object.
#' @param ... Label options, including `text` as a column name or formula.
#' @return The modified `g2` object.
#' @export
#' @examples
#' tree = list(name = 'root', children = list(list(name = 'leaf')))
#' g2() |> mark_tree(data = list(value = tree)) |> labels_node(text = ~ name)
labels_node = function(chart = NULL, ...) {
  mod = check_chart(labels_node, chart, list(...))
  if (!is.null(mod)) return(mod)
  if (!length(chart$layers)) chart = ensure_mark(chart)
  n = length(chart$layers)
  chart$layers[[n]]$nodeLabels = c(
    chart$layers[[n]]$nodeLabels, list(as_vars(list(...)))
  )
  chart$last_op = 'mark'
  chart
}

mark_option = function(chart, field, value) {
  was_empty = !length(chart$layers)
  if (was_empty) chart = ensure_mark(chart)
  n = if (was_empty) 1L else length(chart$layers)
  current = chart$layers[[n]][[field]]
  if (is.list(current) && is.list(value)) value = modifyList(current, value)
  chart$layers[[n]][[field]] = value
  chart$last_op = 'mark'
  chart
}

#' Set Style on the Last Mark
#'
#' @param chart A `g2` object.
#' @param ... Style options such as `fill`, `stroke`, `lineWidth`,
#'   `fillOpacity`, `strokeOpacity`.
#' @return The modified `g2` object.
#' @export
#' @examples
#' g2(mtcars, hp ~ mpg) |>
#'   style_mark(fill = 'steelblue', stroke = 'white', lineWidth = 1)
style_mark = function(chart = NULL, ...) {
  mod = check_chart(style_mark, chart, list(...))
  if (!is.null(mod)) return(mod)
  was_empty = !length(chart$layers)
  if (was_empty) chart = ensure_mark(chart)
  n = if (was_empty) 1L else length(chart$layers)
  chart$layers[[n]]$style = list(...)
  chart
}

#' Add a Slider
#'
#' Add a range slider to a positional channel for zooming/panning.
#'
#' @param chart A `g2` object.
#' @param channel Positional channel: `'x'` or `'y'`.
#' @param ... Slider options.
#' @return The modified `g2` object.
#' @examples
#' p = g2(mtcars, hp ~ mpg)
#' p |> slider_x() |> slider_y()
slider_ = function(chart = NULL, channel, ...) {
  mod = check_chart(slider_, chart, c(if (!missing(channel)) list(channel), list(...)))
  if (!is.null(mod)) return(mod)
  if (is.null(chart$sliders)) chart$sliders = list()
  args = list(...)
  chart$sliders[[channel]] = if (length(args)) args else TRUE
  chart
}

#' @rdname slider_
#' @export
slider_x = function(chart = NULL, ...) slider_(chart, 'x', ...)

#' @rdname slider_
#' @export
slider_y = function(chart = NULL, ...) slider_(chart, 'y', ...)

#' Add a Scrollbar
#'
#' Add a scrollbar to a positional channel for zooming/panning.
#'
#' @param chart A `g2` object.
#' @param channel Positional channel: `'x'` or `'y'`.
#' @param ... Scrollbar options.
#' @return The modified `g2` object.
#' @examples
#' df = data.frame(x = 1:100, y = cumsum(rnorm(100)))
#' p = g2(df, y ~ x) |> mark_line()
#' p |> scroll_x() |> scroll_y()
scroll_ = function(chart = NULL, channel, ...) {
  mod = check_chart(scroll_, chart, c(if (!missing(channel)) list(channel), list(...)))
  if (!is.null(mod)) return(mod)
  if (is.null(chart$scrollbars)) chart$scrollbars = list()
  args = list(...)
  chart$scrollbars[[channel]] = if (length(args)) args else TRUE
  chart
}

#' @rdname scroll_
#' @export
scroll_x = function(chart = NULL, ...) scroll_(chart, 'x', ...)

#' @rdname scroll_
#' @export
scroll_y = function(chart = NULL, ...) scroll_(chart, 'y', ...)
