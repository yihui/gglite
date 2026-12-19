#' Configure a Scale
#'
#' Add or modify scale settings for a given aesthetic channel. When called
#' immediately after a `mark_*()` function (or after `style_mark()`,
#' `labels()`, etc. that target the last mark), the scale is applied to that
#' mark only. Otherwise it is applied at the chart level and affects all marks.
#' This context-sensitivity enables dual-axis charts: pipe `scale_y()` right
#' after each mark to give it its own independent y scale.
#'
#' G2 scale types: `'linear'`, `'ordinal'`, `'band'`, `'point'`, `'time'`,
#' `'log'`, `'pow'`, `'sqrt'`, `'threshold'`, `'quantize'`, `'quantile'`,
#' `'sequential'`, `'identity'`, `'constant'`.
#'
#' Set `domain = levels` to use the levels of the factor mapped to the channel.
#' This uses the source data, before any G2 transforms, including unused levels.
#' Use `scale_levels()` to apply factor levels to all mapped channels at once.
#'
#' @param chart A `g2` object.
#' @param field Character string naming the channel (e.g., `'x'`, `'y'`,
#'   `'color'`).
#' @param ... Scale options passed to G2 (e.g., `type = 'log'`, `nice = TRUE`,
#'   `domain`, `range`, `zero = TRUE`).
#' @return The modified `g2` object.
#' @examples
#' p = g2(mtcars, hp ~ mpg)
#'
#' # Log-scaled x axis
#' p |> scale_x(type = 'log')
#'
#' # Square-root y axis
#' p |> scale_y(type = 'sqrt')
#'
#' # Ordinal color palette
#' g2(iris, Sepal.Length ~ Sepal.Width, color = ~ Species) |>
#'   scale_color(palette = 'category10')
#'
#' # Compare the default order with the factor level order on both scales
#' d = iris
#' d$Species = factor(d$Species, levels = rev(levels(d$Species)))
#' p = g2(d, ~ Sepal.Length, color = ~ Species) |> mark_density()
#' p
#' p |> scale_levels()
scale_ = function(chart = NULL, field, ...) {
  args = list(...)
  mod = check_chart(scale_, chart, c(if (!missing(field)) list(field), args))
  if (!is.null(mod)) return(mod)
  # The levels function is an opt-in sentinel, not a G2 scale option.
  if (identical(args[['domain']], base::levels)) {
    source = scale_source(chart)
    column = source$mapping[[field]]
    if (!scale_factor(source$data, column)) stop(
      "'domain = levels' requires a mapped factor column in the source data"
    )
    # Keep even a single level as a JSON array.
    args$domain = I(levels(source$data[[column]]))
  }
  if (mark_ctx(chart)) {
    chart$layers[[length(chart$layers)]]$scale[[field]] = args
  } else {
    chart$scales[[field]] = args
  }
  chart
}

#' @rdname scale_
#' @export
scale_x = function(chart = NULL, ...) scale_(chart, 'x', ...)

#' @rdname scale_
#' @export
scale_y = function(chart = NULL, ...) scale_(chart, 'y', ...)

#' @rdname scale_
#' @export
scale_color = function(chart = NULL, ...) scale_(chart, 'color', ...)

#' @rdname scale_
#' @export
scale_size = function(chart = NULL, ...) scale_(chart, 'size', ...)

#' @rdname scale_
#' @export
scale_shape = function(chart = NULL, ...) scale_(chart, 'shape', ...)

#' @rdname scale_
#' @export
scale_opacity = function(chart = NULL, ...) scale_(chart, 'opacity', ...)

#' @rdname scale_
#' @export
scale_levels = function(chart = NULL) {
  mod = check_chart(scale_levels, chart, list())
  if (!is.null(mod)) return(mod)
  source = scale_source(chart)
  channels = names(source$mapping)[vapply(source$mapping, function(column) {
    scale_factor(source$data, column)
  }, logical(1))]
  if (!length(channels)) stop(
    "'scale_levels()' requires a mapped factor column in the source data"
  )
  scales = if (mark_ctx(chart)) {
    chart$layers[[length(chart$layers)]]$scale
  } else chart$scales
  for (channel in channels) {
    opts = as.list(scales[[channel]])
    opts$domain = base::levels
    chart = do.call(scale_, c(list(chart, channel), opts))
  }
  chart
}

scale_source = function(chart) {
  layer = if (mark_ctx(chart)) chart$layers[[length(chart$layers)]]
  data = layer$data
  # A transform-only data spec reads from the chart's data.
  if (is.null(data) || (
    is.list(data) && !is.data.frame(data) &&
    identical(names(data), 'transform')
  )) data = chart$data
  list(
    data = data,
    mapping = modifyList(chart$aesthetics, as.list(layer$encode))
  )
}

scale_factor = function(data, column) {
  is.data.frame(data) && is.character(column) && length(column) == 1L &&
    !is.na(column) && column %in% names(data) && is.factor(data[[column]])
}
