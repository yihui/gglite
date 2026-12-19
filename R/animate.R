#' Set Animation Options
#'
#' Configure animation for the most recently added mark, or the
#' automatically-inferred mark when none has been added explicitly. G2 supports
#' `enter`, `update`, and `exit` animations. Calls for different phases
#' accumulate, and repeated calls for the same phase merge their options.
#'
#' Built-in animation types for the `type` option include:
#'
#' - `fadeIn`, `fadeOut`: fade marks in or out.
#' - `scaleInX`, `scaleInY`, `scaleOutX`, `scaleOutY`: scale individual marks
#'   along the x or y direction.
#' - `growInX`, `growInY`: reveal marks along the x or y direction.
#' - `zoomIn`, `zoomOut`: zoom marks in or out.
#' - `waveIn`: reveal marks with a wave effect.
#' - `pathIn`: reveal a path by drawing its stroke.
#' - `morphing`: transition between shapes.
#'
#' The named list `ani_types` provides these names for tab completion;
#' for example, use `ani_types$fadeIn` as the `type` value.
#'
#' @param chart A `g2` object.
#' @param ... An animation phase (`'enter'`, `'update'`, or `'exit'`), followed
#'   by its options; or named lists for the phases. Set to `FALSE` to disable
#'   animation entirely.
#' @return The modified `g2` object.
#' @export
#' @examples
#' p = g2(data.frame(x = c('A', 'B', 'C'), y = c(3, 7, 2)), y ~ x)
#' # Fade-in animation on bars
#' p |>
#'   animate('enter', type = 'fadeIn', duration = 1000) |>
#'   animate('exit', type = 'fadeOut')
#'
#' # Wave-in animation
#' p |> animate('enter', type = ani_types$waveIn, duration = 800)
#'
#' # Disable animation
#' p |> animate(FALSE)
animate = function(chart = NULL, ...) {
  mod = check_chart(animate, chart, list(...))
  if (!is.null(mod)) return(mod)
  was_empty = !length(chart$layers)
  if (was_empty) chart = ensure_mark(chart)
  n = if (was_empty) 1L else length(chart$layers)
  args = list(...)
  if (length(args) && is.character(args[[1]]) &&
      (is.null(names(args)) || !nzchar(names(args)[1]))) {
    phase = match.arg(args[[1]], c('enter', 'update', 'exit'))
    value = setNames(list(args[-1]), phase)
    cur = chart$layers[[n]]$animate
    chart$layers[[n]]$animate = modifyList(if (is.list(cur)) cur else list(), value)
  } else if (length(args) == 1 && is.logical(args[[1]])) {
    chart$layers[[n]]$animate = args[[1]]
  } else {
    chart$layers[[n]]$animate = args
  }
  chart
}

#' @rdname animate
#' @export
ani_types = local({
  types = c(
    'fadeIn', 'fadeOut', 'scaleInX', 'scaleOutX', 'scaleInY', 'scaleOutY',
    'waveIn', 'morphing', 'zoomIn', 'zoomOut', 'pathIn', 'growInX', 'growInY'
  )
  setNames(as.list(types), types)
})
