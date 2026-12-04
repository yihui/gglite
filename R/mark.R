#' Add a Geometry Layer (Mark)
#'
#' Generic function to add a mark (geometry layer) to the chart. Use the
#' specific `mark_*()` wrappers for convenience.
#'
#' @param chart A `g2` object.
#' @param type Character string for the G2 mark type.
#' @param ... Mark-level options passed to G2, such as `data`, `encode`,
#'   `transform`, `style`, `animate`, `labels`, `tooltip`, `axis`, `legend`.
#'   When `data` is a data frame, only columns referenced by the chart or
#'   mark-level encodings are kept. Wrap it in [I()] to preserve all columns.
#'   An unnamed formula such as `y ~ x` or `~ x` sets mark-level encodings,
#'   like [g2()]. Named one-sided formulas such as `color = ~ group` also
#'   specify encodings; other named values remain mark options. Use `encode`
#'   or [encode()] for non-formula encodings. Do not specify the same channel
#'   more than once. Faceting belongs on the chart, not in a mark formula.
#'   For reference lines, ranges, connectors, and gauges, unnamed arguments
#'   can specify positions or gauge data directly. Named non-formula options,
#'   including `x` and `y`, are passed to G2. Unnamed values cannot be
#'   combined with `data`, and unnamed positions cannot be combined with
#'   conflicting encodings.
#' @return The modified `g2` object.
mark_ = function(chart = NULL, type, ...) {
  if (!missing(type) && inherits(type, 'formula') &&
      is.character(chart) && length(chart) == 1L)
    return(g2_mod(mark_, c(list(chart, type), list(...))))
  if (!missing(type) && !inherits(chart, c('g2', 'g2_mod')) && !is.null(chart))
    return(g2_mod(mark_, c(list(type, chart), list(...))))
  mod = check_chart(mark_, chart, c(if (!missing(type)) list(type), list(...)))
  if (!is.null(mod)) return(mod)
  args = mark_mappings(list(...))
  layer = list(type = type)
  if (length(args$options)) layer = modifyList(layer, args$options)
  chart$layers = c(chart$layers, list(layer))
  chart$last_op = 'mark'
  if (length(args$mappings))
    chart = do.call(encode, c(list(chart), args$mappings))
  chart
}

mark_mappings = function(opts) {
  nms = names(opts)
  if (is.null(nms)) nms = rep('', length(opts))
  mappings = list()
  if (length(opts) && !nzchar(nms[1]) && inherits(opts[[1]], 'formula')) {
    f = opts[[1]]
    rhs = f[[length(f)]]
    if (is.call(rhs) && identical(rhs[[1]], as.name('|')))
      stop('Faceting is not supported in mark formulas')
    mappings = parse_formula(f)$aesthetics
    opts = opts[-1]
    nms = nms[-1]
  }
  formulas = nzchar(nms) & vapply(opts, function(x) {
    inherits(x, 'formula') && length(x) == 2L
  }, logical(1))
  if (any(nms[formulas] %in% c('data', 'encode')))
    stop('Mark data and encode options cannot be formulas')
  named = as_vars(opts[formulas])
  channels = c(names(mappings), names(named))
  if (anyDuplicated(channels))
    stop('Cannot specify the same encoding more than once')
  mappings = c(mappings, named)
  opts = opts[!formulas]
  if (length(mappings) && !is.null(opts$encode) && (
    !is.list(opts$encode) || any(channels %in% names(opts$encode))
  )) stop('Cannot combine formula mappings with conflicting encodings')
  list(options = opts, mappings = mappings)
}

# ---- Basic marks ----

#' @details `mark_interval()`: Add an interval mark for bar and column charts.
#' @rdname mark_
#' @export
#' @examples
#'
#' # Bar chart
#' df = data.frame(x = c('A', 'B', 'C'), y = c(3, 7, 2))
#' g2(df, y ~ x) |> mark_interval()
#'
#' # Stacked bar chart
#' df = data.frame(
#'   x = rep(c('A', 'B'), each = 2), y = c(3, 2, 5, 4),
#'   color = rep(c('a', 'b'), 2)
#' )
#' g2(df, y ~ x, color = ~ color) |>
#'   mark_interval() |> transform('stackY')
mark_interval = function(chart = NULL, ...) mark_(chart, 'interval', ...)

#' @details `mark_line()`: Connect x/y points in data order.
#' @rdname mark_
#' @export
#' @examples
#'
#' # Spiral from x/y coordinates
#' n = 100
#' t = seq(0, 4 * pi, length.out = n)
#' df = data.frame(x = t * cos(t), y = t * sin(t))
#' g2(df, y ~ x) |> mark_line()
mark_line = function(chart = NULL, ...) mark_(chart, 'line', ...)

#' @details `mark_point()`: Add a point mark (scatter plot).
#' @rdname mark_
#' @export
#' @examples
#'
#' # Scatter plot
#' g2(mtcars, hp ~ mpg, color = ~ cyl) |> mark_point()
#' g2(mtcars) + mark_point(hp ~ mpg, color = ~ cyl)
mark_point = function(chart = NULL, ...) {
  opts = list(...)
  style = if ('style' %in% names(opts)) opts['style'] else list()
  opts$style = modifyList(list(style = list(shape = 'point')), style)$style
  do.call(mark_, c(list(chart, 'point'), opts))
}

#' @details `mark_area()`: Add an area mark (filled region under the line).
#' @rdname mark_
#' @export
#' @examples
#'
#' # Area chart
#' p |> mark_area()
mark_area = function(chart = NULL, ...) mark_(chart, 'area', ...)

#' @details `mark_rect()`: Draw rectangles. Commonly used with a `bin`
#'   transform for 2-D histograms.
#' @rdname mark_
#' @export
#' @examples
#'
#' # 2-D histogram using bin transform
#' g2(mtcars, hp ~ mpg) |>
#'   mark_rect() |> transform('bin', thresholdsX = 10, thresholdsY = 10)
mark_rect = function(chart = NULL, ...) mark_(chart, 'rect', ...)

#' @details `mark_cell()`: Draw rectangular cells, commonly used for heatmaps
#'   and calendar charts.
#' @rdname mark_
#' @export
#' @examples
#'
#' # Heatmap cells
#' df = expand.grid(x = LETTERS[1:4], y = LETTERS[1:4])
#' df$value = seq_len(nrow(df))
#' g2(df, y ~ x, color = ~ value) |> mark_cell()
mark_cell = function(chart = NULL, ...) mark_(chart, 'cell', ...)

#' @details `mark_text()`: Place text labels at data coordinates.
#' @rdname mark_
#' @export
#' @examples
#'
#' # Bar chart with text labels
#' df = data.frame(x = c('A', 'B', 'C'), y = c(3, 7, 2))
#' g2(df, y ~ x) |>
#'   mark_interval() |>
#'   mark_text(text = ~ y)
mark_text = function(chart = NULL, ...) mark_(chart, 'text', ...)

#' @details `mark_path()`: Draw SVG-like paths from the `d` aesthetic, one per
#'   row. Use `mark_line()` to connect x/y points.
#' @rdname mark_
#' @export
#' @examples
#'
#' # Generate a flower from several SVG paths
#' cx = 200
#' cy = 200
#' angles = seq(0, 2 * pi, length.out = 7)[-7]
#' d = vapply(angles, function(a) {
#'   tip = c(cx + 150 * cos(a), cy + 150 * sin(a))
#'   c1 = c(cx + 85 * cos(a - 0.4), cy + 85 * sin(a - 0.4))
#'   c2 = c(cx + 85 * cos(a + 0.4), cy + 85 * sin(a + 0.4))
#'   sprintf(
#'     'M %.0f %.0f Q %.0f %.0f %.0f %.0f Q %.0f %.0f %.0f %.0f Z',
#'     cx, cy, c1[1], c1[2], tip[1], tip[2], c2[1], c2[2], cx, cy
#'   )
#' }, character(1))
#' df = data.frame(d = d, petal = LETTERS[seq_along(d)])
#' g2(df) |>
#'   mark_path(d = ~ d, color = ~ petal) |>
#'   scale_color(palette = 'category10') |>
#'   style_mark(stroke = 'white', lineWidth = 2)
mark_path = function(chart = NULL, ...) mark_(chart, 'path', ...)

#' @details `mark_polygon()`: Draw filled polygon shapes.
#' @rdname mark_
#' @export
#' @examples
#'
#' # Triangle polygon
#' df = data.frame(x = c(0, 1, 0.5), y = c(0, 0, 1))
#' g2(df, y ~ x) |> mark_polygon()
mark_polygon = function(chart = NULL, ...) mark_(chart, 'polygon', ...)

#' @details `mark_image()`: Place images at data coordinates. Requires an
#'   `src` encoding for image URLs.
#' @rdname mark_
#' @export
#' @examples
#'
#' # Image mark at two data points
#' df = data.frame(x = 1:2, y = 1:2)
#' g2(df, y ~ x) |>
#'   mark_image() |>
#'   style_mark(src = 'https://gw.alipayobjects.com/mdn/rms_dfc253/afts/img/A*SZGfRaFPkIoAAAAAAAAAAAAAARQnAQ')
mark_image = function(chart = NULL, ...) mark_(chart, 'image', ...)

#' @details `mark_link()`: Draw links (lines) between pairs of points, using the
#'   default G2 color unless a color encoding or stroke is specified.
#' @rdname mark_
#' @export
#' @examples
#'
#' # Link mark with the same data structure as ggplot2::geom_segment()
#' df = data.frame(
#'   x = c(1, 2, 3), y = c(1, 3, 2), xend = c(2, 3, 4), yend = c(3, 2, 4)
#' )
#' g2(df, y ~ x) |>
#'   mark_link(x = ~ x + xend, y = ~ y + yend)
mark_link = function(chart = NULL, ...) mark_(chart, 'link', ...)

# ---- Reference / annotation marks ----

#' @details `mark_line_x()`: Draw a vertical reference line at a given x
#'   position. An unnamed argument specifies the position directly.
#' @rdname mark_
#' @export
#' @examples
#'
#' # Scatter plot with reference lines and shaded regions
#' p = g2(mtcars, hp ~ mpg) |> mark_point()
#' p |> mark_line_x(20) |> style_mark(stroke = 'red', lineDash = c(4, 4))
mark_line_x = function(chart = NULL, ...)
  mark_reference(mark_line_x, chart, 'lineX', 'x', 1L, list(...))

#' @details `mark_line_y()`: Draw a horizontal reference line at a given y
#'   position. An unnamed argument specifies the position directly.
#' @rdname mark_
#' @export
#' @examples
#' p |> mark_line_y(150) |> style_mark(stroke = 'red', lineDash = c(4, 4))
mark_line_y = function(chart = NULL, ...)
  mark_reference(mark_line_y, chart, 'lineY', 'y', 1L, list(...))

#' @details `mark_range()`: Shade a rectangular region defined by x and y
#'   intervals. Pass the x and y intervals as two unnamed arguments.
#' @rdname mark_
#' @export
#' @examples
#' p |> mark_range(c(15, 25), c(100, 200)) |>
#'   style_mark(fill = 'steelblue', fillOpacity = 0.15)
mark_range = function(chart = NULL, ...)
  mark_reference(mark_range, chart, 'range', c('x', 'y'), 2L, list(...))

#' @details `mark_range_x()`: Shade a vertical band defined by an x interval.
#'   An unnamed argument specifies the interval directly.
#' @rdname mark_
#' @export
#' @examples
#' p |> mark_range_x(c(15, 25)) |>
#'   style_mark(fill = 'steelblue', fillOpacity = 0.15)
mark_range_x = function(chart = NULL, ...)
  mark_reference(mark_range_x, chart, 'rangeX', 'x', 2L, list(...))

#' @details `mark_range_y()`: Shade a horizontal band defined by a y interval.
#'   An unnamed argument specifies the interval directly.
#' @rdname mark_
#' @export
#' @examples
#' p |> mark_range_y(c(100, 200)) |>
#'   style_mark(fill = 'orange', fillOpacity = 0.15)
mark_range_y = function(chart = NULL, ...)
  mark_reference(mark_range_y, chart, 'rangeY', 'y', 2L, list(...))

mark_inline = function(fn, chart, type, args, convert) {
  mod = check_chart(fn, chart, args)
  if (!is.null(mod)) return(mod)
  nms = names(args)
  if (is.null(nms)) nms = rep('', length(args))
  values = args[!nzchar(nms)]
  opts = args[nzchar(nms)]
  if (length(values) == 1L && inherits(values[[1]], 'formula'))
    return(do.call(mark_, c(list(chart, type), values, opts)))
  if (length(values)) {
    if ('data' %in% names(opts))
      stop('Cannot combine unnamed values with mark data')
    inline = convert(values)
    if (!is.null(inline$encode) && 'encode' %in% names(opts) && (
      !is.list(opts$encode) || any(names(inline$encode) %in% names(opts$encode))
    )) stop('Cannot combine unnamed positions with conflicting encodings')
    opts = modifyList(opts, inline)
  }
  do.call(mark_, c(list(chart, type), opts))
}

mark_reference = function(
  fn, chart, type, channels, size, args, endpoints = FALSE
) {
  mark_inline(fn, chart, type, args, function(positions) {
    if (length(positions) != length(channels) ||
        any(!vapply(positions, function(x) is.atomic(x) && length(x) == size,
                    logical(1))))
      stop('Supply ', length(channels), ' unnamed position(s), each of length ', size)
    if (endpoints) {
      positions = unlist(lapply(positions, as.list), recursive = FALSE)
      channels = as.vector(rbind(channels, paste0(channels, '1')))
    }
    names(positions) = channels
    list(
      data = list(type = 'inline', value = list(positions)),
      encode = as.list(setNames(channels, channels))
    )
  })
}

#' @details `mark_connector()`: Draw a connector line with optional labels
#'   between two data points. Pass the x and y coordinates as two unnamed
#'   two-element vectors.
#' @rdname mark_
#' @export
#' @examples
#'
#' # Bar chart with connector annotation
#' df = data.frame(x = c('A', 'B'), y = c(3, 7))
#' g2(df, y ~ x) |>
#'   mark_interval() |> style_mark(fill = '#ddd') |>
#'   mark_connector(c('A', 'B'), c(3, 7)) |>
#'   style_mark(strokeOpacity = 1) |>
#'   labels(text = '+133%')
mark_connector = function(chart = NULL, ...)
  mark_reference(
    mark_connector, chart, 'connector', c('x', 'y'), 2L, list(...),
    endpoints = TRUE
  )

# ---- Statistical / composite marks ----

#' @details `mark_box()`: Draw pre-computed box elements (for custom box
#'   plots).
#' @rdname mark_
#' @export
mark_box = function(chart = NULL, ...) mark_(chart, 'box', ...)

#' @details `mark_boxplot()`: A composite mark that automatically computes box
#'   plot statistics (median, quartiles, whiskers) from raw data.
#' @rdname mark_
#' @export
#' @examples
#'
#' # Box plot and beeswarm
#' p = g2(iris, Sepal.Width ~ Species)
#' p |> mark_boxplot()
mark_boxplot = function(chart = NULL, ...) mark_(chart, 'boxplot', ...)

#' @details `mark_beeswarm()`: Display individual data points using force
#'   simulation to avoid overlapping. Particularly useful for visualizing
#'   distributions within categories.
#' @rdname mark_
#' @export
#' @examples
#' p |> mark_beeswarm()
mark_beeswarm = function(chart = NULL, ...) mark_(chart, 'beeswarm', ...)

#' @details `mark_density()`: Visualize probability density using kernel
#'   density estimation (KDE). When the chart has a numeric `x` aesthetic, the
#'   KDE transform and encodings are configured automatically: the density is
#'   computed for the `x` column, and if `color` is also mapped, separate
#'   density curves are drawn for each group. Formula mappings in `...` work
#'   like [encode()]; explicit `data`/`encode` options bypass this
#'   auto-configuration.
#' @rdname mark_
#' @export
#' @examples
#'
#' # Density plot by species
#' g2(iris, ~ Sepal.Width, color = ~ Species) |> mark_density()
mark_density = function(chart = NULL, ...) {
  mod = check_chart(mark_density, chart, list(...))
  if (!is.null(mod)) return(mod)
  args = mark_mappings(list(...))
  opts = args$options
  chart = do.call(mark_, c(list(chart, 'density'), opts))
  if (is.null(opts$data) && is.null(opts$encode) && is.data.frame(chart$data)) {
    n = length(chart$layers)
    attr(chart$layers[[n]], 'density_auto') =
      list(field = NULL, color = chart$aesthetics$color)
    field = chart$aesthetics$x
    if (!is.null(field) && is.numeric(chart$data[[field]])) {
      chart = encode_density(
        chart, list(x = field, color = chart$aesthetics$color)
      )
      chart$aesthetics$x = NULL
    }
  }
  if (length(args$mappings))
    chart = do.call(encode, c(list(chart), args$mappings))
  chart
}

encode_density = function(chart, mappings) {
  n = length(chart$layers)
  layer = chart$layers[[n]]
  auto = attr(layer, 'density_auto')
  if (is.null(auto) || !any(c('x', 'color') %in% names(mappings))) return(chart)
  field = if ('x' %in% names(mappings)) mappings$x else auto$field
  color = if ('color' %in% names(mappings)) mappings$color else auto$color
  if (!is.null(field) && (
    !is.character(field) || length(field) != 1L ||
    !field %in% names(chart$data) || !is.numeric(chart$data[[field]])
  )) stop("Density 'x' must name a numeric column")
  if (!is.null(color) && (
    !is.character(color) || length(color) != 1L ||
    !color %in% names(chart$data)
  )) stop("Density 'color' must name a column")
  if (!is.null(field)) {
    chart$data$.x = if (is.null(color)) field else chart$data[[color]]
    layer$data = list(transform = list(list(
      type = 'kde', field = field,
      groupBy = c(list('.x'), if (!is.null(color)) list(color)), size = 20L
    )))
    layer$encode = modifyList(
      list(x = '.x', y = 'y', size = 'size'), layer$encode %||% list()
    )
    layer$encode$x = '.x'
    layer$encode$color = color
    if (is.null(layer$tooltip)) layer$tooltip = FALSE
    if (is.null(chart$axes$x$title) ||
        identical(chart$axes$x$title, auto$color %||% auto$field))
      chart$axes$x$title = color %||% field
    if (is.null(chart$axes$y$title) ||
        identical(chart$axes$y$title, auto$field))
      chart$axes$y$title = field
  }
  attr(layer, 'density_auto') = list(field = field, color = color)
  chart$layers[[n]] = layer
  chart
}

#' @details `mark_heatmap()`: A composite mark for rendering heatmaps from
#'   point data.
#' @rdname mark_
#' @export
#' @examples
#'
#' # Heatmap from point data
#' g2(iris, Sepal.Length ~ Sepal.Width, color = ~ Petal.Length) |>
#'   mark_heatmap()
mark_heatmap = function(chart = NULL, ...) mark_(chart, 'heatmap', ...)

#' @details `mark_vector()`: Draw arrows or vectors. Useful for wind or flow
#'   field visualizations.
#' @rdname mark_
#' @export
mark_vector = function(chart = NULL, ...) mark_(chart, 'vector', ...)

# ---- Graph marks ----

#' @details `mark_node()`: Used in graph visualizations together with
#'   [mark_edge()].
#' @rdname mark_
#' @export
mark_node = function(chart = NULL, ...) mark_(chart, 'node', ...)

#' @details `mark_edge()`: Used in graph visualizations together with
#'   [mark_node()].
#' @rdname mark_
#' @export
mark_edge = function(chart = NULL, ...) mark_(chart, 'edge', ...)

# ---- Layout marks (complex / composite) ----

#' @details `mark_sankey()`: Draw a Sankey diagram. Data should have
#'   `source`, `target`, and `value` columns.
#' @rdname mark_
#' @export
#' @examples
#'
#' # Sankey and chord diagrams
#' df = data.frame(
#'   source = c('A', 'A', 'B'), target = c('B', 'C', 'C'),
#'   value = c(5, 3, 2)
#' )
#' g2(df) |>
#'   mark_sankey(source = ~ source, target = ~ target, value = ~ value) |>
#'   layout_mark(nodeAlign = 'center')
mark_sankey = function(chart = NULL, ...) mark_(chart, 'sankey', ...)

#' @details `mark_chord()`: Draw a chord diagram. Data should have `source`,
#'   `target`, and `value` columns.
#' @rdname mark_
#' @export
#' @examples
#' g2(df) |> mark_chord(source = ~ source, target = ~ target, value = ~ value)
mark_chord = function(chart = NULL, ...) mark_(chart, 'chord', ...)

#' @details `mark_treemap()`: Draw a treemap layout. Data should be
#'   hierarchical (a nested list with `name`, `value`, and optionally
#'   `children` fields).
#' @rdname mark_
#' @export
#' @examples
#'
#' # Treemap and circle packing
#' tree_data = list(
#'   name = 'root', children = list(
#'     list(name = 'A', value = 10),
#'     list(name = 'B', value = 20),
#'     list(name = 'C', value = 15)
#'   )
#' )
#' g2() |> mark_treemap(data = list(value = tree_data), value = ~ value)
mark_treemap = function(chart = NULL, ...) mark_(chart, 'treemap', ...)

#' @details `mark_pack()`: Draw a circle packing layout. Data format is the
#'   same as `mark_treemap()`.
#' @rdname mark_
#' @export
#' @examples
#' g2() |>
#'   mark_pack(data = list(value = tree_data), value = ~ value)
mark_pack = function(chart = NULL, ...) mark_(chart, 'pack', ...)

#' @details `mark_force_graph()`: Draw a force-directed graph layout.
#' @rdname mark_
#' @export
mark_force_graph = function(chart = NULL, ...) mark_(chart, 'forceGraph', ...)

#' @details `mark_tree()`: Draw a tree layout.
#' @rdname mark_
#' @export
mark_tree = function(chart = NULL, ...) mark_(chart, 'tree', ...)

#' @details `mark_word_cloud()`: Draw a word cloud.
#' @rdname mark_
#' @export
#' @examples
#'
#' # Word cloud
#' df = data.frame(
#'   text = c('Hello', 'Data', 'Science', 'R', 'G2', 'Chart'),
#'   value = c(30, 25, 20, 15, 10, 5)
#' )
#' g2(df) |> mark_word_cloud(text = ~ text, value = ~ value, color = ~ text)
mark_word_cloud = function(chart = NULL, ...) mark_(chart, 'wordCloud', ...)

#' @details `mark_gauge()`: Draw a gauge (speedometer) chart. An unnamed
#'   argument can supply a proportion or a list containing `target`, `total`,
#'   and optionally `name`, `percent`, and `thresholds`.
#' @rdname mark_
#' @export
#' @examples
#' g2() |> mark_gauge(0.6)
#' g2() |> mark_gauge(list(target = 120, total = 400, name = 'score'))
mark_gauge = function(chart = NULL, ...) {
  mark_inline(mark_gauge, chart, 'gauge', list(...), function(values) {
    if (length(values) != 1L)
      stop('Supply one unnamed proportion or named list of gauge data')
    value = values[[1]]
    scalar = is.numeric(value) && length(value) == 1L
    object = is.list(value) && !is.data.frame(value) &&
      !is.null(names(value)) && all(nzchar(names(value)))
    if (!scalar && !object)
      stop('Supply one unnamed proportion or named list of gauge data')
    list(data = if (is.list(value)) list(value = value) else value)
  })
}

#' @details `mark_liquid()`: Draw a liquid fill gauge.
#' @rdname mark_
#' @export
#' @examples
#'
#' # Liquid fill gauge
#' g2() |> mark_liquid(data = 0.3) |> style_mark(contentText = '30%')
mark_liquid = function(chart = NULL, ...) mark_(chart, 'liquid', ...)

#' @details `mark_shape()`: A custom mark whose rendering is controlled by a
#'   JavaScript render function.
#' @rdname mark_
#' @export
mark_shape = function(chart = NULL, ...) mark_(chart, 'shape', ...)

#' @details `mark_sunburst()`: A composite mark for sunburst (radial partition)
#'   visualization of hierarchical data. This wraps the partition mark with
#'   polar coordinates. The data should be a nested tree structure wrapped in a
#'   list, e.g., `data = list(value = list(tree))`.
#' @rdname mark_
#' @export
#' @examples
#'
#' # Sunburst chart (hierarchical radial partition)
#' tree = list(name = 'root', children = list(
#'   list(name = 'A', value = 10, children = list(
#'     list(name = 'A1', value = 5), list(name = 'A2', value = 5)
#'   )),
#'   list(name = 'B', value = 20)
#' ))
#' g2() |> mark_sunburst(data = list(value = list(tree)), value = ~ value)
mark_sunburst = function(chart = NULL, ...) {
  mod = check_chart(mark_sunburst, chart, list(...))
  if (!is.null(mod)) return(mod)
  opts = list(...)
  # Default to polar coordinates for sunburst layout
  if (is.null(opts$coordinate))
    opts$coordinate = list(type = 'polar')
  if (is.null(opts$axis)) opts$axis = FALSE
  if (is.null(opts$legend)) opts$legend = FALSE
  do.call(mark_, c(list(chart, 'partition'), opts))
}

#' @details `mark_partition()`: A composite mark for hierarchical icicle chart
#'   visualization. For a radial (sunburst) layout, use [mark_sunburst()]
#'   instead. The data should be a nested tree structure wrapped in a list,
#'   e.g., `data = list(value = list(tree))`.
#' @rdname mark_
#' @export
mark_partition = function(chart = NULL, ...) mark_(chart, 'partition', ...)
