#' Shiny G2 Output and Rendering
#'
#' Create a placeholder and reactive renderer for a G2 chart in Shiny.
#' [g2Output()] creates the UI placeholder and attaches the required JavaScript
#' dependencies; [renderG2()] connects a chart expression to that placeholder.
#'
#' @param outputId Output variable name to read the chart from.
#' @param width,height CSS dimensions for the chart container.
#' @return A Shiny UI element.
#' @examples
#' library(shiny)
#' ui = fluidPage(g2Output('chart1'))
#' server = function(input, output, session) {
#'   output$chart1 = renderG2({
#'     g2(mtcars, hp ~ mpg) |> mark_point()
#'   })
#' }
#' if (interactive()) shinyApp(ui, server)
#' @rdname g2Output
#' @export
g2Output = function(outputId, width = '100%', height = '480px') {
  dep = htmltools::htmlDependency(
    'g2-binding', as.character(utils::packageVersion('gglite')),
    src = system.file('www', package = 'gglite'),
    script = 'g2-binding.js',
    head = paste(sprintf('<script src="%s"></script>', g2_cdn()), collapse = '\n')
  )
  shiny::tagList(
    dep,
    shiny::div(
      id = outputId, class = 'gglite-output',
      style = paste0('width:', width, ';height:', height)
    )
  )
}

#' Render a G2 Chart in Shiny
#'
#' Create a reactive G2 chart for use with [g2Output()].
#' Assign it to an output slot: `output$ID = renderG2({...})`.
#'
#' @param expr An expression that returns a `g2` object.
#' @param env The environment in which to evaluate `expr`.
#' @param quoted Whether `expr` is already quoted.
#' @return A render function for use with [g2Output()].
#' @rdname g2Output
#' @export
renderG2 = function(expr, env = parent.frame(), quoted = FALSE) {
  if (!quoted) expr = substitute(expr)
  expr_env = env
  func = function() eval(expr, envir = expr_env)
  shiny::markRenderFunction(g2Output, function() {
    chart = func()
    # Send the spec as a plain string so the Shiny message stays valid JSON even
    # when it embeds raw JS (e.g. a tickMethod function via xfun::js()); the
    # binding revives it client-side. as.character() drops the xfun "json" class
    # that would otherwise make shiny embed it verbatim and break the message.
    list(ctor = chart_ctor(chart), spec = as.character(xfun::tojson(build_config(chart))))
  })
}
