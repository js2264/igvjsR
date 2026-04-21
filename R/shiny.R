# ---- Shiny output / render pair ----

#' Shiny output for an IGV.js browser widget
#'
#' Use `igvOutput()` in the UI of a Shiny app and [renderIgv()] in the server
#' function to embed an interactive IGV.js genome browser.
#'
#' @param outputId Output variable name (string).
#' @param width Widget width (CSS string, default `"100%"`).
#' @param height Widget height (CSS string, default `"600px"`).
#'
#' @return A Shiny UI element (an `htmlwidgets` output binding).
#' @export
#'
#' @examples
#' \dontrun{
#' library(shiny)
#' ui <- fluidPage(igvOutput("browser"))
#' server <- function(input, output, session) {
#'     output$browser <- renderIgv(IgvSession("sacCer3"))
#' }
#' shinyApp(ui, server)
#' }
igvOutput <- function(outputId, width = "100%", height = "600px") {
    htmlwidgets::shinyWidgetOutput(outputId, "igv_session",
        width = width, height = height, package = "igvjsR")
}

#' Shiny render function for an IGV.js browser widget
#'
#' Provides the server-side render expression for [igvOutput()].
#'
#' @param expr An expression that returns an [IgvSession] object (or an
#'   `igv_session` htmlwidget produced by [as_widget()]).
#' @param env The environment in which to evaluate `expr`.
#' @param quoted Logical; whether `expr` is already quoted.
#'
#' @return A `shiny.render.function`.
#' @export
#'
#' @examples
#' \dontrun{
#' library(shiny)
#' ui <- fluidPage(igvOutput("browser"))
#' server <- function(input, output, session) {
#'     output$browser <- renderIgv(IgvSession("sacCer3"))
#' }
#' shinyApp(ui, server)
#' }
renderIgv <- function(expr, env = parent.frame(), quoted = FALSE) {
    if (!quoted) expr <- substitute(expr)
    # Wrap the user expression so IgvSession objects are converted to widgets
    wrapped <- bquote({
        .val <- .(expr)
        if (S7::S7_inherits(.val, IgvSession)) as_widget(.val) else .val
    })
    htmlwidgets::shinyRenderWidget(wrapped, igvOutput, env, quoted = TRUE)
}
