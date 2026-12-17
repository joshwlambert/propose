#' Launch the ***propose*** app
#'
#' @description
#' Builds the app from its user interface ([propose_ui()]) and server
#' ([propose_server()]). `app.R` loads the package's code with its imports
#' ([pkgload::load_all()]) and then calls this function, so the app runs the
#' same way locally, when deployed and in the browser.
#'
#' @return A Shiny app object, from [shiny::shinyApp()].
#' @export
#' @importFrom shiny shinyApp
#' @importFrom pkgload load_all
propose_app <- function() {
  shinyApp(ui = propose_ui(), server = propose_server)
}
