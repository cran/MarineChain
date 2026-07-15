#' Run the MarineChain Simulation Application
#'
#' Launches the interactive, self-contained Shiny dashboard sandbox.
#'
#' @param ... Optional arguments passed directly to the \code{shiny::shinyApp} execution loop.
#' @return No return value, called to launch the interactive web application interface side effects.
#' @examples
#' # Only run execution loops in interactive R sessions
#' if (interactive()) {
#'   run_app()
#' }
#' @importFrom shiny shinyApp
#' @export
run_app <- function(...) {
  shiny::shinyApp(
    ui = app_ui,
    server = app_server,
    options = list(...),
    onStart = NULL
  )
}
