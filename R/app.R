#' Launch the Claude Classifier Shiny App
#'
#' Opens an interactive browser-based interface for loading data, configuring
#' mirror IDs, generating or manually building definitions, running
#' classification, and downloading results.
#'
#' Requires ANTHROPIC_API_KEY to be set in your environment before launching.
#'
#' @param ... Arguments passed to \code{shiny::runApp()}.
#' @export
#' @examples
#' \dontrun{
#'   Sys.setenv(ANTHROPIC_API_KEY = "sk-ant-...")
#'   run_classifier()
#' }
run_classifier <- function(...) {
  app_dir <- system.file("shiny", package = "classifier.cds")
  if (!nzchar(app_dir)) stop("Shiny app not found in package.")
  shiny::runApp(app_dir, ...)
}
