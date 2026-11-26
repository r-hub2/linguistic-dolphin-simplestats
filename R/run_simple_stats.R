#' Open Simple Stats
#'
#' Launch Simple Stats in the RStudio Viewer, or in a web browser when RStudio
#' is not available. In RStudio, it can also be opened from the Addins menu.
#' The running app uses the current R session until it is stopped.
#' @export
run_simple_stats <- function() {
  app_path <- system.file('simple-stats', package = 'simplestats', mustWork = TRUE)
  shiny::runApp(app_path, launch.browser = function(url) {
    viewer <- getOption('viewer')
    if (is.function(viewer)) viewer(url) else utils::browseURL(url)
  })
  invisible(NULL)
}
