#' Interactive tricolore demonstration
#'
#' An interactive demonstration of the tricolore color scale inspired by the
#' colorbrewer2.org application. Helps in picking the right color scale for
#' your data. Requires the shiny and sf packages.
#'
#' @return Opens a shiny app session; called for its side effect.
#'
#' @export
#' @examplesIf interactive()
#' DemoTricolore()
DemoTricolore <- function() {
  rlang::check_installed(c("shiny", "sf"), reason = "to run the demo app.")
  app_dir <- system.file("shiny", package = "tricolore")
  if (app_dir == "") {
    cli::cli_abort(
      "Can't find the demo app. Try re-installing {.pkg tricolore}."
    )
  }
  shiny::runApp(app_dir, display.mode = "normal")
}
