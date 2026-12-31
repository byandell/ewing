#' Isle Royale Wolf-Moose Simulation App (Wrapper Shell)
#'
#' Backward-compatible wrapper for launching the Isle Royale wolf-moose spatial predator-prey
#' simulation application using the generalized `ecosystem_app` platform.
#'
#' @param title Application title string (default: `"Isle Royale Wolf-Moose Simulation Platform"`).
#' @param id Module ID string.
#' @export
#' @rdname isle_royale_app
isle_royale_app <- function(title = "Isle Royale Wolf-Moose Simulation Platform") {
  ecosystem_app(ecosystem = "isle_royale", title = title)
}

#' Isle Royale Input Controls Module Wrapper
#' @param id Module ID string
#' @export
#' @rdname isle_royale_app
isle_royale_input <- function(id) {
  ecosystem_input(id, ecosystem = "isle_royale")
}

#' Isle Royale Output Display Module Wrapper
#' @param id Module ID string
#' @export
#' @rdname isle_royale_app
isle_royale_output <- function(id) {
  ecosystem_output(id, ecosystem = "isle_royale")
}

#' Isle Royale Server Logic Module Wrapper
#' @param id Module ID string
#' @export
#' @rdname isle_royale_app
isle_royale_server <- function(id) {
  ecosystem_server(id, ecosystem = "isle_royale")
}
