#' Compact HTML Summary of a Simulation Object
#'
#' @param object A `ewing` simulation object or named list.
#' @return A single HTML-formatted character string summarizing top-level elements.
#' @keywords internal
#' @export
summary_simobj <- function(object) {
  out <- sapply(object, function(x) {
    if(is.list(x)) {
      x <- names(x)
    }
    paste(x, collapse=",")
  })
  paste(paste(names(out), out, sep = ": "), collapse = "<br>")
}
