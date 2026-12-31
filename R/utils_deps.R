#' Internal Suggested Package Guard
#'
#' Verifies that optional packages listed in `Suggests` are installed before
#' running interactive Shiny, GIS (`sf`), or envelope (`GET`) features.
#'
#' @param pkgs Character vector of required package names.
#' @param caller Optional character string describing the calling function.
#' @return Invisibly returns `TRUE` if all packages are installed; otherwise
#'   throws an informative error.
#' @keywords internal
#' @export
check_suggested <- function(pkgs, caller = NULL) {
  missing_pkgs <- pkgs[!vapply(pkgs, requireNamespace, logical(1L), quietly = TRUE)]
  if (length(missing_pkgs) > 0L) {
    ctx <- if (!is.null(caller) && nzchar(caller)) paste0(" for `", caller, "()`") else ""
    stop(
      "Optional package(s) required", ctx, ": ",
      paste(missing_pkgs, collapse = ", "),
      ". Install with install.packages(c(",
      paste(sprintf('"%s"', missing_pkgs), collapse = ", "),
      ")).",
      call. = FALSE
    )
  }
  invisible(TRUE)
}
