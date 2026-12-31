#' Inspect Upcoming Events in the Simulation Event Queue
#'
#' Non-destructively peeks at the next `k` scheduled events across one or more
#' species in an `ewing` community's leftist-tree event queues, normalizing
#' species-specific physiological clocks (e.g., degree-days vs. hours) onto the
#' common calendar timeline via `getTime()` so ordering matches
#' [future_events()].
#'
#' @param community An `ewing` simulation object from [init_simulation()] or
#'   [future_events()].
#' @param k Maximum number of upcoming events to return (default: `5L`).
#' @param species Optional character vector of species names to inspect.
#'   Defaults to all species in `community`.
#'
#' @return A [tibble::tibble()] ordered by common calendar `time` with columns
#'   `species`, `id`, `time`, `species_time`, `stage`, `event_type`, and
#'   `substrate`.
#' @export
#' @importFrom tibble tibble as_tibble
peek_event_queue <- function(community, k = 5L, species = NULL) {
  if (missing(community) || !is.list(community) || is.null(community$pop)) {
    stop("`community` must be a valid ewing simulation object.")
  }
  if (is.null(species)) {
    species <- get_species(community)
  }

  rows <- lapply(species, function(sp) {
    mat <- get_species(community, sp)
    if (is.null(mat) || !is.matrix(mat) || ncol(mat) < 2L) {
      return(NULL)
    }
    raw_times <- mat["time", -1L, drop = TRUE]
    alive_idx <- which(is.finite(raw_times))
    if (!length(alive_idx)) {
      return(NULL)
    }
    cols <- alive_idx + 1L
    sp_times <- as.numeric(raw_times[alive_idx])
    cal_times <- vapply(
      sp_times,
      function(tv) {
        tryCatch(as.numeric(get_time(community, sp, tv))[1L], error = function(e) tv)
      },
      numeric(1L)
    )
    fut <- get_org_future(community, sp)
    stage_idx <- as.integer(mat["stage", cols, drop = TRUE])
    stage_name <- as.character(fut$current[stage_idx])
    event_type <- as.character(fut[stage_idx, "event"])
    sub_val <- if ("sub.stage" %in% rownames(mat)) {
      as.integer(mat["sub.stage", cols, drop = TRUE])
    } else {
      rep(NA_integer_, length(cols))
    }

    tibble::tibble(
      species = rep(sp, length(cols)),
      id = as.integer(cols),
      time = cal_times,
      species_time = sp_times,
      stage = stage_name,
      event_type = event_type,
      substrate = sub_val
    )
  })

  rows <- Filter(Negate(is.null), rows)
  if (!length(rows)) {
    return(tibble::tibble(
      species = character(0),
      id = integer(0),
      time = numeric(0),
      species_time = numeric(0),
      stage = character(0),
      event_type = character(0),
      substrate = integer(0)
    ))
  }

  out <- do.call(rbind, rows)
  ord <- order(out$time, out$species, out$id)
  out <- out[ord, , drop = FALSE]
  if (nrow(out) > k) {
    out <- out[seq_len(k), , drop = FALSE]
  }
  rownames(out) <- NULL
  tibble::as_tibble(out)
}

#' Advance an Ewing Simulation with Optional Event Tracing
#'
#' Advances an `ewing` simulation by `n` event steps using [future_events()].
#' When `trace = TRUE`, records a structured per-step event trace directly
#' inside the event loop in `community$trace` (with zero per-step setup
#' overhead, ideal for Microscope UI inspection and cross-language parity
#' verification).
#'
#' @param community An `ewing` simulation object from [init_simulation()] or
#'   [future_events()].
#' @param n Integer number of event steps to advance (default: `1L`).
#' @param trace Logical; if `TRUE` (default), records a structured event trace
#'   table in `community$trace` for each executed step.
#' @param species Optional character vector of species names to simulate.
#' @param messages Logical; whether to print console refresh messages
#'   (default: `FALSE`).
#' @param ... Additional arguments passed to [future_events()].
#'
#' @return Updated `ewing` simulation object. When `trace = TRUE`, includes a
#'   `trace` [tibble::tibble()] with columns `step`, `species`, `id`, `time`,
#'   `species_time`, `stage`, `event_type`, `substrate`, and `alive`.
#' @export
step_simulation <- function(community,
                            n = 1L,
                            trace = TRUE,
                            species = NULL,
                            messages = FALSE,
                            ...) {
  if (missing(community) || !is.list(community) || is.null(community$pop)) {
    stop("`community` must be a valid ewing simulation object.")
  }
  n <- as.integer(n)
  if (is.na(n) || n < 1L) {
    stop("`n` must be a positive integer.")
  }
  if (is.null(species)) {
    species <- get_species(community)
  }

  future_events(
    community,
    nstep = n,
    species = species,
    messages = messages,
    plotit = FALSE,
    trace = isTRUE(trace),
    ...
  )
}
