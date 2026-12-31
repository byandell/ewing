#' Inspect Upcoming Events in the Simulation Event Queue
#'
#' Non-destructively peeks at the next `k` scheduled events across one or more
#' species in an `ewing` community's leftist-tree event queues.
#'
#' @param community An `ewing` simulation object from [init.simulation()] or
#'   [future.events()].
#' @param k Maximum number of upcoming events to return (default: `5L`).
#' @param species Optional character vector of species names to inspect.
#'   Defaults to all species in `community`.
#'
#' @return A [tibble::tibble()] ordered by scheduled `time` with columns
#'   `species`, `id`, `time`, `stage`, `event_type`, and `substrate`.
#' @export
#' @importFrom tibble tibble
peek_event_queue <- function(community, k = 5L, species = NULL) {
  if (missing(community) || !is.list(community) || is.null(community$pop)) {
    stop("`community` must be a valid ewing simulation object.")
  }
  if (is.null(species)) {
    species <- get.species(community)
  }

  rows <- lapply(species, function(sp) {
    mat <- get.species(community, sp)
    if (is.null(mat) || !is.matrix(mat) || ncol(mat) < 2L) {
      return(NULL)
    }
    times <- mat["time", -1L, drop = TRUE]
    alive_idx <- which(is.finite(times))
    if (!length(alive_idx)) {
      return(NULL)
    }
    cols <- alive_idx + 1L
    fut <- getOrgFuture(community, sp)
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
      time = as.numeric(times[alive_idx]),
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
#' Advances an `ewing` simulation by `n` event steps using [future.events()].
#' When `trace = TRUE`, records a structured per-step event trace in
#' `community$trace` (ideal for step-by-step UI inspection and cross-language
#' golden-seed parity verification).
#'
#' @param community An `ewing` simulation object from [init.simulation()] or
#'   [future.events()].
#' @param n Integer number of event steps to advance (default: `1L`).
#' @param trace Logical; if `TRUE` (default), records a structured event trace
#'   table in `community$trace` for each executed step.
#' @param species Optional character vector of species names to simulate.
#' @param messages Logical; whether to print console refresh messages
#'   (default: `FALSE`).
#' @param ... Additional arguments passed to [future.events()].
#'
#' @return Updated `ewing` simulation object. When `trace = TRUE`, includes a
#'   `trace` [tibble::tibble()] with columns `step`, `species`, `id`, `time`,
#'   `stage`, `event_type`, `substrate`, and `alive`.
#' @export
#' @importFrom tibble tibble as_tibble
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
    species <- get.species(community)
  }

  if (!isTRUE(trace)) {
    return(future.events(
      community,
      nstep = n,
      species = species,
      messages = messages,
      plotit = FALSE,
      ...
    ))
  }

  prior_trace <- if (is.data.frame(community$trace)) community$trace else NULL
  trace_rows <- vector("list", n)
  executed <- 0L

  for (i in seq_len(n)) {
    next_ev <- peek_event_queue(community, k = 1L, species = species)
    if (nrow(next_ev) == 0L) {
      break
    }

    prev_step <- if (!is.null(community$step)) as.integer(community$step) else 0L
    community <- future.events(
      community,
      nstep = 1L,
      species = species,
      refresh = 1L,
      messages = messages,
      plotit = FALSE,
      ...
    )

    sp <- next_ev$species[1L]
    sp_mat <- get.species(community, sp)
    alive_n <- if (is.matrix(sp_mat) && ncol(sp_mat) >= 2L) {
      sum(is.finite(sp_mat["time", -1L, drop = TRUE]))
    } else {
      0L
    }

    executed <- executed + 1L
    trace_rows[[executed]] <- tibble::tibble(
      step = prev_step + 1L,
      species = sp,
      id = next_ev$id[1L],
      time = next_ev$time[1L],
      stage = next_ev$stage[1L],
      event_type = next_ev$event_type[1L],
      substrate = next_ev$substrate[1L],
      alive = as.integer(alive_n)
    )
  }

  new_trace <- if (executed > 0L) {
    tibble::as_tibble(do.call(rbind, trace_rows[seq_len(executed)]))
  } else {
    tibble::tibble(
      step = integer(0),
      species = character(0),
      id = integer(0),
      time = numeric(0),
      stage = character(0),
      event_type = character(0),
      substrate = integer(0),
      alive = integer(0)
    )
  }

  community$trace <- if (!is.null(prior_trace) && nrow(prior_trace) > 0L) {
    tibble::as_tibble(rbind(prior_trace, new_trace))
  } else {
    new_trace
  }

  community
}
