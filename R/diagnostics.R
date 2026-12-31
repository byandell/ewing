#' Ecological Extinction & Phase-Plane Diagnostics
#'
#' Computes biological calibration and uncertainty diagnostics for individual
#' `ewing` simulations and `ewing_discrete` multi-run ensembles:
#'
#' - `ewing_extinction()`: Calculates per-species extinction probability and
#'   median/mean time-to-extinction across replicate simulations.
#' - `ggplot_phase_plane()`: Plots two-species phase-plane trajectories
#'   (e.g., host vs. parasite abundance over time) with start and end markers.
#'
#' @param sims An `ewing_discrete` ensemble, a single `ewing` simulation object,
#'   or a list of `ewing` objects.
#' @param sim An `ewing` simulation object or `ewing_discrete` ensemble.
#' @param species Optional length-2 character vector of species names to plot
#'   on the x- and y-axes. Defaults to the first two species present.
#'
#' @return
#' - `ewing_extinction()`: A [tibble::tibble()] with columns `species`,
#'   `n_runs`, `n_extinct`, `extinction_prob`, `median_tte`, and `mean_tte`.
#' - `ggplot_phase_plane()`: A `ggplot2` object.
#'
#' @name diagnostics
#' @rdname diagnostics
#' @export
#' @importFrom tibble tibble
#' @importFrom stats median
ewing_extinction <- function(sims) {
  if (inherits(sims, "ewing_discrete")) {
    species_names <- attr(sims, "species")
    if (is.null(species_names)) species_names <- names(sims[[1L]])
    items_attr <- attr(sims, "items")
    rows <- lapply(species_names, function(sp) {
      ttes <- vapply(sims, function(run_i) {
        df <- run_i[[sp]]
        if (is.null(df) || !is.data.frame(df) || nrow(df) == 0L) return(NA_real_)
        age_cols <- if (!is.null(items_attr) && !is.null(items_attr[[sp]])) {
          intersect(items_attr[[sp]], names(df))
        } else {
          setdiff(names(df), c("step", "time", "future"))
        }
        totals <- rowSums(df[, age_cols, drop = FALSE], na.rm = TRUE)
        ext_idx <- which(totals <= 0)
        if (length(ext_idx) > 0L) as.numeric(df$time[ext_idx[1L]]) else NA_real_
      }, numeric(1L))
      n_runs <- length(ttes)
      n_ext <- sum(!is.na(ttes))
      tibble::tibble(
        species = sp,
        n_runs = as.integer(n_runs),
        n_extinct = as.integer(n_ext),
        extinction_prob = if (n_runs > 0L) n_ext / n_runs else NA_real_,
        median_tte = if (n_ext > 0L) stats::median(ttes, na.rm = TRUE) else NA_real_,
        mean_tte = if (n_ext > 0L) mean(ttes, na.rm = TRUE) else NA_real_
      )
    })
    return(tibble::as_tibble(do.call(rbind, rows)))
  }

  # Single ewing object or list of ewing objects
  sim_list <- if (inherits(sims, "ewing")) list(sims) else sims
  if (!is.list(sim_list) || length(sim_list) == 0L) {
    stop("`sims` must be an `ewing`, `ewing_discrete`, or non-empty list of `ewing` objects.")
  }

  species_names <- get_species(sim_list[[1L]])
  rows <- lapply(species_names, function(sp) {
    ttes <- vapply(sim_list, function(s) {
      rc <- read_count(s, species = sp)[[sp]]
      if (is.null(rc) || nrow(rc) == 0L) return(NA_real_)
      age_cols <- levels(get_org_future(s, sp, "ageclass"))
      age_cols <- intersect(age_cols, colnames(rc))
      totals <- rowSums(rc[, age_cols, drop = FALSE], na.rm = TRUE)
      ext_idx <- which(totals <= 0)
      if (length(ext_idx) > 0L) as.numeric(rc[ext_idx[1L], "time"]) else NA_real_
    }, numeric(1L))
    n_runs <- length(ttes)
    n_ext <- sum(!is.na(ttes))
    tibble::tibble(
      species = sp,
      n_runs = as.integer(n_runs),
      n_extinct = as.integer(n_ext),
      extinction_prob = if (n_runs > 0L) n_ext / n_runs else NA_real_,
      median_tte = if (n_ext > 0L) stats::median(ttes, na.rm = TRUE) else NA_real_,
      mean_tte = if (n_ext > 0L) mean(ttes, na.rm = TRUE) else NA_real_
    )
  })
  tibble::as_tibble(do.call(rbind, rows))
}

#' @rdname diagnostics
#' @export
#' @importFrom ggplot2 ggplot aes geom_path geom_point labs theme_minimal
ggplot_phase_plane <- function(sim, species = NULL) {
  build_pair_df <- function(s, sp1, sp2, sim_id = 1L) {
    rc <- read_count(s, species = c(sp1, sp2))
    extract_tot <- function(sp) {
      mat <- rc[[sp]]
      age_cols <- intersect(levels(get_org_future(s, sp, "ageclass")), colnames(mat))
      data.frame(
        step = as.numeric(mat[, "step"]),
        total = as.numeric(rowSums(mat[, age_cols, drop = FALSE], na.rm = TRUE)),
        stringsAsFactors = FALSE
      )
    }
    d1 <- extract_tot(sp1)
    d2 <- extract_tot(sp2)
    steps <- sort(unique(c(d1$step, d2$step)))
    # Step-function alignment (last observation carried forward)
    locf <- function(df, grid) {
      idx <- findInterval(grid, df$step)
      idx[idx == 0L] <- 1L
      df$total[idx]
    }
    data.frame(
      sim = as.character(sim_id),
      step = steps,
      x = locf(d1, steps),
      y = locf(d2, steps),
      stringsAsFactors = FALSE
    )
  }

  if (inherits(sim, "ewing")) {
    spp <- if (is.null(species)) get_species(sim)[1:2] else species[1:2]
    df <- build_pair_df(sim, spp[1L], spp[2L], sim_id = 1L)
  } else if (inherits(sim, "ewing_discrete")) {
    spp_all <- attr(sim, "species")
    if (is.null(spp_all)) spp_all <- names(sim[[1L]])
    spp <- if (is.null(species)) spp_all[1:2] else species[1:2]
    items_attr <- attr(sim, "items")
    parts <- lapply(seq_along(sim), function(sid) {
      s1 <- sim[[sid]][[spp[1L]]]
      s2 <- sim[[sid]][[spp[2L]]]
      a1 <- intersect(items_attr[[spp[1L]]], names(s1))
      a2 <- intersect(items_attr[[spp[2L]]], names(s2))
      s1$total <- rowSums(s1[, a1, drop = FALSE], na.rm = TRUE)
      s2$total <- rowSums(s2[, a2, drop = FALSE], na.rm = TRUE)
      tgrid <- sort(unique(c(s1$time, s2$time)))
      locf_t <- function(d, g) {
        idx <- findInterval(g, d$time)
        idx[idx == 0L] <- 1L
        d$total[idx]
      }
      data.frame(
        sim = as.character(sid),
        step = tgrid,
        x = locf_t(s1, tgrid),
        y = locf_t(s2, tgrid),
        stringsAsFactors = FALSE
      )
    })
    df <- do.call(rbind, parts)
  } else {
    stop("`sim` must be an `ewing` or `ewing_discrete` object.")
  }

  starts <- do.call(rbind, lapply(split(df, df$sim), function(d) d[1L, , drop = FALSE]))
  ends   <- do.call(rbind, lapply(split(df, df$sim), function(d) d[nrow(d), , drop = FALSE]))

  alpha_val <- if (length(unique(df$sim)) > 1L) 0.45 else 0.9
  ggplot2::ggplot(df, ggplot2::aes(x = .data$x, y = .data$y, group = .data$sim)) +
    ggplot2::geom_path(color = "#1f77b4", alpha = alpha_val, linewidth = 0.7) +
    ggplot2::geom_point(data = starts, color = "#2ca02c", shape = 16, size = 2.5) +
    ggplot2::geom_point(data = ends, color = "#d62728", shape = 17, size = 2.8) +
    ggplot2::labs(
      title = paste("Phase-Plane Trajectory:", spp[1L], "vs.", spp[2L]),
      subtitle = "Green circle = start, Red triangle = end",
      x = paste(spp[1L], "abundance"),
      y = paste(spp[2L], "abundance")
    ) +
    ggplot2::theme_minimal()
}
