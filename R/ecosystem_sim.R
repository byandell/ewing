#' Generalized Ecosystem Spatial Predator-Prey Simulation
#'
#' Initializes, runs, and visualizes an individual-based spatial predator-prey simulation
#' model for any target ecosystem or landscape (e.g. `"isle_royale"`, `"yellowstone"`).
#' Incorporates spatial habitat preferences, life stage transitions, and optional
#' empirical census benchmarking data.
#'
#' @param ecosystem Target simulation landscape/site subfolder name under `extdata/` (default: `"isle_royale"`).
#' @param year Target baseline year from census benchmark file if available (default: 1980).
#' @param n_hosts Initial number of host/prey individuals (default: looked up from benchmark CSV or 664).
#' @param n_predators Initial number of predator individuals (default: looked up from benchmark CSV or 50).
#' @param hex_diameter Diameter of hexagonal substrate mesh (default: 0.01 degrees).
#' @param datafile Custom path to data directory or Excel workbook.
#' @param features_rds Optional path or `sf` object for custom site habitat features.
#' @param landmarks_rds Optional path or `sf` object for custom site landmarks.
#'
#' @return `init_ecosystem_sim`: An S3 object of class `c("[ecosystem]_sim", "ecosystem_sim", "ewing")`.
#' @export
#' @name ecosystem_sim
#' @rdname ecosystem_sim
#'
#' @importFrom utils read.csv read.table
init_ecosystem_sim <- function(ecosystem = "isle_royale",
                               year = 1980, 
                               n_hosts = NULL, 
                               n_predators = NULL, 
                               hex_diameter = 0.01,
                               datafile = "",
                               features_rds = NULL,
                               landmarks_rds = NULL) {
  check_suggested("sf", "init_ecosystem_sim")
  
  # Load historical benchmark time series data if available for this ecosystem
  csv_path <- system.file(file.path("doc", ecosystem, "wolf_moose.csv"), package = "ewing")
  if (csv_path == "" || !file.exists(csv_path)) {
    csv_path <- file.path("inst", "doc", ecosystem, "wolf_moose.csv")
  }
  
  hist_data <- NULL
  if (file.exists(csv_path)) {
    hist_data <- utils::read.csv(csv_path, stringsAsFactors = FALSE)
  }
  
  # Lookup baseline population counts for start year if not explicitly provided
  if (!is.null(hist_data) && year %in% hist_data$Year) {
    row_match <- hist_data[hist_data$Year == year, ]
    if (is.null(n_hosts) && "Moose" %in% names(row_match)) n_hosts <- as.numeric(row_match$Moose[1])
    if (is.null(n_predators) && "Wolves" %in% names(row_match)) n_predators <- as.numeric(row_match$Wolves[1])
  }
  
  if (is.null(n_hosts)) n_hosts <- 664
  if (is.null(n_predators)) n_predators <- 50
  
  # 1. Initialize Base Spatial Geography & Habitat Overlay for Target Ecosystem
  hex_obj <- create_isle_royale_hex_overlay(hex_diameter = hex_diameter, features = features_rds, site = ecosystem)
  habitat_overlay <- add_habitat_hex_overlay(hex_obj, features = features_rds, landmarks = landmarks_rds, site = ecosystem)
  
  # 2. Setup Configuration Data Directory
  if (datafile == "") {
    pkg_dir <- system.file(file.path("extdata", ecosystem), package = "ewing")
    if (pkg_dir != "" && dir.exists(pkg_dir)) {
      datafile <- pkg_dir
    } else if (dir.exists(file.path("inst", "extdata", ecosystem))) {
      datafile <- file.path("inst", "extdata", ecosystem)
    }
  }
  
  # 3. Initialize ewing Community Core (event-driven competing risks)
  community <- init_simulation(
    package = "ewing",
    count = c(n_hosts, n_predators),
    datafile = datafile,
    messages = FALSE
  )

  # 4. Precompute Hex Adjacency Graph for Local Neighbor Dispersal
  hex_sf <- habitat_overlay$hex_habitat_sf
  centroids <- sf::st_coordinates(sf::st_centroid(sf::st_geometry(hex_sf)))
  hex_neighbors <- safe_st_intersects(hex_sf, hex_sf)
  probs <- hex_sf$habitat_score / sum(hex_sf$habitat_score)

  # Helper to synchronize a species' spatial population table from community$pop
  sync_species_pop <- function(comm, sp_name, label, prev_df = NULL, acted_ids = integer(0)) {
    mat <- get_species(comm, sp_name)
    if (is.null(mat) || !is.matrix(mat) || ncol(mat) < 2L) {
      return(data.frame(
        id = character(0), species = character(0), ageclass = character(0),
        hex_id = integer(0), lon = numeric(0), lat = numeric(0),
        stringsAsFactors = FALSE
      ))
    }
    raw_times <- mat["time", -1L, drop = TRUE]
    alive_idx <- which(is.finite(raw_times))
    if (!length(alive_idx)) {
      return(data.frame(
        id = character(0), species = character(0), ageclass = character(0),
        hex_id = integer(0), lon = numeric(0), lat = numeric(0),
        stringsAsFactors = FALSE
      ))
    }
    cols <- alive_idx + 1L
    fut <- get_org_future(comm, sp_name)
    stage_idx <- as.integer(mat["stage", cols, drop = TRUE])
    ac <- as.character(fut$ageclass[stage_idx])
    ac[is.na(ac)] <- as.character(fut$current[stage_idx[is.na(ac)]])
    ids <- paste0(substr(label, 1L, 1L), cols)

    if (is.null(prev_df) || nrow(prev_df) == 0L) {
      hex_ids <- sample(seq_len(nrow(hex_sf)), size = length(cols), replace = TRUE, prob = probs)
    } else {
      m <- match(ids, prev_df$id)
      hex_ids <- prev_df$hex_id[m]
      # Newly born individuals inherit a living parent's hex (or habitat-weighted fallback)
      new_mask <- is.na(hex_ids)
      if (any(new_mask)) {
        parent_pool <- prev_df$hex_id[!is.na(prev_df$hex_id)]
        if (length(parent_pool) > 0L) {
          hex_ids[new_mask] <- sample(parent_pool, size = sum(new_mask), replace = TRUE)
        } else {
          hex_ids[new_mask] <- sample(seq_len(nrow(hex_sf)), size = sum(new_mask), replace = TRUE, prob = probs)
        }
      }
      # Local neighbor dispersal for individuals that experienced an event
      if (length(acted_ids) > 0L) {
        move_idx <- which(cols %in% acted_ids & !new_mask)
        for (mi in move_idx) {
          cur_h <- hex_ids[mi]
          nbrs <- hex_neighbors[[cur_h]]
          if (length(nbrs) > 0L) {
            w <- hex_sf$habitat_score[nbrs]
            hex_ids[mi] <- if (length(nbrs) == 1L) nbrs else sample(nbrs, size = 1L, prob = w / sum(w))
          }
        }
      }
    }

    data.frame(
      id = ids,
      species = label,
      ageclass = ac,
      hex_id = as.integer(hex_ids),
      lon = centroids[hex_ids, 1],
      lat = centroids[hex_ids, 2],
      stringsAsFactors = FALSE
    )
  }

  moose_df <- sync_species_pop(community, "moose", "Moose")
  wolf_df  <- sync_species_pop(community, "wolf", "Wolf")

  m_counts <- table(factor(moose_df$ageclass, levels = c("calf", "yearling", "adult", "senior")))
  w_counts <- table(factor(wolf_df$ageclass, levels = c("pup", "subadult", "adult")))
  
  hist_df <- data.frame(
    step = 0,
    time = 0,
    Species = c(rep("moose", 4), rep("wolf", 3)),
    State = c(names(m_counts), names(w_counts)),
    Type = "ageclass",
    Count = c(as.numeric(m_counts), as.numeric(w_counts)),
    stringsAsFactors = FALSE
  )
  
  ds_list <- list()
  if (exists("isle_royale_datasets") && is.list(isle_royale_datasets)) {
    ds_list <- isle_royale_datasets
  } else if (is.character(datafile) && datafile != "" && dir.exists(datafile)) {
    txt_files <- list.files(datafile, pattern = "\\.(txt|csv)$", full.names = TRUE)
    for (f in txt_files) {
      tbl_name <- tools::file_path_sans_ext(basename(f))
      df_f <- tryCatch({
        if (endsWith(f, ".csv")) utils::read.csv(f, stringsAsFactors = FALSE)
        else utils::read.table(f, header = TRUE, sep = "\t", fill = TRUE,
                               check.names = FALSE, stringsAsFactors = FALSE)
      }, error = function(e) NULL)
      if (!is.null(df_f)) ds_list[[tbl_name]] <- df_f
    }
  }
  
  res <- list(
    community = community,
    habitat_overlay = habitat_overlay,
    hex_neighbors = hex_neighbors,
    start_year = year,
    ecosystem = ecosystem,
    moose_pop = moose_df,
    wolf_pop = wolf_df,
    pop = list(moose = moose_df, wolf = wolf_df),
    historical_data = hist_data,
    history = hist_df,
    datafile = datafile,
    datasets = ds_list,
    nstep = 0L
  )
  
  class(res) <- c(paste0(ecosystem, "_sim"), "ecosystem_sim", "ewing")
  return(res)
}

#' Run Ecosystem Spatial Simulation
#'
#' Advances an `ecosystem_sim` object using Bland Ewing's event-driven
#' competing-risks engine ([future_events()]), synchronizing spatial organism
#' positions via local hexagonal-neighbor dispersal weighted by adjacent habitat
#' suitability.
#'
#' @param sim_obj An object of class `ecosystem_sim` or derived species simulation object.
#' @param nstep Number of event steps to run (default: `1000`).
#' @param refresh Refresh step interval for snapshots (default: `10`).
#' @param trace Logical; if `TRUE` (default), records a structured per-step
#'   event trace in `sim_obj$community$trace`.
#' @param ... Additional arguments passed to [future_events()].
#'
#' @return Updated simulation object.
#' @export
#' @rdname ecosystem_sim
run_ecosystem_sim <- function(sim_obj, nstep = 1000, refresh = 10, trace = TRUE, ...) {
  if (!inherits(sim_obj, "ecosystem_sim") && !inherits(sim_obj, "isle_royale_sim")) {
    stop("Input must be an object of class 'ecosystem_sim' or 'isle_royale_sim'.")
  }
  check_suggested("sf", "run_ecosystem_sim")

  hex_sf <- sim_obj$habitat_overlay$hex_habitat_sf
  centroids <- sf::st_coordinates(sf::st_centroid(sf::st_geometry(hex_sf)))
  hex_neighbors <- sim_obj$hex_neighbors
  if (is.null(hex_neighbors)) {
    hex_neighbors <- safe_st_intersects(hex_sf, hex_sf)
    sim_obj$hex_neighbors <- hex_neighbors
  }
  probs <- hex_sf$habitat_score / sum(hex_sf$habitat_score)

  prev_trace_n <- if (is.data.frame(sim_obj$community$trace)) nrow(sim_obj$community$trace) else 0L

  # Advance event-driven competing-risks engine
  sim_obj$community <- future_events(
    sim_obj$community,
    nstep = as.integer(nstep),
    refresh = max(1L, as.integer(min(refresh, nstep))),
    messages = FALSE,
    plotit = FALSE,
    trace = isTRUE(trace),
    ...
  )

  # Identify individuals that experienced events in this batch for local hex dispersal
  new_trace <- if (is.data.frame(sim_obj$community$trace) && nrow(sim_obj$community$trace) > prev_trace_n) {
    sim_obj$community$trace[seq.int(prev_trace_n + 1L, nrow(sim_obj$community$trace)), , drop = FALSE]
  } else {
    NULL
  }

  sync_species_pop <- function(comm, sp_name, label, prev_df) {
    mat <- get_species(comm, sp_name)
    if (is.null(mat) || !is.matrix(mat) || ncol(mat) < 2L) {
      return(data.frame(
        id = character(0), species = character(0), ageclass = character(0),
        hex_id = integer(0), lon = numeric(0), lat = numeric(0),
        stringsAsFactors = FALSE
      ))
    }
    raw_times <- mat["time", -1L, drop = TRUE]
    alive_idx <- which(is.finite(raw_times))
    if (!length(alive_idx)) {
      return(data.frame(
        id = character(0), species = character(0), ageclass = character(0),
        hex_id = integer(0), lon = numeric(0), lat = numeric(0),
        stringsAsFactors = FALSE
      ))
    }
    cols <- alive_idx + 1L
    fut <- get_org_future(comm, sp_name)
    stage_idx <- as.integer(mat["stage", cols, drop = TRUE])
    ac <- as.character(fut$ageclass[stage_idx])
    ac[is.na(ac)] <- as.character(fut$current[stage_idx[is.na(ac)]])
    ids <- paste0(substr(label, 1L, 1L), cols)

    acted_ids <- if (!is.null(new_trace)) {
      unique(new_trace$id[new_trace$species == sp_name])
    } else {
      integer(0)
    }

    m <- match(ids, prev_df$id)
    hex_ids <- prev_df$hex_id[m]
    new_mask <- is.na(hex_ids)
    if (any(new_mask)) {
      parent_pool <- prev_df$hex_id[!is.na(prev_df$hex_id)]
      if (length(parent_pool) > 0L) {
        hex_ids[new_mask] <- sample(parent_pool, size = sum(new_mask), replace = TRUE)
      } else {
        hex_ids[new_mask] <- sample(seq_len(nrow(hex_sf)), size = sum(new_mask), replace = TRUE, prob = probs)
      }
    }
    if (length(acted_ids) > 0L) {
      move_idx <- which(cols %in% acted_ids & !new_mask)
      for (mi in move_idx) {
        cur_h <- hex_ids[mi]
        nbrs <- hex_neighbors[[cur_h]]
        if (length(nbrs) > 0L) {
          w <- hex_sf$habitat_score[nbrs]
          hex_ids[mi] <- if (length(nbrs) == 1L) nbrs else sample(nbrs, size = 1L, prob = w / sum(w))
        }
      }
    }

    data.frame(
      id = ids,
      species = label,
      ageclass = ac,
      hex_id = as.integer(hex_ids),
      lon = centroids[hex_ids, 1],
      lat = centroids[hex_ids, 2],
      stringsAsFactors = FALSE
    )
  }

  sim_obj$moose_pop <- sync_species_pop(sim_obj$community, "moose", "Moose", sim_obj$moose_pop)
  sim_obj$wolf_pop  <- sync_species_pop(sim_obj$community, "wolf", "Wolf", sim_obj$wolf_pop)
  sim_obj$pop <- list(moose = sim_obj$moose_pop, wolf = sim_obj$wolf_pop)

  curr_step <- if (!is.null(sim_obj$community$step)) as.integer(sim_obj$community$step) else as.integer(sim_obj$nstep + nstep)
  curr_time <- if (!is.null(new_trace) && nrow(new_trace) > 0L) {
    as.numeric(new_trace$time[nrow(new_trace)])
  } else if (!is.null(sim_obj$community$count$counts) && nrow(sim_obj$community$count$counts) > 0L) {
    as.numeric(utils::tail(sim_obj$community$count$counts$time, 1L))
  } else {
    as.numeric(curr_step)
  }

  m_curr <- table(factor(sim_obj$moose_pop$ageclass, levels = c("calf", "yearling", "adult", "senior")))
  w_curr <- table(factor(sim_obj$wolf_pop$ageclass, levels = c("pup", "subadult", "adult")))
  step_df <- data.frame(
    step = curr_step,
    time = curr_time,
    Species = c(rep("moose", 4), rep("wolf", 3)),
    State = c(names(m_curr), names(w_curr)),
    Type = "ageclass",
    Count = c(as.numeric(m_curr), as.numeric(w_curr)),
    stringsAsFactors = FALSE
  )
  sim_obj$history <- rbind(sim_obj$history, step_df)
  sim_obj$nstep <- curr_step
  return(sim_obj)
}

#' Plot Ecosystem Simulation
#'
#' @param x An object of class `ecosystem_sim`.
#' @param ... Additional plot options.
#'
#' @return A `ggplot` visualization.
#' @export
#' @rdname ecosystem_sim
ggplot_ecosystem_sim <- function(x, ...) {
  if (!inherits(x, "ecosystem_sim") && !inherits(x, "isle_royale_sim")) {
    stop("Input must be an object of class 'ecosystem_sim' or 'isle_royale_sim'.")
  }
  
  p_map <- autoplot(x$habitat_overlay, ...)
  
  if (!is.null(x$moose_pop) && nrow(x$moose_pop) > 0) {
    moose_sf <- sf::st_as_sf(x$moose_pop, coords = c("lon", "lat"), crs = sf::st_crs(x$habitat_overlay$layer))
    p_map <- p_map +
      ggplot2::geom_sf(data = moose_sf, color = "#27ae60", shape = 21, fill = NA, stroke = 1.0, size = 0.8, alpha = 0.85) +
      ggplot2::geom_sf(data = moose_sf, color = "#27ae60", alpha = 0.4, size = 0.5)
  }
  
  if (!is.null(x$wolf_pop) && nrow(x$wolf_pop) > 0) {
    wolf_sf <- sf::st_as_sf(x$wolf_pop, coords = c("lon", "lat"), crs = sf::st_crs(x$habitat_overlay$layer))
    p_map <- p_map +
      ggplot2::geom_sf(data = wolf_sf, color = "#e74c3c", shape = 24, fill = "#e74c3c", size = 1.2, alpha = 0.9)
  }
  
  eco_title <- if (!is.null(x$ecosystem)) paste0(toupper(substr(x$ecosystem, 1, 1)), substring(x$ecosystem, 2)) else "Ecosystem"
  p_map <- p_map + ggplot2::ggtitle(paste(eco_title, "Simulation (Step", x$nstep, ")"))
  
  if (!is.null(x$historical_data)) {
    df_hist <- x$historical_data
    p_hist <- ggplot2::ggplot(df_hist, ggplot2::aes(x = .data$Year)) +
      ggplot2::geom_line(ggplot2::aes(y = .data$Moose, color = "Historical Moose"), linewidth = 1.0) +
      ggplot2::geom_line(ggplot2::aes(y = .data$Wolves * 40, color = "Historical Wolves (x40)"), linewidth = 1.0, linetype = "dashed") +
      ggplot2::scale_color_manual(
        name = "Empirical Benchmarks",
        values = c("Historical Moose" = "#27ae60", "Historical Wolves (x40)" = "#e74c3c")
      ) +
      ggplot2::theme_minimal() +
      ggplot2::labs(
        title = paste(eco_title, "Census Trajectories"),
        x = "Year", y = "Moose Abundance (Wolves x40)"
      )
    
    if (requireNamespace("cowplot", quietly = TRUE)) {
      return(cowplot::plot_grid(p_map, p_hist, ncol = 1, rel_heights = c(1.2, 1)))
    }
  }
  
  return(p_map)
}

#' @export
plot.ecosystem_sim <- function(x, ...) {
  print(ggplot_ecosystem_sim(x, ...))
}

#' Resolve Cached Spatial Site Datasets
#'
#' Resolves file paths for pre-computed spatial GIS datasets (`.rds`) for a target simulation site
#' or landscape (e.g. `"isle_royale"`), checking installed package directories (`extdata/[site]`)
#' and local development source trees (`inst/extdata/[site]`).
#'
#' @param filename File name string (e.g. `"isle_royale_layer.rds"`).
#' @param site Target site/landscape directory name under `extdata/` (default: `"isle_royale"`).
#'
#' @return Path to target cached dataset file.
#' @export
#' @name get_site_cache_file
#' @rdname get_site_cache_file
get_site_cache_file <- function(filename, site = "isle_royale") {
  pkg_dir <- system.file(file.path("extdata", site), package = "ewing")
  if (pkg_dir != "") {
    fp <- if (filename == "") pkg_dir else file.path(pkg_dir, filename)
    if (file.exists(fp) || dir.exists(fp)) return(fp)
  }
  dev_fp <- if (filename == "") file.path("inst", "extdata", site) else file.path("inst", "extdata", site, filename)
  if (file.exists(dev_fp) || dir.exists(dev_fp)) return(dev_fp)
  if (pkg_dir != "") file.path(pkg_dir, filename) else dev_fp
}

#' @export
#' @rdname get_site_cache_file
get_isle_royale_cache_file <- function(filename) {
  get_site_cache_file(filename, site = "isle_royale")
}
