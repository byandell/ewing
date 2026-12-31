# Helper to render standalone Shinylive WebAssembly apps cleanly without webr::install()

render_standalone_app <- function(app_name, height = 800) {
  cat("```{shinylive-r}\n")
  cat("#| standalone: true\n")
  cat(paste0("#| viewerHeight: ", height, "\n"))
  cat("#| components: [viewer]\n\n")
  
  # Standard webR pre-installed libraries
  cat("library(shiny)\n")
  cat("library(bslib)\n")
  if (app_name %in% c("triangle_app", "hexmove_app", "sysethol_app", "isle_royale_app")) {
    cat("library(ggplot2)\n")
    cat("library(cowplot)\n")
  }
  if (app_name %in% c("hexmove_app", "sysethol_app", "temp_app", "isle_royale_app")) {
    cat("library(dplyr)\n")
    cat("library(tidyr)\n")
    cat("library(tibble)\n")
    cat("library(rlang)\n")
  }
  if (app_name %in% c("five_plot_app", "five_show_app", "temp_app", "sysethol_app")) {
    cat("library(splines)\n")
  }
  cat("library(stats)\n")
  cat("library(graphics)\n")
  cat('.ewing_pkg <- "ewing"\n\n')
  
  # Locate R and data directories robustly regardless of current working directory
  r_dirs <- Filter(dir.exists, c("R", "../R", "../../R", "../ewingApp/R", "../../ewingApp/R", "../ewingGIS/R", "../../ewingGIS/R"))
  default_dir <- if (dir.exists("inst/extdata/default")) "inst/extdata/default" else if (dir.exists("../inst/extdata/default")) "../inst/extdata/default" else file.path("..", "..", "inst", "extdata", "default")
  ir_dir <- { cands <- c(system.file("extdata/isle_royale", package = "ewingGIS"), "../ewingGIS/inst/extdata/isle_royale", "../../ewingGIS/inst/extdata/isle_royale", "inst/extdata/isle_royale"); cands <- cands[nzchar(cands) & dir.exists(cands)]; if (length(cands)) cands[1] else "" }
  
  # Auto-include default data tables for apps that require simulation datasets
  if (app_name %in% c("sysethol_app", "hexmove_app", "temp_app")) {
    data_files <- list.files(default_dir, pattern = "\\.txt$", full.names = TRUE)
    for (f in data_files) {
      tbl_name <- sub("\\.txt$", "", basename(f))
      df <- tryCatch(read.table(f, header = TRUE, fill = TRUE, check.names = FALSE, stringsAsFactors = FALSE), error = function(e) NULL)
      if (!is.null(df)) {
        cat(paste0("# --- Auto-Included Data Table: ", tbl_name, " ---\n"))
        cat(paste0(tbl_name, " <- "))
        dput(df)
        cat("\n\n")
      }
    }
  }
  
  # Auto-include Isle Royale data tables for isle_royale_app
  if (app_name == "isle_royale_app") {
    cat("# --- Auto-Included Isle Royale Datasets List ---\n")
    cat("isle_royale_datasets <- list()\n")
    ir_files <- list.files(ir_dir, pattern = "\\.txt$", full.names = TRUE)
    for (f in ir_files) {
      tbl_name <- sub("\\.txt$", "", basename(f))
      df <- tryCatch(read.table(f, header = TRUE, sep = "\t", fill = TRUE, check.names = FALSE, stringsAsFactors = FALSE), error = function(e) NULL)
      if (!is.null(df)) {
        cat(paste0("# --- Auto-Included Data Table: ", tbl_name, " ---\n"))
        cat(paste0(tbl_name, " <- "))
        dput(df)
        cat(paste0("isle_royale_datasets[['", tbl_name, "']] <- ", tbl_name, "\n\n"))
      }
    }
    
    # Auto-include historical wolf_moose.csv
    csv_file <- if (file.exists("inst/doc/isle_royale/wolf_moose.csv")) "inst/doc/isle_royale/wolf_moose.csv" else if (file.exists("../inst/doc/isle_royale/wolf_moose.csv")) "../inst/doc/isle_royale/wolf_moose.csv" else file.path("..", "..", "inst", "doc", "isle_royale", "wolf_moose.csv")
    if (file.exists(csv_file)) {
      df_wm <- tryCatch(read.csv(csv_file, stringsAsFactors = FALSE), error = function(e) NULL)
      if (!is.null(df_wm)) {
        cat("# --- Auto-Included Historical Census Data: wolf_moose ---\n")
        cat("wolf_moose <- ")
        dput(df_wm)
        cat("isle_royale_datasets[['wolf_moose']] <- wolf_moose\n\n")
      }
    }
    
    # Auto-include spatial sf objects (isle_royale_features.rds, isle_royale_landmarks.rds)
    rds_files <- list.files(ir_dir, pattern = "\\.rds$", full.names = TRUE)
    for (f in rds_files) {
      tbl_name <- sub("\\.rds$", "", basename(f))
      obj <- tryCatch(readRDS(f), error = function(e) NULL)
      if (!is.null(obj)) {
        cat(paste0("# --- Auto-Included Spatial RDS Object: ", tbl_name, " ---\n"))
        cat(paste0(tbl_name, " <- "))
        dput(obj)
        cat(paste0("isle_royale_datasets[['", tbl_name, "']] <- ", tbl_name, "\n\n"))
      }
    }
  }
  
  # Standard core simulation engine source files (excluding sf/leaflet GIS files)
  sim_core_files <- c(
    "utils_deps.R", "scale_mode_module.R", "diagnostics.R", "spline.R", "triangle.R", "substrate_triangle.R", "ewing_substrate.R",
    "ewing_ageclass.R", "ewing_envelope.R", "ewing_snapshot.R", "temp.R",
    "init_temp.R", "temp_design.R", "temp_plot.R", "my.R", "org.R",
    "organism_features.R", "future.R", "future_host.R", "future_meanvalue.R",
    "substrate_host.R", "host_parasite.R", "simdata.R", "redscale.R",
    "init_simulation.R", "init_population.R", "init_timing.R", "init_count.R",
    "future_events.R", "step_simulation.R", "event.R", "event_future.R", "events.R", "leftist.R",
    "community.R", "c_ewing.R", "move.R", "offspring.R", "sim.R", "simple.R",
    "ring.R", "sierpinski.R", "file_count.R", "count_join.R", "summary_ewing.R",
    "summary_simobj.R", "ewing_discrete.R", "make_ewing_discrete.R",
    "ggplot_ewing.R", "ggplot_current.R", "plot_null.R"
  )
  
  # Map apps to their required lightweight R source files
  app_files <- switch(app_name,
    five_plot_app = c("spline.R", "five.R", "five_plot_app.R"),
    five_show_app = c("spline.R", "five.R", "five_show_app.R"),
    triangle_app = c("triangle.R", "substrate_triangle.R", "triangle_app.R"),
    temp_app     = c(sim_core_files, "temp_app.R"),
    hexmove_app  = c(sim_core_files, "step_controls.R", "init_par_app.R", "init_app.R", "substrate_app.R", "hexmove_app.R"),
    sysethol_app = c(
      sim_core_files, "step_controls.R", "init_par_app.R", "init_app.R", "substrate_app.R", "dist_plot_app.R",
      "mult_app.R", "default_choices.R", "discover_dataset_tables.R", "input_app.R", "orig_ewing_app.R", "env_plot_app.R", "download_app.R",
      "sim_app.R", "future_app.R", "sysethol_app.R"
    ),
    isle_royale_app = c(
      sim_core_files, "step_controls.R", "init_par_app.R", "init_app.R", "substrate_app.R", "dist_plot_app.R",
      "mult_app.R", "default_choices.R", "discover_dataset_tables.R", "input_app.R", "habitat.R", "ecosystem_sim.R", "ecosystem_app.R", "isle_royale_sim.R", "isle_royale_app.R"
    )
  )
  
  # Read and output each required R source file (stripping roxygen lines)
  for (f in app_files) {
    fp <- { cands <- file.path(r_dirs, f); cands <- cands[file.exists(cands)]; if (length(cands)) cands[1] else "" }
    if (file.exists(fp)) {
      lines <- readLines(fp, warn = FALSE)
      lines <- lines[!grepl("^\\s*#'", lines)]
      lines <- gsub('package\\s*=\\s*["\']ewing["\']', 'package = .ewing_pkg', lines)
      cat(paste0("# --- Source: ", f, " ---\n"))
      cat(paste(lines, collapse = "\n"))
      cat("\n\n")
    } else {
      warning(paste("Source file not found:", fp))
    }
  }
  
  cat("# --- Launch Application ---\n")
  cat(paste0(app_name, "()\n"))
  cat("```\n")
}
