#' Ewing Substrate by Species
#' 
#' Ewing Substrate by Species with optional hexagonal topology layout, multi-species support, and substrate-level coordinate rescaling.
#' 
#' @aliases ewing_substrate ggplot_ewing_substrate autoplot.ewing_substrate
#' @param community Simulation community object (`ewing` S3 class)
#' @param species Species name or vector of species names (e.g. `"host"`, `"parasite"`, or `c("host", "parasite")`)
#' @param headstuff Title parameters
#' @param units Unit labels
#' @param right Right label
#' @param adj Adjustment
#' @param show_sub Substrate filter (defaults to all active substrates)
#' @param step Current step
#' @param layout Display layout: `"facet"` (default) for separated panels or `"hex"` for global hexagonal substrate grid overlay
#' @param width Substrate radius limit (default: 10)
#' @param step_density Grid density spacing interval (default: 1)
#' @param rescale Logical; if `TRUE` (default for `"hex"` layout), rescales organism local coordinates so they fit strictly within each substrate patch's surface area.
#' @param x_var Axis variable to display: `"step"` (default) or `"time"`.
#' @param ... Additional arguments
#' @export ewing_substrate
#' @importFrom dplyr distinct filter mutate arrange
#' @importFrom tibble tibble
#' @importFrom ggplot2 aes facet_grid facet_wrap geom_text geom_polygon ggplot ggtitle scale_color_manual xlab ylab theme_void coord_fixed guides guide_legend
#' @importFrom rlang .data
ewing_substrate <- function( community,
                             species,
                             headstuff = c( 0, "start", sum( to.plot )),
                             units = get_org_feature( community, species[1], "units" ),
                             right = species[1], adj = c(0,.5,1),
                             show_sub = NULL,
                             step = 0,
                             layout = c("facet", "hex"),
                             width = 10,
                             step_density = 1,
                             rescale = TRUE,
                             x_var = c("step", "time"),
                             ...)
{
  x_var <- match.arg(x_var)
  
  if (inherits(community, "ecosystem_sim") || inherits(community, "isle_royale_sim")) {
    if (missing(species) || is.null(species) || length(species) == 0) {
      species <- get_species(community)
    }
    if (is.null(species) || length(species) == 0) {
      species <- c("moose", "wolf")
    }
    
    dots <- list(...)
    show_land <- if ("show_landmarks" %in% names(dots)) dots$show_landmarks else TRUE
    show_hab <- if ("show_habitat" %in% names(dots)) dots$show_habitat else TRUE
    sp_mode <- if ("species_mode" %in% names(dots)) dots$species_mode else "overlay"
    
    eco_title <- if (!is.null(community$ecosystem) && community$ecosystem != "") {
      if (community$ecosystem == "isle_royale") "Isle Royale" else paste0(toupper(substr(community$ecosystem, 1, 1)), substring(community$ecosystem, 2))
    } else {
      "Isle Royale"
    }
    
    hdr_str <- if (x_var == "step") paste0("Step ", community$nstep) else paste0("Day ", community$nstep)
    
    # Extract future table for Moose
    moose_fut <- community$datasets[["future.moose"]]
    if (is.null(moose_fut)) {
      moose_fut_file <- get_site_cache_file("future.moose.txt", site = community$ecosystem %||% "isle_royale")
      if (file.exists(moose_fut_file)) moose_fut <- tryCatch(utils::read.table(moose_fut_file, header = TRUE, sep = "\t", stringsAsFactors = FALSE), error = function(e) NULL)
    }
    if (!is.null(moose_fut) && "ageclass" %in% names(moose_fut)) {
      moose_fut_sub <- moose_fut[!is.na(moose_fut$ageclass) & moose_fut$ageclass != "" & moose_fut$ageclass != "NA", ]
      moose_fut_sub <- moose_fut_sub[!duplicated(moose_fut_sub$ageclass), ]
      moose_pch_vals <- suppressWarnings(as.numeric(moose_fut_sub$pch))
      moose_pch_vals[is.na(moose_pch_vals)] <- moose_fut_sub$pch[is.na(moose_pch_vals)]
      moose_shapes <- stats::setNames(moose_pch_vals, moose_fut_sub$ageclass)
      moose_colors <- stats::setNames(moose_fut_sub$color, moose_fut_sub$ageclass)
    } else {
      moose_shapes <- c("calf" = 0, "yearling" = 1, "adult" = 2, "senior" = 3)
      moose_colors <- c("calf" = "lightgreen", "yearling" = "green", "adult" = "darkgreen", "senior" = "brown")
    }
    
    # Extract future table for Wolf
    wolf_fut <- community$datasets[["future.wolf"]]
    if (is.null(wolf_fut)) {
      wolf_fut_file <- get_site_cache_file("future.wolf.txt", site = community$ecosystem %||% "isle_royale")
      if (file.exists(wolf_fut_file)) wolf_fut <- tryCatch(utils::read.table(wolf_fut_file, header = TRUE, sep = "\t", stringsAsFactors = FALSE), error = function(e) NULL)
    }
    if (!is.null(wolf_fut) && "ageclass" %in% names(wolf_fut)) {
      wolf_fut_sub <- wolf_fut[!is.na(wolf_fut$ageclass) & wolf_fut$ageclass != "" & wolf_fut$ageclass != "NA", ]
      wolf_fut_sub <- wolf_fut_sub[!duplicated(wolf_fut_sub$ageclass), ]
      wolf_pch_vals <- suppressWarnings(as.numeric(wolf_fut_sub$pch))
      wolf_pch_vals[is.na(wolf_pch_vals)] <- wolf_fut_sub$pch[is.na(wolf_pch_vals)]
      wolf_shapes <- stats::setNames(wolf_pch_vals, wolf_fut_sub$ageclass)
      wolf_colors <- stats::setNames(wolf_fut_sub$color, wolf_fut_sub$ageclass)
    } else {
      wolf_shapes <- c("pup" = 0, "subadult" = 1, "adult" = 2)
      wolf_colors <- c("pup" = "orange", "subadult" = "darkorange", "adult" = "black")
    }
    
    species_lower <- tolower(species)
    include_moose <- any(species_lower %in% c("moose", "host"))
    include_wolf  <- any(species_lower %in% c("wolf", "wolves", "predator", "parasite"))
    
    p_base <- autoplot(community$habitat_overlay, show_landmarks = show_land, show_habitat = show_hab)
    
    plot_moose_fn <- function() {
      if (is.null(community$moose_pop) || nrow(community$moose_pop) == 0) return(p_base + ggplot2::ggtitle(paste0(eco_title, " Moose (0 Individuals)")))
      m_df <- community$moose_pop
      m_df$ageclass <- factor(m_df$ageclass, levels = names(moose_shapes))
      m_sf <- sf::st_as_sf(m_df, coords = c("lon", "lat"), crs = sf::st_crs(community$habitat_overlay$layer))
      p_base +
        ggplot2::geom_sf(data = m_sf, ggplot2::aes(shape = .data$ageclass, color = .data$ageclass),
                         stroke = 1.0, size = 1.8, alpha = 0.85) +
        ggplot2::scale_shape_manual(name = "Moose Age", values = moose_shapes) +
        ggplot2::scale_color_manual(name = "Moose Age", values = moose_colors) +
        ggplot2::ggtitle(paste0(eco_title, " Moose (", hdr_str, ")"))
    }
    
    plot_wolf_fn <- function() {
      if (is.null(community$wolf_pop) || nrow(community$wolf_pop) == 0) return(p_base + ggplot2::ggtitle(paste0(eco_title, " Wolves (0 Individuals)")))
      w_df <- community$wolf_pop
      w_df$ageclass <- factor(w_df$ageclass, levels = names(wolf_shapes))
      w_sf <- sf::st_as_sf(w_df, coords = c("lon", "lat"), crs = sf::st_crs(community$habitat_overlay$layer))
      p_base +
        ggplot2::geom_sf(data = w_sf, ggplot2::aes(shape = .data$ageclass, color = .data$ageclass),
                         stroke = 1.2, size = 2.2, alpha = 0.95) +
        ggplot2::scale_shape_manual(name = "Wolf Age", values = wolf_shapes) +
        ggplot2::scale_color_manual(name = "Wolf Age", values = wolf_colors) +
        ggplot2::ggtitle(paste0(eco_title, " Wolves (", hdr_str, ")"))
    }
    
    if (sp_mode == "separate" && include_moose && include_wolf) {
      p1 <- plot_moose_fn()
      p2 <- plot_wolf_fn()
      return(cowplot::plot_grid(p1, p2, ncol = 2, align = "h"))
    }
    
    if (include_moose && !include_wolf) {
      return(plot_moose_fn())
    }
    
    if (!include_moose && include_wolf) {
      return(plot_wolf_fn())
    }
    
    if (include_moose && include_wolf) {
      m_df <- community$moose_pop
      w_df <- community$wolf_pop
      
      sf_list <- list()
      if (!is.null(m_df) && nrow(m_df) > 0) {
        m_df$Stage <- paste0("Moose: ", m_df$ageclass)
        m_sf <- sf::st_as_sf(m_df, coords = c("lon", "lat"), crs = sf::st_crs(community$habitat_overlay$layer))
        sf_list[["moose"]] <- m_sf
      }
      if (!is.null(w_df) && nrow(w_df) > 0) {
        w_df$Stage <- paste0("Wolf: ", w_df$ageclass)
        w_sf <- sf::st_as_sf(w_df, coords = c("lon", "lat"), crs = sf::st_crs(community$habitat_overlay$layer))
        sf_list[["wolf"]] <- w_sf
      }
      
      if (length(sf_list) == 0) {
        return(p_base + ggplot2::ggtitle(paste0(eco_title, " Substrate Plot (", hdr_str, ")")))
      }
      
      m_labels <- paste0("Moose: ", names(moose_shapes))
      w_labels <- paste0("Wolf: ", names(wolf_shapes))
      
      all_labels <- c(m_labels, w_labels)
      all_shapes <- c(moose_shapes, wolf_shapes)
      names(all_shapes) <- all_labels
      all_colors <- c(moose_colors, wolf_colors)
      names(all_colors) <- all_labels
      
      combined_sf <- do.call(rbind, lapply(sf_list, function(x) x[, c("id", "species", "ageclass", "Stage", "geometry")]))
      combined_sf$Stage <- factor(combined_sf$Stage, levels = all_labels[all_labels %in% unique(combined_sf$Stage)])
      
      p_over <- p_base +
        ggplot2::geom_sf(data = combined_sf, ggplot2::aes(shape = .data$Stage, color = .data$Stage),
                         stroke = 1.1, size = 1.9, alpha = 0.90) +
        ggplot2::scale_shape_manual(name = "Species & Stage", values = all_shapes) +
        ggplot2::scale_color_manual(name = "Species & Stage", values = all_colors) +
        ggplot2::ggtitle(paste0(eco_title, " Substrate Plot (", hdr_str, ")"))
      
      return(p_over)
    }
    
    return(p_base + ggplot2::ggtitle(paste0(eco_title, " Substrate Plot (No Species Selected)")))
  }

  layout <- match.arg(layout)
  
  if (length(species) > 1) {
    res_list <- lapply(species, function(sp) {
      df <- ewing_substrate(community = community, species = sp, headstuff = headstuff,
                            units = units, right = right, adj = adj, show_sub = show_sub,
                            step = step, layout = layout, width = width, step_density = step_density,
                            rescale = rescale, ...)
      if (!is.null(df) && nrow(df) > 0) {
        df$species <- sp
      }
      df
    })
    res_list <- res_list[!sapply(res_list, is.null)]
    if (length(res_list) == 0) return(NULL)
    combined <- do.call(rbind, res_list)
    attr(combined, "species") <- paste(species, collapse = " & ")
    step_val <- if (!is.null(community$step)) community$step else if (!is.null(community$count$step)) community$count$step else if (!is.null(attr(community, "nstep"))) attr(community, "nstep") else step
    attr(combined, "step") <- step_val
    attr(combined, "layout") <- layout
    attr(combined, "width") <- width
    attr(combined, "step_density") <- step_density
    class(combined) <- c("ewing_substrate", class(combined))
    return(combined)
  }
  
  ## plot current stages for species (except random parasites)
  organism <- get_species( community, species )[,-1]
  if(is.null(organism)) # species is not in community
    return(NULL)
  
  future <- get_org_future( community, species, c("color","pch") )
  
  # Substrate names mapping (e.g. fr1, fr2, fr3, fr4, twig, lftop, lfbot)
  substrate_feat <- get_org_feature( community, species, "substrate")
  sub_interact <- get_org_interact(community, substrate_feat, species)
  substrates <- rownames(sub_interact)
  if (is.null(substrates) || length(substrates) == 0) {
    substrates <- names(get_org_interact(community, substrate_feat, substrate_feat))
  }
  if (is.null(show_sub)) show_sub <- substrates
  
  position <- paste( "pos", letters[1:3], sep = "." )
  
  if (layout == "hex") {
    topo <- substrate_topology(width = width, step = step_density)
    n_org <- ncol(organism)
    gx <- numeric(n_org)
    gy <- numeric(n_org)
    
    sub_indices <- organism["sub.stage", ]
    org_sub_names <- substrates[sub_indices]
    
    # Process organisms per substrate patch to rescale local coordinates into substrate surface triangle
    unique_subs <- unique(org_sub_names)
    
    for (sub in unique_subs) {
      idx <- which(org_sub_names == sub)
      
      target_name <- sub
      if (!target_name %in% names(topo)) {
        if (target_name == "twig") target_name <- "tw1"
        if (target_name == "tw1") target_name <- "twig"
      }
      
      cfg <- topo[[target_name]]
      
      pa <- organism["pos.a", idx]
      pb <- organism["pos.b", idx]
      pc <- organism["pos.c", idx]
      
      if (!is.null(cfg)) {
        # Determine substrate surface width (allows substrates of different sizes in future)
        W_sub <- if (!is.null(cfg$width)) (cfg$width - step_density) else (width - step_density)
        
        if (rescale) {
          amin <- min(pa); amax <- max(pa)
          bmin <- min(pb); bmax <- max(pb)
          
          u <- if (amax > amin) (pa - amin) / (amax - amin) else rep(0.5, length(idx))
          v <- if (bmax > bmin) (pb - bmin) / (bmax - bmin) else rep(0.5, length(idx))
          
          # 15% inner padding to ensure symbols sit comfortably inside substrate polygon borders
          u_m <- 0.15 + 0.70 * u
          v_m <- 0.15 + 0.70 * v
          
          a_p <- u_m * W_sub
          b_p <- v_m * (W_sub - a_p)
          c_p <- -(a_p + b_p)
        } else {
          a_p <- pa
          b_p <- pb
          c_p <- pc
        }
        
        off <- cfg$offset
        if (cfg$dir == "up") {
          ga <- a_p + off[1]
          gb <- b_p + off[2]
          gc <- c_p + off[3]
        } else {
          ga <- -a_p + off[1]
          gb <- -b_p + off[2]
          gc <- -c_p + off[3]
        }
        car <- tri2car(tricoord(ga, gb, gc))
        gx[idx] <- car$x
        gy[idx] <- car$y
      } else {
        car <- tri2car(organism[position, idx, drop = FALSE])
        gx[idx] <- car$x
        gy[idx] <- car$y
      }
    }
    
    xy <- data.frame(x = gx, y = gy)
  } else {
    xy <- tri2car( organism[position,] )
  }
  
  dat <- dplyr::filter(
    dplyr::mutate(
      tibble::tibble(xy), 
      stage = organism["stage",],
      substrate = substrates[organism["sub.stage",]],
      pchar = factor(as.character( future$pch[.data$stage + 1] ), levels = unique(as.character(future$pch))),
      color = as.character( future$color[.data$stage + 1] ),
      species = species),
    .data$substrate %in% show_sub)
  
  attr(dat, "species") <- species
  step_val <- if (!is.null(community$step)) community$step else if (!is.null(community$count$step)) community$count$step else if (!is.null(attr(community, "nstep"))) attr(community, "nstep") else step
  attr(dat, "step") <- step_val
  attr(dat, "layout") <- layout
  attr(dat, "width") <- width
  attr(dat, "step_density") <- step_density
  class(dat) <- c("ewing_substrate", class(dat))
  dat
}

#' @param object Object of class `ewing_substrate`
#' @param xlab Label for x axis (facet layout)
#' @param ylab Label for y axis (facet layout)
#' @param layout Display layout (`"facet"` or `"hex"`)
#' @param width Substrate radius limit (for hex layout)
#' @param step_density Grid density spacing interval (for hex layout)
#' @param layers Display layers for hex layout: vector containing any of `"poly"`, `"hex"`, `"organisms"`, `"centers"`, `"labels"`
#' @param ... Additional arguments
#' @importFrom ggplot2 aes facet_grid facet_wrap geom_text geom_polygon ggplot scale_color_manual xlab ylab theme_void coord_fixed guides guide_legend
#' @importFrom rlang .data
#' @importFrom dplyr distinct arrange
#' @rdname ewing_substrate
#' @export
ggplot_ewing_substrate <- function(object,
                                   xlab = "horizontal", ylab = "vertical",
                                   layout = attr(object, "layout"),
                                   width = attr(object, "width"),
                                   step_density = attr(object, "step_density"),
                                   layers = c("poly", "hex", "organisms", "centers", "labels"),
                                   ...)
{
  if (inherits(object, "ggplot")) return(object)
  if (is.null(layout)) layout <- "facet"
  if (is.null(width)) width <- 10
  if (is.null(step_density)) step_density <- 1
  
  species <- attr(object, "species")
  step <- attr(object, "step")
  
  # Allows same color for different pchar, but only one color per pchar.
  tmp <- dplyr::arrange(
    dplyr::distinct(
      dplyr::distinct(object, .data$pchar, .data$color),
      .data$pchar, .keep_all = TRUE),
    .data$pchar)
  col.palate <- tmp$color
  names(col.palate) <- as.character(tmp$pchar)
  
  if (layout == "hex") {
    topo <- substrate_topology(width = width, step = step_density)
    sub_obj <- create_substrate(topo, width = width, step = step_density)
    hex_overlay <- create_hex_overlay(sub_obj, step = step_density)
    
    p <- ggplot2::ggplot()
    if ("poly" %in% layers && nrow(sub_obj$poly) > 0) {
      p <- p + ggplot2::geom_polygon(data = sub_obj$poly, ggplot2::aes(x = x, y = y, group = substrate), 
                                     fill = NA, color = "black", linewidth = 0.7)
    }
    if ("hex" %in% layers && nrow(hex_overlay) > 0) {
      p <- p + ggplot2::geom_polygon(data = hex_overlay, ggplot2::aes(x = x, y = y, group = cell_id), 
                                     fill = NA, color = "gray75", linewidth = 0.3)
    }
    if ("organisms" %in% layers && nrow(object) > 0) {
      p <- p + ggplot2::geom_text(data = object, ggplot2::aes(x = x, y = y, label = pchar, color = pchar), 
                                  fontface = "bold", size = 4) +
        ggplot2::scale_color_manual(name = "Stage", values = col.palate) +
        ggplot2::guides(color = ggplot2::guide_legend(override.aes = list(label = names(col.palate))))
    }
    if ("centers" %in% layers && nrow(sub_obj$centers) > 0) {
      p <- p + ggplot2::geom_text(data = sub_obj$centers, ggplot2::aes(x = x, y = y, label = substrate), 
                                  color = "black", fontface = "bold", size = 4.5)
    }
    if ("labels" %in% layers && nrow(sub_obj$labels) > 0) {
      p <- p + ggplot2::geom_text(data = sub_obj$labels, ggplot2::aes(x = x, y = y, label = label), 
                                  color = "darkred", fontface = "bold", size = 3.5)
    }
    
    return(p + ggplot2::theme_void() + 
             ggplot2::theme(plot.margin = ggplot2::margin(2, 2, 2, 2, "pt")) +
             ggplot2::coord_fixed() + 
             ggplot2::ggtitle(paste(species, "on Hex Substrate Grid at", step, "steps")))
  }
  
  # Default Facet View by Substrate Component
  ggplot2::ggplot(object) +
    ggplot2::aes(.data$x, .data$y, label = .data$pchar, col = .data$pchar) +
    ggplot2::geom_text() +
    ggplot2::facet_wrap(~ substrate) +
    ggplot2::xlab(xlab) +
    ggplot2::ylab(ylab) +
    ggplot2::scale_color_manual(name = "Stage", values = col.palate) + 
    ggplot2::guides(color = ggplot2::guide_legend(override.aes = list(label = names(col.palate)))) +
    ggplot2::ggtitle(paste(species, "on substrate at", step, "steps"))
}
#' @export
#' @rdname ewing_substrate
#' @method autoplot ewing_substrate
autoplot.ewing_substrate <- function(object, ...)
  ggplot_ewing_substrate(object, ...)
