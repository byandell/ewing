#' Plot Current Spatial Distribution of Individuals
#'
#' Renders the current spatial positions and life stages of living individuals
#' for a given species using `ggplot2`.
#'
#' @param x An `ewing` simulation object.
#' @param species Character name of species to plot.
#' @param col Color vector mapped to organism stages.
#' @param headstuff Header metadata vector.
#' @param units Time units for the species.
#' @param right Right-hand label (default: `species`).
#' @param adj Text alignment adjustments.
#' @param position Character vector of tridiagonal coordinate column names.
#' @param pch Plotting character labels by stage.
#' @param cex Character expansion factor.
#' @param stage Numeric vector of current stage indices.
#' @param xlab Horizontal axis label.
#' @param ylab Vertical axis label.
#' @param future Data frame of stage colors and symbols.
#' @param facet Logical; facet by substrate if `TRUE`.
#' @param ... Additional plotting arguments.
#' @return A `ggplot` object (or `NULL` if no individuals exist).
#' @export
#' @importFrom graphics lines mtext par text
#' @importFrom ggplot2 aes facet_wrap geom_text ggplot ggtitle scale_color_manual theme xlab ylab
ggplot_current <- function( x,
                          species,
                          col = as.character( future$color[stage] ),
                          headstuff = c( 0, "start"),
                          units = get_org_feature( x, species, "units" ),
                          right = species, adj = c(0,.5,1),
                          position = paste( "pos", letters[1:3], sep = "." ),
                          pch = as.character( future$pch[stage] ), cex = 0.5,
                          stage = organism["stage",],
                          xlab = "horizontal", ylab = "vertical",
                          future = get_org_future( x, species, c("color","pch") ),
                          facet = TRUE, ...)
{
  ## plot current stages for species (except random parasites)
  organism <- get_species( x, species )[,-1]
  if(is.null(organism))
    return(NULL)
  
  tri_coord <- tri2car( organism[position,] )
  tri_coord$col <- NA
  tri_coord$label <- pch
  values <- future$color
  names(values) <- future$pch
  values <- unique(values)

  # Facet by Substrate.
  # This needs to use generic function to get substrate names.
  tmp <- names(x$org$Interact$substrate$substrate)
  tri_coord$substrate <- tmp[organism["sub.stage",]]
  
  p <- ggplot2::ggplot(tri_coord) +
    ggplot2::aes(x, y, col = label, label = label) +
    ggplot2::geom_text(size=3) +
    ggplot2::xlab(xlab) +
    ggplot2::ylab(ylab) +
    ggplot2::ggtitle(paste(units, "future event", right),
      subtitle = paste(headstuff, collapse = " ")) +
    ggplot2::scale_color_manual(values = values)
  if(facet) {
    p <- p + ggplot2::facet_wrap(~substrate)
  }
  p
}
