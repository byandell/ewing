#' @importFrom stringr str_detect str_remove
#' @importFrom readxl excel_sheets
#' @importFrom tools file_ext
#' @rdname ewing_internal
#' @export
get_organisms <- function(datafile = "") {
  org <- list(species = c("host", "parasite"), substrates = "substrate")
  if(datafile != "") {
    if(tools::file_ext(datafile) %in% c("xls","xlsx")){
      sheets <- readxl::excel_sheets(datafile)
      species <- stringr::str_remove(
        sheets[stringr::str_detect(sheets, "future\\.")],
        "future\\.")
      substrates <- unique(stringr::str_remove(
        sheets[stringr::str_detect(sheets, paste("\\.", species, sep = "", collapse = "|")) &
        !stringr::str_detect(sheets, paste(c("future", species), "\\.", sep = "", collapse = "|"))],
        "\\..*"))
      org <- list(species = species, substrates = substrates)
    }
  }
  org
}
###########################################################################################
#' @rdname ewing_internal
#' @export
get_species <- function( community, species ) {
  if (inherits(community, "ecosystem_sim") || inherits(community, "isle_royale_sim")) {
    spp_names <- if (!is.null(community$pop) && length(community$pop) > 0) {
      names(community$pop)
    } else {
      c("moose", "wolf")
    }
    if (missing(species)) return(spp_names)
    if (is.numeric(species)) species <- spp_names[species]
    if (is.null(species)) return(NULL)
    sp_lower <- tolower(species)
    if (sp_lower %in% c("moose", "host") && !is.null(community$moose_pop)) return(community$moose_pop)
    if (sp_lower %in% c("wolf", "wolves", "predator", "parasite") && !is.null(community$wolf_pop)) return(community$wolf_pop)
    if (!is.null(community$pop[[species]])) return(community$pop[[species]])
    return(NULL)
  }
  
  if( missing( species ))
    return( names( community$pop ))
  if( is.numeric( species ))
    species <- names( community$pop )[species]
  if( is.null( species ) || !species %in% names( community$pop ))
    return( NULL )
  
  ans <- community$pop[[species]]
  if (is.list(ans) && !is.matrix(ans) && !is.data.frame(ans) && !is.null(ans$org)) {
    ans <- ans$org
  }
  if (is.matrix(ans) || is.data.frame(ans)) {
    if (!"up" %in% rownames(ans) && (is.null(colnames(ans)) || colnames(ans)[1] != "dummy")) {
      dummy <- ans[, 1, drop = FALSE]
      colnames(dummy) <- "dummy"
      return(cbind(dummy, ans))
    }
  }
  ans
}
###########################################################################################
get_species_element <- function( community, species, rows, cols )
  community$pop[[species]][rows,cols]
###########################################################################################
put_species <- function( community, species, value )
{
  community$pop[[species]] <- value
  community
}
###############################################################################
put_individual <- function( community, species, individual,
                           id = get_base( community, species ))
{
  community$pop[[species]][,id] <- individual
  community
}  
###############################################################################
get_individual <- function( community, species,
                           id = get_base( community, species ))
  community$pop[[species]][,id]
###############################################################################
get_base <- function( community, species )
  community$pop[[species]]["up",1]
