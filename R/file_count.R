#' @importFrom dplyr bind_rows
#' @importFrom utils read.table
#' @importFrom tibble tibble
put_count <- function( community, append = FALSE )
{
  species <- get_species( community )
  
  countage <- get_count( community,, "countage")
  countsub <- get_count( community,, "countsub")
  countbase <- get_count( community,, "base")
  step_now <- if (append) (get_count( community,, "step" ) %||% 0) else 0
  
  cnames <- c("step", "time", "future",
              paste( "count", 
                     seq( max( unlist( lapply( countage, length )) +
                                 unlist( lapply( countsub, length )))),
                     sep = "" ))

  cnums <- list()
  for( i in species ) {
    cnums[[i]] <- c(
      step_now,
      get_species_element( community, i, c("time","stage"), countbase[i] ),
      countage[[i]],
      countsub[[i]])
  }

  file <- get_count( community,, "file" )
  if(!is.null(file) && is.character(file) && length(file) > 0) {
    if( !( file.exists( file ) & append ))
      cat( "species", cnames, "\n", file = file )
    for( i in species ) {
      cat( i, cnums[[i]], "\n", file = file, append = TRUE )
    }
    community
  } else {
    if(append) {
      counts <- get_count( community,, "counts")
    } else {
      counts <- NULL
    }
    newcounts <- matrix(NA, length(species), length(cnames),
                       dimnames = list(species, cnames)) 
    for(i in species) {
      newcounts[i, seq_along(cnums[[i]])] <- cnums[[i]]
    }
    newcounts <- tibble::tibble(
      data.frame(
        species = species,
        newcounts))
    counts <- dplyr::bind_rows(
      counts,
      newcounts)
    
    set_count( community,, list(counts = counts))
  }
}
###########################################################################################
write_count <- function( community, species, time, future, countage, countsub)
{
  nstep <- get_count( community,, "step" )
  
  cnums <- c(nstep, time, future, countage, countsub)
  
  file <- get_count( community,, "file" )
  if(!is.null(file) && is.character(file) && length(file) > 0) {
    cat( species, cnums, "\n", file = file, append = TRUE )
    
    community
  } else {
    counts <- get_count( community,, "counts")
    cnames <- names(counts)[-1]
    
    newcounts <- matrix(NA, 1, length(cnames),
                          dimnames = list(species, cnames)) 
    newcounts[1, seq_along(cnums)] <- cnums
    
    newcounts <- tibble::tibble(
      data.frame(
        species = species,
        newcounts))
    counts <- dplyr::bind_rows(
      counts,
      newcounts)
    
    set_count( community,, list(counts = counts))
  }
}
###########################################################################################
#' Read Simulation Count Matrices by Species
#'
#' Extracts species-level step, time, age-class, and substrate count matrices
#' from an `ewing` simulation object or its associated output file.
#'
#' @param community An `ewing` simulation object.
#' @param species Character vector of species names to extract.
#' @return Named list of numeric matrices (one per species).
#' @export
#' @importFrom utils read.table
read_count <- function( community, species = unique(counts$species) )
{
  file <- get_count( community,, "file" )
  if(!is.null(file)) {
    counts <- utils::read.table( file, header = TRUE, fill = TRUE )
  } else {
    counts <- get_count( community,, "counts")
  }
  
  count <- list()
  for( i in species ) {
    colnames <- c( levels( get_org_future( community, i, "ageclass" )),
                   levels( get_org_interact( community,, i, "substrate" )))
    count[[i]] <- as.matrix( counts[ counts$species == i, seq( 2, 4 + length( colnames )) ] )
    dimnames( count[[i]] ) <- list( count[[i]][,"step"],
                                    c( "step", "time", "future", colnames ))
  }
  count
}

