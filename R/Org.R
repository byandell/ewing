###########################################################################################
### Organism Features
###########################################################################################
#' Internal Engine Accessors (Exported for Companion Packages)
#'
#' Low-level community, organism metadata, temperature, and coordinate helpers
#' exported with `@keywords internal` for use by companion packages (`ewingGIS`,
#' `ewingApp`) without `:::` calls.
#'
#' @importFrom stringr str_remove
#' @importFrom readxl excel_sheets read_excel
#'
#' @param community A `ewing` simulation community object.
#' @param species Character species name.
#' @param feature Character feature column name(s).
#' @param current Optional current stage index or name.
#' @param future Optional future-events data frame.
#' @param org1name,org2name Character organism/substrate names for interaction lookup.
#' @param event Optional event column name.
#' @param datafile Optional character path to data directory or workbook.
#' @param dataname Character dataset table name.
#' @param tri Matrix or `tricoord` object of triangular coordinates.
#' @param xmult,ymult,sq3 Numeric coordinate projection constants.
#' @param lo.hour,hi.hour Numeric hour bounds for active temperature window.
#' @param degreeday Numeric starting degree-day offset.
#' @param messages Logical; print diagnostic messages if `TRUE`.
#' @param element Character temperature list element name.
#' @param sub Optional sub-element name/index.
#' @param value Value to assign to temperature element.
#' @return Requested metadata, species matrix, coordinate data frame, or updated community object.
#' @name ewing_internal
#' @rdname ewing_internal
#' @keywords internal
#' @export
get_org_feature <- function( community, species, feature = names( OrgFeature ))
{
  OrgFeature <- get_org_info( community, "Feature" )
  if (!is.null(OrgFeature)) {
    if( missing( species ))
      return( row.names( OrgFeature ))
    f <- OrgFeature[ species, feature ]
    if( length( feature ) == 1 ) {
      if( any( is.na( f )))
        return( NA )
      f <- as.character( f )
    }
    else {
      f <- apply( f, 2, as.character )
    }
    f <- c( unlist( f ))
    numf <- suppressWarnings(as.numeric( f ))
    if( all( !is.na( numf )))
      f <- numf
    return(f)
  }
  
  # Fallback for webR standalone adapter objects
  if (missing(species)) return(c("host", "parasite"))
  if (missing(feature) || is.null(feature)) return(c(substrate = "substrate", units = "units"))
  if (length(feature) == 1) {
    if (feature == "substrate") return("substrate")
    if (feature == "units") return("units")
    return(NA)
  }
  res <- rep("substrate", length(feature))
  names(res) <- feature
  res
}
##########################################################################################
get_org_hosts <- function( community, species,
                         feature = c("offspring","attack","substrate") ###HOST SPECIFIC###
)
{
  # This seems overly complicated and adds substrate; maybe function name is wrong
  f <- unique( get_org_feature( community, species, feature ))
  # f[match(species, f, nomatch = 0)] # this would only get species
  o <- get_org_feature( community )
  o[ match( f, o, nomatch = 0 ) ]
}
###########################################################################################
#' @rdname ewing_internal
#' @export
get_org_future <- function( community, species, feature, current,
                          future = OrgFuture[[species]] )
{
  OrgFuture <- get_org_info( community, "Future" )
  if (!is.null(OrgFuture) && !is.null(OrgFuture[[species]])) {
    future <- OrgFuture[[species]]
    if( missing( current )) {
      if( missing( feature ))
        return( future )
      future <- future[,feature]
    }
    else {
      if( !is.numeric( current ))
        current <- match( current, future$current, nomatch = 0 )
      if( missing( feature ))
        future <- future[ current, ]
      else
        future <- future[ current, feature ]
    }
    if( is.null( future ))
      return( NA )
    if(is.character( future ))
      future <- as.factor(future)
    return(future)
  }
  
  # Fallback for webR standalone adapter objects
  if (!is.null(community$pop[[species]])) {
    pch_vec <- community$pop[[species]]$pch
    col_vec <- community$pop[[species]]$col
    fut <- data.frame(pch = pch_vec, color = col_vec, stringsAsFactors = FALSE)
    if (missing(feature)) return(fut)
    if (length(feature) == 1) return(fut[[feature]])
    return(fut[, feature, drop = FALSE])
  }
  NULL
}
###########################################################################################
get_host_interact <- function( community, species, host, avail, event )
{
  id <- get_species_element( community, host, "stage", avail )
  interact <- get_org_interact( community, host, species, event )[id]
  interact[ is.na( interact ) ] <- 0
  interact
}
###########################################################################################
#' @rdname ewing_internal
#' @export
get_org_interact <- function( community,
                            org1name = get_org_feature( community, org2name, "substrate" ),
                            org2name, event = NULL )
{
  OrgInteract <- get_org_info( community, "Interact" )
  if (!is.null(OrgInteract) && !is.null(OrgInteract[[org1name]][[org2name]])) {
    tmp <- OrgInteract[[org1name]][[org2name]]
    if( is.null( event ))
      return( tmp )
    event <- as.character( event )
    inter <- tmp[,event]
    if( length( event ) == 1 )
      names( inter ) <- row.names( tmp )
    if(is.character(inter))
      inter <- factor(inter)
    return(inter)
  }
  
  # Fallback for webR standalone adapter objects
  sub_names <- if (!is.null(community$sub_names)) community$sub_names else c("fr1", "fr2", "fr3", "fr4", "twig", "lftop", "lfbot")
  mat <- matrix(1, nrow = length(sub_names), ncol = 1, dimnames = list(sub_names, "substrate"))
  as.data.frame(mat)
}
###########################################################################################
get_org_mean_value <- function( community, species )
{
  OrgMeanValue <- get_org_info( community, "MeanValue" )
  ## The global org$MeanValue[[species]] contains mean value information.
  OrgMeanValue[[species]]
}
###########################################################################################
copy_org_info <- function( fromname, toname )
{
  out <- list()
  for( i in c("sim")) {
    from <- paste( fromname, i, sep = "." )
    if( exists( from )) {
      toto <- paste( toname, i, sep = "." )
      out[[toto]] <- get( from )
      cat( "copied", from, "to", toto, "into list\n" )
    }
  }
  return(out)
}
###########################################################################################
get_alive_on_substrate <- function( community, species, substrate )
{
  alive <- get_org_alive( community, species )
  alive <- seq_along( alive )[alive]
  alive[ substrate == get_species_element( community, species, "sub.stage", alive ) ]
}
###########################################################################################
get_org_alive <- function( community, species, element )
{
  organism <- get_species( community, species )
  ## identify dead organisms (free nodes for leftist tree)
  tmp <- c( FALSE, apply( organism[c("dist","up","left","right"),-1], 2,
                          function( x ) any( x > 1 )))
  if( !any( tmp )) {
    tmpp <- organism["up",1]
    if( tmpp > 1 )
      tmp[tmpp] <- TRUE
  }
  if( !missing( element ))
    tmp <- organism[ element, tmp ]
  tmp
}
###########################################################################################
get_org_age_class <- function( community, species, stage = seq_len( nrow( future )),
                            future = get_org_future( community, species ))
{
  ageclass <- future$ageclass[stage]
  tmp <- !is.na( ageclass )
  if( any( tmp ))
    ageclass[ !is.na( ageclass ) ]
  else
    NA
}
###########################################################################################
get_org_substrate <- function( community, species, elements = seq_len( nrow( inter )),
                             substrate = get_org_feature( community, species, "substrate" ),
                             inter = get_org_interact( community, substrate, species ))
{
  sites <- inter$substrate[elements]
  tmp <- !is.na( sites )
  if( any( tmp ))
    sites[ !is.na( sites ) ]
  else
    NA
}
###########################################################################################
sample_org_substrate <- function( community, species, elements = seq_len( nrow( inter )),
                                substrate.name = get_org_feature( community, species, "substrate" ),
                                inter = get_org_interact( community, substrate.name, species ))
{
  if( is.na( substrate.name ))
    return( elements )
  newsub <- as.matrix( cbind( elements, inter[ elements, levels( factor(inter$substrate) ) ] ))
  apply( newsub, 1, function( x, is ) {
    ns <- sample( levels( factor(is) ), 1, prob = x[-1] / sum( x[-1] ))
    sub <- seq_len( nrow( inter ))[ ns == is ]
    if( length( sub ) > 1 ) {
      newsub <- get_org_interact( community, substrate.name, substrate.name )[x[1],sub]
      sample( sub, 1, prob = newsub / sum( newsub ))
    }
    else
      sub
  }, inter$substrate )
} 
##########################################################################################
### simulation organism administration
##########################################################################################
init_org_info <- function( package, messages = TRUE, datafile = "", ... )
{
  community <- list( pop = list( ))
  community$org <- list( )
  community$org$package <- package
  ## Get data
  community$org$Feature <- get_org_data(community, "organism", "features",
                                      messages, datafile)
  
  community$pop <- list()
  community
}
##########################################################################################
set_org_info <- function( community, species, hosts, package, messages = TRUE,
                        datafile = "", ... )
{
  Organism <- community$org
  
  if( is.null( Organism$Future ))
    Organism$Future <- list( )
  if( is.null( Organism$Interact ))
    Organism$Interact <- list( )
  
  for( j in hosts )
    if( is.null( Organism$Interact[[j]] ))
      Organism$Interact[[j]] <- list( )
  
  ## Do not reset MeanValue as it may have important spline fits!
  if( is.null( Organism$MeanValue ))
    Organism$MeanValue <- list( )
  
  for( i in species ) {
    future <- get_org_data(community, "future", i,
                         messages, datafile)
    
    # Check that future agrees with organism.feature information
    subclass <- Organism$Feature[i,"subclass"]
    if(!(subclass %in% unique(future$ageclass))) {
      stop(paste("Future table", paste("future", i, sep = "."),
                 "does not include", subclass))
    }
    
    level.ageclass <- unique( future$ageclass )
    level.ageclass <- as.character( level.ageclass[ !is.na( level.ageclass ) ] )
    future$ageclass <- ordered( future$ageclass, level.ageclass )
    Organism$Future[[i]] <- future
    for( j in hosts )
      if( i != j ) {
        Organism$Interact[[j]][[i]] <- get_org_data(community, j, i,
                                                  messages, datafile)
        
        # Check that interaction agrees with host current stage information
        # This is messy!
        if(j %in% species) {
          if(!all(row.names(Organism$Interact[[j]][[i]]) %in%
                  c(as.character(Organism$Future[[j]]$current), i))) {
            stop(paste("Interaction table", paste(j, i, sep = "."),
                       "does not match", j, "current stages"))
          }
        }
      }
    if( is.null( Organism$MeanValue[[i]] ))
      Organism$MeanValue[[i]] <- list( )
    else
      cat( "Keeping Mean Value information for", i, "if any\n" )
  }
  for( i in unique( get_org_feature( community, species, "substrate" ))) {
    Organism$Interact[[i]][[i]] <- get_org_data(community, i, i,
                                              messages, datafile)
  }
  community$org <- Organism
  community
}
###########################################################################################
get_org_data <- function(community, left, right,
                       messages = TRUE, datafile = "")
{
  # Get Organism Data from
  #     package data
  #     global data supplied by user
  #     external data file supplied by user
  sheet <- paste( left, right, sep = "." )
  data_exists <- FALSE
  if (is.character(datafile) && length(datafile) == 1 && nzchar(datafile)) {
    if (dir.exists(datafile)) {
      extensions <- c(".txt", ".tsv", ".csv", ".xls", ".xlsx")
      datafile_paths <- file.path(datafile, paste0(sheet, extensions))
      exist_idx <- file.exists(datafile_paths)
      if (any(exist_idx)) {
        datafile <- datafile_paths[exist_idx][1]
        data_exists <- TRUE
      } else {
        data_exists <- FALSE
      }
      sheet <- ""
    } else if (file.exists(datafile)) {
      data_exists <- TRUE
    }
  }

  if (!data_exists && (is.null(datafile) || datafile == "")) {
    def_file <- get_site_cache_file(paste0(sheet, ".txt"), site = "default")
    if (def_file != "" && file.exists(def_file)) {
      datafile <- def_file
      data_exists <- TRUE
      sheet <- ""
    }
  }

  if(!data_exists) {
    # Load package data or get user-provided global data.
    mydata( sheet, get_org_info( community, "package" ), messages = messages)
    my_eval( sheet )
  } else {
    # Read data file from user if provided.
    if(sheet == "")
      my_read(datafile)
    else {
      out <- as.data.frame(readxl::read_excel(datafile, sheet = sheet, .name_repair = "none"))
      if(names(out)[1] == "") { # first column is actual row names
        rownames(out) <- out[[1]]
        out[[1]] <- NULL
      }
      out
    }
  }
}
###########################################################################################
#' @rdname ewing_internal
#' @export
get_org_names <- function(datafile = "") {
  if(datafile == "") {
    c("organism.features", "future.host", "future.parasite",
      "substrate.host", "substrate.parasite", "substrate.substrate",
      "temperature.base", "temperature.par")
  } else {
    readxl::excel_sheets(datafile)
  }
}
###########################################################################################
#' @rdname ewing_internal
#' @export
get_org_data_simple <- function(community, dataname, datafile = ""){
  out <- get_org_data(
    community,
    left = stringr::str_remove(dataname, "\\..*"),
    right = stringr::str_remove(dataname, ".*\\."),
    messages = FALSE, datafile = datafile)
  # Kludge to reinstate rownames as a column
  if(!identical(rownames(out), as.character(seq_len(nrow(out))))) {
    out <- data.frame(rownames = rownames(out), out)
  }
  out
}
###########################################################################################
get_org_info <- function( community, element )
{
  community$org[[element]]
}
###########################################################################################
set_org_mean_value <- function( community, species, stage, mvalue )
{
  ## The global Organism$MeanValue[[species]] contains mean value information.
  community$org$MeanValue[[species]][[stage]] <- mvalue
  community
}
