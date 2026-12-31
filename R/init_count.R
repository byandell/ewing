###########################################################################################
### Simulation count object administration
###########################################################################################
init_count <- function( community, species, debugit = FALSE, file = NULL, append = FALSE,
                       messages = TRUE, ... )
{
  if(messages) {
    cat( "initial" )
    for( i in species)
      cat( ":", i, sum( apply( get_species( community, i ), 2,
                               function(x) !all(x[c("dist","left","right","up")]==1))) - 1 )
    cat( "\n" )
  }
  
  old_counts <- if (append) get_count( community, , "counts" ) else NULL
  old_step <- if (append) get_count( community, , "step" ) else 0

  count <- list()
  ## leftist tree counters
  count$mintime <- numeric( length( species ))
  count$base <- numeric( length( species ))
  names( count$base ) <- names( count$mintime ) <- species
  count$free <- list()
  
  ## initialize lists to keep track of events
  count$events <- count$countage <- count$countsub <- count$nameage <- count$namesub <- list()
  
  ## Set up hour to degreeday spline based on range of hours if any
  simmin <- c(hr=Inf,DD=Inf)
  for( i in species ) {
    if( is.null( get_species( community, i )))
      stop( paste( "Missing species", i ))
    count$free[[i]] <- 1
    count$base[i] <- get_base( community, i )
    units <- get_org_feature( community, i, "units" )
    tmp <- get_individual( community, i )["time"]
    if( tmp < simmin[units] )
      simmin[units]<- tmp
  }
  if( !append && max( simmin ) < Inf ) {
    community <- active_temp( community, simmin["hr"], , simmin["DD"], messages = messages )
  }
  esums <- c("initial","during","final")
  tmpfn <- function( counter )
  {
    rownames <- levels( counter )
    array( 0, length( rownames ), dimnames = list( rownames ))
  }
  subclass <- get_org_feature( community, species, "subclass" )
  names( subclass ) <- species
  for( i in species ) {
    species.time <- get_individual( community, i )["time"]
    count$mintime[i] <- get_time( community, i, species.time )
    future <- get_org_future( community, i )
    ## possible future events
    count$events[[i]] <- matrix( 0, nrow( future ), length( esums ),
                                 dimnames = list( as.character( future$current ), esums ))
    ## current record of future events
    count$countage[[i]] <- tmpfn( get_org_future( community, i, "ageclass" ))
    count$countsub[[i]] <- tmpfn( get_org_interact( community,, i, "substrate" ))
    
    if( species.time < Inf ) {
      ## count by age groups
      stage <- get_org_alive( community, i, "stage" )
      if( length( stage )) {
        classes <- get_org_age_class( community, i, stage )
        tmp <- table( classes )
        count$countage[[i]][ names( tmp ) ] <- tmp
      }
      ## count by substrate
      substage <- get_org_alive( community, i, "sub.stage" )
      ## only for individuals of class = subclass[i]
      substage <- substage[ subclass[i] == get_org_age_class( community, i, stage ) ]
      if( length( substage )) {
        classes <- get_org_interact( community,, i, "substrate" )
        tmp <- table( classes[substage] )
        count$countsub[[i]][ names( tmp ) ] <- tmp
      }
    }
  }
  count$debug <- debugit
  
  # If file is NULL, then don't write to file; keep counts internal
  count$file <- file
  if (append && !is.null(old_counts)) {
    count$counts <- old_counts
    count$step <- old_step
  }
  
  community$count <- count
  
  ## Put counts in file
  community <- put_count( community, append )
  
  ## tally events at start of simulation
  set_events( community, "initial" )
}
###########################################################################################
get_count <- function( community, species, element )
{
  count <- community$count[[element]]
  if( !missing( species ))
    count <- count[[species]]
  count
}
###########################################################################################
set_step <- function( community, step )
  set_count( community,, list( step = step ))
###########################################################################################
set_count <- function( community, species, elements )
{
  count <- community$count
  for( i in names( elements )) {
    if( missing( species ))
      count[[i]] <- elements[[i]]
    else
      count[[i]][[species]] <- elements[[i]]
  }
  community$count <- count
  community
}
