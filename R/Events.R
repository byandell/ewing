###########################################################################################
update_events <- function( community, species, event, increment = 1 )
{
  community$count$events[[species]][event,"during"] <-
    community$count$events[[species]][event,"during"] + increment
  community
}
###########################################################################################
set_events <- function( community, period )
{
  count <- community$count
  for( species in get_species( community )) {
    current <- get_org_future( community, species, "current" )
    events <- rep( 0, length( current ))
    names( events ) <- as.character( current )
    
    stage <- get_org_alive( community, species, "stage" )
    if( length( stage )) {
      tmp <- tapply( stage, current[stage], length )
      tmp[ is.na( tmp ) ] <- 0
      events[ names( tmp ) ] <- tmp
    }
    
    count$events[[species]][,period] <- events
  }
  community$count <- count
  community
}
