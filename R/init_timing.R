###########################################################################################
### Timing of simulation run
###########################################################################################
init_timing <- function( community )
{
  ## initialize timing
  events <- NULL
  for( species in get_species( community ))
    events <- c( events, levels( get_org_future( community, species, "event" )))
  events <- sort( unique( events ))
  tmp <- c("total",events,"refresh","other")
  cpu <- matrix( 0, 3, length( tmp ),
                 dimnames = list( c("user","system","total"), tmp ))
  community$cpu <- cpu
  community <- set_timing( community, "total" )
  community
}
###########################################################################################
set_timing <- function( community, string, flag = -1 ) {
  if( !is.null( community$cpu ))
    community$cpu[,string] <- community$cpu[,string] + flag * proc.time()[1:3]
  community
}
###########################################################################################
fini_timing <- function( community )
{
  if( !is.null( community$cpu )) {
    community <- set_timing( community, "total", 1 )
    community$cpu[,"other"] <- community$cpu[,"total"] - apply( community$cpu[,-1], 1, sum )
  }
  community
}
