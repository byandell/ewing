## $Id: sim.R,v 0.9 2002/12/09 yandell@stat.wisc.edu Exp $
##
## Functions for Bland Ewing's modeling.
##
##     Copyright (C) 2000,2001,2002 Brian S. Yandell.
##
## This program is free software; you can redistribute it and/or modify it
## under the terms of the GNU General Public License as published by the
## Free Software Foundation; either version 2, or (at your option) any
## later version.
##
## These functions are distributed in the hope that they will be useful,
## but WITHOUT ANY WARRANTY; without even the implied warranty of
## MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
## GNU General Public License for more details.
##
## The text of the GNU General Public License, version 2, is available
## as http://www.gnu.org/copyleft or by writing to the Free Software
## Foundation, 59 Temple Place - Suite 330, Boston, MA 02111-1307, USA.
##
### migrate count$count* to writeCount and then retrieve with readCount
###########################################################################################
update_count <- function(community, species, individual, is.death = FALSE, step) {
  community <- update_events(community, species, individual["future"])
  if (!missing(step)) {
    community <- set_count(community, elements = list(step = step))
  }

  ## move individual through age classes or drop if it dies
  countage <- get_count( community, species, "countage" )
  ageclass <- get_org_age_class( community, species, individual["stage"] )
  if( !is.na( ageclass )) {
    ageclass <- as.character( ageclass )
    countage[ageclass] <- max(countage[ageclass] - 1, 0)
  }
  ageclass <- get_org_age_class( community, species, individual["future"] )
  if( !is.na( ageclass )) {
    ageclass <- as.character( ageclass )
    countage[ageclass] <- countage[ageclass] + 1
  }
  ## move individual across substrate elements or drop if it dies
  countsub <- get_count( community, species, "countsub" )
  substrate <- get_org_feature( community, species, "substrate" )
  elements <- get_org_interact( community, substrate, species, "substrate" )
  element <- elements[ individual["sub.stage"] ]
  subclass <- get_org_feature( community, species, "subclass" )
  include <- subclass == get_org_age_class( community, species, individual[c("stage","future")] )
  # need 2 values; if only one, replicate it.
  include <- rep_len(include, 2)
  ## leave old substrate
  if (!is.na(element) && include[1]) {
    element <- as.character( element )
    countsub[element] <- max(countsub[element] - 1, 0)
  }
  if (!is.death && include[2]) {
    ## move to new substrate
    newsub <- individual["sub.future"]
    if( !is.na( newsub )) {
      element <- elements[newsub]
      if( !is.na( element )) {
        element <- as.character( element )
        countsub[element] <- countsub[element] + 1
      }
    }
  }
  ## record counts
  community <- set_count( community, species,
                        list( countage = countage, countsub = countsub ))
  community <- write_count( community, species, individual["time"], individual["future"],
               countage, countsub )
}
###########################################################################################
update_counts <- function( community, species, newbirths )
{
  community <- update_events( community, species, 1, newbirths )
  
  countage <- get_count( community, species, "countage" )
  countsub <- get_count( community, species, "countsub" )
  subclass <- get_org_feature( community, species, "subclass" )
  ageclass <- get_org_age_class( community, species, 1 )
  individual <- get_individual( community, species )
  if( !is.na( ageclass[1] )) {
    ageclass <- as.character( ageclass )
    countage[ageclass] <- newbirths + countage[ageclass]
    if( subclass == ageclass ) {
      substrate <- get_org_substrate( community, species, individual["sub.stage"] )
      if( !is.na( substrate[1] )) {
        substrate <- as.character( substrate )
        countsub[substrate] <- newbirths + countsub[substrate]
      }
    }
  }
  community <- set_count( community, species,
                        list( countage = countage, countsub = countsub ))
  community <- write_count( community, species, individual["time"], 1, countage, countsub )
}
###########################################################################################
put_base <- function( community, species, id,
                     free = get_count( community, species, "free" ))
{
  base <- get_base( community, species )
  if( !missing( id ))
    free <- leftist_free( free, id )
  mintime <- max( get_count( community, species, "mintime" ),
                 get_time( community, species,
                         get_species_element( community, species, "time", base )))
  set_count( community, species, list( base = base, free = free, mintime = mintime ))
}
