#' realize future events in quantitative population ethology simulation
#' 
#' Steps through future events for community with one or more species. Keeps
#' track of counts by age classes and substrates.
#' 
#' This is the main routine for Ewing's Quantitative Population Ethology. It
#' steps through future events for individuals starting with the next minimum
#' future event time.
#' 
#' All individuals have a `current` stage and are organized into an event
#' queue, which is a triply-linked leftist tree, based on the scheduled time
#' for their next `future` event. Each species has its own leftist tree, with
#' the tops of those trees identifying the individuals with the closest (in
#' time) next `future` event. Internal routine `put.species`, in conjuction
#' with `leftist.update`, `leftist.remove` or `leftist.birth`, modify the
#' leftist trees when there is an individual event update, death (remove) or
#' birth(s), respectfully.
#' 
#' An individual in a species will progress from `current` to `future` stage
#' when its event time is at the top of the event queue. The `fid` points to
#' the row in this table corresponding to the `future` stage, which would then
#' become the `current` stage. The code uses numeric `fid` because it ends up
#' in a vector of other numeric values.
#' 
#' Note that sometimes there are multiple rows with the same `current` value,
#' which are competing risks. For instance `future.host` has competing risks
#' from the `current` stage `second.3` of becoming `female` or `male`, while
#' `future.parasite` has competing risk from the current stage `adult` to
#' `feed` or `ovip`osit, with return lines from `feed` and `ovip` to `adult`.
#' That is, an adult parasite might feed or oviposit, which have different
#' health and population consequences: feeding prolongs life while ovipositing
#' produces new offspring and depletes life.
#' 
#' The `time` entry is used to schedule the time of the `future` event. That
#' is, when and individual appears at the top of the event queue.
#' 
#' A plot is created periodically unless \code{plotit=FALSE}. If argument
#' `file` is set to a file name, an external file is written with simulation
#' counts for re-plotting.
#' 
#' @param community object with population data by species
#' @param ... additional arguments passed to `initCount`
#' @param nstep number of steps to perform
#' @param species list of species to simulate
#' @param refresh plot refresh rate
#' @param cex character expansion
#' @param substrate.plot show plots of substrate use
#' @param extinct stop when first specied becomes extinct
#' @param timeit record timing by event
#' @param debugit detailed debug for advanced users
#' @param messages logical; print progress refresh messages if \code{TRUE}
#' @param append logical or \code{NULL}; append to existing simulation counts
#' @param trace logical; if \code{TRUE}, record a structured per-step event
#'   trace table in \code{community$trace} (default: \code{FALSE})
#' @return List containing the following items: \item{pop}{updated community of
#' species} \item{org}{organism information (from \code{init_simulation}}
#' \item{temp}{temperature and time curve structure} \item{count}{simulation
#' counts} \item{cpu}{CPU use summary}
#' @author Brian S. Yandell
#' @seealso \code{\link{init_simulation}}, \code{\link{event_future}}
#' @references See \url{www.stat.wisc.edu/~yandell/ewing}.
#' @keywords utilities
#' @examples
#' 
#' 
#' \dontrun{
#'   init_simulation(mystuff)
#' ## step through 4000 future events
#' step.mystuff <- future_events(mystuff,4000)
#' ## replot the results
#' plot.ewing( step.mystuff )
#' ## reprint timing of most recent future_events run
#' print.timing()
#' ## or of the one you want
#' print.timing( step.mystuff$timing )
#' ## show temperature information used in simulation
#' showTemp( step.mystuff$temperature )
#' ## continue on with more future events
#' step.further <- future_events( step.mystuff,4000 )
#' }
#' 
#' 
#' @export future_events
future_events <- function( community,
                           nstep = 4000,
                           species = get_species( community ),
                           
                           refresh = nstep / 20, cex = 0.5,
                           substrate.plot = TRUE, extinct = TRUE,
                           timeit = TRUE, debugit = FALSE,
                           messages = TRUE, append = NULL, trace = FALSE, ... )
  
{
  ## Integrity check of dataset, and initialization of tallies.
  if( missing( community ))
    stop( "Must specify a community." )
  
  if (is.null(append)) {
    append <- !is.null(community$count$counts) && nrow(community$count$counts) > 0
  }
  
  if( debugit ) cat( "initialization\n" )
  community <- init_count( community, species, debugit = debugit, file = NULL,
                           append = append, messages = messages )
  if( timeit )
    community <- init_timing( community )
  
  mintime <- get_count( community, , "mintime" )
  species.now <- species[ mintime == min( mintime ) ][1]
  future <- get_org_future( community, species.now )
  
  # Set up list for plot information.
  p <- list()
  pstep <- 0
  if (!is.null(community$plot)) {
    p <- community$plot
    pstep <- length(p)
  }
  
  start_step <- if (append && !is.null(community$count$step)) community$count$step else 0
  prior_trace <- if (isTRUE(trace) && is.data.frame(community$trace)) community$trace else NULL
  trace_rows <- if (isTRUE(trace)) vector("list", nstep) else NULL
  trace_n <- 0L
  steps_done <- 0L
  
  ## for nstep steps schedule future events and process immediate events
  for( istep in seq( nstep )) {
    ## stop if any extinct and extinct flag on, or all extinct
    omintime <- mintime
    mintime <- get_count( community, , "mintime" )
    if( debugit ) print( mintime )
    if( min( mintime ) < min( omintime )) {
      cat( "time reversal!\n" ) # should not happen
      browser()
    }
    tmp <- mintime == Inf
    if( any( tmp )) {
      if( extinct | all( tmp )) {
        for( i in names( mintime )[tmp] )
          cat( "***", i, "is extinct ***\n" )
        if( plotit )
          plot.ewing( community, substrate = substrate.plot, cex = cex, ...)
        break
      }
    }
    ## each species is always sorted so 1st element is next future event
    species.prev <- species.now
    species.now <- species[ mintime == min( mintime ) ][1]
    individual <- get_individual( community, species.now )
    if( is.na( individual["time"] ) | individual["time"] == Inf ) {
      cat( "No more finite future events. End of simulation.\n" )
      break
    }
    if( all( individual[c("dist","left","right","up")] == 1 )) {
      cat( individual["time"], ": last", species.now, "alive",
           get_count( community, species.now, "base" ), "\n" )
    }
    if( species.now != species.prev )
      future <- get_org_future( community, species.now )
    ## make future event the current stage
    current <- individual["stage"]
    stage <- as.character( future$current[current] )
    if(!length(stage))
      stop(paste("no stage", current))
    community <- update_count( community, species.now, individual, stage == "death",
                              start_step + istep )
    individual["stage"] <- current
    individual["sub.stage"] <- individual["sub.future"]
    community <- put_individual( community, species.now, individual )
    
    if( debugit ) {
      cat( species.now, istep, "base",
           get_count( community, species.now, "base" ), "\n" )
      print( c( step = istep, 
                countage = sum( get_count( community, species.now, "countage" )),
                countsub = sum( get_count( community, species.now, "countsub" )),
                round( individual["time"], 2 ), current, stage ))
    }
    
    ## processing of immediate, pending and future events
    ## this is the main show--all the rest is setup
    event.type <- as.character( future[ current, "event" ] )
    if( debugit ) cat( "do", event.type, istep, stage,
                       as.character( future$current[ individual["future"] ] ),
                       individual["time"], "\n" )
    community <- set_timing( community, event.type )
    if( event.type == "death" )
      community <- event_death( community, species.now )
    else {
      if( event.type != "future" ) {
        ## this routine could be user supplied
        ## generic routines are event.birth, event.attack
        event.parsed <- dispatch_event_handler( event.type )
        community <- event.parsed( community, species.now )
      }
      community <- event_future( community, species.now )
    }
    community <- set_timing( community, event.type, 1 )
    steps_done <- istep

    if (isTRUE(trace)) {
      sp_mat <- get_species(community, species.now)
      alive_n <- if (is.matrix(sp_mat) && ncol(sp_mat) >= 2L) {
        sum(is.finite(sp_mat["time", -1L, drop = TRUE]))
      } else {
        0L
      }
      base_id <- as.integer(get_count(community, species.now, "base"))
      sub_val <- if ("sub.stage" %in% names(individual)) as.integer(individual["sub.stage"]) else NA_integer_
      trace_n <- trace_n + 1L
      trace_rows[[trace_n]] <- tibble::tibble(
        step = as.integer(start_step + istep),
        species = as.character(species.now),
        id = base_id,
        time = as.numeric(mintime[species.now]),
        species_time = as.numeric(individual["time"]),
        stage = as.character(stage),
        event_type = as.character(event.type),
        substrate = sub_val,
        alive = as.integer(alive_n)
      )
    }
    
    ## refresh plot
    if( refresh & ! ( istep %% refresh )) {
      community <- set_timing( community, "refresh" )
      # Save the ewing_ageclass and ewing_substrate objects.
      pstep <- pstep + 1
      p[[pstep]] <- ewing_snapshot(community, start_step + istep, ...)
      
      if(messages) {
        cat( "refresh", istep )
        for( j in get_species( community ))
          cat( ":", j, sum( get_count( community, j, "countage" ), na.rm = TRUE ))
        cat( "\n" )
      }
      community <- set_timing( community, "refresh", 1 )
    }
    ## periodic browser if in debug mode
    if( debugit ) {
      cat( "done", istep, "\n" )    
      if( refresh & !( istep %% refresh )) {
        cat( "Type \"c\" to continue or \"Q\" to quit.\n" )
        browser()
      }
    }
  }
  community <- set_timing( community, "refresh" )
  ## end of main loop on future events
  if( debugit ) cat("done\n")
  
  if( sum( get_org_alive( community, species.now )) > 1 ) {
    ## tally events at end of simulation
    community <- set_events( community, "final" )
  }
  community <- set_timing( community, "refresh", 1 )
  
  community <- fini_timing( community )
  community$step <- start_step + steps_done
  attr(community, "nstep") <- start_step + steps_done
  
  if( !refresh | (nstep%%refresh)) {
    pstep <- pstep + 1
    p[[pstep]] <- ewing_snapshot(community, start_step + steps_done, ...)
  }
  community$plot <- p

  if (isTRUE(trace)) {
    new_trace <- if (trace_n > 0L) {
      tibble::as_tibble(do.call(rbind, trace_rows[seq_len(trace_n)]))
    } else {
      tibble::tibble(
        step = integer(0),
        species = character(0),
        id = integer(0),
        time = numeric(0),
        species_time = numeric(0),
        stage = character(0),
        event_type = character(0),
        substrate = integer(0),
        alive = integer(0)
      )
    }
    community$trace <- if (!is.null(prior_trace) && nrow(prior_trace) > 0L) {
      tibble::as_tibble(rbind(prior_trace, new_trace))
    } else {
      new_trace
    }
  }
  
  community
}
