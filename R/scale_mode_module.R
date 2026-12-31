#' Microscope vs. Telescope Simulation Scale Controls & Inspectors
#'
#' Reusable Shiny modules and pure-R helpers for switching between
#' **Microscope Mode** (step-by-step event inspection, leftist-tree queue peek,
#' and undo history buffer) and **Telescope Mode** (batch/ensemble runs and
#' keyframe snapshot scrubbing).
#'
#' @param id Module ID string.
#' @param selected Initial scale mode (`"microscope"` or `"telescope"`).
#' @param simres Reactive or static `ewing` simulation object.
#' @param trace_df Event trace data frame (`sim$trace`).
#' @param history List of saved simulation states.
#' @param state Simulation state to push onto history buffer.
#' @param max_len Maximum number of states retained in the undo ring buffer
#'   (default: `25L`).
#' @param sim An `ewing` simulation object.
#' @param index 1-based snapshot index into `sim$plot`.
#'
#' @name scale_mode_module
#' @rdname scale_mode_module
#' @export
scale_mode_input <- function(id, selected = "microscope") {
  ns <- shiny::NS(id)
  shiny::radioButtons(
    ns("mode"),
    label = "Scale Mode:",
    choices = c(
      "Microscope (Step)" = "microscope",
      "Telescope (Macro)" = "telescope"
    ),
    selected = selected,
    inline = TRUE
  )
}

#' @rdname scale_mode_module
#' @export
scale_mode_server <- function(id) {
  shiny::moduleServer(id, function(input, output, session) {
    shiny::reactive({
      if (!is.null(input$mode)) input$mode else "microscope"
    })
  })
}

#' @rdname scale_mode_module
#' @export
format_event_explainer <- function(trace_df) {
  if (is.null(trace_df) || !is.data.frame(trace_df) || nrow(trace_df) == 0L) {
    return("Ready to step: click +1, +5, or +20 to inspect individual competing-risks events.")
  }
  last <- trace_df[nrow(trace_df), , drop = FALSE]
  sub_txt <- if ("substrate" %in% names(last) && !is.na(last$substrate[1L])) {
    paste0(" on substrate ", last$substrate[1L])
  } else {
    ""
  }
  sprintf(
    "Step %d (t = %.2f): %s #%d stage '%s' [%s]%s - %d %s alive.",
    as.integer(last$step[1L]),
    as.numeric(last$time[1L]),
    as.character(last$species[1L]),
    as.integer(last$id[1L]),
    as.character(last$stage[1L]),
    as.character(last$event_type[1L]),
    sub_txt,
    as.integer(last$alive[1L]),
    as.character(last$species[1L])
  )
}

#' @rdname scale_mode_module
#' @export
push_sim_history <- function(history, state, max_len = 25L) {
  if (is.null(history) || !is.list(history)) {
    history <- list()
  }
  if (is.null(state)) {
    return(history)
  }
  history[[length(history) + 1L]] <- state
  if (length(history) > max_len) {
    history <- history[seq.int(length(history) - max_len + 1L, length(history))]
  }
  history
}

#' @rdname scale_mode_module
#' @export
pop_sim_history <- function(history) {
  if (is.null(history) || !is.list(history) || length(history) == 0L) {
    return(list(state = NULL, history = list()))
  }
  n <- length(history)
  state <- history[[n]]
  rest <- if (n > 1L) history[seq_len(n - 1L)] else list()
  list(state = state, history = rest)
}

#' @rdname scale_mode_module
#' @export
snapshot_count <- function(sim) {
  if (is.null(sim) || !is.list(sim) || is.null(sim$plot) || !is.list(sim$plot)) {
    return(0L)
  }
  length(sim$plot)
}

#' @rdname scale_mode_module
#' @export
get_snapshot <- function(sim, index = 1L) {
  n <- snapshot_count(sim)
  if (n == 0L) {
    return(NULL)
  }
  idx <- max(1L, min(as.integer(index), n))
  sim$plot[[idx]]
}

#' @rdname scale_mode_module
#' @export
event_inspector_output <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(
    shiny::uiOutput(ns("last_event_banner")),
    shiny::fluidRow(
      shiny::column(
        width = 6,
        shiny::h4("Upcoming Event Queue (Leftist Tree Top 5)"),
        shiny::tableOutput(ns("queue_table"))
      ),
      shiny::column(
        width = 6,
        shiny::h4("Recent Executed Events"),
        shiny::tableOutput(ns("trace_table"))
      )
    )
  )
}

#' @rdname scale_mode_module
#' @export
event_inspector_server <- function(id, simres) {
  shiny::moduleServer(id, function(input, output, session) {
    resolve_comm <- shiny::reactive({
      sim <- if (shiny::is.reactive(simres)) simres() else simres
      if (is.null(sim)) return(NULL)
      if (!is.null(sim$pop)) return(sim)
      if (!is.null(sim$community) && !is.null(sim$community$pop)) return(sim$community)
      NULL
    })

    output$last_event_banner <- shiny::renderUI({
      comm <- resolve_comm()
      msg <- format_event_explainer(if (!is.null(comm)) comm$trace else NULL)
      shiny::div(
        style = "padding: 8px 12px; margin-bottom: 10px; border-left: 4px solid #0d6efd; background: #f8f9fa; font-size: 0.9rem;",
        shiny::tags$strong("Last Event: "),
        msg
      )
    })

    output$queue_table <- shiny::renderTable({
      comm <- resolve_comm()
      if (is.null(comm)) {
        return(data.frame(Message = "No active single-run community."))
      }
      q <- tryCatch(peek_event_queue(comm, k = 5L), error = function(e) NULL)
      if (is.null(q) || nrow(q) == 0L) {
        return(data.frame(Message = "Event queue empty."))
      }
      q$time <- round(q$time, 3)
      as.data.frame(q)
    }, striped = TRUE, hover = TRUE, spacing = "xs")

    output$trace_table <- shiny::renderTable({
      comm <- resolve_comm()
      if (is.null(comm) || is.null(comm$trace) || nrow(comm$trace) == 0L) {
        return(data.frame(Message = "Use Microscope step buttons (+1, +5, +20) to record an event trace."))
      }
      tr <- utils::tail(comm$trace, 8L)
      tr <- tr[rev(seq_len(nrow(tr))), , drop = FALSE]
      tr$time <- round(tr$time, 3)
      as.data.frame(tr)
    }, striped = TRUE, hover = TRUE, spacing = "xs")
  })
}

#' @rdname scale_mode_module
#' @export
spotlight_banner_output <- function(id) {
  ns <- shiny::NS(id)
  shiny::uiOutput(ns("banner"))
}

#' @rdname scale_mode_module
#' @export
spotlight_banner_server <- function(id, simres) {
  shiny::moduleServer(id, function(input, output, session) {
    output$banner <- shiny::renderUI({
      sim <- if (shiny::is.reactive(simres)) simres() else simres
      comm <- if (!is.null(sim) && !is.null(sim$pop)) {
        sim
      } else if (!is.null(sim) && !is.null(sim$community) && !is.null(sim$community$pop)) {
        sim$community
      } else {
        NULL
      }
      if (is.null(comm) || is.null(comm$trace) || nrow(comm$trace) == 0L) {
        return(NULL)
      }
      msg <- format_event_explainer(comm$trace)
      shiny::div(
        style = "padding: 6px 10px; margin-bottom: 8px; border-left: 4px solid #0d6efd; background: #f0f6ff; font-size: 0.86rem; border-radius: 3px;",
        shiny::tags$strong("Spatial Spotlight: "),
        msg
      )
    })
  })
}

#' @rdname scale_mode_module
#' @export
snapshot_scrubber_output <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(
    shiny::uiOutput(ns("scrubber_ui")),
    shiny::plotOutput(ns("scrubber_plot"), height = "520px")
  )
}

#' @rdname scale_mode_module
#' @export
snapshot_scrubber_server <- function(id, simres) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns

    output$scrubber_ui <- shiny::renderUI({
      sim <- if (shiny::is.reactive(simres)) simres() else simres
      n <- snapshot_count(sim)
      if (n == 0L) {
        return(shiny::p("Run a single simulation in Telescope mode to record keyframes for timeline scrubbing."))
      }
      shiny::sliderInput(
        ns("frame_idx"),
        label = paste0("Keyframe Snapshot (1 to ", n, "):"),
        min = 1L,
        max = n,
        value = n,
        step = 1L,
        width = "100%"
      )
    })

    output$scrubber_plot <- shiny::renderPlot({
      sim <- if (shiny::is.reactive(simres)) simres() else simres
      n <- snapshot_count(sim)
      if (n == 0L) {
        return(plot_null("No recorded keyframes yet"))
      }
      idx <- input$frame_idx %||% n
      snap <- get_snapshot(sim, idx)
      if (is.null(snap)) {
        return(plot_null("Snapshot unavailable"))
      }
      if (!is.null(snap$substrate)) {
        return(ggplot2::autoplot(snap$substrate))
      }
      if (!is.null(snap$ageclass)) {
        return(ggplot2::autoplot(snap$ageclass))
      }
      plot_null("Snapshot contains no plottable layer")
    })
  })
}
