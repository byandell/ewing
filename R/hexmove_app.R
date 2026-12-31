#' Hexmove Input Module
#' @param id Module ID string
#' @export
#' @rdname hexmove_app
hexmove_input <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(
    init_par_input(ns("init_par")),
    shiny::hr(),
    substrate_input(ns("substrate"))
  )
}

#' Hexmove Output Module
#' @param id Module ID string
#' @export
#' @rdname hexmove_app
hexmove_output <- function(id) {
  ns <- shiny::NS(id)
  bslib::navset_tab(
    bslib::nav_panel("Hex Substrate Map", substrate_output(ns("substrate"))),
    bslib::nav_panel("Simulation Summary", init_output(ns("init")))
  )
}

#' Hexmove Server Module
#' @param id Module ID string
#' @param mysim Optional pre-initialized simulation
#' @param width Substrate radius limit
#' @param step Step density spacing interval
#' @export
#' @rdname hexmove_app
hexmove_server <- function(id, mysim = NULL, width = 10, step = 1) {
  shiny::moduleServer(id, function(input, output, session) {
    init_par <- init_par_server("init_par")
    siminit <- init_server("init", init_par)
    
    initial_state <- shiny::reactive({
      if (!is.null(mysim)) {
        mysim
      } else {
        siminit()
      }
    })
    
    substrate_server("substrate", initial_state, width = width, step_density = step)
  })
}

#' Interactive Hex Substrate Organism Movement Application
#'
#' Shiny application built on `init_par_server`, `init_server`, and `substrate_server`
#' that visualizes organism positions on a hexagonal substrate network using their global tridiagonal coordinates
#' and allows interactive stepping through simulation events (+1, +10, +100 steps).
#'
#' @param mysim Optional pre-initialized `ewing` simulation community object. If NULL, initializes default simulation.
#' @param width Substrate radius limit (default: 10).
#' @param step Numeric step density spacing interval (default: 1).
#' @param title Application title string.
#' @export
#' @rdname hexmove_app
hexmove_app <- function(mysim = NULL, width = 10, step = 1, title = "Organism Movement on Hex Grid") {
  
  ui <- bslib::page_sidebar(
    title = title,
    sidebar = bslib::sidebar(
      width = 340,
      hexmove_input("hexmove")
    ),
    hexmove_output("hexmove")
  )
  
  server <- function(input, output, session) {
    hexmove_server("hexmove", mysim = mysim, width = width, step = step)
  }
  
  shiny::shinyApp(ui = ui, server = server)
}
