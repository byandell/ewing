#' Ewing Future Events App
#' 
#' Module tracking direct continuous horizon mappings specifically built on processing
#' deterministic `future_events()` sequences rather than discrete simulation iterations.
#' 
#' @param title Application title
#' @param id module ID string
#' @param siminit reactive state of an initialized `community` topological root
#' @export
#' @importFrom utils write.csv
#' @importFrom stringr str_remove
#' @importFrom purrr map
#' @importFrom ggplot2 autoplot ggplot ggtitle
#' @importFrom cowplot plot_grid
future_app <- function(title = "Population Ethology") {
  ui <- bslib::page_sidebar(
    title = title,
    sidebar = bslib::sidebar(
      init_par_input("init_par"),
      dist_plot_input("dist_plot"),
      future_input("future")),
    bslib::navset_tab(
      bslib::nav_panel("Dist", dist_plot_output("dist_plot")),
      bslib::nav_panel("Substrate",
        bslib::card(substrate_output("substrate_init")),
        bslib::card(substrate_output("substrate"))),
      bslib::nav_panel("Params", future_output("future")))
  )
  server <- function(input, output, server) {
    init_par <- init_par_server("init_par")
    siminit <- init_server("init", init_par)
    simres <- future_server("future", siminit)
    dist_plot_server("dist_plot", simres)
    substrate_server("substrate_init", siminit)
    substrate_server("substrate", simres)
  }
  
  shiny::shinyApp(ui = ui, server = server)
}
#' @export
#' @rdname future_app
future_server <- function(id, siminit) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    
    simres <- shiny::reactive({
      future_events(shiny::req(siminit()), nstep = shiny::req(input$steps),
                    plotit = FALSE) # simulate future events
    })

    output$summary <- shiny::renderUI({
      out <- summary_simobj(summary(shiny::req(simres())))
      shiny::HTML(out)
    })
    
    # Result.
    simres
  })
}
#' Ewing Input
#' @export
#' @rdname future_app
future_input <- function(id) {
  ns <- shiny::NS(id)
  shiny::sliderInput(ns("steps"),
                     label = "Simulation steps:",
                     min = 1000,
                     max = 10000,
                     value = 1000,
                     step = 500)
}
#' Ewing Output
#' @export
#' @rdname future_app
future_output <- function(id) {
  ns <- shiny::NS(id)
  shiny::uiOutput(ns("summary"))
}
