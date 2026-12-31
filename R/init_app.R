#' Ewing Initialization App
#' 
#' A module rendering environment initialization frameworks independently out of standard runtime constraints.
#' Evaluates base configurations via `init_simulation()`.
#' 
#' @param title Application title
#' @param id module ID string
#' @param init_par list of natively structured initialization counts (e.g. `$host`, `$parasite`)
#' @export
#' @importFrom utils write.csv
#' @importFrom stringr str_remove
#' @importFrom purrr map
#' @importFrom ggplot2 autoplot ggplot ggtitle
#' @importFrom cowplot plot_grid
init_app <- function(title = "Population Ethology") {
  ui <- bslib::page_sidebar(
    title = title,
    sidebar = bslib::sidebar(
      init_par_input("init_par")),
    init_output("init"),
    substrate_output("substrate")
  )
  server <- function(input, output, server) {
    init_par <- init_par_server("init_par")
    siminit <- init_server("init", init_par)
    substrate_server("substrate", siminit)
  }
  shiny::shinyApp(ui = ui, server = server)
}
#' @export
#' @rdname init_app
init_server <- function(id, init_par) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    
    siminit <- shiny::reactive({
      init_simulation(count = as.numeric(c(shiny::req(init_par$host),
                                           shiny::req(init_par$parasite))))
    })
    
    output$init <- shiny::renderUI({
      out <- summary_simobj(shiny::req(siminit()))
      shiny::HTML(out)
    })

    # Return.
    siminit
  })
}
#' @export
#' @rdname init_app
init_output <- function(id) {
  ns <- shiny::NS(id)
  shiny::uiOutput(ns("init"))
}
