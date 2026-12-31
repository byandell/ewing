#' Ewing Initialization App
#' 
#' Shiny module capturing baseline evaluation traits and populating parameter inputs dynamically
#' based heavily on external matrix definitions.
#' 
#' @param title Application title
#' @param id module ID string
#' @param simres reactive simulation state used to structure dynamic data grid evaluations
#' @param datafile reactive filepath pointing to optional target parameter overwrites
#' @export
#' @importFrom utils write.csv
#' @importFrom stringr str_remove
#' @importFrom purrr map
#' @importFrom ggplot2 autoplot ggplot ggtitle
#' @importFrom cowplot plot_grid
init_par_app <- function(title = "Population Ethology") {
  ui <- bslib::page_sidebar(
    title = title,
    sidebar = bslib::sidebar(
      init_par_input("init_par")),
    init_par_ui("init_par"),
    init_par_output("init_par")
  )
  server <- function(input, output, server) {
    init_par <- init_par_server("init_par")
  }
  shiny::shinyApp(ui = ui, server = server)
}
#' @export
#' @rdname init_par_app
init_par_server <- function(id, simres = shiny::reactiveVal(NULL), datafile = shiny::reactiveVal("")) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    
    species <- shiny::reactive({
      get_organisms()$species
    })
    output$sppsize <- shiny::renderUI({
      shiny::req(species()) # "host", "parasite"
      lapply(species(), function(x) {
        shiny::sliderInput(ns(x),
                           label = paste0("Number of ", x, "s:"),
                           min = 0,
                           max = 500,
                           value = 100,
                           step = 20)
      })
    })

    datanames <- shiny::reactive({
      get_org_names()
    })
    output$inputfiles <- shiny::renderUI({
      shiny::tagList(
        shiny::selectInput(ns("dataname"), "", datanames(), "organism.features"),
        DT::dataTableOutput(ns("org_table")))
    })
    
    output$org_table <- DT::renderDataTable({
      get_org_data_simple(simres(), shiny::req(input$dataname), datafile())
    }, escape = FALSE, options = list(scrollX = TRUE, pageLength = 10))
    
    # Show parameters
    output$show_par <- shiny::renderUI({
      nlist <- names(input)
      # Remove any internal inputs, which have numbers.
      glist <- grep("[0-9]", names(input))
      if(length(glist))
        nlist <- nlist[-glist]
      # Construct output string.
      out <- paste0("inputs: ", paste(nlist, collapse = ", "))
      for(i in nlist) {
        out <- paste(out, "<br>",
                     paste(i, input[[i]], sep = " = "))
      }
      shiny::HTML(out)
    })
    
    # Return.
    input
  })
}
#' @export
#' @rdname init_par_app
init_par_input <- function(id) {
  ns <- shiny::NS(id)
  shiny::uiOutput(ns("sppsize"))
}
#' @export
#' @rdname init_par_app
init_par_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::uiOutput(ns("show_par"))
}
#' @export
#' @rdname init_par_app
init_par_output <- function(id) {
  ns <- shiny::NS(id)
  shiny::uiOutput(ns("inputfiles"))
}
