# Following needed to prepare for Posit Connect
#renv::install("byandell-syseth/ewing")
#renv::snapshot()
#renv::record("byandell-syseth/ewing")

library(DT)
library(cowplot)
library(ewing)

title <- "Systems Ethology"

ui <- shiny::fluidPage(
  shiny::titlePanel(title),
  shiny::sidebarLayout(
    shiny::sidebarPanel(
      ewing::ewingInput("ewing")
    ),
    shiny::mainPanel(
      ewing::ewingOutput("ewing")
    )
  )
)
server <- function(input, output, server) {
  ewing::ewingServer("ewing")
}

shiny::shinyApp(ui = ui, server = server)
