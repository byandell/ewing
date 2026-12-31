#' Generalized Ecosystem Simulation App
#'
#' Interactive platform for exploring spatial predator-prey dynamics over customizable
#' real-world landscape geography, habitat suitability features, life stage age classes,
#' and empirical census benchmarks.
#'
#' @param ecosystem Target simulation landscape/site subfolder name under `extdata/` (default: `"isle_royale"`).
#' @param title Application title string.
#' @param id Module ID string.
#' @export
#' @rdname ecosystem_app
#' @importFrom utils read.csv read.table
ecosystem_app <- function(ecosystem = "isle_royale", title = NULL) {
  check_suggested(c("shiny", "bslib", "sf"), "ecosystemApp")
  if (is.null(title)) {
    title <- paste(paste0(toupper(substr(ecosystem, 1, 1)), substring(ecosystem, 2)), "Predator-Prey Simulation Platform")
  }
  
  ui <- bslib::page_sidebar(
    title = title,
    sidebar = bslib::sidebar(
      width = 340,
      ecosystem_input("eco", ecosystem = ecosystem)
    ),
    ecosystem_output("eco", ecosystem = ecosystem)
  )

  server <- function(input, output, session) {
    ecosystem_server("eco", ecosystem = ecosystem)
  }

  shiny::shinyApp(ui = ui, server = server)
}

#' Ecosystem Input Controls UI Module
#' @export
#' @rdname ecosystem_app
ecosystem_input <- function(id, ecosystem = "isle_royale") {
  ns <- shiny::NS(id)

  csv_path <- system.file(file.path("doc", ecosystem, "wolf_moose.csv"), package = "ewing")
  if (csv_path == "" || !file.exists(csv_path)) {
    csv_path <- file.path("inst", "doc", ecosystem, "wolf_moose.csv")
  }

  years <- 1980:2019
  if (file.exists(csv_path)) {
    df <- tryCatch(utils::read.csv(csv_path), error = function(e) NULL)
    if (!is.null(df) && "Year" %in% names(df)) years <- df$Year
  }

  shiny::tagList(
    shiny::tags$style(shiny::HTML(sprintf("
      #%s .form-group { margin-bottom: 4px; }
      #%s .irs { margin-bottom: 0px; }
      #%s .irs-with-grid { height: 34px; }
      #%s .checkbox { margin-top: 1px; margin-bottom: 2px; }
      #%s .radio-inline, #%s .checkbox-inline { margin-right: 10px; }
      #%s label { font-size: 0.82rem; margin-bottom: 1px; }
      #%s div.shiny-options-group { margin-top: -2px; }
    ", id, id, id, id, id, id, id, id))),

    # 1. Scale Mode Toggle (Microscope vs Telescope)
    scale_mode_input(ns("scale_mode"), selected = "telescope"),

    # 1A. Microscope Controls: Step +1 / +5 / +20 / Back & Reset
    shiny::conditionalPanel(
      condition = sprintf("input['%s'] == 'microscope'", ns("scale_mode-mode")),
      shiny::div(
        style = "display: flex; gap: 4px; margin: 4px 0;",
        shiny::actionButton(ns("step_1"), "+1", class = "btn-primary", style = "flex: 1; font-weight: 600; padding: 3px 4px; font-size: 0.82rem;"),
        shiny::actionButton(ns("step_5"), "+5", class = "btn-primary", style = "flex: 1; font-weight: 600; padding: 3px 4px; font-size: 0.82rem;"),
        shiny::actionButton(ns("step_20"), "+20", class = "btn-primary", style = "flex: 1; font-weight: 600; padding: 3px 4px; font-size: 0.82rem;"),
        shiny::actionButton(ns("step_back"), "Back", class = "btn-outline-secondary", style = "flex: 1; font-weight: 600; padding: 3px 4px; font-size: 0.82rem;")
      ),
      shiny::div(
        style = "display: flex; gap: 8px; margin: 2px 0 6px 0;",
        shiny::actionButton(ns("reset_micro"), "Reset", class = "btn-warning", style = "flex: 1; font-weight: 600; padding: 3px 6px; font-size: 0.85rem;")
      )
    ),

    # 1B. Telescope Controls: Logarithmic Step Slider & Action Buttons
    shiny::conditionalPanel(
      condition = sprintf("input['%s'] == 'telescope'", ns("scale_mode-mode")),
      step_size_slider(ns("step_size"), "Steps per click:", selected = 200),
      shiny::div(
        style = "display: flex; gap: 8px; margin: 4px 0 6px 0;",
        shiny::actionButton(ns("step_sim"), "Run", class = "btn-primary", style = "flex: 1; font-weight: 600; padding: 3px 6px; font-size: 0.85rem;"),
        shiny::actionButton(ns("reset_sim"), "Reset", class = "btn-warning", style = "flex: 1; font-weight: 600; padding: 3px 6px; font-size: 0.85rem;")
      )
    ),

    # 2. Population & Hexagon Extent Sliders
    shiny::sliderInput(ns("n_hosts"), "Initial Hosts:", min = 50, max = 3000, value = 664, step = 50),
    shiny::sliderInput(ns("n_predators"), "Initial Predators:", min = 0, max = 60, value = 50, step = 2),
    shiny::sliderInput(ns("hex_diameter"), "Hex Diameter:", min = 0.005, max = 0.03, value = 0.01, step = 0.001),

    # 3. Conditional Substrate Plot Display Options
    shiny::conditionalPanel(
      condition = sprintf("input['%s'] == 'Substrate Plot'", ns("tabset")),
      shiny::div(style = "border-top: 1px solid rgba(0,0,0,0.1); margin: 4px 0 2px 0;"),
      substrate_control_input(ns("sub_ctrls"), species = c("Moose" = "moose", "Wolves" = "wolf"), time_label = "Days")
    ),

    # 4. Conditional Census Benchmarks Overlay Options
    shiny::conditionalPanel(
      condition = sprintf("input['%s'] == 'Census Benchmarks'", ns("tabset")),
      shiny::div(style = "border-top: 1px solid rgba(0,0,0,0.1); margin: 4px 0 2px 0;"),
      shiny::div(
        style = "display: flex; gap: 12px; align-items: center; margin-bottom: 2px;",
        shiny::checkboxInput(ns("bench_show_habitat"), "Habitat Features", value = TRUE),
        shiny::checkboxInput(ns("bench_show_landmarks"), "Landmarks", value = TRUE)
      )
    ),

    # 5. Conditional Age Classes Options (Age Classes tab)
    shiny::conditionalPanel(
      condition = sprintf("input['%s'] == 'Age Classes'", ns("tabset")),
      shiny::div(style = "border-top: 1px solid rgba(0,0,0,0.1); margin: 4px 0 2px 0;"),
      age_class_control_input(ns("age_ctrls"), time_label = "Days")
    ),

    shiny::div(style = "border-top: 1px solid rgba(0,0,0,0.1); margin: 4px 0 2px 0;"),

    # 6. Bottom Section: Baseline Year & Status
    shiny::selectInput(ns("start_year"), "Baseline Year:", choices = years, selected = 1980),
    shiny::uiOutput(ns("status"))
  )
}

#' Ecosystem Output Display UI Module
#' @param id Module ID string
#' @param ecosystem Target ecosystem (default: `"isle_royale"`).
#' @export
#' @rdname ecosystem_app
ecosystem_output <- function(id, ecosystem = "isle_royale") {
  ns <- shiny::NS(id)
  shiny::tagList(
    shiny::tabsetPanel(
      id = ns("tabset"),
      type = "tabs",
      shiny::tabPanel(
        "Substrate Plot",
        spotlight_banner_output(ns("eco_spotlight")),
        shiny::plotOutput(ns("substrate_plot"), height = "650px")
      ),
      shiny::tabPanel(
        "Age Classes",
        dist_plot_output(ns("dist_plot"))
      ),
      shiny::tabPanel(
        "Census Benchmarks",
        shiny::plotOutput(ns("autoplot"), height = "650px")
      ),
      shiny::tabPanel(
        "Live Demographics",
        shiny::br(),
        shiny::h4("Live Organism Population Summary (Updates Live on Simulation Step)"),
        shiny::tableOutput(ns("summary_table"))
      ),
      shiny::tabPanel(
        "Event Inspector",
        shiny::br(),
        event_inspector_output(ns("event_insp"))
      ),
      shiny::tabPanel(
        "Input Data",
        shiny::br(),
        input_app_input(ns("input_data"), ecosystem = ecosystem),
        input_app_output(ns("input_data"))
      )
    )
  )
}

#' Ecosystem Server Logic Module
#' @param id Module ID string
#' @param ecosystem Target ecosystem (default: `"isle_royale"`).
#' @export
#' @rdname ecosystem_app
ecosystem_server <- function(id, ecosystem = "isle_royale") {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns

    status_msg <- shiny::reactiveVal("")
    sim_state <- shiny::reactiveVal(NULL)
    sim_history <- shiny::reactiveVal(list())
    sub_ctrls <- substrate_control_server("sub_ctrls")
    age_ctrls <- age_class_control_server("age_ctrls")
    event_inspector_server("event_insp", simres = sim_state)
    spotlight_banner_server("eco_spotlight", simres = sim_state)

    shiny::observeEvent(input$start_year, {
      yr <- as.numeric(input$start_year)
      csv_path <- system.file(file.path("doc", ecosystem, "wolf_moose.csv"), package = "ewing")
      if (csv_path == "" || !file.exists(csv_path)) {
        csv_path <- file.path("inst", "doc", ecosystem, "wolf_moose.csv")
      }

      if (file.exists(csv_path)) {
        df <- tryCatch(utils::read.csv(csv_path), error = function(e) NULL)
        if (!is.null(df) && "Year" %in% names(df) && yr %in% df$Year) {
          row_match <- df[df$Year == yr, ]
          if ("Moose" %in% names(row_match)) shiny::updateSliderInput(session, "n_hosts", value = as.numeric(row_match$Moose[1]))
          if ("Wolves" %in% names(row_match)) shiny::updateSliderInput(session, "n_predators", value = as.numeric(row_match$Wolves[1]))
        }
      }
    })

    shiny::observeEvent(list(input$reset_sim, input$reset_micro, input$start_year),
      {
        yr <- as.numeric(input$start_year)
        nh <- input$n_hosts
        np <- input$n_predators
        hd <- input$hex_diameter

        shiny::req(yr, nh, np, hd)

        sim <- init_ecosystem_sim(
          ecosystem = ecosystem,
          year = yr,
          n_hosts = nh,
          n_predators = np,
          hex_diameter = hd
        )

        steps <- parse_step_size(input$step_size)
        if (is.null(steps) || steps <= 0) steps <- 200
        sim <- run_ecosystem_sim(sim, nstep = steps)

        sim_history(list())
        sim_state(sim)
        status_msg(paste0("<div style='color:green;'><b>Simulation Initialized:</b> Year ", yr, " with ", nh, " Hosts and ", np, " Predators (Executed ", steps, " initial steps).</div>"))
      },
      ignoreNULL = FALSE
    )

    do_eco_step <- function(steps) {
      sim <- sim_state()
      shiny::req(sim)
      sim_history(push_sim_history(sim_history(), sim, max_len = 25L))
      updated_sim <- run_ecosystem_sim(sim, nstep = steps)
      sim_state(updated_sim)
      status_msg(paste0("<div style='color:blue;'><b>Executed ", steps, " step(s):</b> Total Steps = ", updated_sim$nstep, "</div>"))
    }

    shiny::observeEvent(input$step_1, { do_eco_step(1L) })
    shiny::observeEvent(input$step_5, { do_eco_step(5L) })
    shiny::observeEvent(input$step_20, { do_eco_step(20L) })

    shiny::observeEvent(input$step_back, {
      popped <- pop_sim_history(sim_history())
      if (!is.null(popped$state)) {
        sim_history(popped$history)
        sim_state(popped$state)
        status_msg(paste0("<div style='color:#6c757d;'><b>Stepped Back:</b> Total Steps = ", popped$state$nstep, "</div>"))
      }
    })

    shiny::observeEvent(input$step_sim, {
      steps <- parse_step_size(input$step_size)
      if (is.null(steps) || steps <= 0) steps <- 200
      do_eco_step(steps)
    })

    output$substrate_plot <- shiny::renderPlot({
      sim <- sim_state()
      shiny::req(sim)
      ewing_substrate(
        sim,
        species = sub_ctrls$species(),
        species_mode = sub_ctrls$species_mode(),
        show_habitat = sub_ctrls$show_habitat(),
        show_landmarks = sub_ctrls$show_landmarks(),
        x_var = sub_ctrls$x_var()
      )
    })

    dist_plot_server("dist_plot", simres = sim_state, x_var = age_ctrls$x_var, total = age_ctrls$total, norm = age_ctrls$norm)

    output$autoplot <- shiny::renderPlot({
      sim <- sim_state()
      shiny::req(sim)
      show_hab <- if (!is.null(input$bench_show_habitat)) input$bench_show_habitat else TRUE
      show_land <- if (!is.null(input$bench_show_landmarks)) input$bench_show_landmarks else TRUE
      ggplot_ecosystem_sim(sim, show_habitat = show_hab, show_landmarks = show_land)
    })

    output$summary_table <- shiny::renderTable({
      sim <- sim_state()
      shiny::req(sim)

      moose_counts <- table(sim$moose_pop$ageclass)
      wolf_counts <- table(sim$wolf_pop$ageclass)

      df_moose <- data.frame(
        Species = "Moose",
        AgeClass = names(moose_counts),
        Count = as.numeric(moose_counts),
        stringsAsFactors = FALSE
      )

      df_wolf <- data.frame(
        Species = "Wolf",
        AgeClass = names(wolf_counts),
        Count = as.numeric(wolf_counts),
        stringsAsFactors = FALSE
      )

      rbind(df_moose, df_wolf)
    })

    pkg_dir <- get_site_cache_file("", site = ecosystem)
    input_app_server("input_data", simres = sim_state, datafile = shiny::reactiveVal(pkg_dir), ecosystem = ecosystem)

    output$status <- shiny::renderUI({
      shiny::HTML(status_msg())
    })
  })
}
