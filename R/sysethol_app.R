#' Systems Ethology App
#' 
#' Interactive Systems Ethology platform orchestrating host-parasite individual-based simulations,
#' age class distributions, hexagonal spatial substrate networks, variance envelopes, and input data tables.
#' 
#' @param title Application title
#' @param id Module ID string
#' @param ecosystem Target ecosystem name (e.g. `"default"`, `"isle_royale"`). Defaults to `"default"`.
#' @export
#' @importFrom ggplot2 autoplot ggplot ggtitle
#' @importFrom cowplot plot_grid
sysethol_app <- function(title = "Systems Ethology Platform", ecosystem = "default") {
  check_suggested(c("shiny", "bslib"), "sysetholApp")
  ui <- bslib::page_sidebar(
    title = title,
    sidebar = bslib::sidebar(
      width = 320,
      sysethol_input("sysethol")
    ),
    sysethol_output("sysethol")
  )
  
  server <- function(input, output, session) {
    sysethol_server("sysethol", ecosystem = ecosystem)
  }
  
  shiny::shinyApp(ui = ui, server = server)
}

#' Systems Ethology App for Specific Ecosystem
#' 
#' Unified platform wrapper launching the Systems Ethology simulation application
#' for any target ecosystem (e.g. `"default"`, `"isle_royale"`).
#' 
#' @param ecosystem Target ecosystem (default: `"default"`).
#' @param title Optional application title.
#' @export
#' @rdname sysethol_app
sysethol_system <- function(ecosystem = "default", title = NULL) {
  if (identical(ecosystem, "default")) {
    sysethol_app(title = title %||% "Systems Ethology Platform", ecosystem = "default")
  } else {
    ecosystem_app(ecosystem = ecosystem, title = title)
  }
}

#' Systems Ethology Input Controls Module
#' @export
#' @rdname sysethol_app
sysethol_input <- function(id) {
  ns <- shiny::NS(id)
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

    shiny::div(
      style = "font-size: 0.85rem;",

      # 1. Scale Mode Toggle (Microscope vs Telescope)
      scale_mode_input(ns("scale_mode"), selected = "microscope"),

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

      # 1B. Telescope Controls: Batch / Ensemble Runner
      shiny::conditionalPanel(
        condition = sprintf("input['%s'] == 'telescope'", ns("scale_mode-mode")),
        shiny::conditionalPanel(
          condition = sprintf("input['%s'] == '1'", ns("nsim")),
          step_size_slider(ns("step_size"), "Steps per click:", selected = 50)
        ),
        shiny::div(
          style = "display: flex; gap: 8px; margin: 4px 0 6px 0;",
          shiny::actionButton(ns("run_engine"), "Run", class = "btn-primary", style = "flex: 1; font-weight: 600; padding: 3px 6px; font-size: 0.85rem;"),
          shiny::actionButton(ns("reset_engine"), "Reset", class = "btn-warning", style = "flex: 1; font-weight: 600; padding: 3px 6px; font-size: 0.85rem;")
        ),
        shiny::radioButtons(ns("nsim"), "Simulations:", choices = c(1, 10, 20, 50, 100, 200), selected = 1, inline = TRUE),
        shiny::conditionalPanel(
          condition = sprintf("input['%s'] != '1'", ns("nsim")),
          shiny::sliderInput(ns("steps"), "Total Steps:", min = 500, max = 5000, value = 1000, step = 500)
        )
      ),

      # 2. Population Initial Counts
      shiny::sliderInput(ns("n_host"), "Hosts:", min = 0, max = 500, value = 200, step = 20),
      shiny::sliderInput(ns("n_parasite"), "Parasites:", min = 0, max = 500, value = 100, step = 20),
      
      # 3. Conditional Substrate Plots Display Options
      shiny::conditionalPanel(
        condition = sprintf("input['%s'] == 'Substrate Plots'", ns("tabset")),
        shiny::div(style = "border-top: 1px solid rgba(0,0,0,0.1); margin: 4px 0 2px 0;"),
        axis_unit_input(ns("substrate_axis")),
        substrate_input(ns("substrate"))
      ),
      
      # 4. Conditional Age Classes Display Options
      shiny::conditionalPanel(
        condition = sprintf("input['%s'] == 'Age Classes'", ns("tabset")),
        shiny::div(style = "border-top: 1px solid rgba(0,0,0,0.1); margin: 4px 0 2px 0;"),
        age_class_control_input(ns("age_ctrls"))
      ),
      
      # 5. Conditional Envelope Display Options
      shiny::conditionalPanel(
        condition = sprintf("input['%s'] == 'Envelope Plots' && input['%s'] != '1'", ns("tabset"), ns("nsim")),
        shiny::div(style = "border-top: 1px solid rgba(0,0,0,0.1); margin: 4px 0 2px 0;"),
        shiny::checkboxInput(ns("confidence"), "Confidence Envelope", TRUE)
      )
    )
  )
}

#' Systems Ethology Output Display Module
#' @export
#' @rdname sysethol_app
sysethol_output <- function(id) {
  ns <- shiny::NS(id)
  shiny::uiOutput(ns("sysethol_tabs"))
}

#' Systems Ethology Server Module
#' @param id Module ID string
#' @param ecosystem Target ecosystem name (default: `"default"`).
#' @export
#' @rdname sysethol_app
sysethol_server <- function(id, ecosystem = "default") {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    
    current_sim <- shiny::reactiveVal(NULL)
    sim_history <- shiny::reactiveVal(list())
    scale_mode <- scale_mode_server("scale_mode")
    sub_x_var <- axis_unit_server("substrate_axis")
    age_ctrls <- age_class_control_server("age_ctrls")
    
    # Initialize simulation on start
    shiny::observe({
      if (is.null(current_sim())) {
        nh <- input$n_host %||% 200
        np <- input$n_parasite %||% 100
        sim <- init_simulation(count = c(nh, np), messages = FALSE)
        sim <- step_simulation(sim, n = 5L, trace = TRUE, messages = FALSE)
        current_sim(sim)
      }
    })

    # Helper for Microscope stepping with undo history
    do_micro_step <- function(n_steps) {
      nh <- input$n_host %||% 200
      np <- input$n_parasite %||% 100
      sim <- current_sim()
      if (is.null(sim) || inherits(sim, "ewing_discrete")) {
        sim <- init_simulation(count = c(nh, np), messages = FALSE)
      }
      sim_history(push_sim_history(sim_history(), sim, max_len = 25L))
      sim <- step_simulation(sim, n = n_steps, trace = TRUE, messages = FALSE)
      current_sim(sim)
    }

    shiny::observeEvent(input$step_1, { do_micro_step(1L) })
    shiny::observeEvent(input$step_5, { do_micro_step(5L) })
    shiny::observeEvent(input$step_20, { do_micro_step(20L) })

    shiny::observeEvent(input$step_back, {
      popped <- pop_sim_history(sim_history())
      if (!is.null(popped$state)) {
        sim_history(popped$history)
        current_sim(popped$state)
      }
    })
    
    # Run Engine button (Telescope mode)
    shiny::observeEvent(input$run_engine, {
      nsim_val <- as.numeric(input$nsim %||% 1)
      nh <- input$n_host %||% 200
      np <- input$n_parasite %||% 100
      
      shiny::withProgress(message = "Executing Simulation Engine...", value = 0.2, {
        if (nsim_val == 1) {
          sz <- parse_step_size(input$step_size %||% 50)
          sim <- current_sim()
          if (is.null(sim) || inherits(sim, "ewing_discrete")) {
            sim <- init_simulation(count = c(nh, np), messages = FALSE)
          }
          sim_history(push_sim_history(sim_history(), sim, max_len = 25L))
          sim <- future_events(sim, nstep = sz, plotit = FALSE, messages = FALSE)
          current_sim(sim)
        } else {
          tot_steps <- as.numeric(input$steps %||% 1000)
          sims <- ewing_discrete(nsim = nsim_val, nstep = tot_steps, count = c(nh, np), verbose = FALSE)
          current_sim(sims)
        }
        shiny::incProgress(0.8, detail = "Done")
      })
    })
    
    # Reset Engine buttons
    do_reset <- function() {
      nh <- input$n_host %||% 200
      np <- input$n_parasite %||% 100
      sim <- init_simulation(count = c(nh, np), messages = FALSE)
      sim_history(list())
      current_sim(sim)
    }
    shiny::observeEvent(input$reset_engine, { do_reset() })
    shiny::observeEvent(input$reset_micro, { do_reset() })
    
    # Input Data App Server
    input_app_server("input_app", simres = current_sim, ecosystem = ecosystem)
    
    # Compose Dist Plot Module for Age Classes
    dist_plot_server("dist_plot", simres = current_sim, x_var = age_ctrls$x_var, total = age_ctrls$total, norm = age_ctrls$norm)

    # Microscope Event Inspector, Spatial Spotlight & Telescope Snapshot Scrubber
    event_inspector_server("event_insp", simres = current_sim)
    spotlight_banner_server("sub_spotlight", simres = current_sim)
    snapshot_scrubber_server("scrubber", simres = current_sim)
    
    # Dynamic Tabs tailored to Scale Mode & nsim
    output$sysethol_tabs <- shiny::renderUI({
      mode <- scale_mode()
      nsim_val <- as.numeric(input$nsim %||% 1)
      if (identical(mode, "microscope")) {
        bslib::navset_tab(
          id = ns("tabset"),
          bslib::nav_panel("Event Inspector", bslib::card(event_inspector_output(ns("event_insp")))),
          bslib::nav_panel("Substrate Plots", bslib::card(
            spotlight_banner_output(ns("sub_spotlight")),
            substrate_output(ns("substrate"))
          )),
          bslib::nav_panel("Age Classes", bslib::card(dist_plot_output(ns("dist_plot")))),
          bslib::nav_panel("Input Data", bslib::card(
            input_app_input(ns("input_app"), ecosystem = ecosystem),
            input_app_output(ns("input_app"))
          ))
        )
      } else if (nsim_val == 1) {
        bslib::navset_tab(
          id = ns("tabset"),
          bslib::nav_panel("Substrate Plots", bslib::card(substrate_output(ns("substrate")))),
          bslib::nav_panel("Age Classes", bslib::card(dist_plot_output(ns("dist_plot")))),
          bslib::nav_panel("Time Scrubber", bslib::card(snapshot_scrubber_output(ns("scrubber")))),
          bslib::nav_panel("Event Inspector", bslib::card(event_inspector_output(ns("event_insp")))),
          bslib::nav_panel("Input Data", bslib::card(
            input_app_input(ns("input_app"), ecosystem = ecosystem),
            input_app_output(ns("input_app"))
          ))
        )
      } else {
        bslib::navset_tab(
          id = ns("tabset"),
          bslib::nav_panel("Substrate Plots", bslib::card(substrate_output(ns("substrate")))),
          bslib::nav_panel("Age Classes", bslib::card(dist_plot_output(ns("dist_plot")))),
          bslib::nav_panel("Envelope Plots", bslib::card(shiny::plotOutput(ns("env_plot"), height = "500px"))),
          bslib::nav_panel("Input Data", bslib::card(
            input_app_input(ns("input_app"), ecosystem = ecosystem),
            input_app_output(ns("input_app"))
          ))
        )
      }
    })
    
    # Substrate Plots Tab Module
    substrate_server("substrate", simres = current_sim)
    
    # Envelope Plots Tab
    output$env_plot <- shiny::renderPlot({
      sim <- current_sim()
      conf_val <- input$confidence %||% TRUE
      if (inherits(sim, "ewing_discrete")) {
        ggplot_ewing_envelopes(sim, confidence = conf_val)
      } else if (!is.null(sim)) {
        # Single run fallback: build envelope from current sim
        env <- ewing_envelopes(sim)
        ggplot_ewing_envelopes(env, confidence = conf_val)
      } else {
        ggplot2::ggplot() + ggplot2::theme_void() + ggplot2::ggtitle("No active simulation for envelope plot")
      }
    })
    
    # Return active simulation state
    current_sim
  })
}
