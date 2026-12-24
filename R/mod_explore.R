#' Shiny UI for ***Explore*** page
#'
#' @inheritParams shiny::moduleServer
#'
#' @return Output from [shiny::tagList()].
#' @keywords internal
#' @importFrom shiny actionButton div HTML icon mainPanel NS radioButtons
#' @importFrom shiny sidebarLayout sidebarPanel tagList tags uiOutput
#' @importFrom shinyFeedback useShinyFeedback
#' @importFrom bslib accordion accordion_panel card card_header nav_panel
#' @importFrom bslib navset_card_underline value_box
#' @importFrom bsicons bs_icon
explore_ui <- function(id) {
  ns <- NS(id)

  tagList(
    useShinyFeedback(),

    # CSS to add margin around accordions
    tags$head(
      tags$style(HTML("
      .accordion-item {
        margin-top: 15px !important;
        margin-bottom: 15px !important;
        border-top-width: 5px !important;
      }

       /* Allow the dropdown to infront of the card */
        .bslib-card.allow-overflow,
        .bslib-card.allow-overflow .card-body {
          overflow: visible !important;
        }
    "))
    ),
    page_title("Explore Outbreak Scenarios"),
    sidebarLayout(
      sidebarPanel(
        replicates_input(ns = ns, page = "explore"),
        initial_cases_input(ns = ns),
        div(
          class = "d-flex gap-2 mb-3",
          actionButton(
            ns("simulate"),
            "Simulate outbreak",
            class = "btn-primary flex-fill text-wrap px-2",
            style = "min-width: 0;"
          ),
          actionButton(
            ns("reset"),
            "Reset Defaults",
            class = "btn-outline-secondary flex-fill text-wrap px-2",
            icon = icon("rotate-left"),
            style = "min-width: 0;"
          )
        ),
        # download a report of the last simulation (see R/export.R and
        # www/js/propose_export.js); disabled until there are results to export
        actionButton(
          ns("export"),
          "Export results",
          icon = icon("download"),
          class = "btn-outline-primary w-100 mb-3",
          disabled = TRUE
        ),
        tags$b("Pathogen Parameters"),
        patho_param_input(ns = ns),
        offspring_input(ns = ns),
        delays_input(ns = ns, delay_type = "incubation"),
        symptom_event_prob_input(ns = ns),
        tags$b("Intervention Parameters"),
        intervention_input(
          ns = ns,
          isolation_switch = TRUE,
          contact_tracing = TRUE
        ),
        tags$b("Simulation Control Parameters"),
        sim_input(ns = ns)
      ),
      mainPanel(
        accordion(
          open = FALSE,
          accordion_panel(
            title = "Show simulation parameter distributions",
            icon = bs_icon("bar-chart-line"),
            navset_card_underline(
              id = ns("dist_tabs"),
              nav_panel(
                "Offspring distribution",
                # interactive chart (Observable Plot), drawn in the browser into
                # this div by www/js/propose_plots.js; its height is reserved
                div(
                  id = ns("offspring_dist_plot"),
                  style = "min-height: 400px;"
                ),
                tags$p(
                  class = "small text-muted mt-2",
                  "The probability distribution of the number of secondary cases
                  produced by a single infectious case, shown for community and
                  isolated cases (and asymptomatic cases when enabled). This is
                  the offspring distribution the branching-process model samples
                  to generate onward transmission.",
                  # the selected pathogen and the source of its community R0
                  # and dispersion, filled by the server
                  uiOutput(ns("offspring_caption_source"), inline = TRUE)
                )
              ),
              nav_panel(
                "Incubation period",
                # interactive chart (Observable Plot), drawn in the browser into
                # this div by www/js/propose_plots.js; its height is reserved
                div(
                  id = ns("incubation_dist_plot"),
                  style = "min-height: 400px;"
                ),
                tags$p(
                  class = "small text-muted mt-2",
                  "The probability density of the incubation period (the delay
                  from infection to symptom onset) under the selected
                  distribution. Each simulated case draws its symptom onset time
                  from this distribution.",
                  # the selected pathogen and the source of its incubation
                  # period, filled by the server
                  uiOutput(ns("incubation_caption_source"), inline = TRUE)
                )
              ),
              nav_panel(
                "Onset-to-isolation",
                # interactive chart (Observable Plot), drawn in the browser into
                # this div by www/js/propose_plots.js; its height is reserved
                div(
                  id = ns("onset_to_isolation_dist_plot"),
                  style = "min-height: 400px;"
                ),
                tags$p(
                  class = "small text-muted mt-2",
                  "The probability density of the delay from symptom onset to
                  isolation under the selected distribution. Shorter delays
                  isolate cases sooner and prevent more onward transmission."
                )
              ),
              nav_panel(
                "Presymptomatic transmission",
                # interactive chart (Observable Plot), drawn in the browser into
                # this div by www/js/propose_plots.js; its height is reserved
                div(
                  id = ns("presymptomatic_dist_plot"),
                  style = "min-height: 400px;"
                ),
                tags$p(
                  class = "small text-muted mt-2",
                  "The probability density of when transmission occurs relative
                  to the infector's own symptom onset. Probability mass before
                  day zero represents transmission that happens before symptoms
                  appear (presymptomatic transmission)."
                )
              )
            )
          )
        ),
        value_box(
          title = "Probability of outbreak control",
          value = uiOutput(ns("extinct")),
          uiOutput(ns("extinct_ci")),
          showcase = bs_icon("virus"),
          # a plain card until the first simulation; then coloured by the
          # probability of control (see control_prob_to_hex() and the server)
          id = ns("control_box")
        ),
        card(
          card_header(
            class = "d-flex justify-content-between align-items-center",
            "Outbreak Projections",
            div(
              class = "custom-pill-toggle",
              radioButtons(
                inputId = ns("plot_style"),
                label = NULL,
                choices = c("Trajectories" = "indiv", "Mean & CI" = "summary"),
                inline = TRUE
              )
            )
          ),
          navset_card_underline(
            nav_panel(
              "Cumulative cases",
              # interactive chart (Observable Plot), drawn in the browser into
              # this div by www/js/propose_plots.js; its height is reserved so
              # the caption below doesn't move when the chart is drawn
              div(id = ns("cumulative_cases"), style = "min-height: 400px;"),
              tags$p(
                class = "small text-muted mt-2",
                paste(
                  CHART_CAPTIONS$explore_cumulative,
                  CHART_CAPTIONS$explore_views
                )
              )
            ),
            nav_panel(
              "Weekly cases",
              # interactive chart (Observable Plot), drawn in the browser into
              # this div by www/js/propose_plots.js; its height is reserved so
              # the caption below doesn't move when the chart is drawn
              div(id = ns("weekly_cases"), style = "min-height: 400px;"),
              tags$p(
                class = "small text-muted mt-2",
                paste(
                  CHART_CAPTIONS$explore_weekly,
                  CHART_CAPTIONS$explore_views
                )
              ),
              div(
                class = "alert alert-warning small mt-2",
                role = "alert",
                bs_icon("exclamation-triangle-fill"),
                "A decline in weekly cases toward the end of an outbreak may
                  reflect genuine control, but can also be an artefact of the
                  maximum case cap: once an outbreak reaches the cap the
                  simulation stops generating new infections, yet cases infected
                  shortly beforehand are still counted as their symptoms appear
                  over subsequent weeks (delayed by the incubation period)."
              )
            )
          )
        )
      )
    )
  )
}

#' Shiny server for ***Explore*** page
#'
#' @inheritParams shiny::moduleServer
#'
#' @return Output from [shiny::moduleServer()].
#' @autoglobal
#' @keywords internal
#' @importFrom shiny eventReactive moduleServer observe observeEvent reactive
#' @importFrom shiny reactiveVal reactiveValuesToList renderText renderUI req
#' @importFrom shiny updateActionButton updateNumericInput
#' @importFrom shiny updateSelectInput updateSliderInput
#' @importFrom bslib nav_hide nav_show
#' @importFrom ringbp detect_extinct
#' @importFrom data.table := .SD
#' @importFrom stats aggregate as.formula quantile
#' @importFrom utils head
explore_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    observeEvent(input$pathogen_defaults, {
      defaults <- PROPOSE_DEFAULTS[[input$pathogen_defaults]]
      reset_pathogen_params(session = session, defaults = defaults)
    })

    # the source of the incubation period (or that it is a placeholder or
    # user-defined), in the sidebar and in the incubation period plot's caption
    output$incubation_source <- renderUI(incubation_source_ui(input))
    output$incubation_caption_source <-
      renderUI(incubation_caption_source_ui(input))
    # the source of the community R0 and dispersion, likewise, in the sidebar
    # and in the offspring distribution plot's caption
    output$offspring_source <- renderUI(offspring_source_ui(input))
    output$offspring_caption_source <-
      renderUI(offspring_caption_source_ui(input))

    # User-input checking with feedback ---------------------------------------
    offspring_feedback_server(input)
    symptom_event_prob_feedback_server(input)
    contact_tracing_feedback_server(input)
    test_sensitivity_feedback_server(input)
    npi_activation_day_feedback_server(input)
    sim_feedback_server(input)

    # hide the onset-to-isolation distribution tab when isolation is switched
    # off, since the delay is not used by the simulation in that case.
    observeEvent(input$isolation_on, {
      if (isTRUE(input$isolation_on)) {
        nav_show("dist_tabs", target = "Onset-to-isolation")
      } else {
        nav_hide("dist_tabs", target = "Onset-to-isolation")
      }
    })

    # the parameters, settings and seed of the last simulation, recorded when
    # it runs (see `scenario` below); NULL until the first simulation
    run_info <- reactiveVal(NULL)

    # runs the simulation in steps, with a progress bar and Cancel (see
    # scenario_runner())
    runner <- scenario_runner(
      session,
      title = "Simulating outbreaks",
      cancelled = "Simulation cancelled.",
      on_finish = function(simulations, info) {
        run_info(info)
        simulations[[1]]
      }
    )
    # the simulation that last finished, waiting (req()) until there is one,
    # and how many have (0 before the first)
    scenario <- runner$result
    simulate <- runner$count

    # No runtime modalDialog on the Explore page (replicates capped at 100 and
    # RUNTIME_SECONDS_PER_SIM * replicates < RUNTIME_WARN_SECONDS)
    observeEvent(input$simulate, {
      # the sidebar inputs as a canonical parameter list, which every modelling
      # page turns into {ringbp} options the same way (see scenario_opts())
      params <- collect_params(input)
      shared <- shared_settings(input)

      # the seed entered, or a random one if left blank; recorded for the
      # export
      seed <- set_sim_seed(input$seed)

      runner$start(
        scenarios = list(params),
        shared = shared,
        seed = seed$seed,
        # what this simulation ran with, recorded as the last simulation's
        # (run_info) for the Export results report when it finishes
        info = list(
          params = params,
          # the raw input values, to redraw the parameter distribution charts
          # as they were for this simulation
          inputs = reactiveValuesToList(input),
          shared = shared,
          seed = seed$seed,
          seed_chosen = seed$chosen
        )
      )
    })

    # capped outbreak to prevent overshooting the cumulative cases cap for
    # plotting, extinct and uncapped replicates are unchanged. Capped at the
    # case cap the simulation ran with (not the live cap input, in case input
    # is changed afterwards)
    scenario_capped <- reactive(
      cap_scenario(scenario(), run_info()$shared$cap_cases)
    )

    # probability of outbreak control (proportion of replicates controlled) with
    # a Clopper-Pearson exact 95% CI
    control <- reactive(control_stats(scenario()))
    output$extinct <- renderText(signif(control()$p, digits = 2))
    output$extinct_ci <- renderUI(control_ci_caption(control()))
    # colour the value box from red to green; handled by the 'colourValueBox'
    # message handler in app_header()
    observeEvent(control(), {
      session$sendCustomMessage("colourValueBox", list(
        id = session$ns("control_box"),
        colour = control_prob_to_hex(control()$p)
      ))
    })
    # the caps a simulation ran with, recorded when it runs (eventReactive
    # reads the inputs then), so the dashed cap lines always match the
    # results shown, even if a cap input is changed afterwards
    sim_caps <- eventReactive(scenario(), list(
      weeks = input$cap_max_days / 7,
      cases = input$cap_cases
    ))
    # the two interactive outbreak charts (Observable Plot): the div each is
    # drawn into, the column of the simulation results it plots, its y-axis
    # titles for the Trajectories and Mean & CI views, and whether it has a
    # case cap line (the weekly chart has none)
    outbreak_charts <- list(
      list(
        box = "cumulative_cases",
        column = "cumulative",
        ylab = "Cumulative number of cases",
        ylab_summary = "Cumulative number of cases (Mean & 95% CI)",
        case_cap = TRUE
      ),
      list(
        box = "weekly_cases",
        column = "weekly_cases",
        ylab = "Number of cases per week",
        ylab_summary = "Weekly cases (Mean & 95% CI)",
        case_cap = FALSE
      )
    )
    # the y-axis title for the chosen view
    outbreak_ylab <- function(chart) {
      if (input$plot_style == "summary") chart$ylab_summary else chart$ylab
    }

    # before the first simulation, draw each outbreak chart empty (axes, cap
    # lines and a message), so the panel has its final layout from the start.
    # The empty axes run from 0 to the current caps, and follow the cap inputs
    # and the Trajectories / Mean & CI buttons until a simulation replaces them
    observe({
      req(simulate() == 0, input$cap_max_days >= 1, input$cap_cases >= 1)
      for (chart in outbreak_charts) {
        session$sendCustomMessage("plotOutbreakChart", list(
          id = session$ns(chart$box),
          empty = TRUE,
          ylab = outbreak_ylab(chart),
          cap_weeks = input$cap_max_days / 7,
          # the case cap line (NULL, sent as null, for the weekly chart)
          cap_cases = if (chart$case_cap) input$cap_cases,
          # the top of the empty y-axis
          y_max = input$cap_cases,
          emptyText = "Click 'Simulate outbreak' to see projections"
        ))
      }
    })

    # build one outbreak chart's data and send it to the browser, where the
    # 'plotOutbreakChart' handler in www/js/propose_plots.js draws it into the
    # chart's div
    send_outbreak_chart <- function(chart) {
      outbreak <- scenario_capped()
      # mean and 95% interval of the column each week, across replicates
      summ <- aggregate(
        as.formula(paste(chart$column, "~ week")),
        data = outbreak,
        FUN = function(x) {
          c(avg = mean(x), lwr = quantile(x, 0.025), upr = quantile(x, 0.975))
        }
      )
      summ <- do.call(data.frame, summ)
      names(summ) <- c("week", "mean", "lwr", "upr")
      # each outbreak up to the week it first reaches its final size
      outbreak <- outbreak[, head(.SD, which.max(cumulative)), by = sim]
      # whether each row's outbreak was controlled (TRUE/FALSE)
      status <- detect_extinct(scenario())
      outbreak[, controlled := sim %in% status[extinct == 1, sim]]
      session$sendCustomMessage("plotOutbreakChart", list(
        id = session$ns(chart$box),
        # which view to draw: "indiv" (Trajectories) or "summary" (Mean & CI)
        view = input$plot_style,
        # the plotted column is sent as 'cases', so the browser draws either
        # chart with the same code
        # each line is coloured by its group: whether the outbreak was
        # controlled, "Yes" or "No"
        data = data.frame(
          sim = outbreak$sim,
          week = outbreak$week,
          cases = outbreak[[chart$column]],
          group = ifelse(outbreak$controlled, "Yes", "No")
        ),
        summary = summ,
        ylab = outbreak_ylab(chart),
        # the groups, their line colours (the two ends of the value box's
        # colour scale: green for controlled, red for not) and their label in
        # the tooltip; no legend
        groups = c("Yes", "No"),
        colours = control_prob_to_hex(c(1, 0)),
        groupLabel = "Controlled",
        legend = FALSE,
        # the simulation's caps, drawn as dashed lines: time in weeks, and
        # cases (NULL, sent as null, when the chart has no case cap line)
        cap_weeks = sim_caps()$weeks,
        cap_cases = if (chart$case_cap) sim_caps()$cases
      ))
    }
    # after each simulation, and when the Trajectories / Mean & CI view
    # changes, send both outbreak charts
    observeEvent(list(scenario(), input$plot_style), {
      for (chart in outbreak_charts) send_outbreak_chart(chart)
    })

    # Export results ----------------------------------------------------------
    # the button is enabled once there are results to export
    observeEvent(scenario(), {
      updateActionButton(session, "export", disabled = FALSE)
    })
    # send the report's content to the browser, where the 'exportReport'
    # handler in www/js/propose_export.js adds the charts and downloads it
    observeEvent(input$export, {
      run <- run_info()
      req(run)
      ctrl <- control()
      pathogen <- export_pathogen(run$inputs$pathogen_defaults)
      # the references: propose [1] and {ringbp} [2], then the published
      # sources of the parameters the simulation took from the preset, cited
      # in the parameters table
      references <- export_references(run$inputs)
      session$sendCustomMessage("exportReport", list(
        # the browser adds the local date, time and ".html" to the file name
        filename_prefix = "propose-explore",
        analysis = "Exploratory analysis",
        results = data.frame(
          Result = "Probability of outbreak control",
          Value = sprintf(
            "%s (95%% CI: %s - %s)",
            signif(ctrl$p, digits = 2),
            signif(ctrl$lower, digits = 2),
            signif(ctrl$upper, digits = 2)
          )
        ),
        # definitions behind the result: what counts as controlled, and how
        # the confidence interval is calculated
        results_notes = export_control_notes(
          controlled = round(ctrl$p * run$shared$replicates),
          shared = run$shared
        ),
        # the results charts, in order; `views` asks for both views of an
        # outbreak chart, drawn in the browser from the data it already has
        charts = list(
          list(
            type = "outbreak",
            id = session$ns("cumulative_cases"),
            title = "Cumulative cases",
            caption = CHART_CAPTIONS$explore_cumulative,
            views = I(c("indiv", "summary")),
            view_captions = VIEW_CAPTIONS
          ),
          list(
            type = "outbreak",
            id = session$ns("weekly_cases"),
            title = "Weekly cases",
            caption = CHART_CAPTIONS$explore_weekly,
            views = I(c("indiv", "summary")),
            view_captions = VIEW_CAPTIONS
          )
        ),
        methods = I(export_methods(run$params, run$shared, pathogen)),
        # the parameter distribution charts, drawn from the inputs the
        # simulation ran with (the page's charts follow the current inputs)
        distributions = export_distribution_charts(run$inputs, run$params),
        params = export_params_table(
          run$params, pathogen,
          citations = references$citations
        ),
        settings = export_settings_table(run$shared, run$seed, run$seed_chosen),
        metadata = export_metadata(),
        packages = export_packages_table(),
        references = I(references$references)
      ))
    })

    # Parameter distribution plots ------------------------------------------
    offspring_dist_plot(input, session, "offspring_dist_plot")
    incubation_dist_plot(input, session, "incubation_dist_plot")
    onset_to_isolation_dist_plot(input, session, "onset_to_isolation_dist_plot")
    presymptomatic_dist_plot(input, session, "presymptomatic_dist_plot")

    observeEvent(input$reset, {
      # set pathogen_defaults back to default
      updateSelectInput(session, "pathogen_defaults", selected = "disease_x")

      defaults <- PROPOSE_DEFAULTS[[input$pathogen_defaults]]
      reset_pathogen_params(session = session, defaults = defaults)

      # reset non-pathogen parameters
      reset_intervention_params(session = session)
      updateNumericInput(
        session,
        "cap_max_days",
        value = PROPOSE_DEFAULTS$cap_max_days
      )
      updateNumericInput(
        session,
        "cap_cases",
        value = PROPOSE_DEFAULTS$cap_cases
      )
      updateSliderInput(
        session,
        "replicates",
        value = PROPOSE_DEFAULTS$replicates$explore
      )
      updateSliderInput(
        session,
        "initial_cases",
        value = PROPOSE_DEFAULTS$initial_cases
      )
    })
  })
}
