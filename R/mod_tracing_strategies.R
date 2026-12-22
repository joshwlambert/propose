#' Shiny UI for ***Contact Tracing Strategies*** page
#'
#' @inheritParams shiny::moduleServer
#'
#' @return Output from [shiny::tagList()].
#' @keywords internal
#' @importFrom shiny actionButton checkboxInput div HTML icon mainPanel NS
#' @importFrom shiny numericInput sidebarLayout sidebarPanel tagList tags
#' @importFrom shiny uiOutput
#' @importFrom shinyFeedback useShinyFeedback
#' @importFrom bslib accordion accordion_panel layout_columns nav_panel
#' @importFrom bslib navset_card_underline tooltip value_box
#' @importFrom bsicons bs_icon
tracing_strategies_ui <- function(id) {
  ns <- NS(id)

  tagList(
    useShinyFeedback(),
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
    page_title("Contact tracing strategies for outbreak control"),
    sidebarLayout(
      sidebarPanel(
        div(
          class = "d-flex gap-2 mb-3",
          actionButton(
            ns("simulate"),
            "Simulate outbreak(s)",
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
        replicates_input(ns = ns, page = "tracing_strategies", numeric = TRUE),
        numericInput(
          ns("initial_cases"),
          label = tagList(
            "Number of initial cases",
            tooltip(
              bs_icon("info-circle"),
              "Number of initially infectious individuals at the start of each
              simulated outbreak. They all seed independent transmission chains
              within the same simulation run."
            )
          ),
          value = 5,
          min = 1
        ),
        tags$b("Pathogen Parameters"),
        patho_param_input(ns = ns),
        offspring_input(ns = ns),
        delays_input(ns = ns, delay_type = "incubation"),
        symptom_event_prob_input(ns = ns),
        tags$b("Simulation Control Parameters"),
        sim_input(ns = ns),
        tags$p(
          class = "text-muted small mt-3",
          bs_icon("info-circle"),
          HTML("&nbsp;"),
          "On this page non-pharmaceutical interventions (NPIs) are assumed to
            be active from the start of the outbreak (no activation delay)."
        )
      ),
      mainPanel(
        accordion(
          open = FALSE,
          accordion_panel(
            title = "Show simulation parameter distributions",
            icon = bs_icon("bar-chart-line"),
            navset_card_underline(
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
                  # the selected pathogen and the source of its incubation
                  # period, filled by the server
                  uiOutput(ns("incubation_caption_source"), inline = TRUE)
                )
              ),
              nav_panel(
                "Presymptomatic transmission",
                # interactive chart (Observable Plot), drawn in the browser into
                # this div by www/js/propose_plots.js; its height is reserved
                div(
                  id = ns("presymptomatic_dist_plot"),
                  style = "min-height: 400px;"
                )
              )
            )
          )
        ),
        tags$hr(),
        accordion(
          open = FALSE,
          accordion_panel(
            title = "Digital Contact Tracing",
            icon = bs_icon("phone-vibrate"),
            checkboxInput(
              ns("digital_contact_tracing"),
              label = tagList(
                "Digital Contact Tracing",
                tooltip(
                  bs_icon("info-circle"),
                  "Digital contact tracing is a public health strategy that
                  utilises mobile technology (e.g. Bluetooth proximity sensors
                  and GPS location tracking) to automatically identify and
                  notify individuals who have been in close contact with an
                  infected person. It can rapidly alert potentially exposed
                  people so they can self-isolate or get tested."
                )
              ),
              value = FALSE
            ),
            tags$b("Intervention Parameters"),
            # digital contact tracing parameters
            numericInput(
              ns("app_uptake"),
              label = tagList(
                "Percentage of the population using the contact tracing app",
                tooltip(
                  bs_icon("info-circle"),
                  "The percentage of the population actively using the app.
                  Because digital tracing requires both the infected person
                  and the exposed contact to have the app installed to
                  register an interaction, the probability of a contact
                  being successfully logged scales with the square of the
                  adoption rate."
                )
              ),
              value = 50,
              min = 0,
              max = 100,
              step = 10,
              width = "100%"
            ),
            numericInput(
              ns("app_sensitivity"),
              label = tagList(
                "Sensitivity of contact tracing app to identify contact",
                tooltip(
                  bs_icon("info-circle"),
                  "The system's ability to accurately measure proximity and
                  duration determines the tracing identification. The system's
                  sensitivity is its ability to successfully detect true
                  epidemiological exposures (e.g., within 2 meters for at
                  least 15 minutes). When app sensitivity is less than 100%
                  some contacts will be missed."
                )
              ),
              value = 50,
              min = 0,
              max = 100,
              step = 10,
              width = "100%"
            ),
            layout_columns(
              col_widths = c(6, 6),
              tagList(
                tags$b("Onset-to-isolation delay"),
                delays_input(
                  ns = ns,
                  delay_type = "onset_to_isolation",
                  id_prefix = "dct_",
                  accordion = FALSE
                )
              ),
              # interactive chart (Observable Plot), drawn in the browser into
              # this div by www/js/propose_plots.js; its height is reserved
              div(
                id = ns("dct_onset_to_isolation_dist_plot"),
                style = "min-height: 400px;"
              )
            ),
            checkboxInput(
              ns("dct_quarantine"),
              label = tagList(
                "Quarantine",
                tooltip(
                  bs_icon("info-circle"),
                  "When quarantine is enabled, traced contacts are isolated as
                    soon as they are identified, regardless of whether they are
                    symptomatic (presymptomatic isolation). When disabled,
                    traced contacts are only isolated once they show symptoms,
                    allowing for transmission during the presymptomatic phase."
                )
              ),
              value = PROPOSE_DEFAULTS$quarantine
            )
          )
        ),
        tags$hr(),
        accordion(
          open = FALSE,
          accordion_panel(
            title = "Manual Contact Tracing",
            icon = bs_icon("person-check"),
            checkboxInput(
              ns("manual_contact_tracing"),
              label = tagList(
                "Manual Contact Tracing",
                tooltip(
                  bs_icon("info-circle"),
                  "Traditional manual contact tracing is a core public health
                  strategy where trained investigators interview confirmed
                  infected patients to identify anyone they may have exposed
                  during their infectious period. Once identified, health
                  workers individually reach out to these potentially exposed
                  individuals to notify them of their risk, provide testing
                  resources, and issue isolation/quarantine directives."
                )
              ),
              value = FALSE
            ),
            tags$b("Intervention Parameters"),
            # manual contact tracing parameters
            numericInput(
              ns("contact_known"),
              label = tagList(
                "Percentage of contacts that are known to the infected
                individual.",
                tooltip(
                  bs_icon("info-circle"),
                  "Percentage of contacts known is the percentage of people that
                  the infected individual has interacted with over their
                  infectious period that are known and could be named by the
                  infector. Interactions with an unknown contact cannot be
                  recalled and thus not traced."
                )
              ),
              value = 50,
              min = 0,
              max = 100,
              step = 10,
              width = "100%"
            ),
            numericInput(
              ns("contact_recall"),
              label = tagList(
                "Percentage of contacts that can be accurately recalled and
                their willingness to share those details.",
                tooltip(
                  bs_icon("info-circle"),
                  "Contact recall is an infected person's ability and
                  willingness to accurately remember and disclose every
                  individual they were in close proximity to during their
                  infectious window. We assume contacts are randomly recalled
                  and do not differentiate between contact types (e.g. household
                  versus stranger)."
                )
              ),
              value = 50,
              min = 0,
              max = 100,
              step = 10,
              width = "100%"
            ),
            numericInput(
              ns("system_coverage"),
              label = tagList(
                "Percentage of reported contacts that are successfully traced",
                tooltip(
                  bs_icon("info-circle"),
                  "The centralised contact tracing system will aim to contact
                  trace all reported contacts that are recalled by infected
                  individuals. However, not all contacts will be successfully
                  contacted and informed by the system. When system coverage
                  is less than 100% some reported contacts will be missed."
                )
              ),
              value = 50,
              min = 0,
              max = 100,
              step = 10,
              width = "100%"
            ),
            layout_columns(
              col_widths = c(6, 6),
              tagList(
                tags$b("Onset-to-isolation delay"),
                delays_input(
                  ns = ns,
                  delay_type = "onset_to_isolation",
                  id_prefix = "mct_",
                  accordion = FALSE
                )
              ),
              # interactive chart (Observable Plot), drawn in the browser into
              # this div by www/js/propose_plots.js; its height is reserved
              div(
                id = ns("mct_onset_to_isolation_dist_plot"),
                style = "min-height: 400px;"
              )
            ),
            checkboxInput(
              ns("mct_quarantine"),
              label = tagList(
                "Quarantine",
                tooltip(
                  bs_icon("info-circle"),
                  "When quarantine is enabled, traced contacts are isolated as
                    soon as they are identified, regardless of whether they are
                    symptomatic (presymptomatic isolation). When disabled,
                    traced contacts are only isolated once they show symptoms,
                    allowing for transmission during the presymptomatic phase."
                )
              ),
              value = PROPOSE_DEFAULTS$quarantine
            )
          )
        ),
        tags$hr(),
        accordion(
          open = FALSE,
          accordion_panel(
            title = "Informal Contact Tracing",
            icon = bs_icon("people"),
            checkboxInput(
              ns("informal_contact_tracing"),
              label = tagList(
                "Informal Contact Tracing",
                tooltip(
                  bs_icon("info-circle"),
                  "Informal contact tracing is ..."
                )
              ),
              value = FALSE
            ),
            tags$b("Intervention Parameters"),
            # informal contact tracing parameters
            numericInput(
              ns("ict_contact_known"),
              label = tagList(
                "Percentage of contacts that are known to the infected
                individual.",
                tooltip(
                  bs_icon("info-circle"),
                  "Percentage of contacts known is the percentage of people that
                  the infected individual has interacted with over their
                  infectious period that are known and could be named by the
                  infector. Interactions with an unknown contact cannot be
                  recalled and thus not traced."
                )
              ),
              value = 50,
              min = 0,
              max = 100,
              step = 10,
              width = "100%"
            ),
            numericInput(
              ns("contact_informed"),
              label = tagList(
                "Percentage of known contacts that are contacted directly by
                the infected individual.",
                tooltip(
                  bs_icon("info-circle"),
                  "Informing contacts is an infected person actively
                  communicating their infection status with recent contacts to
                  alert them that they may be infected."
                )
              ),
              value = 50,
              min = 0,
              max = 100,
              step = 10,
              width = "100%"
            ),
            layout_columns(
              col_widths = c(6, 6),
              tagList(
                tags$b("Onset-to-isolation delay"),
                delays_input(
                  ns = ns,
                  delay_type = "onset_to_isolation",
                  id_prefix = "ict_",
                  accordion = FALSE
                )
              ),
              # interactive chart (Observable Plot), drawn in the browser into
              # this div by www/js/propose_plots.js; its height is reserved
              div(
                id = ns("ict_onset_to_isolation_dist_plot"),
                style = "min-height: 400px;"
              )
            ),
            checkboxInput(
              ns("ict_quarantine"),
              label = tagList(
                "Quarantine",
                tooltip(
                  bs_icon("info-circle"),
                  "When quarantine is enabled, traced contacts are isolated as
                    soon as they are identified, regardless of whether they are
                    symptomatic (presymptomatic isolation). When disabled,
                    traced contacts are only isolated once they show symptoms,
                    allowing for transmission during the presymptomatic phase."
                )
              ),
              value = PROPOSE_DEFAULTS$quarantine
            )
          )
        ),
        tags$hr(),
        accordion(
          open = TRUE,
          accordion_panel(
            title = "Compare Contact Tracing Strategies",
            icon = bs_icon("lightbulb"),
            tags$b("Onset-to-isolation delay by strategy"),
            # interactive chart (Observable Plot), drawn in the browser into
            # this div by www/js/propose_plots.js; its height is reserved
            div(
              id = ns("onset_to_isolation_dist_plot_combined"),
              style = "min-height: 400px;"
            ),
            tags$b("Comparison for outbreak control"),
            layout_columns(
              col_widths = c(4, 4, 4),
              value_box(
                title = "Probability of Outbreak Control with Digital Contact
                  Tracing",
                value = uiOutput(ns("dct_extinct")),
                uiOutput(ns("dct_extinct_ci")),
                showcase = bs_icon("virus"),
                theme = "bg-gradient-blue-purple"
              ),
              value_box(
                title = "Probability of Outbreak Control with Manual Contact
                  Tracing",
                value = uiOutput(ns("mct_extinct")),
                uiOutput(ns("mct_extinct_ci")),
                showcase = bs_icon("virus"),
                theme = "bg-gradient-green-yellow"
              ),
              value_box(
                title = "Probability of Outbreak Control with Informal Contact
                  Tracing",
                value = uiOutput(ns("ict_extinct")),
                uiOutput(ns("ict_extinct_ci")),
                showcase = bs_icon("virus"),
                theme = "bg-gradient-pink-purple"
              )
            ),
            # interactive chart (Observable Plot), drawn in the browser into
            # this div by www/js/propose_plots.js; its height is reserved
            div(
              id = ns("cumulative_outbreak_size"), style = "min-height: 400px;"
            )
          )
        )
      )
    )
  )
}

#' Shiny server for ***Contact Tracing Strategies*** page
#'
#' @inheritParams shiny::moduleServer
#'
#' @return Output from [shiny::moduleServer()].
#' @autoglobal
#' @keywords internal
#' @importFrom shiny actionButton modalDialog moduleServer observe
#' @importFrom shiny observeEvent reactive reactiveValuesToList
#' @importFrom shiny renderText renderUI req showModal tags
#' @importFrom shiny updateCheckboxInput updateNumericInput updateRadioButtons
#' @importFrom shiny updateSelectInput
#' @importFrom stats median quantile
tracing_strategies_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    observeEvent(input$pathogen_defaults, {
      defaults <- PROPOSE_DEFAULTS[[input$pathogen_defaults]]
      reset_pathogen_params(session = session, defaults = defaults)
    })

    # the source of the incubation period (or that it is a placeholder or
    # user-defined), in the sidebar and in the incubation period plot's caption
    output$incubation_source <- renderUI(incubation_source_ui(input))
    output$incubation_caption_source <- renderUI(
      incubation_caption_source_ui(input)
    )
    # the source of the community R0 and dispersion, likewise, in the sidebar
    # and in the offspring distribution plot's caption
    output$offspring_source <- renderUI(offspring_source_ui(input))
    output$offspring_caption_source <- renderUI(
      offspring_caption_source_ui(input)
    )

    # User-input checking with feedback ---------------------------------------
    offspring_feedback_server(input)
    symptom_event_prob_feedback_server(input)
    sim_feedback_server(input)

    # the sidebar inputs as a canonical parameter list (see
    # canonical_params()), which each strategy's scenario starts from
    base_params <- reactive({
      req(input$transmissibility_ui, input$incubation_ui)
      canonical_params(reactiveValuesToList(input))
    })
    # the scenario for one strategy: its proportion of contacts traced (0-1),
    # its onset-to-isolation delay, in either mode, from its prefixed inputs
    # (`prefix`, e.g. "dct_"), and whether contacts are quarantined. This page
    # has no NPI activation day or test sensitivity inputs: NPIs are active from
    # the start, and every case tests positive ({ringbp}'s default)
    strategy_params <- function(prefix, traced, quarantine) {
      params <- base_params()
      delay <- delay_fields(
        delay_inputs(input, "onset_to_isolation", id_prefix = prefix),
        "onset_to_isolation"
      )
      req(valid_delay(delay))
      params$isolation_on <- TRUE
      params$onset_to_isolation_distribution <- delay$distribution
      params$onset_to_isolation_par1 <- delay$par1
      params$onset_to_isolation_par2 <- delay$par2
      # UI collects percentages, as canonical parameters do
      params$symptomatic_traced <- traced * 100
      params$quarantine <- isTRUE(quarantine)
      params$test_sensitivity <- 1
      params$npi_activation_day <- 0
      req(length(validate_params(params)) == 0L)
      params
    }


    observeEvent(input$simulate, {
      # every ticked strategy is simulated separately, so the size of the job
      # scales with how many are being evaluated, not with the replicates alone
      n_strategies <- sum(
        isTRUE(input$digital_contact_tracing),
        isTRUE(input$manual_contact_tracing),
        isTRUE(input$informal_contact_tracing)
      )
      # Require at least one contact tracing strategy to be selected
      if (n_strategies == 0L) {
        showModal(modalDialog(
          title = "Warning: No contact tracing strategies have been selected.",
          "Please tick the strategy(s) you'd like to evaluate.",
          footer = actionButton(ns("cancel"), "Cancel")
        ))
        return()
      }
      n_sims <- shared_settings(input)$replicates * n_strategies
      # the three strategies differ only in their onset-to-isolation delay and
      # their derived tracing proportion, so any ticked one prices the rest
      # closely enough; 0.5 stands in for that proportion, which each strategy
      # computes from a different pair of sidebar inputs
      prefix <- if (isTRUE(input$digital_contact_tracing)) {
        "dct_"
      } else if (isTRUE(input$manual_contact_tracing)) {
        "mct_"
      } else {
        "ict_"
      }
      runner$confirm(
        n_sims,
        probe = scenario_probe(
          strategy_params(prefix, 0.5, FALSE), shared_settings(input)
        ),
        start_run = start_run
      )
    })

    # runs the strategies in steps, with a progress bar and Cancel (see
    # scenario_runner()): one scenario per ticked strategy, each starting from
    # the run's seed
    runner <- scenario_runner(
      session,
      title = "Simulating contact tracing strategies",
      on_finish = function(simulations, info) {
        # a strategy that wasn't ticked is NULL
        results <- list(
          dct_scenario = NULL, mct_scenario = NULL, ict_scenario = NULL
        )
        results[info$strategies] <- simulations
        results
      }
    )
    # the results of the run that last finished, a list with one simulation per
    # strategy (dct_scenario, mct_scenario, ict_scenario; NULL for one that
    # wasn't ticked), waiting (req()) until there are some; and how many runs
    # have finished (0 before the first)
    scenario <- runner$result
    simulate <- runner$count

    # start a run: set the seed and build a scenario for each ticked strategy
    # (shared_settings() and strategy_params() check the inputs)
    start_run <- function() {
      # the seed entered, or a random one if left blank
      seed <- set_sim_seed(input$seed)

      # a scenario for each ticked strategy, in the order they are run
      strategies <- list()
      if (isTRUE(input$digital_contact_tracing)) {
        # Digital tracing coverage: both the infector and contact need the app
        # (uptake squared), scaled by the app's sensitivity.
        req(
          !is.na(input$app_uptake),
          input$app_uptake >= 0,
          input$app_uptake <= 100
        )
        req(
          !is.na(input$app_sensitivity),
          input$app_sensitivity >= 0,
          input$app_sensitivity <= 100
        )
        # UI collects percentages; convert to proportions (0-1) before combining
        dct_symptomatic_traced <- (input$app_uptake / 100)^2 *
          (input$app_sensitivity / 100)
        strategies$dct_scenario <- strategy_params(
          "dct_", dct_symptomatic_traced, input$dct_quarantine
        )
      }
      if (isTRUE(input$manual_contact_tracing)) {
        req(
          !is.na(input$contact_known),
          input$contact_known >= 0,
          input$contact_known <= 100
        )
        req(
          !is.na(input$contact_recall),
          input$contact_recall >= 0,
          input$contact_recall <= 100
        )
        req(
          !is.na(input$system_coverage),
          input$system_coverage >= 0,
          input$system_coverage <= 100
        )

        # UI collects percentages; convert to proportions (0-1) before combining
        mct_symptomatic_traced <- (input$contact_known / 100) *
          (input$contact_recall / 100) * (input$system_coverage / 100)
        strategies$mct_scenario <- strategy_params(
          "mct_", mct_symptomatic_traced, input$mct_quarantine
        )
      }
      if (isTRUE(input$informal_contact_tracing)) {
        req(
          !is.na(input$ict_contact_known),
          input$ict_contact_known >= 0,
          input$ict_contact_known <= 100
        )
        req(
          !is.na(input$contact_informed),
          input$contact_informed >= 0,
          input$contact_informed <= 100
        )
        # UI collects percentages; convert to proportions (0-1) before combining
        ict_symptomatic_traced <- (input$ict_contact_known / 100) *
          (input$contact_informed / 100)
        strategies$ict_scenario <- strategy_params(
          "ict_", ict_symptomatic_traced, input$ict_quarantine
        )
      }
      req(length(strategies) > 0)

      runner$start(
        scenarios = unname(strategies),
        shared = shared_settings(input),
        seed = seed$seed,
        info = list(strategies = names(strategies))
      )
    }
    # probability of outbreak control for each strategy, with a Clopper-Pearson
    # exact 95% CI (see control_stats()): NULL when a strategy was not
    # simulated, so the value box falls back to NA
    control_ci_caption <- function(s) {
      if (is.null(s)) {
        return(NULL)
      }
      tags$small(
        class = "text-white-50",
        sprintf(
          "95%% CI: %s - %s",
          signif(s$lower, digits = 2),
          signif(s$upper, digits = 2)
        )
      )
    }

    dct_stats <- reactive(control_stats(scenario()$dct_scenario))
    mct_stats <- reactive(control_stats(scenario()$mct_scenario))
    ict_stats <- reactive(control_stats(scenario()$ict_scenario))

    output$dct_extinct <- renderText(
      if (is.null(dct_stats())) NA else signif(dct_stats()$p, digits = 2)
    )
    output$dct_extinct_ci <- renderUI(control_ci_caption(dct_stats()))
    output$mct_extinct <- renderText(
      if (is.null(mct_stats())) NA else signif(mct_stats()$p, digits = 2)
    )
    output$mct_extinct_ci <- renderUI(control_ci_caption(mct_stats()))
    output$ict_extinct <- renderText(
      if (is.null(ict_stats())) NA else signif(ict_stats()$p, digits = 2)
    )
    output$ict_extinct_ci <- renderUI(control_ci_caption(ict_stats()))

    # Cumulative outbreak size by tracing strategy --------------------------
    # median cumulative outbreak size for each strategy, with its 95%
    # interval, drawn in the browser by the 'plotPointRange' handler in
    # www/js/propose_plots.js: upright, one slot per strategy, in one colour.
    # Before the first simulation it sends an empty chart with a prompt.
    observe({
      chart <- list(
        id = session$ns("cumulative_outbreak_size"),
        horizontal = FALSE,
        # All three strategies are always shown on the x-axis, in a fixed
        # order, regardless of which were actually simulated.
        categories = I(c("Digital", "Manual", "Informal")),
        categoryAxis = "Contact tracing strategy",
        valueAxis = "Cumulative outbreak size (median & 95% CI)",
        # tooltip labels, and case counts with thousands separators
        categoryName = "Strategy",
        valueName = "Median",
        valueFormat = ",.0f"
      )
      if (simulate() == 0) {
        req(input$cap_cases >= 1)
        chart$empty <- TRUE
        chart$emptyText <- "Click 'Simulate outbreak(s)' to see results"
        # with no data, the y axis runs from 0 to the case cap (it follows the
        # input until the first simulation)
        chart$valueDomain <- c(0, input$cap_cases)
        session$sendCustomMessage("plotPointRange", chart)
        return()
      }
      scenarios <- scenario()
      strategy_levels <- as.character(chart$categories)
      scen_list <- list(
        scenarios$dct_scenario,
        scenarios$mct_scenario,
        scenarios$ict_scenario
      )
      # Final cumulative outbreak size for each replicate (`cumulative` is
      # monotonic within a `sim`), summarised to a median and 95% interval
      # across the replicates. Unsimulated strategies contribute NA so their
      # x-axis slot is retained but no point is drawn.
      summ <- lapply(scen_list, function(s) {
        if (is.null(s)) {
          return(c(med = NA_real_, lwr = NA_real_, upr = NA_real_))
        }
        sizes <- s[, max(cumulative), by = sim]$V1
        c(
          med = median(sizes),
          lwr = quantile(sizes, 0.025, names = FALSE),
          upr = quantile(sizes, 0.975, names = FALSE)
        )
      })
      chart$empty <- FALSE
      # NA for an unsimulated strategy arrives in the browser as null, which
      # Plot skips, so its slot stays empty
      chart$data <- data.frame(
        category = strategy_levels,
        value = vapply(summ, `[`, numeric(1), "med"),
        lower = vapply(summ, `[`, numeric(1), "lwr"),
        upper = vapply(summ, `[`, numeric(1), "upr")
      )
      session$sendCustomMessage("plotPointRange", chart)
    })

    # parameter distribution plots ------------------------------------------
    offspring_dist_plot(input, session, "offspring_dist_plot")
    incubation_dist_plot(input, session, "incubation_dist_plot")
    presymptomatic_dist_plot(input, session, "presymptomatic_dist_plot")

    # per-strategy onset-to-isolation delay distribution plots
    onset_to_isolation_dist_plot(
      input, session, "dct_onset_to_isolation_dist_plot",
      id_prefix = "dct_", col = "#4682B4"
    )
    onset_to_isolation_dist_plot(
      input, session, "mct_onset_to_isolation_dist_plot",
      id_prefix = "mct_", col = "#228B22"
    )
    onset_to_isolation_dist_plot(
      input, session, "ict_onset_to_isolation_dist_plot",
      id_prefix = "ict_", col = "#8B0000"
    )

    # All three strategies' onset-to-isolation delays overlaid on one plot,
    # coloured to match the individual per-strategy plots above.
    onset_to_isolation_dist_plot_combined(
      input, session, "onset_to_isolation_dist_plot_combined",
      id_prefixes = c(Digital = "dct_", Manual = "mct_", Informal = "ict_"),
      # hex codes of R's "steelblue", "forestgreen" and "red4"
      palette = c("#4682B4", "#228B22", "#8B0000"),
      toggles = c(
        "digital_contact_tracing",
        "manual_contact_tracing",
        "informal_contact_tracing"
      )
    )

    observeEvent(input$reset, {
      # set pathogen_defaults back to default
      updateSelectInput(session, "pathogen_defaults", selected = "disease_x")

      defaults <- PROPOSE_DEFAULTS[[input$pathogen_defaults]]
      reset_pathogen_params(session = session, defaults = defaults)

      # reset non-pathogen parameters, per contact tracing strategy
      for (prefix in c("dct_", "mct_", "ict_")) {
        updateSelectInput(
          session,
          paste0(prefix, "onset_to_isolation_distribution"),
          selected = PROPOSE_DEFAULTS$onset_to_isolation_distribution
        )
        updateNumericInput(
          session,
          paste0(prefix, "onset_to_isolation_meanlog"),
          value = PROPOSE_DEFAULTS$onset_to_isolation_meanlog
        )
        updateNumericInput(
          session,
          paste0(prefix, "onset_to_isolation_sdlog"),
          value = PROPOSE_DEFAULTS$onset_to_isolation_sdlog
        )
        # basic onset-to-isolation UI: mean derived from the advanced (lnorm)
        # default, variability resets to moderate
        updateNumericInput(
          session,
          paste0(prefix, "basic_onset_to_isolation_mean"),
          value = round(
            convert_params_lnorm(
              meanlog = PROPOSE_DEFAULTS$onset_to_isolation_meanlog,
              sdlog = PROPOSE_DEFAULTS$onset_to_isolation_sdlog
            )$mean,
            1
          )
        )
        updateRadioButtons(
          session,
          paste0(prefix, "basic_onset_to_isolation_variability"),
          selected = "default"
        )
        updateCheckboxInput(
          session,
          paste0(prefix, "quarantine"),
          value = PROPOSE_DEFAULTS$quarantine
        )
      }
      # Digital tracing coverage is derived from the app parameters
      updateNumericInput(session, "app_uptake", value = 50)
      updateNumericInput(session, "app_sensitivity", value = 50)
      # Manual tracing coverage is derived from known contacts, recall and
      # system coverage
      updateNumericInput(session, "contact_known", value = 50)
      updateNumericInput(session, "contact_recall", value = 50)
      updateNumericInput(session, "system_coverage", value = 50)
      # Informal tracing coverage is derived from known and informed contacts
      updateNumericInput(session, "ict_contact_known", value = 50)
      updateNumericInput(session, "contact_informed", value = 50)
      updateNumericInput(
        session, "cap_max_days",
        value = PROPOSE_DEFAULTS$cap_max_days
      )
      updateNumericInput(
        session, "cap_cases",
        value = PROPOSE_DEFAULTS$cap_cases
      )
      updateNumericInput(
        session,
        "replicates",
        value = PROPOSE_DEFAULTS$replicates$tracing_strategies
      )
      updateNumericInput(
        session, "initial_cases",
        value = PROPOSE_DEFAULTS$initial_cases
      )
    })
  })
}
