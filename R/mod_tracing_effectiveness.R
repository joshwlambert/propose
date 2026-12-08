#' Shiny UI for ***Contact Tracing Effectiveness*** page
#'
#' @inheritParams shiny::moduleServer
#'
#' @return Output from [shiny::tagList()].
#' @keywords internal
tracing_effectiveness_ui <- function(id) {
  ns <- NS(id)

  tagList(
    useShinyFeedback(),
    use_waiter(),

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

    page_title("Contact tracing effectiveness for outbreak control"),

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
        # download a report of the last simulation (see R/export.R and
        # www/propose_export.js); disabled until there are results to export
        actionButton(
          ns("export"),
          "Export results",
          icon = icon("download"),
          class = "btn-outline-primary w-100 mb-3",
          disabled = TRUE
        ),
        tags$b("Contact Tracing Sweep"),
        contact_tracing_seq_input(ns = ns, from = 0, to = 100, by = 20),
        replicates_input(ns = ns, page = "tracing_effectiveness", numeric = TRUE),
        numericInput(
          ns("initial_cases"),
          label = tagList(
            "Number of initial cases",
            tooltip(
              bsicons::bs_icon("info-circle"),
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
        tags$b("Intervention Parameters"),
        intervention_input(ns = ns),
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
              nav_panel(
                "Offspring distribution",
                # interactive chart (Observable Plot), drawn in the browser into
                # this div by www/propose_plots.js; its height is reserved
                div(id = ns("offspring_dist_plot"), style = "min-height: 400px;")
              ),
              nav_panel(
                "Incubation period",
                # interactive chart (Observable Plot), drawn in the browser into
                # this div by www/propose_plots.js; its height is reserved
                div(id = ns("incubation_dist_plot"), style = "min-height: 400px;")
              ),
              nav_panel(
                "Onset-to-isolation",
                # interactive chart (Observable Plot), drawn in the browser into
                # this div by www/propose_plots.js; its height is reserved
                div(id = ns("onset_to_isolation_dist_plot"), style = "min-height: 400px;")
              ),
              nav_panel(
                "Presymptomatic transmission",
                # interactive chart (Observable Plot), drawn in the browser into
                # this div by www/propose_plots.js; its height is reserved
                div(id = ns("presymptomatic_dist_plot"), style = "min-height: 400px;")
              )
            )
          )
        ),

        tags$h4("Outbreak control"),
        # interactive chart (Observable Plot), drawn in the browser into this
        # div by www/propose_plots.js; its height is reserved
        div(id = ns("outbreak_control_vs_tracing"), style = "min-height: 400px;"),
        tags$p(
          class = "small text-muted mt-2",
          "Percentage of simulated outbreaks that were brought under control
          (i.e., became extinct before reaching the case or time caps) at each
          level of contact tracing."
        ),
        tags$hr(),
        tags$h4("Effective reproduction number"),
        # interactive chart (Observable Plot), drawn in the browser into this
        # div by www/propose_plots.js; its height is reserved
        div(id = ns("reff_vs_tracing"), style = "min-height: 400px;"),
        tags$p(
          class = "small text-muted mt-2",
          "Median effective reproduction number across simulated outbreaks at
          each level of contact tracing. Shaded bands show the interquartile
          range (darker) and 95% interval (lighter) across replicates. The
          dashed horizontal line at R = 1 marks the threshold below which an
          outbreak is expected to decline."
        ),
        tags$hr(),
        tags$h4("Maximum weekly cases in controlled outbreaks"),
        # interactive chart (Observable Plot), drawn in the browser into this
        # div by www/propose_plots.js; its height is reserved
        div(id = ns("max_weekly_vs_tracing"), style = "min-height: 400px;"),
        tags$p(
          class = "small text-muted mt-2",
          "Distribution of the maximum number of cases observed in any single
          week, across only those simulated outbreaks that were brought under
          control. Box shading is proportional to the percentage of outbreaks
          controlled, also labelled above each box."
        )
      )
    )
  )
}

#' Shiny server for ***Contact Tracing Effectiveness*** page
#'
#' @inheritParams shiny::moduleServer
#'
#' @return Output from [shiny::moduleServer()].
#' @keywords internal
tracing_effectiveness_server <- function(id) {
  moduleServer(id, function(input, output, session) {

    ns <- session$ns

    # User-input checking with feedback ---------------------------------------
    offspring_feedback_server(input)
    symptom_event_prob_feedback_server(input)
    contact_tracing_seq_feedback_server(input)
    test_sensitivity_feedback_server(input)
    npi_activation_day_feedback_server(input)
    sim_feedback_server(input)

    community <- reactive({
      if (isTRUE(input$transmissibility_ui == "basic")) {
        req(!is.na(input$basic_community_r0), input$basic_community_r0 >= 0)
        # guard for startup where input is NULL before the radioButtons registers
        req(input$basic_transmission_variability)
        k <- BASIC_K[[input$basic_transmission_variability]]
        \(n) rnbinom(n = n, mu = input$basic_community_r0, size = k)
      } else if (input$community_offspring_distribution == "nbinom") {
        req(input$community_r0 >= 0)
        \(n) rnbinom(n = n, mu = input$community_r0, size = input$community_disp)
      } else if (input$community_offspring_distribution == "pois") {
        req(input$community_r0 >= 0)
        \(n) rpois(n = n, lambda = input$community_r0)
      } else if (input$community_offspring_distribution == "geom") {
        req(input$community_r0 >= 0)
        \(n) rgeom(n = n, prob = 1 / (1 + input$community_r0))
      }
    })

    isolated <- reactive({
      if (isTRUE(input$transmissibility_ui == "basic")) {
        req(!is.na(input$basic_isolated_r0), input$basic_isolated_r0 >= 0)
        # guard for startup where input is NULL before the radioButtons registers
        req(input$basic_transmission_variability)
        k <- BASIC_K[[input$basic_transmission_variability]]
        \(n) rnbinom(n = n, mu = input$basic_isolated_r0, size = k)
      } else if (input$isolated_offspring_distribution == "nbinom") {
        \(n) rnbinom(n = n, mu = input$isolated_r0, size = input$isolated_disp)
      } else if (input$isolated_offspring_distribution == "pois") {
        \(n) rpois(n = n, lambda = input$isolated_r0)
      } else if (input$isolated_offspring_distribution == "geom") {
        \(n) rgeom(n = n, prob = 1 / (1 + input$isolated_r0))
      }
    })

    incubation_period <- reactive({
      if (isTRUE(input$incubation_ui == "basic")) {
        # guard for startup where input is NULL before the radioButtons registers
        req(input$basic_incubation_variability)
        req(!is.na(input$basic_incubation_mean), input$basic_incubation_mean > 0)
        shape <- BASIC_DELAY_SHAPE[[input$basic_incubation_variability]]
        \(n) rgamma(
          n = n,
          shape = shape,
          scale = input$basic_incubation_mean / shape
        )
      } else if (input$incubation_distribution == "lnorm") {
        \(n) rlnorm(n = n, meanlog = input$incubation_meanlog, sdlog = input$incubation_sdlog)
      } else if (input$incubation_distribution == "gamma") {
        \(n) rgamma(n = n, shape = input$incubation_shape, scale = input$incubation_scale)
      } else if (input$incubation_distribution == "weibull") {
        \(n) rweibull(n = n, shape = input$incubation_shape, scale = input$incubation_scale)
      }
    })

    onset_to_isolation <- reactive({
      if (isTRUE(input$onset_to_isolation_ui == "basic")) {
        # guard for startup where input is NULL before the radioButtons registers
        req(input$basic_onset_to_isolation_variability)
        req(
          !is.na(input$basic_onset_to_isolation_mean),
          input$basic_onset_to_isolation_mean > 0
        )
        shape <- BASIC_DELAY_SHAPE[[input$basic_onset_to_isolation_variability]]
        \(n) rgamma(n = n, shape = shape, scale = input$basic_onset_to_isolation_mean / shape)
      } else if (input$onset_to_isolation_distribution == "lnorm") {
        \(n) rlnorm(n = n, meanlog = input$onset_to_isolation_meanlog, sdlog = input$onset_to_isolation_sdlog)
      } else if (input$onset_to_isolation_distribution == "gamma") {
        \(n) rgamma(n = n, shape = input$onset_to_isolation_shape, scale = input$onset_to_isolation_scale)
      } else if (input$onset_to_isolation_distribution == "weibull") {
        \(n) rweibull(n = n, shape = input$onset_to_isolation_shape, scale = input$onset_to_isolation_scale)
      }
    })

    # asymptomatic offspring, only used when the advanced UI toggle is enabled
    # (named to avoid confusion with input$asymptomatic, the % asymptomatic)
    asymptomatic_offspring <- reactive({
      req(input$asymptomatic_offspring_distribution)
      req(!is.na(input$asymptomatic_r0), input$asymptomatic_r0 >= 0)
      if (input$asymptomatic_offspring_distribution == "nbinom") {
        req(!is.na(input$asymptomatic_disp), input$asymptomatic_disp > 0)
        \(n) rnbinom(n = n, mu = input$asymptomatic_r0, size = input$asymptomatic_disp)
      } else if (input$asymptomatic_offspring_distribution == "pois") {
        \(n) rpois(n = n, lambda = input$asymptomatic_r0)
      } else if (input$asymptomatic_offspring_distribution == "geom") {
        \(n) rgeom(n = n, prob = 1 / (1 + input$asymptomatic_r0))
      }
    })

    offspring <- reactive({
      if (isTRUE(input$transmissibility_ui == "advanced") &&
          isTRUE(input$asymptomatic_transmissibility_different)) {
        offspring_opts(
          community = community(),
          isolated = isolated(),
          asymptomatic = asymptomatic_offspring()
        )
      } else {
        offspring_opts(community = community(), isolated = isolated())
      }
    })

    delays <- reactive({
      delay_opts(
        incubation_period = incubation_period(),
        onset_to_isolation = onset_to_isolation()
      )
    })

    loading <- tagList(
      spin_hexdots(),
      h3("Running contact tracing sweep.", style = "color: #000080; margin-top: 40px;")
    )

    # UI collects percentages; convert the swept values to proportions (0-1)
    # for the model. Held as a reactive because the confirmation modal needs the
    # number of tracing levels to size the job before the sweep is run.
    tracing_seq <- reactive({
      req(!is.na(input$symptomatic_traced_from), !is.na(input$symptomatic_traced_to), !is.na(input$symptomatic_traced_by))
      req(input$symptomatic_traced_from >= 0, input$symptomatic_traced_to <= 100)
      req(input$symptomatic_traced_from <= input$symptomatic_traced_to)
      req(input$symptomatic_traced_by > 0)
      seq(
        from = input$symptomatic_traced_from,
        to = input$symptomatic_traced_to,
        by = input$symptomatic_traced_by
      ) / 100
    })

    simulate <- reactiveVal(0L)
    # the inputs, settings, seed and tracing levels of the last sweep, recorded
    # when it runs (see `sweep_results` below); NULL until the first sweep
    run_info <- reactiveVal(NULL)

    observeEvent(input$simulate, {
      req(!is.na(input$replicates), input$replicates >= 1)
      # the whole sweep is re-run at every tracing level, so this page runs far
      # more simulations than its replicate count alone suggests
      n_sims <- input$replicates * length(tracing_seq())
      seconds <- estimate_runtime(n_sims, probe = function(n) {
        scenario_sim(
          n = n,
          initial_cases = input$initial_cases,
          offspring = offspring(),
          delays = delays(),
          event_probs = event_prob_opts(
            asymptomatic = input$asymptomatic / 100,
            presymptomatic_transmission = input$presymptomatic_transmission / 100,
            # the sweep's total cost is the sum over its levels, so price it at
            # their mean rather than at either end
            symptomatic_traced = npi_activation(
              mean(tracing_seq()), input$npi_activation_day
            )
          ),
          interventions = intervention_opts(
            quarantine = input$quarantine,
            test_sensitivity = npi_activation(
              input$test_sensitivity, input$npi_activation_day
            )
          ),
          sim = sim_opts(cap_max_days = input$cap_max_days, cap_cases = input$cap_cases)
        )
      })
      if (seconds > RUNTIME_WARN_SECONDS) {
        showModal(runtime_modal(ns, n_sims, seconds))
      } else {
        simulate(simulate() + 1L)
      }
    })

    observeEvent(input$ok, {
      simulate(simulate() + 1L)
      removeModal()
    })
    observeEvent(input$cancel, {
      removeModal()
    })

    sweep_results <- eventReactive(simulate(), {
      req(simulate() > 0)
      req(input$replicates >= 1, input$initial_cases >= 1)
      req(input$cap_max_days >= 1, input$cap_cases >= 1)
      req(input$asymptomatic >= 0, input$asymptomatic <= 100)
      req(input$presymptomatic_transmission >= 0, input$presymptomatic_transmission <= 100)
      req(input$test_sensitivity >= 0, input$test_sensitivity <= 1)
      req(!is.na(input$npi_activation_day), input$npi_activation_day >= 0)

      waiter_show(html = loading, color = transparent(0.75))
      on.exit(waiter_hide())

      # the seed entered, or a random one if left blank. Set once for the
      # whole sweep. Recorded for the export
      seed <- set_sim_seed(input$seed)

      # what this sweep ran with, for the Export results report (the inputs
      # may change afterwards)
      run_info(list(
        # the raw input values, for the parameters and to redraw the
        # parameter distribution charts as they were for this sweep
        inputs = reactiveValuesToList(input),
        shared = list(
          replicates = input$replicates,
          initial_cases = input$initial_cases,
          cap_max_days = input$cap_max_days,
          cap_cases = input$cap_cases
        ),
        seed = seed$seed,
        seed_chosen = seed$chosen,
        # the percentages of contacts traced that were simulated
        tracing_pct = tracing_seq() * 100
      ))

      per_scenario <- lapply(tracing_seq(), function(p) {
        sim <- scenario_sim(
          n = input$replicates,
          initial_cases = input$initial_cases,
          offspring = offspring(),
          delays = delays(),
          event_probs = event_prob_opts(
            # UI collects percentages; the model expects proportions (0-1)
            asymptomatic = input$asymptomatic / 100,
            presymptomatic_transmission = input$presymptomatic_transmission / 100,
            # gate the swept value so NPIs only activate from `npi_activation_day`
            symptomatic_traced = npi_activation(p, input$npi_activation_day)
          ),
          interventions = intervention_opts(
            quarantine = input$quarantine,
            test_sensitivity = npi_activation(
              input$test_sensitivity, input$npi_activation_day
            )
          ),
          sim = sim_opts(cap_max_days = input$cap_max_days, cap_cases = input$cap_cases)
        )
        # `effective_r0` is constant across weeks within each replicate;
        # take it once per `sim` then compute quantile summaries.
        eff <- sim[, effective_r0[1], by = sim]$V1
        # max weekly cases across extinct (= controlled) replicates only
        extinct_sims <- detect_extinct(sim)[extinct == 1L, sim]
        max_weekly <- if (length(extinct_sims) > 0L) {
          sim[sim %in% extinct_sims, max(weekly_cases), by = sim]$V1
        } else {
          numeric(0)
        }
        # same Clopper-Pearson CI as the value box in Explore and Compare
        control <- control_stats(sim)
        list(
          pcontrol = control$p,
          lwr_control = control$lower,
          upr_control = control$upper,
          median_reff = median(eff, na.rm = TRUE),
          lwr_reff = stats::quantile(eff, 0.025, na.rm = TRUE),
          iqr_lwr_reff = stats::quantile(eff, 0.25, na.rm = TRUE),
          iqr_upr_reff = stats::quantile(eff, 0.75, na.rm = TRUE),
          upr_reff = stats::quantile(eff, 0.975, na.rm = TRUE),
          max_weekly_cases = max_weekly
        )
      })

      df <- data.frame(
        # plot tracing_pct and control_pct as %
        tracing_pct = tracing_seq() * 100,
        control_pct = vapply(per_scenario, `[[`, numeric(1), "pcontrol") * 100,
        lwr_control_pct = vapply(per_scenario, `[[`, numeric(1), "lwr_control") * 100,
        upr_control_pct = vapply(per_scenario, `[[`, numeric(1), "upr_control") * 100,
        median_reff = vapply(per_scenario, `[[`, numeric(1), "median_reff"),
        lwr_reff = vapply(per_scenario, `[[`, numeric(1), "lwr_reff"),
        iqr_lwr_reff = vapply(per_scenario, `[[`, numeric(1), "iqr_lwr_reff"),
        iqr_upr_reff = vapply(per_scenario, `[[`, numeric(1), "iqr_upr_reff"),
        upr_reff = vapply(per_scenario, `[[`, numeric(1), "upr_reff")
      )
      df$max_weekly_cases <- I(lapply(per_scenario, `[[`, "max_weekly_cases"))
      df
    })

    # % of outbreaks controlled at each tracing level, with its 95% CI as a
    # band, drawn in the browser by the 'plotLineBands' handler in
    # www/propose_plots.js. Before the first simulation it sends an empty
    # chart with a prompt instead.
    observe({
      chart <- list(
        id = session$ns("outbreak_control_vs_tracing"),
        xlab = "Contacts traced (%)",
        ylab = "Simulated outbreaks controlled (%)",
        xDomain = c(0, 100),
        yDomain = c(0, 100),
        colour = "#4682B4"
      )
      if (simulate() == 0) {
        chart$empty <- TRUE
        chart$emptyText <- "Click 'Simulate outbreak(s)' to see results"
        session$sendCustomMessage("plotLineBands", chart)
        return()
      }
      df <- sweep_results()
      chart$empty <- FALSE
      # only the columns the chart uses, as x (the line's x), y (the line's
      # y), lwr and upr (the band). max_weekly_cases is a list column, one
      # vector per tracing level, which doesn't send as a table column
      chart$data <- data.frame(
        x = df$tracing_pct,
        y = df$control_pct,
        lwr = df$lwr_control_pct,
        upr = df$upr_control_pct
      )
      # one band; list() inside list() arrives in the browser as an array
      chart$bands <- list(
        list(lower = "lwr", upper = "upr", label = "95%", opacity = 0.15)
      )
      session$sendCustomMessage("plotLineBands", chart)
    })

    # median effective R at each tracing level, with its 95% interval and
    # interquartile range as bands and a dashed line at R = 1, drawn in the
    # browser by the 'plotLineBands' handler in www/propose_plots.js. Before
    # the first simulation it sends an empty chart with a prompt instead.
    observe({
      chart <- list(
        id = session$ns("reff_vs_tracing"),
        xlab = "Contacts traced (%)",
        ylab = "Median effective reproduction number",
        xDomain = c(0, 100),
        yDomain = c(0, 1.5),
        colour = "#4682B4",
        # R values are small, so show 2 decimal places in the tooltip
        yFormat = ".2f"
      )
      if (simulate() == 0) {
        chart$empty <- TRUE
        chart$emptyText <- "Click 'Simulate outbreak(s)' to see results"
        session$sendCustomMessage("plotLineBands", chart)
        return()
      }
      df <- sweep_results()
      chart$empty <- FALSE
      # the y axis runs to at least 1.5, so the R = 1 line is always shown
      chart$yDomain <- c(0, max(df$upr_reff, 1.5, na.rm = TRUE))
      chart$data <- data.frame(
        x = df$tracing_pct,
        y = df$median_reff,
        lwr = df$lwr_reff,
        upr = df$upr_reff,
        iqr_lwr = df$iqr_lwr_reff,
        iqr_upr = df$iqr_upr_reff
      )
      # two bands, widest first so the darker interquartile range is drawn
      # on top of the lighter 95% interval
      chart$bands <- list(
        list(lower = "lwr", upper = "upr", label = "95%", opacity = 0.15),
        list(lower = "iqr_lwr", upper = "iqr_upr", label = "IQR", opacity = 0.35)
      )
      chart$hline <- 1
      session$sendCustomMessage("plotLineBands", chart)
    })

    # box plots of the maximum weekly cases in controlled outbreaks at each
    # tracing level, shaded and labelled by the % of outbreaks controlled,
    # drawn in the browser by the 'plotBoxes' handler in
    # www/propose_plots.js. Before the first simulation it sends an empty
    # chart with a prompt instead.
    observe({
      chart <- list(
        id = session$ns("max_weekly_vs_tracing"),
        xlab = "Contacts traced (%)",
        ylab = "Maximum weekly cases in controlled outbreaks"
      )
      if (simulate() == 0) {
        # the tracing levels set by the inputs, one slot each (this axis
        # updates as the inputs change, until the first simulation)
        chart$xDomain <- I(tracing_seq() * 100)
        chart$empty <- TRUE
        chart$emptyText <- "Click 'Simulate outbreak(s)' to see results"
        chart$yMax <- 1
        session$sendCustomMessage("plotBoxes", chart)
        return()
      }
      df <- sweep_results()
      # each box's statistics, as R's boxplot() calculates them: the lower
      # whisker, lower quartile, median, upper quartile and upper whisker
      # (outliers beyond the whiskers aren't drawn).
      # NA where no outbreak was controlled at that tracing level
      stats <- t(vapply(df$max_weekly_cases, function(v) {
        if (length(v) == 0) rep(NA_real_, 5) else grDevices::boxplot.stats(v)$stats
      }, numeric(5)))
      chart$empty <- FALSE
      # the tracing levels that were simulated, one box each. Taken from the
      # results rather than the inputs, so changing the inputs after a run
      # doesn't move the axis away from the boxes
      chart$xDomain <- I(df$tracing_pct)
      chart$data <- data.frame(
        x = df$tracing_pct,
        lower = stats[, 1],
        q1 = stats[, 2],
        median = stats[, 3],
        q3 = stats[, 4],
        upper = stats[, 5],
        # the number of controlled outbreaks each box summarises
        n = lengths(df$max_weekly_cases),
        control_pct = df$control_pct
      )
      # the y axis runs to the highest upper whisker (at least 1)
      chart$yMax <- max(c(stats[, 5], 1), na.rm = TRUE)
      session$sendCustomMessage("plotBoxes", chart)
    })

    # Export results ----------------------------------------------------------
    # the button is enabled once there are results to export
    observeEvent(sweep_results(), {
      updateActionButton(session, "export", disabled = FALSE)
    })
    # send the report's content to the browser, where the 'exportReport'
    # handler in www/propose_export.js adds the charts and downloads it
    observeEvent(input$export, {
      run <- run_info()
      req(run)
      # the results charts, as on the page: each with its heading as the
      # title and the text below it as the caption, drawn in the browser from
      # the data the page's chart already has
      charts <- list(
        list(
          type = "lineBands",
          id = session$ns("outbreak_control_vs_tracing"),
          title = "Outbreak control",
          caption = paste(
            "Percentage of simulated outbreaks that were brought under",
            "control (i.e., became extinct before reaching the case or time",
            "caps) at each level of contact tracing."
          )
        ),
        list(
          type = "lineBands",
          id = session$ns("reff_vs_tracing"),
          title = "Effective reproduction number",
          caption = paste(
            "Median effective reproduction number across simulated outbreaks",
            "at each level of contact tracing. Shaded bands show the",
            "interquartile range (darker) and 95% interval (lighter) across",
            "replicates. The dashed horizontal line at R = 1 marks the",
            "threshold below which an outbreak is expected to decline."
          )
        ),
        list(
          type = "boxes",
          id = session$ns("max_weekly_vs_tracing"),
          title = "Maximum weekly cases in controlled outbreaks",
          caption = paste(
            "Distribution of the maximum number of cases observed in any",
            "single week, across only those simulated outbreaks that were",
            "brought under control. Box shading is proportional to the",
            "percentage of outbreaks controlled, also labelled above each box."
          )
        )
      )
      # the parameters the sweep ran with (the contacts traced, which the
      # sweep varies, is NA), and the parameter distribution charts drawn
      # from them, as in the page's accordion (the page's charts follow the
      # current inputs)
      params <- canonical_params(run$inputs)
      distributions <- export_distribution_charts(run$inputs, params)
      # the parameters table, with the contacts traced described by the
      # levels the sweep ran (e.g. "Varied from 0% to 100% in steps of 20%"),
      # and the simulation settings table, as on Explore
      pathogen <- export_pathogen(run$inputs$pathogen_defaults)
      params_table <- export_params_table(
        params, pathogen,
        sweep = list(symptomatic_traced = run$tracing_pct)
      )
      settings <- export_settings_table(run$shared, run$seed, run$seed_chosen)
      # the Methods text: first, the analysis this page reproduces (Hellewell
      # et al. 2020, reference [3]), then the model, describing the sweep in
      # place of a single level of contact tracing
      methods <- c(
        paste(
          "This report presents an analysis like that of Hellewell et al.",
          "(2020) [3], who in February 2020 evaluated the feasibility of",
          "controlling the transmission of COVID-19, then a novel respiratory",
          "pathogen, by isolating cases and tracing their contacts, at a time",
          "when very limited data were available. Outbreaks are simulated at",
          "a range of levels of contact tracing, to show how much contact",
          "tracing is needed to bring them under control."
        ),
        export_methods(
          params, run$shared, pathogen,
          sweep = list(symptomatic_traced = run$tracing_pct)
        )
      )
      # the references: propose [1], ringbp [2], Hellewell et al. [3]
      bib <- bibtex::read.bib(file.path("www", "references.bib"))
      references <- c(
        export_references(),
        format(bib["Hellewell2020"], style = "html")
      )

      # the report's content, in the order it appears in the report; there is
      # no results table, as the page has no value box
      session$sendCustomMessage("exportReport", list(
        # the browser adds the local date, time and ".html" to the file name
        filename_prefix = "propose-tracing-effectiveness",
        analysis = "Contact tracing effectiveness",
        # the definitions of outbreak control and its confidence interval,
        # above the charts
        results_notes = export_control_notes(
          controlled = NULL, shared = run$shared
        ),
        charts = charts,
        methods = I(methods),
        distributions = distributions,
        params = params_table,
        settings = settings,
        metadata = export_metadata(),
        packages = export_packages_table(),
        references = I(references)
      ))
    })

    # Parameter distribution plots ------------------------------------------
    offspring_dist_plot(input, session, "offspring_dist_plot")
    incubation_dist_plot(input, session, "incubation_dist_plot")
    onset_to_isolation_dist_plot(input, session, "onset_to_isolation_dist_plot")
    presymptomatic_dist_plot(input, session, "presymptomatic_dist_plot")
  })
}
