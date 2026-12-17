#' Shiny UI for ***Outbreak Size & Length*** page
#'
#' @inheritParams shiny::moduleServer
#'
#' @return Output from [shiny::tagList()].
#' @keywords internal
#' @importFrom shiny actionButton div HTML icon mainPanel NS sidebarLayout
#' @importFrom shiny sidebarPanel tagList tags uiOutput
#' @importFrom shinyFeedback useShinyFeedback
#' @importFrom bslib accordion accordion_panel card card_header nav_panel
#' @importFrom bslib navset_card_underline
#' @importFrom bsicons bs_icon
#' @importFrom waiter use_waiter
outbreak_size_ui <- function(id) {
  ns <- NS(id)

  tagList(
    useShinyFeedback(),
    use_waiter(),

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

    page_title("Outbreak Size & Length"),

    sidebarLayout(
      sidebarPanel(
        div(
          class = "d-flex gap-2 mb-3",
          actionButton(
            ns("simulate"),
            "Simulate outbreaks",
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
        replicates_input(
          ns = ns,
          page = "outbreak_size",
          numeric = TRUE,
          tip = "This controls the number of independent outbreaks to simulate.
              More replicates produce smoother outbreak size and length
              distributions but take longer to run."
        ),
        initial_cases_input(ns = ns, value = 1),
        tags$b("Pathogen Parameters"),
        patho_param_input(ns = ns),
        r0_seq_input(ns = ns, from = 0.1, to = 1.1, by = 0.1),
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
                "Incubation period",
                # interactive chart (Observable Plot), drawn in the browser into
                # this div by www/propose_plots.js; its height is reserved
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
                "Onset-to-isolation",
                # interactive chart (Observable Plot), drawn in the browser into
                # this div by www/propose_plots.js; its height is reserved
                div(
                  id = ns("onset_to_isolation_dist_plot"),
                  style = "min-height: 400px;"
                )
              ),
              nav_panel(
                "Presymptomatic transmission",
                # interactive chart (Observable Plot), drawn in the browser into
                # this div by www/propose_plots.js; its height is reserved
                div(
                  id = ns("presymptomatic_dist_plot"),
                  style = "min-height: 400px;"
                )
              )
            )
          )
        ),

        card(
          card_header("Outbreak size by R0"),
          # interactive chart (Observable Plot), drawn in the browser into
          # this div by www/propose_plots.js; its height is reserved
          div(id = ns("size_dist"), style = "min-height: 400px;"),
          tags$p(
            class = "small text-muted mt-2",
            "Outbreak size is the total number of cases across all generations
              of transmission. For each community R0 the simulated outbreaks are
              binned into size categories and shown as the proportion of
              outbreaks in each category (stacked to 1). Outbreaks that reach
              the case or time caps are truncated at the cap. The effective
              reproduction number realised in each outbreak may be lower than
              the basic community R0 shown on the x-axis when interventions
              (e.g. contact tracing, isolation or quarantine) are active."
          )
        ),

        card(
          card_header("Outbreak length by R0"),
          navset_card_underline(
            nav_panel(
              "Generations",
              # interactive chart (Observable Plot), drawn in the browser into
              # this div by www/propose_plots.js; its height is reserved
              div(id = ns("length_generations"), style = "min-height: 400px;")
            ),
            nav_panel(
              "Time (weeks)",
              # interactive chart (Observable Plot), drawn in the browser into
              # this div by www/propose_plots.js; its height is reserved
              div(id = ns("length_time"), style = "min-height: 400px;")
            )
          ),
          tags$p(
            class = "small text-muted mt-2",
            "For each community R0 the simulated outbreaks are binned by length
              and shown as the proportion of outbreaks in each category (stacked
              to 1). Use the tabs to switch between the number of
              branching-process generations until the outbreak ends and the
              outbreak duration in weeks. The effective reproduction number
              realised in each outbreak may be lower than the basic community R0
              shown on the x-axis when interventions (e.g. contact tracing,
              isolation or quarantine) are active."
          )
        )
      )
    )
  )
}

#' Shiny server for ***Outbreak Size & Length*** page
#'
#' @inheritParams shiny::moduleServer
#'
#' @return Output from [shiny::moduleServer()].
#' @autoglobal
#' @keywords internal
#' @importFrom shiny eventReactive h3 moduleServer observe observeEvent reactive
#' @importFrom shiny reactiveVal removeModal renderUI req showModal tagList
#' @importFrom shiny updateCheckboxInput updateNumericInput updateRadioButtons
#' @importFrom shiny updateSelectInput updateSliderInput
#' @importFrom bslib nav_hide nav_show update_switch
#' @importFrom ringbp delay_opts event_prob_opts intervention_opts
#' @importFrom ringbp offspring_opts scenario_sim sim_opts
#' @importFrom waiter spin_hexdots transparent waiter_hide waiter_show
#' @importFrom grDevices colorRampPalette
#' @importFrom stats rgeom rnbinom rpois runif
outbreak_size_server <- function(id) {
  moduleServer(id, function(input, output, session) {

    ns <- session$ns

    observeEvent(input$pathogen_defaults, {
      defaults <- PROPOSE_DEFAULTS[[input$pathogen_defaults]]
      reset_pathogen_params(session = session, defaults = defaults)
    })

    # the source of the incubation period (or that it is a placeholder or
    # user-defined), in the sidebar and in the incubation period plot's caption
    output$incubation_source <- renderUI(incubation_source_ui(input))
    output$incubation_caption_source <-
      renderUI(incubation_caption_source_ui(input))
    # the source of the dispersion (R0 is swept, so it is not the pathogen's)
    output$offspring_source <- renderUI(offspring_source_ui(input, r0 = FALSE))

    # User-input checking with feedback ---------------------------------------
    offspring_feedback_server(input)
    r0_seq_feedback_server(input)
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

    # sequence of community R0 values to sweep over.
    r0_seq <- reactive({
      req(
        !is.na(input$community_r0_from),
        !is.na(input$community_r0_to),
        !is.na(input$community_r0_by)
      )
      req(
        input$community_r0_from >= 0,
        input$community_r0_by > 0,
        input$community_r0_from <= input$community_r0_to
      )
      seq(
        from = input$community_r0_from,
        to = input$community_r0_to,
        by = input$community_r0_by
      )
    })

    # build ringbp::offspring_opts() for a single community R0, holding the
    # offspring distribution, dispersions and isolated R0 fixed across the sweep
    offspring <- function(r0,
                          distribution,
                          community_k,
                          isolated_r0,
                          isolated_k) {
      community <- switch(
        distribution,
        nbinom = \(n) rnbinom(n = n, mu = r0, size = community_k),
        pois = \(n) rpois(n = n, lambda = r0),
        geom = \(n) rgeom(n = n, prob = 1 / (1 + r0))
      )
      isolated <- switch(
        distribution,
        nbinom = \(n) rnbinom(n = n, mu = isolated_r0, size = isolated_k),
        pois = \(n) rpois(n = n, lambda = isolated_r0),
        geom = \(n) rgeom(n = n, prob = 1 / (1 + isolated_r0))
      )
      offspring_opts(community = community, isolated = isolated)
    }

    # the incubation period in either mode, Basic or Advanced (see
    # delay_fields())
    incubation_period <- reactive(delay_input_sampler(input, "incubation"))

    onset_to_isolation <- reactive({
      # isolation switch off: disable isolation entirely, no cases are
      # isolated regardless of the (hidden) contact tracing / quarantine inputs
      if (isFALSE(input$isolation_on)) {
        return(function(n) rep(NO_ISOLATION_DELAY, n))
      }
      # otherwise the delay in either mode, Basic or Advanced (see
      # delay_fields())
      delay_input_sampler(input, "onset_to_isolation")
    })

    delays <- reactive({
      delay_opts(
        incubation_period = incubation_period(),
        onset_to_isolation = onset_to_isolation()
      )
    })

    simulate <- reactiveVal(0L)

    observeEvent(input$simulate, {
      req(!is.na(input$replicates), input$replicates >= 1)
      # one simulation run per replicate per swept R0 value
      n_sims <- input$replicates * length(r0_seq())
      seconds <- estimate_runtime(n_sims, probe = function(n) {
        scenario_sim(
          n = n,
          initial_cases = input$initial_cases,
          # cost rises steadily with R0 across this sweep, so price it at the
          # mean of the swept values rather than at either end
          offspring = offspring(
            mean(r0_seq()),
            input$community_offspring_distribution,
            input$community_disp,
            input$isolated_r0,
            input$isolated_disp
          ),
          delays = delays(),
          event_probs = event_prob_opts(
            asymptomatic = input$asymptomatic / 100,
            presymptomatic_transmission =
              input$presymptomatic_transmission / 100,
            symptomatic_traced = npi_activation(
              input$symptomatic_traced / 100, input$npi_activation_day
            )
          ),
          interventions = intervention_opts(
            quarantine = input$quarantine,
            test_sensitivity = npi_activation(
              input$test_sensitivity, input$npi_activation_day
            )
          ),
          sim = sim_opts(
            cap_max_days = input$cap_max_days,
            cap_cases = input$cap_cases
          )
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

    loading <- tagList(
      spin_hexdots(),
      h3("Simulating Outbreaks.", style = "color: #000080; margin-top: 40px;")
    )

    # sweep over R0: reduced to one summary row per replicate.
    # `cases_per_gen` is a list-column repeated across the
    # weekly rows of each replicate, so its first element holds the full
    # per-generation case counts. `scenario_sim()` pads every replicate to a
    # common week range with trailing zero-case weeks, so outbreak duration is
    # the last week with new cases (not `max(week)`).
    sweep <- eventReactive(simulate(), {
      req(simulate() > 0)
      waiter_show(
        html = loading,
        color = transparent(0.75)
      )
      on.exit(waiter_hide())
      req(input$replicates >= 1)
      req(input$initial_cases >= 1)
      req(input$asymptomatic >= 0 && input$asymptomatic <= 100)
      req(
        input$presymptomatic_transmission >= 0 &&
          input$presymptomatic_transmission <= 100
      )
      req(input$symptomatic_traced >= 0 && input$symptomatic_traced <= 100)
      req(input$test_sensitivity >= 0 && input$test_sensitivity <= 1)
      req(!is.na(input$npi_activation_day), input$npi_activation_day >= 0)
      req(input$cap_max_days >= 1)
      req(input$cap_cases >= 1)

      # default to random seed if not specified by user
      if (is.na(input$seed)) {
        set.seed(runif(n = 1, min = 1, max = 1e5))
      } else {
        set.seed(input$seed)
      }

      r0s <- r0_seq()
      distribution <- input$community_offspring_distribution
      community_k <- input$community_disp
      isolated_r0 <- input$isolated_r0
      isolated_k <- input$isolated_disp
      delays_opt <- delays()
      event_probs <- event_prob_opts(
        # UI collects percentages; the model expects proportions (0-1)
        asymptomatic = input$asymptomatic / 100,
        presymptomatic_transmission = input$presymptomatic_transmission / 100,
        # UI collects a percentage; the model expects a proportion (0-1).
        # Gate the value so NPIs only activate from `npi_activation_day`.
        symptomatic_traced = npi_activation(
          input$symptomatic_traced / 100, input$npi_activation_day
        )
      )
      interventions <- intervention_opts(
        quarantine = input$quarantine,
        test_sensitivity = npi_activation(
          input$test_sensitivity, input$npi_activation_day
        )
      )
      sim <- sim_opts(
        cap_max_days = input$cap_max_days,
        cap_cases = input$cap_cases
      )

      per_r0 <- lapply(r0s, function(r0) {
        out <- scenario_sim(
          n = input$replicates,
          initial_cases = input$initial_cases,
          offspring = offspring(
            r0,
            distribution,
            community_k,
            isolated_r0,
            isolated_k
          ),
          delays = delays_opt,
          event_probs = event_probs,
          interventions = interventions,
          sim = sim
        )
        summ <- out[, list(
          size = max(cumulative),
          generations = length(cases_per_gen[[1L]]),
          weeks = max(week[weekly_cases > 0L])
        ), by = sim]
        summ$r0 <- r0
        summ
      })
      do.call(rbind, per_r0)
    })

    # stacked bars of a binned outbreak metric (the `column` of the sweep
    # results, e.g. size), one stacked column per R0, showing the proportion of
    # outbreaks in each category. Drawn in the browser by the
    # 'plotStackedBars' handler in www/propose_plots.js. Before the first
    # simulation it sends an empty chart with a prompt instead. `chart` is one
    # element of `output_size_and_length` below. (A function, rather than code
    # inside the for loop, so each observer keeps its own `chart`.)
    send_stacked_bars <- function(chart) {
      # R evaluates arguments lazily: without force(), `chart` would only be
      # read when the observer first runs, after the for loop has finished,
      # so every observer would get the loop's last chart
      force(chart)
      observe({
        msg <- list(
          id = session$ns(chart$box),
          xlab = "Community R\u2080",
          ylab = "Proportion of outbreaks",
          # the categories, bottom to top, and their colours (hex codes), from
          # light (smallest) to dark (largest)
          categories = I(chart$labels),
          colours =
            I(colorRampPalette(chart$palette)(length(chart$labels))),
          legendTitle = chart$legend_title
        )
        if (simulate() == 0) {
          # the R0 values set by the inputs, one column each (this axis
          # updates as the inputs change, until the first simulation)
          msg$xDomain <- I(r0_seq())
          msg$empty <- TRUE
          msg$emptyText <- "Click 'Simulate outbreak(s)' to see results"
          session$sendCustomMessage("plotStackedBars", msg)
          return()
        }
        df <- sweep()
        r0 <- factor(df$r0, levels = sort(unique(df$r0)))
        category <- cut(
          df[[chart$column]],
          breaks = chart$breaks, labels = chart$labels, right = TRUE
        )
        # the number of outbreaks in each category at each R0, and the
        # proportion of that R0's outbreaks, one row per R0 and category
        counts <- table(category = category, r0 = r0)
        data <- as.data.frame(
          counts,
          responseName = "n",
          stringsAsFactors = FALSE
        )
        data$prop <- as.vector(prop.table(counts, margin = 2L))
        data$x <- as.numeric(data$r0)
        msg$empty <- FALSE
        # the R0 values that were simulated, taken from the results rather
        # than the inputs, so changing the inputs after a run doesn't move the
        # axis away from the bars
        msg$xDomain <- I(as.numeric(levels(r0)))
        msg$data <- data[c("x", "category", "n", "prop")]
        session$sendCustomMessage("plotStackedBars", msg)
      })
    }

    output_size_and_length <- list(
      list(
        box = "size_dist", column = "size",
        breaks = c(-Inf, 5, 10, 50, 100, Inf),
        labels = c("1-5", "6-10", "11-50", "51-100", ">100"),
        legend_title = "Outbreak size",
        palette = c("#deebf7", "#08306b")
      ),
      list(
        box = "length_generations", column = "generations",
        breaks = c(-Inf, 1, 2, 5, 10, Inf),
        labels = c("1", "2", "3-5", "6-10", ">10"),
        legend_title = "Generations",
        palette = c("#e5f5e0", "#00441b")
      ),
      list(
        box = "length_time", column = "weeks",
        breaks = c(-Inf, 0, 1, 2, 4, Inf),
        labels = c("0", "1", "2", "3-4", ">4"),
        legend_title = "Duration (weeks)",
        palette = c("#e5f5e0", "#00441b")
      )
    )
    for (chart in output_size_and_length) {
      send_stacked_bars(chart)
    }

    # Parameter distribution plots ------------------------------------------
    incubation_dist_plot(input, session, "incubation_dist_plot")
    onset_to_isolation_dist_plot(input, session, "onset_to_isolation_dist_plot")
    presymptomatic_dist_plot(input, session, "presymptomatic_dist_plot")

    observeEvent(input$reset, {
      # set pathogen_defaults back to default
      updateSelectInput(session, "pathogen_defaults", selected = "disease_x")

      defaults <- PROPOSE_DEFAULTS[[input$pathogen_defaults]]
      reset_pathogen_params(session = session, defaults = defaults)

      # reset the R0 sweep inputs (not covered by reset_pathogen_params)
      updateNumericInput(session, "community_r0_from", value = 0.1)
      updateNumericInput(session, "community_r0_to", value = 1.1)
      updateNumericInput(session, "community_r0_by", value = 0.1)

      # reset non-pathogen parameters
      updateSelectInput(
        session,
        "onset_to_isolation_distribution",
        selected = PROPOSE_DEFAULTS$onset_to_isolation_distribution
      )
      updateNumericInput(
        session,
        "onset_to_isolation_meanlog",
        value = PROPOSE_DEFAULTS$onset_to_isolation_meanlog
      )
      updateNumericInput(
        session,
        "onset_to_isolation_sdlog",
        value = PROPOSE_DEFAULTS$onset_to_isolation_sdlog
      )
      # basic onset-to-isolation UI: mean derived from the advanced (lnorm)
      # default, variability resets to moderate
      updateNumericInput(
        session,
        "basic_onset_to_isolation_mean",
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
        "basic_onset_to_isolation_variability",
        selected = "default"
      )
      updateNumericInput(
        session,
        "symptomatic_traced",
        value = PROPOSE_DEFAULTS$symptomatic_traced
      )
      update_switch(
        "isolation_on",
        value = PROPOSE_DEFAULTS$isolation_on,
        session = session
      )
      updateCheckboxInput(
        session,
        "quarantine",
        value = PROPOSE_DEFAULTS$quarantine
      )
      updateNumericInput(
        session,
        "test_sensitivity",
        value = PROPOSE_DEFAULTS$test_sensitivity
      )
      updateNumericInput(
        session,
        "npi_activation_day",
        value = PROPOSE_DEFAULTS$npi_activation_day
      )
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
      updateNumericInput(
        session,
        "replicates",
        value = PROPOSE_DEFAULTS$replicates$outbreak_size
      )
      updateSliderInput(session, "initial_cases", value = 1)
    })
  })
}
