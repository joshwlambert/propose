#' Shiny UI for ***Compare*** page
#'
#' @description
#' The sidebar is deliberately the ***Explore*** page's sidebar, built from the
#' same input functions in the same order, so the two pages read the same way.
#' It is split into two parts:
#'
#' * a **shared settings** card holding the simulation settings that are held
#'   constant across scenarios ([replicates_input()], [initial_cases_input()]
#'   and [sim_input()]), and
#' * everything below it, which describes the **scenario currently being
#'   built** and is snapshotted by the "Add scenario" button.
#'
#' Scenarios are added one at a time and simulated together by a single "Run
#' comparison". Because nothing is simulated until then, every scenario in a
#' comparison is necessarily run under the same shared settings, which is what
#' makes the probabilities of outbreak control comparable between them.
#'
#' @inheritParams shiny::moduleServer
#'
#' @return Output from [shiny::tagList()].
#' @keywords internal
#' @importFrom shiny actionButton div HTML icon mainPanel NS radioButtons
#' @importFrom shiny sidebarLayout sidebarPanel tagList tags uiOutput
#' @importFrom shinyFeedback useShinyFeedback
#' @importFrom bslib accordion accordion_panel card card_header nav_panel
#' @importFrom bslib navset_card_underline tooltip
#' @importFrom bsicons bs_icon
compare_ui <- function(id) {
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

      /* colour key linking a scenario to its series in every plot */
      .scenario-swatch {
        display: inline-block;
        width: 0.85rem;
        height: 0.85rem;
        border-radius: 50%;
        margin-right: 0.5rem;
        vertical-align: baseline;
      }

      /* the scenario's colour identifies the box without tinting the value */
      .scenario-box {
        border-left-width: 6px !important;
        border-radius: var(--bs-border-radius);
      }

      /* highlight the cells of the parameter table that actually differ */
      .compare-table td.differs {
        font-weight: 600;
      }
      .compare-table th, .compare-table td {
        padding: 0.4rem 0.6rem;
      }
    "))
    ),
    page_title("Compare Outbreak Scenarios"),
    sidebarLayout(
      sidebarPanel(
        card(
          card_header(
            "Shared across all scenarios",
            tooltip(
              bs_icon("info-circle"),
              "These settings are applied to every scenario in the comparison.
              They are held constant so that the scenarios differ only in the
              parameters you change: the maximum number of cases in particular
              defines when an outbreak counts as controlled, so probabilities of
              outbreak control are only comparable between scenarios that share
              it. The seed is drawn once per comparison and reused for every
              scenario, which makes a comparison reproducible: the same settings
              give the same answer every time."
            )
          ),
          # numeric rather than a slider, and defaulting higher than the
          # Explore page: a comparison is only as good as its confidence
          # intervals, and separating scenarios needs more replicates than
          # looking at one
          replicates_input(ns = ns, page = "compare", numeric = TRUE),
          initial_cases_input(ns = ns),
          sim_input(ns = ns)
        ),
        div(
          class = "d-flex gap-2 mb-2",
          actionButton(
            ns("add_scenario"),
            "Add scenario",
            class = "btn-primary flex-fill text-wrap px-2",
            icon = icon("plus"),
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
        div(
          class = "d-flex gap-2 mb-3",
          actionButton(
            ns("run_comparison"),
            "Run comparison",
            class = "btn-primary flex-fill text-wrap px-2",
            style = "min-width: 0;"
          ),
          actionButton(
            ns("clear_all"),
            "Clear all",
            class = "btn-outline-secondary flex-fill text-wrap px-2",
            icon = icon("trash-can"),
            style = "min-width: 0;"
          )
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
        )
      ),
      mainPanel(
        accordion(
          open = FALSE,
          accordion_panel(
            title = "Show simulation parameter distributions",
            icon = bs_icon("bar-chart-line"),
            tags$p(
              class = "small text-muted",
              "These show the parameters currently set in the sidebar, which are
              the parameters of the scenario you are about to add."
            ),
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

        # full-width banner to notify the simulation controls have changed
        uiOutput(ns("stale_banner")),
        card(
          card_header(
            class = "d-flex justify-content-between align-items-center",
            "Scenarios in this comparison",
            uiOutput(ns("scenarios_badge"), inline = TRUE)
          ),
          uiOutput(ns("scenario_list"))
        ),
        card(
          card_header(
            class = "d-flex justify-content-between align-items-center",
            "What differs between the scenarios",
            uiOutput(ns("diff_badge"), inline = TRUE)
          ),
          uiOutput(ns("diff_table"))
        ),
        card(
          card_header(
            class = "d-flex justify-content-between align-items-center",
            "Probability of outbreak control",
            uiOutput(ns("results_badge"), inline = TRUE)
          ),
          uiOutput(ns("control_boxes")),
          # interactive chart (Observable Plot), drawn in the browser into this
          # div by www/js/propose_plots.js; its height is reserved
          div(id = ns("control_plot"), style = "min-height: 400px;"),
          tags$p(
            class = "small text-muted mt-2",
            "The proportion of simulated outbreaks that were controlled under
            each scenario, with a 95% confidence interval. Intervals that
            overlap indicate the scenarios cannot be clearly separated at this
            number of replicates; increasing the replicates in the shared
            settings narrows them."
          )
        ),
        card(
          card_header(
            class = "d-flex justify-content-between align-items-center",
            "Outbreak Projections",
            div(
              class = "d-flex align-items-center gap-3",
              uiOutput(ns("projections_badge"), inline = TRUE),
              div(
                class = "custom-pill-toggle",
                radioButtons(
                  inputId = ns("plot_style"),
                  label = NULL,
                  choices = c(
                    "Mean & CI" = "summary",
                    "Trajectories" = "indiv"
                  ),
                  inline = TRUE
                )
              )
            )
          ),
          navset_card_underline(
            nav_panel(
              "Cumulative cases",
              # interactive chart (Observable Plot), drawn in the browser into
              # this div by www/js/propose_plots.js; its height is reserved
              div(id = ns("cumulative_cases"), style = "min-height: 400px;"),
              tags$p(
                class = "small text-muted mt-2",
                "The cumulative number of cases (by date of symptom onset) over
                the course of each outbreak, with one colour per scenario. The
                Mean & CI view shows the mean across replicates with a 95%
                interval; the Trajectories view shows every simulated outbreak
                individually. Dashed lines mark the maximum case and time caps
                at which the simulation stops."
              )
            ),
            nav_panel(
              "Weekly cases",
              # interactive chart (Observable Plot), drawn in the browser into
              # this div by www/js/propose_plots.js; its height is reserved
              div(id = ns("weekly_cases"), style = "min-height: 400px;"),
              tags$p(
                class = "small text-muted mt-2",
                "The number of new cases each week, counted by date of symptom
                onset, with one colour per scenario."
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
        ),
        card(
          card_header(
            class = "d-flex justify-content-between align-items-center",
            uiOutput(ns("size_title"), inline = TRUE),
            uiOutput(ns("size_badge"), inline = TRUE)
          ),
          uiOutput(ns("size_boxes")),
          tags$p(
            class = "small text-muted mt-2",
            "The total number of cases each scenario reached by the end of the
            simulation, as the middle outbreak of those simulated with a 95%
            interval around it. Half of simulated outbreaks fall below the
            headline figure and half above; the upper end of the interval is the
            reasonable worst case to plan against. The horizon is the maximum
            number of days set in the shared settings, so lengthening it lets
            outbreaks that are still growing accumulate more cases."
          )
        )
      )
    )
  )
}

#' Shiny server for ***Compare*** page
#'
#' @inheritParams shiny::moduleServer
#'
#' @return Output from [shiny::moduleServer()].
#' @autoglobal
#' @keywords internal
#' @importFrom shiny actionButton div icon isolate moduleServer
#' @importFrom shiny observe observeEvent reactive reactiveVal
#' @importFrom shiny reactiveValuesToList renderUI req
#' @importFrom shiny showNotification tagAppendAttributes tagList tags
#' @importFrom shiny updateNumericInput updateSelectInput updateSliderInput
#' @importFrom bslib accordion accordion_panel layout_column_wrap nav_hide
#' @importFrom bslib nav_show value_box
#' @importFrom bsicons bs_icon
#' @importFrom data.table := .SD rbindlist setorder
#' @importFrom stats quantile
#' @importFrom utils head
compare_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # the pathogen a scenario being loaded into the sidebar switches the
    # pathogen selector to, until that switch reaches the server (NULL when no
    # load is under way), so the switch does not reset the parameters being
    # loaded with it
    loading_pathogen <- reactiveVal(NULL)

    observeEvent(input$pathogen_defaults, {
      loading <- loading_pathogen()
      loading_pathogen(NULL)
      if (identical(input$pathogen_defaults, loading)) {
        return()
      }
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

    # Building the set of scenarios -------------------------------------------
    # each element is a record of the canonical parameters (which define the
    # simulation, and by which scenarios are compared and deduplicated) and the
    # raw sidebar values (kept only so a scenario can be loaded back into the
    # sidebar in the mode it was entered in). Labels and colours are derived
    # from the set rather than stored, so they stay consistent as scenarios are
    # added and removed.
    scenarios <- reactiveVal(list())

    scenario_params <- reactive(lapply(scenarios(), `[[`, "params"))
    # the pathogen preset is not a model parameter, so it is not part of the
    # canonical parameters; it is read back off the raw snapshot to name the
    # scenario
    scenario_pathogens <- reactive(vapply(
      scenarios(),
      function(s) as_chr_scalar(s$raw$pathogen_defaults),
      character(1)
    ))
    # short names go where space is scarce (plot legends, the parameter table
    # header, value box titles); full names go in the scenario list, and on the
    # value boxes as a tooltip
    names_ <- reactive(scenario_names(scenario_params(), scenario_pathogens()))
    colours <- reactive(COMPARE_PALETTE[seq_along(scenarios())])

    observeEvent(input$add_scenario, {
      current <- scenarios()
      if (length(current) >= MAX_SCENARIOS) {
        showNotification(
          sprintf(
            "At most %d scenarios can be compared at once. Remove one first.",
            MAX_SCENARIOS
          ),
          type = "error"
        )
        return()
      }

      raw <- reactiveValuesToList(input)
      params <- canonical_params(raw)

      problems <- validate_params(params)
      if (length(problems) > 0) {
        showNotification(
          tagList(
            tags$b("This scenario cannot be added:"),
            tags$ul(lapply(problems, tags$li))
          ),
          type = "error",
          duration = 10
        )
        return()
      }

      duplicate <- which(vapply(
        current, function(s) identical(s$params, params), logical(1)
      ))
      if (length(duplicate) > 0) {
        showNotification(
          sprintf(
            "These parameters are identical to \"%s\", which is already in the
             comparison. Change a parameter before adding another scenario.",
            names_()$full[duplicate[1]]
          ),
          type = "error",
          duration = 10
        )
        return()
      }

      scenarios(c(current, list(list(params = params, raw = raw))))
    })

    observeEvent(input$clear_all, {
      scenarios(list())
      # discard the previous run too, rather than leaving results on screen for
      # scenarios that no longer exist
      runner$clear()
      results_key(NULL)
    })

    # Remove and load buttons are rendered per scenario, but the number of
    # scenarios is capped, so the observers can be registered once here rather
    # than accumulating a new one each time the list is re-rendered.
    lapply(seq_len(MAX_SCENARIOS), function(i) {
      observeEvent(input[[paste0("remove_", i)]], {
        # re-rendering the scenario list recreates these buttons, which resets
        # their click count to zero; that is a change, so guard against acting
        # on it as though it were a click
        req(input[[paste0("remove_", i)]] > 0)
        current <- scenarios()
        req(length(current) >= i)
        scenarios(current[-i])
      })
      observeEvent(input[[paste0("load_", i)]], {
        req(input[[paste0("load_", i)]] > 0)
        current <- scenarios()
        req(length(current) >= i)
        vals <- current[[i]]$raw
        # restore the scenario's pathogen too; if the selector is already on it
        # no change reaches the server, so there is no reset to skip
        pathogen <- vals$pathogen_defaults
        if (!is.null(pathogen) &&
              !identical(pathogen, input$pathogen_defaults)) {
          loading_pathogen(pathogen)
          updateSelectInput(session, "pathogen_defaults", selected = pathogen)
        }
        apply_params(session = session, vals = vals)
        showNotification(
          sprintf("Loaded \"%s\" into the sidebar.", names_()$full[i]),
          type = "message"
        )
      })
    })

    output$scenario_list <- renderUI({
      current <- scenarios()
      if (length(current) == 0) {
        return(
          div(
            class = "text-center text-muted py-3",
            bs_icon("layers", size = "2rem"),
            tags$p(
              class = "mb-0 mt-2",
              "No scenarios yet. Set the parameters in the sidebar and press
              \"Add scenario\", then change a parameter and add another."
            )
          )
        )
      }
      scenario_names_now <- names_()
      scenario_colours <- colours()
      tagList(
        lapply(seq_along(current), function(i) {
          div(
            class = "d-flex justify-content-between align-items-center
              border-bottom py-2",
            div(
              tags$span(
                class = "scenario-swatch",
                style = sprintf("background-color: %s;", scenario_colours[i])
              ),
              # the full name here, where there is room for every departure
              tags$b(scenario_names_now$full[i])
            ),
            div(
              class = "d-flex gap-2",
              actionButton(
                ns(paste0("load_", i)),
                "Load into sidebar",
                class = "btn-sm btn-outline-secondary",
                icon = icon("pen-to-square")
              ),
              actionButton(
                ns(paste0("remove_", i)),
                "Remove",
                class = "btn-sm btn-outline-danger",
                icon = icon("xmark")
              )
            )
          )
        }),
        tags$p(
          class = "small text-muted mt-3 mb-0",
          sprintf(
            "%d of %d scenarios. Press \"Run comparison\" to simulate them.",
            length(current), MAX_SCENARIOS
          )
        )
      )
    })

    # Running the comparison --------------------------------------------------
    shared <- reactive(shared_settings(input))


    observeEvent(input$run_comparison, {
      if (length(scenarios()) < 2) {
        showNotification(
          "Add at least two scenarios before running a comparison.",
          type = "error"
        )
        return()
      }
      if (is.na(input$replicates) || input$replicates < 1) {
        showNotification(
          "The number of simulation replicates must be at least 1.",
          type = "error"
        )
        return()
      }
      # one simulation per replicate for each scenario in the comparison
      n_sims <- input$replicates * length(scenarios())
      # every scenario in a comparison runs under the same shared settings
      runner$confirm(
        n_sims,
        probe = scenario_probe(scenarios()[[1]]$params, shared()),
        start_run = start_comparison
      )
    })

    # runs the comparison in steps, with a progress bar and Cancel (see
    # scenario_runner()). Every scenario starts from the comparison's seed, so
    # differences between them are driven by their parameters
    runner <- scenario_runner(
      session,
      title = "Running comparison",
      cancelled = "Comparison cancelled.",
      on_finish = function(simulations, info) {
        list(
          scenarios = info$current,
          labels = info$labels,
          full_labels = info$full_labels,
          colours = COMPARE_PALETTE[seq_along(info$current)],
          settings = info$settings,
          simulations = simulations,
          # computed before the simulations are combined for plotting, while
          # each still carries the `extinct` attribute detect_extinct() reads
          control = lapply(simulations, control_stats),
          # taken from the raw simulations rather than the capped copies used
          # for plotting, so the reported size is the one the model produced
          size = lapply(
            simulations,
            outbreak_size_stats,
            cap_cases = info$settings$cap_cases
          )
        )
      }
    )
    # the results of the comparison that last finished, waiting (req()) until
    # there are some, and how many comparisons have finished (0 before the
    # first)
    results <- runner$result
    run <- runner$count

    # start a comparison: take the scenarios and settings, and choose the seed
    start_comparison <- function() {
      current <- scenario_params()
      req(length(current) >= 2)
      settings <- shared()

      # one seed for the whole comparison, which every scenario starts from:
      # the seed entered, or a random one if left blank
      seed <- set_sim_seed(input$seed)

      runner$start(
        scenarios = current,
        shared = settings,
        seed = seed$seed,
        info = list(
          current = current,
          settings = settings,
          # the names as they stood at run time, so the figures keep naming
          # the scenarios they were actually built from
          labels = names_()$short,
          full_labels = names_()$full
        )
      )
    }

    # a comparison is out of date once the scenarios or the shared settings have
    # changed since the run that produced the results on screen
    current_key <- reactive(list(scenarios = scenarios(), settings = shared()))
    results_key <- reactiveVal(NULL)
    observeEvent(results(), {
      results_key(isolate(current_key()))
    })

    stale <- reactive({
      if (is.null(results_key())) {
        return(FALSE)
      }
      !identical(current_key(), results_key())
    })

    # Shown on every card of the comparison, so the warning is visible wherever
    # the user happens to be looking when they change something. The wording
    # says "results" rather than "this", because on the scenario list and the
    # parameter table it is the results elsewhere that have fallen behind: those
    # two cards always reflect the current scenarios.
    stale_badge <- reactive({
      if (!isTRUE(stale())) {
        return(NULL)
      }
      tags$span(
        class = "badge bg-warning text-dark",
        bs_icon("exclamation-triangle-fill"),
        " Results are out of date - press Run comparison"
      )
    })
    output$scenarios_badge <- renderUI(stale_badge())
    output$diff_badge <- renderUI(stale_badge())
    output$results_badge <- renderUI(stale_badge())
    output$projections_badge <- renderUI(stale_badge())
    output$size_badge <- renderUI(stale_badge())

    # the same condition said once, loudly, at the top of the results. `role`
    # makes a screen reader announce it when it appears, which matters for a
    # message that arrives in response to an edit elsewhere on the page.
    output$stale_banner <- renderUI({
      if (!isTRUE(stale())) {
        return(NULL)
      }
      div(
        class = "alert alert-warning d-flex align-items-center",
        role = "alert",
        bs_icon("exclamation-triangle-fill"),
        tags$span(
          class = "ms-2",
          tags$b("Results are out of date."),
          " The scenarios or the shared settings have changed since these
          results were produced. Press \"Run comparison\" to update them."
        )
      )
    })

    # What differs between the scenarios --------------------------------------
    output$diff_table <- renderUI({
      current <- scenario_params()
      if (length(current) < 2) {
        return(
          div(
            class = "text-muted",
            "Add a second scenario to see what differs between them."
          )
        )
      }
      differences <- param_diff(current)
      scenario_names_now <- names_()
      scenario_colours <- colours()

      header <- tags$thead(tags$tr(
        tags$th("Parameter"),
        lapply(seq_along(current), function(i) {
          # short names in the header, which has one column per scenario; the
          # full name is a tooltip rather than a wider column
          tags$th(
            title = scenario_names_now$full[i],
            tags$span(
              class = "scenario-swatch",
              style = sprintf("background-color: %s;", scenario_colours[i])
            ),
            scenario_names_now$short[i]
          )
        })
      ))

      param_rows <- function(names, highlight) {
        lapply(names, function(nm) {
          tags$tr(
            tags$td(param_label(nm, current)),
            lapply(current, function(s) {
              value <- s[[nm]]
              # "not applicable" is a statement about this scenario, not a
              # repeat-of-the-cell-above mark, so it is spelled out
              if (length(value) != 1L || is.na(value)) {
                tags$td(
                  class = "text-muted fst-italic",
                  title = paste(
                    "Not applicable: this parameter cannot affect this",
                    "scenario, so it has no value here."
                  ),
                  "n/a"
                )
              } else {
                tags$td(
                  class = if (highlight) "differs" else NULL,
                  format_param(nm, value)
                )
              }
            })
          )
        })
      }

      varying <- if (length(differences$varying) == 0) {
        div(
          class = "alert alert-info small mb-0",
          bs_icon("info-circle-fill"),
          " These scenarios have identical parameters."
        )
      } else {
        tags$table(
          class = "table table-sm compare-table",
          header,
          tags$tbody(param_rows(differences$varying, highlight = TRUE))
        )
      }

      tagList(
        varying,
        if (length(differences$shared) > 0) {
          accordion(
            open = FALSE,
            accordion_panel(
              title = sprintf(
                "%d parameters do not differ between the scenarios",
                length(differences$shared)
              ),
              icon = bs_icon("check2-all"),
              tags$table(
                class = "table table-sm compare-table",
                tags$tbody(param_rows(differences$shared, highlight = FALSE))
              )
            )
          )
        },
        tags$p(
          class = "small text-muted mt-2 mb-0",
          tags$b("n/a"),
          " marks a parameter that cannot affect that scenario, the contact
          tracing settings of a scenario where cases are never isolated, for
          example. It does not mean the value is the same as another scenario's.
          Parameters are only listed as differing when they take two or more
          different values among the scenarios they do apply to."
        )
      )
    })

    # Probability of outbreak control -----------------------------------------
    output$control_boxes <- renderUI({
      if (run() == 0) {
        return(div(class = "text-muted", RUN_PROMPT))
      }
      res <- results()
      boxes <- lapply(seq_along(res$labels), function(i) {
        # The scenario's colour is carried by the left edge and the icon rather
        # than by the box background. Filling the box would tie the reading of
        # the headline probability to a categorical palette that carries no
        # meaning about it: a poorly controlled scenario would show up green and
        # a well controlled one orange. It would also be unreadable — only two
        # of the six palette colours have enough contrast for white text.
        tagAppendAttributes(
          value_box(
            title = tags$span(title = res$full_labels[i], res$labels[i]),
            value = signif(res$control[[i]]$p, digits = 2),
            control_ci_caption(res$control[[i]], class = "text-muted"),
            showcase = tags$div(
              bs_icon("virus"),
              style = sprintf("color: %s;", res$colours[i])
            )
          ),
          class = "scenario-box",
          style = sprintf("border-left: 6px solid %s;", res$colours[i])
        )
      })
      do.call(layout_column_wrap, c(list(width = 1 / 2), boxes))
    })

    # Total outbreak size ------------------------------------------------------
    output$size_title <- renderUI({
      if (run() == 0) {
        return("Total outbreak size")
      }
      sprintf(
        "Total outbreak size after %s days",
        results()$settings$cap_max_days
      )
    })

    output$size_boxes <- renderUI({
      if (run() == 0) {
        return(div(class = "text-muted", RUN_PROMPT))
      }
      res <- results()
      boxes <- lapply(seq_along(res$labels), function(i) {
        size <- res$size[[i]]
        tagAppendAttributes(
          value_box(
            title = tags$span(title = res$full_labels[i], res$labels[i]),
            value = format_cases(size$median),
            tags$small(
              class = "text-muted",
              sprintf(
                "95%% interval: %s - %s cases",
                format_cases(size$lower), format_cases(size$upper)
              )
            ),
            # an outbreak that reached the cap was still growing when counting
            # stopped, so its size is a floor rather than a result
            if (size$capped > 0) {
              tags$small(
                class = "text-warning",
                bs_icon("exclamation-triangle-fill"),
                sprintf(
                  " %s%% of outbreaks reached the %s-case cap and were still
                    growing",
                  signif(100 * size$capped, digits = 2),
                  format_cases(res$settings$cap_cases)
                )
              )
            },
            showcase = tags$div(
              bs_icon("people-fill"),
              style = sprintf("color: %s;", res$colours[i])
            )
          ),
          class = "scenario-box",
          style = sprintf("border-left: 6px solid %s;", res$colours[i])
        )
      })
      do.call(layout_column_wrap, c(list(width = 1 / 2), boxes))
    })

    # probability of outbreak control for each scenario, with its 95% CI,
    # drawn in the browser by the 'plotPointRange' handler in
    # www/js/propose_plots.js: horizontal, one row per scenario (the first at
    # the top), each in its scenario's colour. Before the first comparison it
    # sends an empty chart with the run prompt instead.
    observe({
      chart <- list(
        id = session$ns("control_plot"),
        horizontal = TRUE,
        valueAxis = "Probability of outbreak control (95% CI)",
        valueDomain = c(0, 1),
        # tooltip labels for the category and the value, and the value's
        # rounding (2 decimal places)
        categoryName = "Scenario",
        valueName = "Probability",
        valueFormat = ".2f"
      )
      if (run() == 0) {
        chart$empty <- TRUE
        chart$emptyText <- RUN_PROMPT
        session$sendCustomMessage("plotPointRange", chart)
        return()
      }
      res <- results()
      chart$empty <- FALSE
      chart$data <- data.frame(
        category = res$labels,
        value = vapply(res$control, `[[`, numeric(1), "p"),
        lower = vapply(res$control, `[[`, numeric(1), "lower"),
        upper = vapply(res$control, `[[`, numeric(1), "upper")
      )
      # the scenarios, in order, and their colours (the same as the scenario
      # list and the value boxes)
      chart$categories <- I(res$labels)
      chart$colours <- I(res$colours)
      session$sendCustomMessage("plotPointRange", chart)
    })

    # Layered outbreak projections --------------------------------------------
    # one row per (scenario, sim, week), with the scenario factor levels pinned
    # to the order scenarios were added so each keeps its colour
    combined <- reactive({
      res <- results()
      dt <- rbindlist(lapply(
        seq_along(res$simulations),
        function(i) {
          capped <- cap_scenario(res$simulations[[i]], res$settings$cap_cases)
          capped[, scenario := res$labels[i]][]
        }
      ))
      dt[, scenario := factor(scenario, levels = res$labels)]
      dt[]
    })

    # the two interactive outbreak charts (Observable Plot), drawn by the
    # same 'plotOutbreakChart' handler in www/js/propose_plots.js as Explore's,
    # but coloured by scenario: the div each is drawn into, the column of the
    # simulation results it plots, its y-axis titles for the Trajectories and
    # Mean & CI views, and whether it has a case cap line (the weekly chart
    # has none)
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
        ylab_summary = "Number of cases per week (Mean & 95% CI)",
        case_cap = FALSE
      )
    )
    # the y-axis title for the chosen view
    outbreak_ylab <- function(chart) {
      if (input$plot_style == "summary") chart$ylab_summary else chart$ylab
    }

    # before the first comparison, draw each outbreak chart empty (axes, cap
    # lines and the run prompt). The empty axes run from 0 to the current
    # caps, and follow the cap inputs and the Trajectories / Mean & CI
    # buttons until a comparison replaces them
    observe({
      req(run() == 0, input$cap_max_days >= 1, input$cap_cases >= 1)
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
          emptyText = RUN_PROMPT
        ))
      }
    })

    # build one outbreak chart's data, coloured by scenario, and send it to
    # the browser
    send_outbreak_chart <- function(chart) {
      res <- results()
      dt <- combined()
      column <- chart$column
      # mean and 95% interval of the column each week, across replicates, for
      # each scenario
      summ <- dt[
        ,
        list(
          mean = mean(.SD[[1L]]),
          lwr = quantile(.SD[[1L]], 0.025, names = FALSE),
          upr = quantile(.SD[[1L]], 0.975, names = FALSE)
        ),
        by = list(scenario, week),
        .SDcols = column
      ]
      setorder(summ, scenario, week)
      # each outbreak up to the week it first reaches its final size
      trajectories <- dt[
        , head(.SD, which.max(cumulative)),
        by = list(scenario, sim)
      ]
      setorder(trajectories, scenario, sim, week)
      session$sendCustomMessage("plotOutbreakChart", list(
        id = session$ns(chart$box),
        # which view to draw: "indiv" (Trajectories) or "summary" (Mean & CI)
        view = input$plot_style,
        # the plotted column is sent as 'cases'; each line is coloured by its
        # group, the scenario
        data = data.frame(
          sim = trajectories$sim,
          week = trajectories$week,
          cases = trajectories[[column]],
          group = as.character(trajectories$scenario)
        ),
        summary = data.frame(
          week = summ$week,
          mean = summ$mean,
          lwr = summ$lwr,
          upr = summ$upr,
          group = as.character(summ$scenario)
        ),
        ylab = outbreak_ylab(chart),
        # the scenarios, their colours (the same as the scenario list and the
        # value boxes) and their label in the tooltip, with a legend
        groups = I(res$labels),
        colours = I(res$colours),
        groupLabel = "Scenario",
        legend = TRUE,
        # the caps the comparison ran with, drawn as dashed lines: time in
        # weeks, and cases (NULL, sent as null, for the weekly chart)
        cap_weeks = res$settings$cap_max_days / 7,
        cap_cases = if (chart$case_cap) res$settings$cap_cases
      ))
    }
    # after each comparison, and when the Trajectories / Mean & CI view
    # changes, send both outbreak charts
    observeEvent(list(results(), input$plot_style), {
      for (chart in outbreak_charts) send_outbreak_chart(chart)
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
      updateNumericInput(
        session,
        "replicates",
        value = PROPOSE_DEFAULTS$replicates$compare
      )
      updateSliderInput(
        session,
        "initial_cases",
        value = PROPOSE_DEFAULTS$initial_cases
      )
    })
  })
}
