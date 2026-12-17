#' Generate [bslib::accordion()] with inputs for parameterising model
#' interventions: the `onset_to_isolation` argument in [ringbp::delay_opts()],
#' `symptomatic_traced` argument in [ringbp::event_prob_opts()], and
#' `quarantine` argument in [ringbp::intervention_opts()]
#'
#' @description
#' Renders the "Interventions" accordion. The onset-to-isolation delay
#' ([delays_input()]), the `quarantine` checkbox (the `quarantine` argument
#' in [ringbp::intervention_opts()]), the test sensitivity input and the NPI
#' activation day input are always included. The NPI activation day gates the
#' time-varying `symptomatic_traced` and `test_sensitivity` model arguments via
#' [npi_activation()] in the consuming module. The other controls are composed
#' via flags so each page can show only the intervention inputs it needs:
#'
#' * `contact_tracing = TRUE` adds the single contact tracing percentage input
#'   (the `symptomatic_traced` argument in [ringbp::event_prob_opts()]). Pages
#'   that sweep contact tracing (e.g. the Tracing Effectiveness page) leave this
#'   `FALSE` and supply their own sweep input ([contact_tracing_seq_input()]).
#' * `isolation_switch = TRUE` prepends a master [bslib::input_switch()]
#'   (`isolation_on`) and reveals the controls above (plus `quarantine`) only
#'   when it is on. When the switch is off, the consuming module overrides
#'   `onset_to_isolation` to a very large finite delay so no isolation (and
#'   hence no contact tracing) occurs.
#'
#' @param ns A namespace created with [shiny::NS()].
#' @param isolation_switch A `logical` scalar. When `TRUE` the master
#' `isolation_on` switch is shown and gates the other controls. Defaults to
#' `FALSE`.
#' @param contact_tracing A `logical` scalar. When `TRUE` the single contact
#' tracing percentage input is included. Defaults to `FALSE`.
#' @param ... [dots] Not used, will throw a warning if arguments are supplied.
#'
#' @return A [bslib::accordion()] object.
#' @keywords internal
#' @importFrom shiny checkboxInput conditionalPanel numericInput tagList tags
#' @importFrom bslib accordion accordion_panel input_switch tooltip
#' @importFrom bsicons bs_icon
intervention_input <- function(ns,
                               isolation_switch = FALSE,
                               contact_tracing = FALSE,
                               ...) {
  chkDots(...)
  # assemble the controls
  controls <- tagList(
    tags$b("Onset-to-isolation delay"),
    delays_input(
      ns = ns, delay_type = "onset_to_isolation", accordion = FALSE
    ),
    tags$hr()
  )
  if (contact_tracing) {
    controls <- tagList(
      controls,
      tags$b("Contact tracing"),
      numericInput(
        ns("symptomatic_traced"),
        label = tagList(
          "The percentage of contacts that are successfully traced (on
          average)",
          tooltip(
            bs_icon("info-circle"),
            "The percentage of contacts of a symptomatic infectious individual
            that are successfully traced, on average. Each contact is traced
            independently with this percentage as its chance, so the realised
            proportion varies between simulations. Traced individuals are
            isolated at the earliest of the time their infector is isolated or
            until they get a positive test result and isolate themselves,
            whichever comes first."
          )
        ),
        value = PROPOSE_DEFAULTS$symptomatic_traced,
        min = 0,
        max = 100
      ),
      tags$hr()
    )
  }
  controls <- tagList(
    controls,
    checkboxInput(
      ns("quarantine"),
      label = tagList(
        "Quarantine",
        tooltip(
          bs_icon("info-circle"),
          "When quarantine is enabled, traced contacts are isolated as soon
          as they are identified, regardless of whether they are symptomatic
          (presymptomatic isolation). When disabled, traced contacts are only
          isolated once they show symptoms, allowing for transmission during
          the presymptomatic phase."
        )
      ),
      value = PROPOSE_DEFAULTS$quarantine
    ),
    tags$hr(),
    numericInput(
      ns("test_sensitivity"),
      label = tagList(
        "Test sensitivity",
        tooltip(
          bs_icon("info-circle"),
          "The proportion of symptomatic infected individuals who test positive
          and therefore isolate. By default test sensitivity is 1, so every
          symptomatic case that is tested receives a true positive result and
          isolates. When test sensitivity is less than 1, some symptomatic cases
          receive a false negative result and are not isolated through testing,
          though they may still be isolated if their infector is traced."
        )
      ),
      value = PROPOSE_DEFAULTS$test_sensitivity,
      min = 0,
      max = 1,
      step = 0.05
    ),
    tags$hr(),
    numericInput(
      ns("npi_activation_day"),
      label = tagList(
        "NPI activation day",
        tooltip(
          bs_icon("info-circle"),
          "The day of the outbreak on which non-pharmaceutical interventions
          (NPIs) become active. Before this day no cases are isolated through
          testing and no contacts are traced, representing the delay before
          interventions can be implemented. A value of 0 means interventions
          are active immediately."
        )
      ),
      value = PROPOSE_DEFAULTS$npi_activation_day,
      min = 0,
      step = 1
    )
  )

  # optionally gate the controls behind the isolation switch.
  body <- if (isolation_switch) {
    tagList(
      input_switch(
        ns("isolation_on"),
        label = tagList(
          "Isolate cases",
          tooltip(
            bs_icon("info-circle"),
            "When enabled, symptomatic cases are isolated after the
            onset-to-isolation delay, and contact tracing and quarantine
            options become available. When disabled, no cases are isolated and
            therefore no intervention is active."
          )
        ),
        value = PROPOSE_DEFAULTS$isolation_on
      ),
      conditionalPanel(
        condition = "input.isolation_on == true",
        ns = ns,
        tags$hr(),
        controls
      )
    )
  } else {
    controls
  }

  accordion(
    accordion_panel(
      title = "Interventions",
      icon = bs_icon("shield-shaded"),
      body
    ),
    open = FALSE
  )
}

#' Register input-validation feedback for the `test_sensitivity` intervention
#' input rendered by [intervention_input()]
#'
#' @param input The Shiny `input` reactive of the calling module.
#'
#' @return Invisible `NULL`; called for side-effects.
#' @keywords internal
#' @importFrom shiny observeEvent req
#' @importFrom shinyFeedback hideFeedback showFeedbackDanger
# nolint next: object_length_linter.
test_sensitivity_feedback_server <- function(input) {
  observeEvent(input$test_sensitivity, {
    req(!is.na(input$test_sensitivity))
    if (input$test_sensitivity < 0 || input$test_sensitivity > 1) {
      showFeedbackDanger(
        "test_sensitivity",
        text = "Error: Test sensitivity must be between 0 and 1."
      )
    } else {
      hideFeedback("test_sensitivity")
    }
  })
  invisible(NULL)
}

#' Register input-validation feedback for the `npi_activation_day` intervention
#' input rendered by [intervention_input()]
#'
#' @param input The Shiny `input` reactive of the calling module.
#'
#' @return Invisible `NULL`; called for side-effects.
#' @keywords internal
#' @importFrom shiny observeEvent req
#' @importFrom shinyFeedback hideFeedback showFeedbackDanger
# nolint next: object_length_linter.
npi_activation_day_feedback_server <- function(input) {
  observeEvent(input$npi_activation_day, {
    req(!is.na(input$npi_activation_day))
    if (input$npi_activation_day < 0) {
      showFeedbackDanger(
        "npi_activation_day",
        text = "Error: NPI activation day cannot be negative."
      )
    } else {
      hideFeedback("npi_activation_day")
    }
  })
  invisible(NULL)
}
