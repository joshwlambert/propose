#' Generate [bslib::accordion()] with inputs for parameterising `asymptomatic`
#' and `presymptomatic_transmission` arguments in [ringbp::event_prob_opts()]
#'
#' @param ns A namespace created with [shiny::NS()].
#' @param ... [dots] Not used, will throw a warning if arguments are supplied.
#'
#' @return A [bslib::accordion()] object.
#' @keywords internal
#' @importFrom shiny numericInput tagList
#' @importFrom bslib accordion accordion_panel tooltip
#' @importFrom bsicons bs_icon
symptom_event_prob_input <- function(ns, ...) {
  accordion(
    accordion_panel(
      title = "Symptom event probabilities",
      icon = bs_icon("person-fill-gear"),
      numericInput(
        ns("asymptomatic"),
        label = tagList(
          "The percentage of infected individuals who are asymptomatic
          (on average)",
          tooltip(
            bs_icon("info-circle"),
            "The percentage of infected individuals who show no symptoms
            (asymptomatic) throughout their entire infectious period, on
            average. Each case is asymptomatic independently with this
            percentage as its chance, so the realised proportion varies between
            simulations. 0% causes everyone to develop symptoms during their
            infection; conversely, 100% causes no one to develop symptoms.
            Asymptomatic individuals never develop symptoms and so are never
            isolated, and their contacts are never traced."
          )
        ),
        value = PROPOSE_DEFAULTS$disease_x$asymptomatic,
        min = 0,
        max = 100
      ),
      numericInput(
        ns("presymptomatic_transmission"),
        label = tagList(
          "The percentage of transmission that occurs before symptom onset",
          tooltip(
            bs_icon("info-circle"),
            "The percentage of all transmission that occurs before the
            infector's symptom onset. Higher values mean more transmission
            happens during the presymptomatic phase, before isolation can be
            triggered by symptoms."
          )
        ),
        value = PROPOSE_DEFAULTS$disease_x$presymptomatic_transmission,
        min = 0,
        max = 100
      )
    ),
    open = FALSE
  )
}

#' Register input-validation feedback for [symptom_event_prob_input()]
#'
#' @param input The Shiny `input` reactive of the calling module.
#'
#' @return Invisible `NULL`; called for side-effects.
#' @keywords internal
#' @importFrom shiny observeEvent req
#' @importFrom shinyFeedback hideFeedback showFeedbackDanger
# nolint next: object_length_linter.
symptom_event_prob_feedback_server <- function(input) {
  observeEvent(input$asymptomatic, {
    req(!is.na(input$asymptomatic))
    if (input$asymptomatic < 0 || input$asymptomatic > 100) {
      showFeedbackDanger(
        "asymptomatic",
        text = "Error: Percentage of asymptomatic cases must be between 0 and
          100."
      )
    } else {
      hideFeedback("asymptomatic")
    }
  })
  observeEvent(input$presymptomatic_transmission, {
    req(!is.na(input$presymptomatic_transmission))
    if (input$presymptomatic_transmission < 0 ||
          input$presymptomatic_transmission > 100) {
      showFeedbackDanger(
        "presymptomatic_transmission",
        text = "Error: Percentage of presymptomatic transmission must be between
          0 and 100."
      )
    } else {
      hideFeedback("presymptomatic_transmission")
    }
  })
  invisible(NULL)
}
