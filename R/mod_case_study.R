#' Shiny UI for the ***Case studies*** page
#'
#' @description
#' A card for each case study in [CASE_STUDIES], linking to its page.
#'
#' @inheritParams shiny::moduleServer
#'
#' @return Output from [shiny::tagList()].
#' @keywords internal
#' @importFrom shiny tagList tags
#' @importFrom bslib card card_body card_header layout_column_wrap
#' @importFrom bsicons bs_icon
case_studies_ui <- function(id) {
  tagList(
    page_title("Case studies"),

    tags$p(
      class = "lead",
      "Worked examples of how targeted interventions were used in response to
      real infectious disease outbreaks."
    ),

    # do.call() passes each card in the list as an argument
    do.call(layout_column_wrap, c(
      list(width = "320px", fill = FALSE),
      lapply(CASE_STUDIES, function(case_study) {
        card(
          card_header(
            tags$b(paste0(case_study$pathogen, ": ", case_study$country))
          ),
          card_body(
            tags$div(
              tags$div(tags$b("Country: "), case_study$country),
              tags$div(tags$b("Pathogen: "), case_study$pathogen),
              tags$div(tags$b("Strategy: "), case_study$strategy)
            ),
            tags$p(case_study$summary),
            # stretched-link makes the whole card clickable
            tags$a(
              href = page_address(case_study$page),
              class = "open-page stretched-link btn btn-primary mt-auto",
              `data-value` = case_study$page,
              "Read the ", case_study$country, " case study ",
              bs_icon("arrow-right")
            )
          )
        )
      })
    ))
  )
}

#' Shiny UI for a ***Case study*** page
#'
#' Renders a case-study HTML fragment inline (via [shiny::includeHTML()]) so it
#' inherits the app's styling, rather than being sandboxed in an `<iframe>`. The
#' fragments live in `www/case_studies/` and must be body-only HTML (no
#' `<html>`, `<head>`, `<body>` or `<style>` wrappers).
#'
#' @inheritParams shiny::moduleServer
#' @param file_name A `character` string with the file name of the case-study
#' HTML fragment in `www/case_studies/`, including the `.html` file extension.
#'
#' @return Output from [shiny::tagList()].
#' @keywords internal
#' @importFrom shiny includeHTML tagList tags
#' @importFrom bsicons bs_icon
case_study_ui <- function(id, file_name) {
  tagList(
    tags$a(
      href = page_address("Case studies"),
      class = "open-page d-inline-block my-3",
      `data-value` = "Case studies",
      bs_icon("arrow-left"), " All case studies"
    ),
    tags$div(
      class = "case-study",
      includeHTML(file.path("www", "case_studies", file_name))
    )
  )
}

# Case-study pages are static content and currently have no server logic.
# case_study_server <- function(id) {
#   moduleServer(id, function(input, output, session) {
#     # Insert case-study server logic here
#   })
# }
