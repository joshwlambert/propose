#' Shiny UI for ***Citation*** page
#'
#' @inheritParams shiny::moduleServer
#'
#' @return Output from [shiny::tagList()].
#' @keywords internal
#' @importFrom shiny markdown NS tagList tags verbatimTextOutput
citation_ui <- function(id) {
  ns <- NS(id)

  tagList(
    page_title("Citation"),

    tags$div(
      markdown(
        "When using the ***propose*** web app please cite the work using:"
      )
    ),
    verbatimTextOutput(ns("propose_citation")),
    tags$div(
      markdown(
        "If you are additionally using the `{ringbp}` R package or would also
        like to cite the package with the epidemiological model powering
        ***propose***, please use:"
      )
    ),
    verbatimTextOutput(ns("ringbp_citation")),
    tags$div(
      tags$h3("Papers using ", ringbp_name())
    ),
    verbatimTextOutput(ns("paper_citations"))
  )
}

#' Shiny server for ***Citation*** page
#'
#' @inheritParams shiny::moduleServer
#'
#' @return Output from [shiny::moduleServer()].
#' @keywords internal
#' @importFrom shiny moduleServer renderPrint
#' @importFrom bibtex read.bib
#' @importFrom utils citation
citation_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    output$propose_citation <- renderPrint(propose_citation())
    output$ringbp_citation <- renderPrint(citation(package = "ringbp"))
    output$paper_citations <- renderPrint(
      read.bib(file.path("www", "references.bib"))["Hellewell2020"]
    )
  })
}
