#' Shiny UI for ***Contact Us*** page
#'
#' @inheritParams shiny::moduleServer
#'
#' @return Output from [shiny::tagList()].
#' @keywords internal
#' @importFrom shiny markdown NS tagList tags
#' @importFrom bslib card card_body card_header layout_column_wrap
#' @importFrom bsicons bs_icon
contact_ui <- function(id) {
  tagList(
    page_title("Contact Us"),

    # outline the card a link in the directions points to, which shows where it
    # is when all the cards are already on screen
    tags$style(
      ".contact-card:target { outline: 3px solid var(--bs-primary); }"
    ),

    card(
      card_header(
        class = "bg-light",
        bs_icon("info-square"),
        "Directions"
      ),
      card_body(
        markdown(
          "* If you have a general question about ***propose***, please
            [email us](#contact-email).
            * If you have a problem to report about ***propose***, please
            [raise an issue on GitHub](#contact-issue).
            * If you would like to contribute to the project, see our
            [contributing instructions](#contact-contribute)."
        )
      )
    ),

    layout_column_wrap(
      width = "200px", height = 300,
      card(
        id = "contact-email",
        class = "contact-card",
        card_header(
          class = "bg-warning",
          bs_icon("envelope"),
          "Email us"
        ),
        card_body(
          markdown(
            "To contact the lead developer of the ***propose*** app please
              email: joshua.lambert@lshtm.ac.uk"
          )
        )
      ),
      card(
        id = "contact-issue",
        class = "contact-card",
        card_header(
          class = "bg-success",
          bs_icon("github"),
          "Raise an issue on GitHub"
        ),
        card_body(
          # nolint start: line_length_linter.
          markdown(
            "If you have an issue with ***propose*** please file an issue on the
        GitHub repository at the link below:

        <a href='https://github.com/joshwlambert/propose/issues/new' target='_blank' rel='noopener noreferrer'><strong><em>propose</em></strong> Issue tracker</a>.

        You will need a GitHub account to do this."
          )
          # nolint end
        )
      ),
      card(
        id = "contact-contribute",
        class = "contact-card",
        card_header(
          class = "bg-primary",
          bs_icon("file-plus"),
          "Contribute to the project"
        ),
        card_body(
          # nolint start: line_length_linter.
          markdown(
            "If you have any questions about how to contribute to the project
        please see our <a href='https://github.com/joshwlambert/propose/blob/main/.github/CONTRIBUTING.md' target='_blank' rel='noopener noreferrer'>Contributing guidelines</a>.

        ***propose*** is an open-source project, and contributions to the
        project will be fairly recognised.

        ***propose*** has an MIT license, therefore, you may copy and modify the
        app for your own purposes, however, we encourage you to contribute your
        changes to this project as they may benefit other users."
          )
          # nolint end
        )
      )
    )
  )
}

# The contact page currently has no server logic
# contact_server <- function(id) {
#   moduleServer(id, function(input, output, session) {
#     # Insert contact server logic here
#   })
# }
