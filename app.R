library(shiny)
library(shinyFeedback)
library(bslib)
library(bsicons)
library(ringbp)
library(tinyplot)
library(bibtex)
library(waiter)

ui <- propose_ui()

server <- function(input, output, session) {

  # open the page the static Home page (index.html) asks for, when the app
  # runs inside it (see www/embed.js)
  observeEvent(input$requested_tab, {
    updateTabsetPanel(session, "navbarid", selected = input$requested_tab)
    session$sendCustomMessage("scrollToTop", TRUE)
  })

  # make Shiny name a link to homepage
  observeEvent(input$go_home, {
    updateTabsetPanel(session, "navbarid", selected = "Home")
  })

  # logic to switch tabs when the Hero button is clicked
  observeEvent(input$go_explore, {
    updateTabsetPanel(session, "navbarid", selected = "Explore")
    session$sendCustomMessage("scrollToTop", TRUE)
  })

  observeEvent(input$go_compare, {
    updateTabsetPanel(session, "navbarid", selected = "Compare")
    session$sendCustomMessage("scrollToTop", TRUE)
  })

  # logic to jump to the manual from the Home page docs banner
  observeEvent(input$go_manual, {
    updateTabsetPanel(session, "navbarid", selected = "manual")
    session$sendCustomMessage("scrollToTop", TRUE)
  })

  # logic to jump to the contact tracing effectiveness page from the Home page
  observeEvent(input$go_tracing_effectiveness, {
    updateTabsetPanel(session, "navbarid", selected = "Tracing Effectiveness")
    session$sendCustomMessage("scrollToTop", TRUE)
  })

  # logic to jump to the contact tracing strategies page from the Home page
  observeEvent(input$go_tracing_strategies, {
    updateTabsetPanel(session, "navbarid", selected = "Tracing Strategies")
    session$sendCustomMessage("scrollToTop", TRUE)
  })

  # logic to jump to the outbreak size & length page from the Home page
  observeEvent(input$go_outbreak_size, {
    updateTabsetPanel(session, "navbarid", selected = "Outbreak Size & Length")
    session$sendCustomMessage("scrollToTop", TRUE)
  })

  # logic to jump to the case study pages from the Home page
  observeEvent(input$go_case_singapore, {
    updateTabsetPanel(session, "navbarid", selected = "COVID-19 Singapore")
    session$sendCustomMessage("scrollToTop", TRUE)
  })
  observeEvent(input$go_case_england, {
    updateTabsetPanel(session, "navbarid", selected = "COVID-19 England")
    session$sendCustomMessage("scrollToTop", TRUE)
  })

  explore_server("explore")
  compare_server("compare")
  tracing_effectiveness_server("tracing_effectiveness")
  tracing_strategies_server("tracing_strategies")
  outbreak_size_server("outbreak_size")
  about_server("about")
  citation_server("citation")
  manual_server("manual", session)
}

shinyApp(ui = ui, server = server)
