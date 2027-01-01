#' The ***propose*** user interface
#'
#' @description
#' Builds the app's navbar UI. With `static_home = TRUE` it builds the same
#' navbar and Home tab with every other page left empty: that version is
#' rendered to static HTML at build time and served as the site's static Home
#' page (`index.html`), which shows instantly and starts the full app in the
#' background (see `www/js/home.js`). Building both from this one function keeps
#' the static Home page identical to the app's Home tab.
#'
#' @param static_home A `logical` scalar: `FALSE` (default) for the app, `TRUE`
#' for the static Home page.
#'
#' @return A [bslib::page_navbar()] UI definition.
#' @keywords internal
#' @importFrom shiny actionButton actionLink br div h1 hr HTML img p tagList
#' @importFrom shiny tags
#' @importFrom bslib bs_theme card card_header layout_column_wrap nav_menu
#' @importFrom bslib nav_panel nav_panel_hidden page_navbar
#' @importFrom bsicons bs_icon
#' @importFrom brand.yml read_brand_yml
propose_ui <- function(static_home = FALSE) {
  page_navbar(
    title = actionLink(
      inputId = "go_home",
      label = tags$img(
        src = "images/logos/name_logo.png",
        height = "40px",
        alt = "Propose logo"
      ),
      style = "color: inherit; text-decoration: none;"
    ),
    window_title = "Propose",
    theme = bs_theme(brand = TRUE),
    id = "navbarid",
    fillable = FALSE,
    header = tagList(
      # the case studies' hidden pages (nav_panel_hidden()) otherwise leave a
      # blank item in the Docs menu
      tags$style("#navbarid .dropdown-menu a[disabled] { display: none; }"),
      if (static_home) home_header() else app_header()
    ),
    nav_panel(
      title = "Home",
      icon = bs_icon("house"),

      # hero Section
      div(
        class = "bg-light p-5 rounded-lg m-3 text-center",
        img(
          src = "images/logos/hex_logo.png",
          style = "height: 180px; margin-bottom: 2rem; filter: drop-shadow(0 5px
            15px rgba(0,0,0,0.1));"
        ),
        h1("Control Pandemics Early", class = "display-4"),
        p(
          propose_name(),
          " is a web interface for modelling targeted individual-level
            interventions for infectious disease outbreak control.",
          class = "lead"
        ),
        hr(class = "my-4"),
        br(),
        # two entry points to Explore and Compage pages
        tags$head(tags$style(HTML(" .home-cta { background-color: transparent;
          color: #000080; border: 2px solid #000080; padding: 8px 28px;
          transition: background-color .15s ease-in-out, color .15s ease-in-out;
          } .home-cta:hover, .home-cta:focus { background-color: #000080; color:
          #fff; } "))),
        div(
          class = "d-flex justify-content-center align-items-center flex-wrap
            gap-3",
          actionButton(
            "go_explore",
            "Start Exploring",
            class = "btn-lg home-cta"
          ),
          actionButton(
            "go_compare",
            "Start Comparing",
            class = "btn-lg home-cta"
          )
        )
      ),
      # Feature Cards
      layout_column_wrap(
        width = 1 / 2,
        card(
          card_header(bs_icon("shield-check"), "Built by epidemiologists"),
          tags$p("Built by epidemiologists with experience working on: COVID-19,
            Ebola, Mpox and more."),
          tags$p("The simulation model has been peer-reviewed and was used to
            inform the COVID-19 response.")
        ),
        card(
          card_header(bs_icon("graph-up"), "Gain Insights"),
          tags$p(
            "Out of the box structured analyses and visualisations provided
            in ",
            propose_name(),
            " enable quick scientific and policy-relevant insights"
          )
        )
      ),
      # Docs banner
      tags$div(
        style = "background: linear-gradient(90deg, #000080 0%, #3949ab 50%,
                 #5c6bc0 100%); color: white; padding: 3rem 2rem; margin-top:
                 3rem; display: flex; align-items: center; justify-content:
                 center; gap: 1.5rem; flex-wrap: wrap; text-align: center;",
        bs_icon("book", size = "3rem"),
        tags$div(
          style = "text-align: left;",
          tags$p(
            "New to ", propose_name("?"),
            class = "mb-1",
            style = "font-size: 1.25rem; font-weight: 300;"
          ),
          actionLink(
            "go_manual",
            tagList("Read the manual ", bs_icon("arrow-right")),
            style = "color: white; font-weight: 600; font-size: 1.1rem;
              text-decoration: underline;"
          )
        )
      ),
      tags$div(
        class = "text-center",
        style = "margin-top: 3rem;",
        tags$h2("Pre-packaged outbreak analyses"),
        tags$p(
          "Analyses configured to tackle specific outbreak response questions.",
          class = "lead text-muted"
        )
      ),
      tags$div(
        style = "display: grid; grid-template-columns: 1fr 1fr; gap: 0;
                 margin-top: 1.5rem;",
        # first-row-left: colour block
        tags$div(
          style = "background-color: #CBD8C3; min-height: 220px;"
        ),
        # first-row-right: contact tracing effectiveness link block
        actionLink(
          "go_tracing_effectiveness",
          tagList(
            bs_icon("people", size = "3rem"),
            tags$span(
              tagList(
                "Effectiveness of contact tracing ",
                bs_icon("arrow-right")
              ),
              style = "font-weight: 600; font-size: 1.6rem;"
            )
          ),
          style = "background-color: #111111; color: white;
                   min-height: 220px; display: flex; flex-direction: column;
                   align-items: center; justify-content: center; gap: 0.75rem;
                   padding: 1.5rem; text-align: center; text-decoration: none;"
        ),
        # second-row-left: contact tracing strategies link block
        actionLink(
          "go_tracing_strategies",
          tagList(
            bs_icon("diagram-3", size = "3rem"),
            tags$span(
              tagList("Contact tracing strategies ", bs_icon("arrow-right")),
              style = "font-weight: 600; font-size: 1.6rem;"
            )
          ),
          style = "background-color: #111111; color: white;
                   min-height: 220px; display: flex; flex-direction: column;
                   align-items: center; justify-content: center; gap: 0.75rem;
                   padding: 1.5rem; text-align: center; text-decoration: none;"
        ),
        # second-row-right: colour block
        tags$div(
          style = "background-color: #EADFC9; min-height: 220px;"
        ),
        # third-row-left: colour block
        tags$div(
          style = "background-color: #F7F4EB; min-height: 220px;"
        ),
        # third-row-right: outbreak size & length link block
        actionLink(
          "go_outbreak_size",
          tagList(
            bs_icon("bar-chart-line", size = "3rem"),
            tags$span(
              tagList("Outbreak size & length ", bs_icon("arrow-right")),
              style = "font-weight: 600; font-size: 1.6rem;"
            )
          ),
          style = "background-color: #111111; color: white;
                   min-height: 220px; display: flex; flex-direction: column;
                   align-items: center; justify-content: center; gap: 0.75rem;
                   padding: 1.5rem; text-align: center; text-decoration: none;"
        )
      ),
      # Case studies banner
      tags$div(
        style = "background-color: #D07A5E;
                 color: white;
                 padding: 3rem 2rem;
                 margin-top: 3rem;
                 display: flex;
                 flex-direction: column;
                 align-items: center;
                 justify-content: center;
                 gap: 0.75rem;
                 text-align: center;",
        bs_icon("globe-americas", size = "3rem"),
        tags$p(
          "Real-world targeted intervention strategies for infectious disease
            outbreaks",
          class = "mb-2",
          style = "font-size: 1.25rem; font-weight: 300; max-width: 700px;"
        ),
        actionLink(
          "go_case_singapore",
          tagList("Singapore COVID-19 ", bs_icon("arrow-right")),
          style = "color: white; font-weight: 600; font-size: 1.1rem;
            text-decoration: underline;"
        ),
        actionLink(
          "go_case_england",
          tagList("England COVID-19 ", bs_icon("arrow-right")),
          style = "color: white; font-weight: 600; font-size: 1.1rem;
            text-decoration: underline;"
        )
      )
    ),
    nav_panel(
      title = "Explore",
      icon = bs_icon("sliders"),
      if (!static_home) explore_ui("explore")
    ),
    nav_panel(
      title = "Compare",
      icon = bs_icon("layers"),
      if (!static_home) compare_ui("compare")
    ),
    nav_menu(
      title = "Analyses",
      icon = bs_icon("graph-up-arrow"),
      nav_panel(
        title = "Tracing Effectiveness",
        if (!static_home) tracing_effectiveness_ui("tracing_effectiveness")
      ),
      nav_panel(
        title = "Tracing Strategies",
        if (!static_home) tracing_strategies_ui("tracing_strategies")
      ),
      nav_panel(
        title = "Outbreak Size & Length",
        if (!static_home) outbreak_size_ui("outbreak_size")
      )
    ),
    # do.call() passes each element of the list to nav_menu() as an argument
    do.call(nav_menu, c(
      list(
        title = "Docs",
        icon = bs_icon("book"),
        nav_panel(
          title = tagList(propose_name(), " manual"),
          value = "manual",
          if (!static_home) manual_ui("manual")
        ),
        nav_panel(
          title = "FAQs",
          if (!static_home) faq_ui("faq")
        ),
        nav_panel(
          title = "Case studies",
          if (!static_home) case_studies_ui("case_studies")
        ),
        nav_panel(
          title = tagList(ringbp_name(), " vignettes"),
          value = "ringbp vignettes",
          if (!static_home) docs_ui("docs")
        )
      ),
      # each case study's page: not listed in the menu, as the Case studies page
      # links to them
      lapply(CASE_STUDIES, function(case_study) {
        nav_panel_hidden(
          case_study$page,
          if (!static_home) case_study_ui(case_study$page, case_study$file)
        )
      })
    )),
    nav_menu(
      title = "About",
      # differs from the value of the About page below, which links open by name
      value = "about_menu",
      icon = bs_icon("info-square"),
      nav_panel(
        title = tagList("About ", propose_name()),
        value = "About",
        if (!static_home) about_ui("about")
      ),
      nav_panel(
        title = "Citation",
        if (!static_home) citation_ui("citation")
      ),
      nav_panel(
        title = "Funding",
        if (!static_home) funding_ui("funding")
      ),
      nav_panel(
        title = "Contact Us",
        if (!static_home) contact_ui("contact")
      )
    ),
    footer = app_footer()
  )
}

#' Page footer for the app and the static Home page
#'
#' @description
#' The ***propose*** logo and links to every page, grouped under the same
#' headings as the navbar, above the copyright line and a link to the source
#' code. Each link holds the name of the page it opens (its `value` in the
#' navbar) in its `data-value`. In the app a click sends that name to the
#' server as `input$requested_tab` (see [app_header()]); on the static Home page
#' `www/js/home.js` opens the app on that page.
#'
#' @return A `<footer>` [htmltools::tag].
#' @keywords internal
#' @importFrom shiny img tagList tags
#' @importFrom bsicons bs_icon
app_footer <- function() {
  # one element per column: its headings, each with its links, as the page's
  # name in the navbar = the text shown
  columns <- list(
    list(
      Explore = list(Explore = "Explore"),
      Compare = list(Compare = "Compare")
    ),
    list(
      Analyses = list(
        "Tracing Effectiveness" = "Tracing Effectiveness",
        "Tracing Strategies" = "Tracing Strategies",
        "Outbreak Size & Length" = "Outbreak Size & Length"
      )
    ),
    list(
      Docs = list(
        manual = tagList(propose_name(), " manual"),
        FAQs = "FAQs",
        "Case studies" = "Case studies",
        "ringbp vignettes" = tagList(ringbp_name(), " vignettes")
      )
    ),
    list(
      About = list(
        About = tagList("About ", propose_name()),
        Citation = "Citation",
        Funding = "Funding",
        "Contact Us" = "Contact Us"
      )
    )
  )

  # a heading with its list of links
  link_group <- function(heading, links) {
    tags$div(
      tags$h2(
        class = "h6 fw-bold mb-2",
        style = "font-variant: small-caps; font-size: 1.15rem;",
        heading
      ),
      tags$ul(
        class = "list-unstyled mb-0",
        lapply(names(links), function(page) {
          tags$li(
            class = "mb-1",
            tags$a(
              href = page_address(page),
              class = "open-page link-secondary text-decoration-none",
              `data-value` = page,
              links[[page]]
            )
          )
        })
      )
    )
  }

  tags$footer(
    class = "border-top mt-5 px-3 pt-4 pb-3",
    tags$div(
      class = "row gy-3",
      tags$div(
        class = "col-12 col-lg-3 align-self-center",
        img(
          src = "images/logos/name_logo.png",
          height = "80px",
          alt = "Propose logo"
        )
      ),
      lapply(columns, function(column) {
        tags$div(
          class = "col-6 col-md-3 col-lg d-flex flex-column gap-3",
          Map(link_group, names(column), column, USE.NAMES = FALSE)
        )
      })
    ),
    tags$div(
      class = "border-top mt-4 pt-3 text-center",
      style = "color: #888;",
      tags$p("\u00A9 2026-2027 ", propose_name(), " project."),
      tags$p("Powered by ", ringbp_name()),
      tags$a(
        href = "https://github.com/joshwlambert/propose",
        bs_icon("github", size = "2rem", title = "View source on GitHub"),
        style = "color: #24292e; text-decoration: none;"
      )
    )
  )
}

#' Page header for the app
#'
#' @description
#' The app's own scripts: scrolling to the top on page changes, colouring a
#' value box from the server (the ***Explore*** page's probability of
#' control value box), opening the page an `open-page` link asks
#' for (the footer's and the case studies'), moving between the pages of the
#' manual, and
#' `www/js/embed.js`, which lets the app run inside the static Home page (it
#' reports when the app is ready, opens the page the static Home page asks
#' for, and returns to the static Home page from the app's Home link).
#'
#' @return A [htmltools::tagList()].
#' @keywords internal
#' @importFrom shiny HTML tagList tags
app_header <- function() {
  tagList(
    tags$script(HTML(
      "Shiny.addCustomMessageHandler('scrollToTop', function(x) {
         window.scrollTo(0, 0);
       });
       // colour a value box from the server, with white text (used for the
       // Explore page's probability of control value box); dropping bslib's
       // 'default' value box theme also drops its gradient icon fill, so the
       // icon turns white with the text
       Shiny.addCustomMessageHandler('colourValueBox', function(x) {
         var el = document.getElementById(x.id);
         el.classList.remove('default');
         el.style.backgroundColor = x.colour;
         el.style.color = '#fff';
       });
       // links to other pages (footer, case studies): ask the server to open
       // the page
       document.addEventListener('click', function(e) {
         var link = e.target.closest('.open-page');
         if (!link) return;
         e.preventDefault();
         Shiny.setInputValue('requested_tab', link.getAttribute('data-value'),
           { priority: 'event' });
       });
       // previous and next page links in the manual: open that page in the
       // manual's menu (data-menu) and scroll to the top
       document.addEventListener('click', function(e) {
         var link = e.target.closest('.manual-page-link');
         if (!link) return;
         e.preventDefault();
         var menu = document.getElementById(link.getAttribute('data-menu'));
         var page = link.getAttribute('data-value');
         var item = Array.prototype.find.call(
           menu.querySelectorAll('a[data-value]'),
           function(a) { return a.getAttribute('data-value') === page; }
         );
         if (item) {
           item.click();
           window.scrollTo(0, 0);
         }
       });
       // Bootstrap opens a navbar menu when a page in it is opened by a link
       // elsewhere, leaving the menu over the page, so close it
       $(document).on('shown.bs.tab', function() {
         $('#navbarid .dropdown-menu, #navbarid .dropdown-toggle')
           .removeClass('show');
         $('#navbarid [aria-expanded]').attr('aria-expanded', 'false');
       });"
    )),
    tags$script(src = "js/embed.js"),
    # interactive plots: Observable Plot (https://observablehq.com/plot/),
    # which is built on D3, so D3 must load first
    tags$script(src = "lib/d3-7.9.2.min.js"),
    tags$script(src = "lib/plot-0.6.19.umd.min.js"),
    # propose's own interactive plot code, which uses the two libraries above
    tags$script(src = "js/propose_plots.js"),
    # the Export results reports, which redraw charts with propose_plots.js
    tags$script(src = "js/propose_export.js"),
    # the progress bar shown while outbreaks are simulated, with Cancel
    tags$script(src = "js/propose_progress.js")
  )
}

#' Page header for the static Home page
#'
#' @description
#' The static Home page's stylesheet and script (`www/css/home.css`,
#' `www/js/home.js`), which start the app in a hidden frame and reveal it when
#' a page is chosen.
#'
#' @return A [htmltools::tagList()].
#' @keywords internal
#' @importFrom shiny tagList tags
home_header <- function() {
  tagList(
    tags$link(rel = "stylesheet", href = "css/home.css"),
    tags$script(src = "js/home.js")
  )
}
