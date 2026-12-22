#' Shiny UI for ***Manual*** page
#'
#' @inheritParams shiny::moduleServer
#'
#' @return Output from [shiny::tagList()].
#' @keywords internal
#' @importFrom shiny actionLink div h2 h3 h4 h5 HTML img NS p tagList tags
#' @importFrom bslib nav_panel navset_pill_list
#' @importFrom bsicons bs_icon
#' @importFrom bibtex read.bib
manual_ui <- function(id) {
  ns <- NS(id)

  tagList(
    page_title("Manual"),
    # the previous and next page links at the bottom of each page
    tags$style(
      ".manual-page-nav { display: flex; justify-content: space-between;
         gap: 1rem; margin-top: 2.5rem; padding-top: 1rem;
         border-top: 1px solid var(--bs-border-color); }
       .manual-page-nav a { display: flex; align-items: center; gap: 0.25em;
         min-height: 44px; padding: 0.25rem 0.5rem;
         color: var(--bs-secondary-color); text-decoration: none; }
       .manual-page-nav a:hover { color: var(--bs-link-hover-color); }
       .manual-page-nav .bi { font-size: 2rem; flex-shrink: 0; }
       .manual-page-nav .manual-page-direction { display: block;
         font-size: 0.8rem; text-transform: uppercase;
         letter-spacing: 0.05em; }
       .manual-page-nav .manual-page-next { text-align: right; }"
    ),
    # This creates the vertical sidebar layout
    navset_pill_list(
      # the previous and next page links find the menu by this id
      id = ns("pages"),
      widths = c(3, 9), # Left column width (3) and right column width (9)

      "Overview",
      nav_panel(
        "Overview",
        h2("Overview"),
        div(
          class = "alert alert-info d-flex align-items-center",
          role = "alert",
          bs_icon("info-circle-fill"),
          tags$span(
            class = "ms-2",
            propose_name(), " is currently in development. New features
                    and improvements are being implemented continuously, so some
                    pages and options may change between releases."
          )
        ),
        p(propose_name(), " is a public health decision support tool for early
                  infectious disease outbreak response. It lets you explore how
                  the characteristics of a pathogen and the public health
                  response together determine whether an emerging outbreak can
                  be brought under control."),
        p("The rest of this manual walks through each page in turn."),
        tags$hr(style = "margin-top: 2.5rem;"),
        h3("The epidemic model"),
        p(
          "Under the hood, ", propose_name(), " runs the ", ringbp_name(),
          " branching process model, which simulates outbreaks as chains of
                  transmission between individuals. Each infectious individual
                  is either in the ", HTML("<em>community</em>,"), " where they
                  transmit freely, or ", HTML("<em>isolated</em>,"), " where
                    onward transmission is reduced. Interventions such as case
                    isolation, contact tracing and quarantine act to move
                    individuals into isolation, and thereby interrupt
                    transmission."
        ),
        tags$figure(
          style = "text-align: center; margin: 1.5rem 0;",
          div(
            style = "display: flex; align-items: center;
                      justify-content: center; gap: 1.5rem; flex-wrap: wrap;",
            img(
              src = "images/logos/hex_logo.svg",
              alt = "propose hex logo",
              style = "width: 130px; height: auto;"
            ),
            bs_icon("link", style = "font-size: 3.5rem; color: #6c757d;"),
            img(
              src = "images/logos/ringbp_hex_logo.svg",
              alt = "ringbp hex logo",
              style = "width: 130px; height: auto;"
            )
          ),
          tags$figcaption(
            "Powered by the ", ringbp_name(), " epidemic model,
                    implemented as an ",
            # nolint next: line_length_linter.
            HTML('<a href="https://epiforecasts.io/ringbp/" target="_blank" rel="noopener noreferrer">R package</a>.'),
            style = "font-size: 0.875rem; color: #6c757d; margin-top: 0.5rem;"
          )
        ),
        p(
          "The parameterisation of the epidemic model in ", propose_name(),
          " is deliberately simple. Alongside the pathogen's transmissibility
                  and the delays in the response, you can control the proportion
                  of cases that are asymptomatic and how much they transmit, and
                  the proportion of transmission that happens before symptom
                  onset (presymptomatic transmission). These matter because
                  asymptomatic and presymptomatic transmission can make an
                  outbreak difficult to control with targeted interventions such
                  as case isolation and contact tracing, which rely on
                  identifying cases through their symptoms."
        ),
        tags$hr(style = "margin-top: 2.5rem;"),
        h3("What you can do with ", propose_name()),
        p("There are currently three main features:"),
        tags$ul(
          tags$li(
            tags$b("Explore"), " a single outbreak scenario in detail: setting
                          pathogen and intervention parameters, simulating
                          outbreaks and visualising the results (the ",
            tags$em("Explore"), " page)."
          ),
          tags$li(tags$b("Compare"), " several scenarios against each other:
                          layering scenarios that differ in the pathogen, in the
                          response, or in both, and reading off how their
                          epidemic dynamics and their chances of control differ
                          (the ", tags$em("Compare"), " page)."),
          tags$li(
            tags$b("Analyse"), " how outbreak outcomes change across
                          a range of conditions: the effectiveness of
                          contact tracing, different contact tracing
                          strategies, and the distribution of outbreak size
                          and length (the ", tags$em("Analyses"), " menu)."
          )
        ),
        tags$hr(style = "margin-top: 2.5rem;"),
        h3("Open source and collaborative"),
        p("Both ", propose_name(), " and ", ringbp_name(), " are open-source
                  projects, developed collaboratively with academics and public
                  health professionals. Being open-source means the underlying
                  code and epidemic model are freely available to inspect, use
                  and build on, which makes the results transparent and
                  reproducible and allows the methods to be independently
                  scrutinised. Developing the projects collaboratively keeps
                  them grounded in the real needs of outbreak response: input
                  from public health professionals helps ensure the tools answer
                  practically useful questions, while academic collaboration
                  keeps the science rigorous and up to date. Together this
                  builds trust in the tools and lets the wider community
                  contribute improvements. Both projects are hosted on GitHub,
                  where you can browse the source code, report issues and
                  contribute."),
        manual_page_nav(ns, "Overview")
      ),
      "Getting Started",
      nav_panel(
        "Quick Start",
        h2("Quick Start"),
        p(
          "When you first open ", propose_name(), " you land on the ",
          tags$em("Home"), " page. From here you can jump straight into
                  the ", tags$em("Explore"), " page by clicking the ",
          tags$b("'Start Exploring'"), " button, or use the navigation
                  bar at the top of the page to move around the app."
        ),
        h3("Finding your way around", style = "margin-top: 2.5rem;"),
        p("The navigation bar at the top of the page groups the app into
                  a few areas:"),
        tags$ul(
          tags$li(tags$b("Home"), ": the home page, with the
                          'Start Exploring' and 'Start Comparing' buttons and
                          shortcut tiles into the rest of the app."),
          tags$li(tags$b("Explore"), ": the main page for setting up,
            simulating and visualising a single outbreak scenario."),
          tags$li(
            tags$b("Compare"), ": the same controls as ",
            HTML("<em>Explore</em>,"), " but for building up several
                          scenarios and simulating them together, so their
                          epidemic dynamics and chances of control can be read
                          side by side."
          ),
          tags$li(
            tags$b("Analyses"), ": a drop-down menu of pre-packaged
                          analyses that each tackle a specific outbreak-response
                          question: ",
            HTML("<em>Tracing Effectiveness</em>, <em>Tracing
                          Strategies</em>, and <em>Outbreak Size &amp;
                          Length</em>.")
          ),
          tags$li(tags$b("Docs"), ": a drop-down menu containing this
                          manual, answers to common questions (FAQs), real-world
                          COVID-19 case studies, and the ", ringbp_name(), "
                          documentation."),
          tags$li(
            tags$b("About"), ": a drop-down menu containing background on the
                          project, how to cite the tool, details of the funders,
                          and how to get in touch."
          )
        ),
        p("If the navigation bar items are not shown (for example on a narrow
                  screen), click the navbar toggler (\u2630) to reveal them."),
        h3("Shortcuts from the Home page", style = "margin-top: 2.5rem;"),
        p(
          "The ", tags$em("Home"), " page also has shortcuts into the rest of
                  the app: buttons opening the ", tags$em("Explore"), " and ",
          tags$em("Compare"), " pages, tiles that launch each of the
                  pre-packaged analyses, links to the COVID-19 case studies, and
                  a banner linking to this manual. These lead to the same pages
                  as the navigation-bar menus."
        ),
        h3("Where to go next", style = "margin-top: 2.5rem;"),
        p("If you are new to ", propose_name(","), " a good place to start
                  is the ", tags$em("Explore"), " page, described in the next
                    section of this manual. Once you are comfortable setting up
                    and simulating outbreaks there, the ",
          tags$em("Compare"), " page
                      lets you weigh several of them against each other, and the
                      pre-packaged ", tags$em("Analyses"), " are a natural next
                  step."),
        manual_page_nav(ns, "Quick Start")
      ),
      nav_panel(
        "Explore outbreak scenarios",
        h2("Using the Explore page"),
        h5("Understand how to explore outbreak scenarios in ", propose_name()),
        p("Once you are on the Explore page you can set up outbreak
                  scenarios by specifying the characteristics (parameters) of
                  the pathogen and the intervention, and then simulate
                  outbreaks and explore the results."),
        tags$figure(
          style = "text-align: center; margin: 1.5rem 0;",
          img(
            src = "images/manual/explore_workflow.png",
            style = "max-width: 80%; height: auto; padding: 1rem;"
          ),
          tags$figcaption(
            "Typical workflow for outbreak exploration.",
            style = "font-size: 0.875rem; color: #6c757d; margin-top: 0.5rem;"
          )
        ),
        h3("Select Pathogen", style = "margin-top: 2.5rem;"),
        p(
          "A good way to start using the Explore page is to choose a
                  preset from the ", tags$em("Select Pathogen Parameters"),
          " menu. Each named pathogen populates the parameters with
                  values representative of that pathogen, drawn from estimates
                  published in the literature. ", propose_name(), " currently
                  includes presets for:"
        ),
        tags$ul(
          tags$li(tags$b("Disease X"), ": not a specific pathogen;
                          see below."),
          tags$li(tags$b("COVID-19"), ": Wild-type, Alpha, Delta and
                          Omicron variants."),
          tags$li(HTML("<b>SARS</b>.")),
          tags$li(HTML("<b>MERS</b>.")),
          tags$li(tags$b("Ebola"), ": Zaire and Sudan species."),
          tags$li(HTML("<b>Marburg</b>.")),
          tags$li(tags$b("Influenza"), ": H5N1, H1N1pdm and H7N9
                          subtypes."),
          tags$li(HTML("<b>Meningitis B</b>.")),
          tags$li(HTML("<b>Andes (Hanta)virus</b>."))
        ),
        p(
          "By default, the chosen pathogen is ",
          HTML("<em>Disease X</em>."), " Unlike the named presets
                  above, it is not based on a specific pathogen: its
                  parameters are sensible generic starting values, chosen to
                  give you a reasonable scenario to start exploring and
                  modifying. They are not a consensus of expert opinion, and
                  not a prediction of a future pandemic's characteristics.
                  See the FAQs page for more."
        ),
        p("The pathogen and intervention parameters are grouped. By
                  clicking on, for example, 'Pathogen transmissibility'
                  it will expand and allow you to change those parameters. All
                  groups of parameters expand once clicked, and will minimise if
                  clicked again."),
        p("If you want to reset the parameters in the Explore page back to their
                  default values you can click the 'Reset Defaults' button. This
                  resets the chosen pathogen to 'Disease X' and resets the
                  pathogen, intervention, and simulation control parameters back
                  to their default values."),
        h3("Toggle Parameters", style = "margin-top: 2.5rem;"),
        p(
          "The Explore page sidebar is set up to let you modify every aspect of
                  the epidemic model. The top of the sidebar has two
                  always-visible sliders (number of replicates and initial
                  cases), and the rest of the sidebar is organised into three
                  collapsible groups: ",
          HTML("<em>Pathogen Parameters</em>, <em>Intervention Parameters</em>,
                  and <em>Simulation Control Parameters</em>."),
          " Each panel within
                  a group expands when clicked and minimises when clicked again,
                  so you can focus on the parameters you're actively editing."
        ),
        p(tags$b("A note on inline validation."), " Some inputs (for example
                  R0 values, percentages, and simulation caps) are checked as
                  you type. If you enter a value that isn't allowed (e.g. a
                  negative R0, or a percentage outside [0, 100]) the field is
                  highlighted and a short error message appears beneath it. Fix
                  the value before clicking 'Simulate outbreak'."),
        h4("Basic and Advanced modes", style = "margin-top: 1.5rem;"),
        p(
          "Some parameter panels, pathogen transmissibility and the delay
            distributions (incubation period and onset-to-isolation),
            offer a ",
          tags$em("User mode"), " toggle with ", tags$b("Basic"),
          " and ", tags$b("Advanced"), " options."
        ),
        tags$ul(
          tags$li(tags$b("Basic"), " mode asks for a small number of intuitive
                          quantities. For transmissibility you set an average
                          number of secondary infections (R0), an R0 for
                          isolated cases, and a transmission-variability level
                          (homogeneous, moderate or high) that controls how much
                          superspreading occurs. For a delay you set an average
                          number of days and a variability level (low, moderate
                          or high)."),
          tags$li(tags$b("Advanced"), " mode exposes the full underlying
                          distributions. For transmissibility you choose an
                          offspring distribution (Negative Binomial, Poisson or
                          Geometric) and its parameters separately for community
                          and isolated cases, and can optionally give
                          asymptomatic cases a different transmissibility. For a
                          delay you choose a distribution family (Lognormal,
                          Gamma or Weibull) and set its parameters.")
        ),
        p("Basic mode is a good starting point; switch to Advanced when you
                  need finer control over the shape of a distribution."),
        h4(
          "Top of sidebar: replicates and initial cases",
          style = "margin-top: 1.5rem;"
        ),
        p(tags$em("Number of simulation replicates"), " controls how many
                  independent outbreaks are simulated. More replicates give a
                  smoother estimate of the probability of outbreak control and
                  tighter confidence intervals, at the cost of longer run times.
                  ", tags$em("Number of initial cases"), " controls how many
                  infectious individuals seed each outbreak."),
        h4("Pathogen Parameters", style = "margin-top: 1.5rem;"),
        p("These describe the disease being modelled. They're what change
                  when you pick a preset from 'Select Pathogen Parameters'."),
        tags$ul(
          tags$li(
            tags$b("Pathogen transmissibility."),
            " Controls how many secondary cases each infectious individual
                          produces, set separately for cases in the ",
            tags$em("community"), " and cases that are ",
            HTML("<em>isolated</em>."), " In Basic mode you set an R0 and a
              transmission-variability level; in Advanced mode you choose an
              offspring distribution (Negative Binomial, Poisson or Geometric)
              and, for the Negative Binomial, a dispersion parameter ",
            HTML("(<em>k</em>)"), " where
                smaller values mean more superspreading."
          ),
          tags$li(
            tags$b("Incubation period."),
            " The delay between infection and symptom onset. In Basic mode you
                          set an average and a variability level; in Advanced
                          mode you choose a distribution (Lognormal, Gamma or
                          Weibull) and set its parameters."
          ),
          tags$li(
            tags$b("Symptom event probabilities."),
            " The percentage of cases that are asymptomatic, and the percentage
                          of transmission that happens before symptom onset
                          (presymptomatic transmission). Both are entered as
                          percentages between 0 and 100."
          )
        ),
        h4("Intervention Parameters", style = "margin-top: 1.5rem;"),
        p(
          "These describe how the public health response tries to control
                  transmission. They sit behind an ", tags$em("Isolate cases"),
          " switch: when it is off no cases are isolated and no
                  intervention is active; turn it on to reveal the controls
                  below."
        ),
        tags$ul(
          tags$li(
            tags$b("Onset-to-isolation delay."),
            " The delay between a person developing symptoms and being isolated.
                          As with the incubation period, Basic mode takes an
                          average and a variability level, while Advanced mode
                          takes a distribution family (Lognormal, Gamma or
                          Weibull) and its parameters. Shorter delays mean
                          faster isolation and typically better control."
          ),
          tags$li(
            tags$b("Contact tracing."),
            " The percentage of a symptomatic case's contacts that are
                          successfully traced (0 - 100). Higher values
                          represent
                          more effective contact tracing systems."
          ),
          tags$li(
            tags$b("Quarantine."),
            " Tick this box to quarantine traced contacts, preventing onward
                          transmission before symptom onset. Leave it unticked
                          to model isolation of symptomatic cases only."
          ),
          tags$li(
            tags$b("Test sensitivity."),
            " The proportion of symptomatic cases that test positive
                          and therefore isolate (0 - 1). At the default of 1
                          every symptomatic case that is tested isolates; lower
                          values mean some cases return a false negative and
                          are not isolated through testing."
          ),
          tags$li(
            tags$b("NPI activation day."),
            " The day of the outbreak on which interventions become
                          active. Before this day no cases are isolated through
                          testing and no contacts are traced, representing the
                          delay before a response can be mounted. A value of 0
                          means interventions are active immediately."
          )
        ),
        h4("Simulation Control Parameters", style = "margin-top: 1.5rem;"),
        p("These control how each simulation is run, independent of the
                  disease or intervention."),
        tags$ul(
          tags$li(
            tags$b("Maximum number of days."),
            " A simulation stops once it reaches this many days.
                          The default is 100. Increase this if you want to
                          simulate longer outbreaks."
          ),
          tags$li(
            tags$b("Maximum number of cases."),
            " A simulation stops once it reaches this many cases.
                          This prevents a single runaway outbreak from taking
                          a long time to finish."
          ),
          tags$li(
            tags$b("Seed for simulation model."),
            " Leave blank for a different random seed each run, or
                          set a number to make the result reproducible.
                          Running the same parameters with the same seed will
                          produce the same outbreaks."
          )
        ),
        h3("Preview parameter distributions", style = "margin-top: 2.5rem;"),
        p("Above the results, the ", tags$em("Show simulation parameter
                  distributions"), " panel lets you preview the distributions
                  implied by your current parameter choices before you simulate.
                  It has tabs for the offspring distribution, the incubation
                  period, the onset-to-isolation delay and presymptomatic
                  transmission, so you can check that each looks sensible."),
        p("These distribution previews update in real time as you change the
                  parameters, so you do not need to click 'Simulate outbreak' to
                  refresh them. The 'Simulate outbreak' button is only needed to
                  update the outbreak plots and metrics."),
        h3("Simulate Outbreak", style = "margin-top: 2.5rem;"),
        p("The simulation is not automatically run when the parameter
                  values are changed. Once all the parameter values are set to
                  desired values, click 'Simulate outbreak' to run the
                  simulation model and produce results."),
        p("While the simulation runs, a progress bar shows how many outbreaks
                  have been simulated and an estimate of the time left. With
                  few replicates (e.g. 5, the default) it only appears briefly;
                  the more replicates, the longer the simulation takes."),
        p("Click 'Cancel' on the progress bar to stop the simulation. It stops
                  after the outbreaks being simulated at the time, usually
                  within a few seconds, and the previous results stay on the
                  page."),
        h3("Explore results", style = "margin-top: 2.5rem;"),
        p(
          "Currently ",
          propose_name(),
          " visualises two aspects of the outbreaks:"
        ),
        tags$ul(
          tags$li("Cumulative cases"),
          tags$li("Weekly cases")
        ),
        p("and two types of data visualisations for each aspect of outbreak
                  data:"),
        tags$ul(
          tags$li("Individual outbreak trajectories, each coloured green if the
                          outbreak was controlled and red if it was not"),
          tags$li("Mean and CI across outbreak replicates")
        ),
        p("The results from an outbreak simulation can be visualised using each
                  setting without having to rerun the simulation. Simply click
                  on the 'Trajectories' (default) or 'Mean & CI' button, and the
                  'Cumulative' (default) or 'Weekly cases' tab to explore each
                  data visualisation."),
        p("The probability of outbreak control (extinction) is also calculated,
                  and shown in the value box above the figure. This tells you
                  what proportion of the simulated outbreak replicates did not
                  sustain human-to-human transmission until the end of the
                  simulation. A 95% confidence interval is shown beneath the
                  value, reflecting the uncertainty in this estimate from the
                  finite number of replicates. Running more replicates gives a
                  narrower interval. The box is coloured by the probability,
                  from red (none of the outbreaks controlled) to green (all
                  controlled). By default the simulation is set to run for 100
                  days, but this can be changed in the 'Simulation Control
                  parameters'."),
        manual_page_nav(ns, "Explore outbreak scenarios")
      ),
      nav_panel(
        "Compare outbreak scenarios",
        h2("Comparing outbreak scenarios"),
        h5("How do several intervention scenarios stack up against each
                   other?"),
        p("The ", tags$em("Explore"), " page simulates one scenario at a
                  time. The ", tags$em("Compare"), " page layers any number of
                  scenarios (up to six) on the same figures, so the effect of
                  changing a parameter can be read directly rather than
                  remembered between runs."),
        h3("Building a comparison"),
        p(
          "The sidebar is the same as the ", tags$em("Explore"), " page's,
                  with one difference: the settings at the top are ",
          HTML("<b>shared across every scenario</b>,"), " while everything
                  below them describes the scenario you are currently building."
        ),
        tags$ol(
          tags$li("Set the parameters for your first scenario and press
                          'Add scenario'. Nothing is simulated yet, the
                          parameters are simply recorded."),
          tags$li("Change one parameter, for example the community R0 or
                          the percentage of contacts traced, and press 'Add
                          scenario' again."),
          tags$li("Repeat for as many scenarios as you want to compare."),
          tags$li("Press 'Run comparison' to simulate all of them
                          together.")
        ),
        h3("How scenarios are named"),
        p("Every scenario is named by the same rule: the pathogen it
                  was built from, the contact tracing regime it is running,
                  and then the ways it departs from the pathogen default
                  parameters in the app."),
        p("The tracing regime is always stated, because it is what this
                  page exists to compare. Contact tracing is abbreviated to
                  'CT', and the percentage appears only when it is not the
                  default (80%):"),
        tags$ul(
          tags$li(tags$b("'SARS, CT'"), ": cases are isolated and
                          contacts traced at the default percentage (80%)."),
          tags$li(tags$b("'SARS, CT 30%'"), ": as above, but with the
                          percentage of contacts traced changed to 30%."),
          tags$li(tags$b("'SARS, CT, quarantine'"), ": as the first,
                          with quarantine of traced contacts switched on."),
          tags$li(tags$b("'SARS, no CT'"), ": cases are isolated, but
                          no contacts are traced."),
          tags$li(tags$b("'SARS, no isolation'"), ": no case is isolated,
                          so
                          nothing is traced or quarantined either.")
        ),
        p("Anything else appears only when it departs from the pathogen
                  preset: raising the community R0 to 4 on a Disease X scenario
                  gives 'Disease X, CT, R0 4'."),
        p("Because a scenario is described against its own pathogen and never
                  against another scenario, names do not depend on the order you
                  added things in, and adding or removing a scenario never
                  renames the others. No scenario is singled out as a baseline
                  either: comparing SARS with MERS has no baseline, just two
                  scenarios."),
        p("Names describe the epidemiology rather than the model's internals. A
                  delay appears as an average in days and transmission as a word
                  - 'homogeneous', 'variable', 'superspreading' - rather than as
                  distribution parameters. This is what lets the same scenario
                  be named the same way whether you entered it through the Basic
                  or the Advanced controls; it also means that using a
                  pathogen's published dispersion instead of the Basic control's
                  homogeneous simplification shows up in the name, because it
                  genuinely changes the outbreak."),
        p("Where a scenario departs from its pathogen in more ways than
                  will fit, the name is shortened and ends in an ellipsis; the
                  scenario list below always shows the full name, and hovering
                  over a column header or a value box title shows it too. If two
                  shortened names would read the same, the app says more about
                  them rather than numbering them, and only numbers a scenario
                  when saying more would make the name unreadable."),
        p("The colour beside a scenario's name is the colour of its
                  series in every figure and of its value box. 'Load into
                  sidebar' brings a scenario's pathogen and parameters back
                  into the sidebar so you can edit it, and 'Remove' drops it
                  from the comparison."),
        h3("What is shared, and why"),
        p("The number of replicates, the number of initial cases, the
                  two simulation caps and the seed apply to every scenario. They
                  are shared rather than set per scenario because a comparison
                  between scenarios that did not share them would not be a fair
                  one:"),
        tags$ul(
          tags$li(tags$b("Maximum number of cases"), " defines when an
                          outbreak counts as controlled, so probabilities of
                          outbreak control are only comparable between scenarios
                          that use the same cap."),
          tags$li(tags$b("Maximum number of days"), " decides how far
                          each outbreak is followed."),
          tags$li(tags$b("Number of initial cases"), " changes how each
                          outbreak is seeded, which would confound any other
                          difference."),
          tags$li(tags$b("Number of replicates"), " sets how wide the confidence
                          intervals are. It starts at 100 here, rather than the
                          handful the Explore page uses, because a comparison is
                          read through those intervals and too few replicates
                          leaves them too wide to separate anything. A
                          comparison runs this many simulations for every
                          scenario, so the total grows quickly. If a comparison
                          is expected to take more than 30 seconds, the app
                          tells you how long and asks you to confirm before it
                          starts; while it runs, a progress bar shows how far it
                          has got, and it can be cancelled."),
          tags$li(tags$b("Seed"), " is drawn once per comparison and reused for
                          every scenario, which makes a comparison reproducible:
                          run it again with the same settings and you get the
                          same answer. It does not cancel out simulation noise
                          between scenarios, so small differences between them
                          may still be chance, widen your confidence in a
                          difference by raising the number of replicates, not by
                          fixing the seed. Leaving the seed blank gives a
                          different comparison each time you press 'Run
                          comparison'.")
        ),
        p("Because scenarios are only simulated when you press 'Run comparison',
                  every scenario in a comparison is always run under the current
                  shared settings. If you change a shared setting, or add or
                  remove a scenario, after running, a 'Results are out of date'
                  badge appears on every card until you run the comparison
                  again. The scenario list and the parameter table always show
                  what you have set now; it is the figures and the probabilities
                  of outbreak control that lag behind until you re-run."),
        h3("Reading the results"),
        p("The ", tags$b("'What differs between the scenarios'"), " table
                  lists only the parameters that are not the same in every
                  scenario, one row per parameter and one column per scenario.
                  Parameters that do not differ are collapsed into an expandable
                  section beneath it, so the table answers the question 'what is
                  actually different here?' at a glance."),
        p(tags$b("'n/a'"), " marks a parameter that cannot affect that
                  particular scenario: the onset-to-isolation delay and the
                  contact tracing settings of a scenario where cases are never
                  isolated, for example. It is a statement about that scenario
                  alone and does ", tags$em("not"), " mean the value is the same
                  as another scenario's."),
        p("Those 'n/a' entries are left out when deciding whether a parameter
                  differs, so a parameter counts as differing only if it takes
                  two or more different values among the scenarios it actually
                  applies to. Without this, switching isolation off in one
                  scenario would report the onset-to-isolation delay, its two
                  distribution parameters, the test sensitivity and the NPI
                  activation day as five separate differences, when the one real
                  difference is that isolation is off."),
        p("The ", tags$b("probability of outbreak control"), " is kept
                  separately for every scenario rather than reduced to a
                  difference: one value box per scenario, each with its own 95%
                  confidence interval, above a figure showing those intervals
                  side by side. Where the intervals overlap, the scenarios
                  cannot be clearly separated at that number of replicates;
                  running more replicates narrows them."),
        p("The ", tags$b("Outbreak Projections"), " figures are the ones
                  from the ", tags$em("Explore"), " page with one colour per
                  scenario. 'Mean & CI' is the default here because it stays
                  readable with several scenarios; 'Trajectories' shows every
                  simulated outbreak individually, coloured by its scenario."),
        p("The ", tags$b("Total outbreak size"), " card at the bottom
                  reports how many cases each scenario reached by the end of the
                  simulation, that is, after the maximum number of days set in
                  the shared settings. The headline figure is the middle
                  outbreak of those simulated, with a 95% interval around it:
                  half of simulated outbreaks fall below the headline and half
                  above, and the upper end of the interval is the reasonable
                  worst case to plan against. A median is used rather than an
                  average because the simulated outbreaks divide into those
                  brought under control early and those that grew unchecked, and
                  an average of the two describes neither."),
        p("Some outbreaks reach the maximum number of cases before the horizon
                  and stop being counted. Where that happens the box says what
                  proportion of outbreaks it applies to, because their true size
                  is larger than the figure shown, they were still growing when
                  counting stopped. If you see that warning and want a genuine
                  projection rather than a floor, raise the maximum number of
                  cases in the shared settings and run the comparison again."),
        h3("Comparisons the page will not let you make"),
        tags$ul(
          tags$li("Adding a scenario whose parameters match one already
                          in the comparison is refused, naming the scenario it
                          duplicates. This includes a scenario entered in Basic
                          mode that is numerically the same as one entered in
                          Advanced mode."),
          tags$li("A scenario with a parameter the simulation cannot
                          accept, such as a negative R0, is refused with an
                          explanation rather than added."),
          tags$li("At most six scenarios can be compared at once, beyond
                          which the figures stop being readable.")
        ),
        manual_page_nav(ns, "Compare outbreak scenarios")
      ),
      "Analyses",
      nav_panel(
        "Tracing Effectiveness",
        h2("Tracing Effectiveness"),
        h5("How effective is contact tracing at controlling an outbreak?"),
        p("The ", tags$em("Tracing Effectiveness"), " page asks a single
                  question: how does the chance of controlling an outbreak
                  change as contact tracing improves? Rather than simulating one
                  scenario like the ", tags$em("Explore"), " page, it sweeps
          across a range of contact tracing levels, simulates many outbreaks at
          each level, and plots how the outcomes change."),
        h3("Where this analysis comes from", style = "margin-top: 2.5rem;"),
        p(
          "This analysis reproduces the approach of the study ",
          tags$a(
            # nolint next: line_length_linter.
            href = "https://www.thelancet.com/article/S2214-109X(20)30074-7/fulltext",
            target = "_blank",
            rel = "noopener noreferrer",
            "Hellewell et al. (2020)"
          ),
          " that the ", ringbp_name(), " model was originally built to
                  implement. In their 2020 study in ",
          tags$em("The Lancet Global Health"), ": ",
          tags$em("Feasibility of controlling COVID-19 outbreaks by isolation of
                  cases and contacts"), ", the authors used the same stochastic
                    branching process model to ask whether isolating cases and
                    tracing their contacts could control emerging COVID-19
                    outbreaks."
        ),
        p("That study swept the percentage of contacts traced from 0% to 100%
          across a range of scenarios, varying the reproduction number, the
          delay from symptom onset to isolation, the amount of transmission
          occurring before symptom onset, and the proportion of subclinical
          (asymptomatic) cases, and measured the probability that an outbreak
          was brought under control. An outbreak was counted as controlled if
          transmission ended within 12 weeks or before reaching a large
          cumulative case count, which corresponds to the time and case caps
          used here."),
        p("The headline finding was that feasibility depends strongly on how
                  much transmission happens before symptoms appear: for a
                  reproduction number around 2.5, roughly 80% of contacts needed
                  to be traced to give a high chance of control, and higher
                  transmissibility or more presymptomatic transmission made
                  control substantially harder. These results helped inform the
                  role of contact tracing in the COVID-19 pandemic response. The
                  plots on this page let you explore the same relationships for
                  the parameters you choose."),
        h3("Setting up the sweep", style = "margin-top: 2.5rem;"),
        p("The sidebar uses the same pathogen, intervention and simulation
                  control parameters as the ", tags$em("Explore"), " page, with
                    one key difference: instead of a single contact tracing
                    value you specify a ",
          tags$em("range"), " of values to sweep over."),
        tags$ul(
          tags$li(
            tags$b("Contact tracing sweep."),
            HTML(" The <em>From</em>, <em>To</em> and <em>By</em> inputs define
                          the range of contact tracing coverage to test, as
                          percentages of contacts traced (0 - 100). For example,
                          from 0 to 100 in steps of 20 simulates outbreaks at
                          0%, 20%, 40%, 60%, 80% and 100% tracing.")
          ),
          tags$li(
            tags$b("Replicates and initial cases."),
            " As on the ", tags$em("Explore"), " page, these set how
                          many independent outbreaks are simulated at ",
            tags$em("each"), " tracing level, and how many infectious
                          individuals seed each outbreak."
          )
        ),
        p(
          "All the other pathogen and intervention parameters - pathogen
                  transmissibility, incubation period, symptom event
                  probabilities, onset-to-isolation delay, quarantine, test
                  sensitivity and NPI activation day - work as they do on
                  the ",
          tags$em("Explore"), " page, and are held fixed across the sweep. The
                  single contact tracing input is the only one replaced by the
                  sweep. Note that, unlike the ", tags$em("Explore"), " page,
                    there is no ", tags$em("Isolate cases"), " switch here: case
                      isolation and the interventions built on it are always
                      active, because the purpose of this page is to measure how
                      their effectiveness changes as contact tracing improves."
        ),
        p(
          "As on the ", tags$em("Explore"), " page, the ",
          tags$em("Show simulation parameter distributions"), " panel lets
                  you preview the offspring, incubation, onset-to-isolation and
                  presymptomatic distributions before you run the sweep."
        ),
        h3("Running the sweep", style = "margin-top: 2.5rem;"),
        p("Click ", tags$b("'Simulate outbreak(s)'"), " to run the sweep.
                  Because a full set of replicates is simulated at every
                  tracing level, the sweep takes longer than a single ",
          tags$em("Explore"), " run, and increasing the number of replicates
                  or the number of tracing levels increases the run time. If the
                  sweep is expected to take more than 30 seconds, the app tells
                  you how long and asks you to confirm before it starts. While
                  it runs, a progress bar shows how many outbreaks have been
                  simulated and an estimate of the time left, and 'Cancel'
                  stops it, keeping the previous results on the page. Click ",
          tags$b("'Reset Defaults'"), " to
                      restore all parameters to their default values."),
        h3("Reading the results", style = "margin-top: 2.5rem;"),
        p("The sweep produces three plots, each with contact tracing coverage
                  (%) on the horizontal axis. Outbreak control is the primary
                  feasibility metric from the Hellewell et al. study, while the
                  effective reproduction number and maximum weekly cases add
                  supporting context on how much transmission is still occurring
                  and how large the controlled outbreaks become:"),
        tags$ul(
          tags$li(
            tags$b("Outbreak control."),
            " The percentage of simulated outbreaks that were brought under
                          control (became extinct before reaching the case or
                          time caps) at each tracing level. A higher percentage,
                          rising with tracing, means tracing is helping to
                          control the outbreak."
          ),
          tags$li(
            tags$b("Effective reproduction number."),
            " The median effective reproduction number across replicates at each
                          tracing level. The shaded bands show the interquartile
                          range (darker) and 95% interval (lighter) across
                          replicates, and a dashed line marks ",
            HTML("<em>R</em> = 1 (the threshold below which an
                          outbreak is expected to decline).")
          ),
          tags$li(
            tags$b("Maximum weekly cases in controlled outbreaks."),
            " A box plot of the largest number of cases seen in any single week,
                          across only the outbreaks that were controlled, at
                          each tracing level. Uncontrolled outbreaks are
                          excluded because they simply grow until they reach the
                          case cap, so their weekly peak reflects the cap rather
                          than being informative. Each box is shaded in
                          proportion to the percentage of outbreaks controlled
                          at that level (also labelled above the box), so you
                          can see both the size of the controlled outbreaks and
                          how often control was achieved."
          )
        ),
        h3("References", style = "margin-top: 2.5rem;"),
        HTML(
          format(
            read.bib(
              file.path("www", "references.bib")
            )["Hellewell2020"],
            style = "html"
          )
        ),
        manual_page_nav(ns, "Tracing Effectiveness")
      ),
      nav_panel(
        "Tracing Strategies",
        h2("Tracing Strategies"),
        div(
          class = "alert alert-warning d-flex align-items-center",
          role = "alert",
          bs_icon("exclamation-triangle-fill"),
          tags$span(
            class = "ms-2",
            "The ", tags$em("Tracing Strategies"), " analysis is still a
                    work-in-progress. It currently provides only basic
                    comparisons of the simulated outbreaks, and will be expanded
                    in future releases."
          )
        ),
        h5("How do different contact tracing strategies compare for outbreak
          control?"),
        p(
          "The ", tags$em("Tracing Strategies"), " page compares different
                  ways of doing contact tracing. Where the ",
          tags$em("Tracing Effectiveness"), " page sweeps a single tracing
            coverage, this page models three distinct real-world tracing
            strategies - digital, manual and informal - and lets you run them
            side by side to compare their effect on outbreak control."
        ),
        h3("The three strategies", style = "margin-top: 2.5rem;"),
        p("Each strategy has its own panel in the main area. Tick a strategy's
                  checkbox to include it in the comparison, then set its
                  parameters. Each strategy turns a few intuitive, real-world
                  quantities into the probability that a symptomatic case's
                  contact is successfully traced."),
        tags$ul(
          tags$li(
            tags$b("Digital contact tracing."),
            " Tracing via a smartphone app (for example using Bluetooth
                          proximity). You set the percentage of the population
                          using the app and the app's sensitivity to detect a
                          genuine contact. Because both the infected person and
                          their contact must have the app installed for an
                          encounter to be logged, the chance of tracing a
                          contact scales with the square of app uptake,
                          multiplied by the app's sensitivity."
          ),
          tags$li(
            tags$b("Manual contact tracing."),
            " Traditional tracing by trained public health staff who interview
                          cases to identify contacts. You set the percentage of
                          contacts that are known to the infected person, the
                          percentage that can be accurately recalled and shared,
                          and the percentage of reported contacts the system
                          successfully reaches. The chance of tracing a contact
                          is the product of these three percentages."
          ),
          tags$li(
            tags$b("Informal contact tracing."),
            " Cases informally alerting their own contacts. You set the
                          percentage of contacts known to the infected person
                          and the percentage of those the person contacts
                          directly. The chance of tracing a contact is the
                          product of these two percentages."
          )
        ),
        p("Each strategy combines its inputs into a single probability
                  that a contact is traced. Writing each input as a proportion
                  (its percentage divided by 100), that probability is:"),
        tags$ul(
          tags$li(HTML(
            "<b>Digital:</b> uptake<sup>2</sup> &times; sensitivity"
          )),
          tags$li(HTML(
            "<b>Manual:</b> contacts&nbsp;known &times; recall &times;
                    system&nbsp;coverage"
          )),
          tags$li(HTML(
            "<b>Informal:</b> contacts&nbsp;known &times; informed"
          ))
        ),
        p("The square in the digital formula reflects that both the
                  infected person and their contact must be using the app for an
                  encounter to be logged, so digital tracing is especially weak
                  when app uptake is low."),
        p(
          "Each strategy also has its own ",
          tags$em("onset-to-isolation delay"), " and ",
          tags$em("quarantine"), " option, so you can reflect that, say,
                  digital tracing isolates contacts faster than manual tracing."
        ),
        h3("Setting up the comparison", style = "margin-top: 2.5rem;"),
        p(
          "The pathogen parameters in the sidebar - pathogen transmissibility,
                  incubation period and symptom event probabilities - are shared
                  across all three strategies, so every strategy is tested
                  against the same outbreak. As on the ",
          tags$em("Explore"), " page, you also set the number of simulation
                  replicates and initial cases, and the simulation control
                  parameters (caps and seed)."
        ),
        p(
          "Unlike the ", tags$em("Explore"), " and ",
          tags$em("Tracing Effectiveness"), " pages, non-pharmaceutical
                  interventions are assumed to be active from the start of the
                  outbreak. There is no NPI activation delay on this
                  page."
        ),
        p(
          "As on the other pages, the ",
          tags$em("Show simulation parameter distributions"), " panel lets you
                  preview the offspring, incubation and presymptomatic
                  distributions. The onset-to-isolation delay is set per
                  strategy, and each strategy's panel shows its own delay
                  distribution alongside the inputs."
        ),
        h3("Running the comparison", style = "margin-top: 2.5rem;"),
        p(
          "Tick at least one strategy, then click ",
          tags$b("'Simulate outbreak(s)'"), " to run the comparison. If no
                  strategy is selected a reminder appears; if the comparison is
                  expected to take more than 30 seconds, the app tells you how
                  long and asks you to confirm before it starts. While it runs,
                  a progress bar shows how far it has got, and 'Cancel' stops
                  it, keeping the previous results on the page. Click ",
          tags$b("'Reset Defaults'"), " to restore all parameters to their
                  default values."
        ),
        h3("Reading the results", style = "margin-top: 2.5rem;"),
        p(
          "The comparison is shown in the ",
          tags$em("Compare Contact Tracing Strategies"), " panel:"
        ),
        tags$ul(
          tags$li(
            tags$b("Onset-to-isolation delay by strategy."),
            " The delay distributions of the selected strategies
                          overlaid on one plot, so you can see how quickly each
                          isolates cases."
          ),
          tags$li(
            tags$b("Probability of outbreak control."),
            " A value box for each strategy showing the proportion of
                          simulated outbreaks that were controlled (went extinct
                          before reaching the case or time caps), with a 95%
                          confidence interval. Strategies that were not selected
                          show no value."
          ),
          tags$li(
            tags$b("Cumulative outbreak size."),
            " The median cumulative outbreak size for each strategy, with a 95%
                          interval across replicates, so you can compare not
                          just whether outbreaks were controlled but how large
                          they grew."
          )
        ),
        manual_page_nav(ns, "Tracing Strategies")
      ),
      nav_panel(
        "Outbreak Size & Length",
        h2("Outbreak Size & Length"),
        h5("How big and how long are outbreaks at different levels of
          transmissibility?"),
        p("The ", tags$em("Outbreak Size & Length"), " page looks at how the
                  size and duration of outbreaks change with transmissibility.
                  Like the ", tags$em("Tracing Effectiveness"), " page it runs a
                    sweep, but here it sweeps the community reproduction number
                    (R0) rather than contact tracing, and summarises the
                    distribution of outbreak outcomes at each level."),
        h3("Setting up the sweep", style = "margin-top: 2.5rem;"),
        p(
          "The key input is the ",
          tags$em("Pathogen transmissibility (R0 sweep)"), " panel, which
                  sweeps the community reproduction number:"
        ),
        tags$ul(
          tags$li(HTML(
            "<b>Community R0 From, To and By.</b> The range of community R0
                    values to test. For example, from 0.1 to 1.1 in steps of 0.1
                    simulates outbreaks at R0 = 0.1, 0.2, ..., 1.1."
          )),
          tags$li(
            tags$b("Offspring distribution, dispersions and isolated R0."),
            " The offspring distribution (Negative Binomial, Poisson or
                          Geometric), the community and isolated dispersions,
                          and the isolated R0 are held fixed across the sweep,
                          only the community R0 changes."
          )
        ),
        p(
          "The remaining parameters work as on the ", tags$em("Explore"),
          " page: incubation period, symptom event probabilities, the
            interventions (behind the ", tags$em("Isolate cases"), " switch,
                    with onset-to-isolation delay, contact tracing, quarantine,
                    test sensitivity and NPI activation day), and the simulation
                    control parameters. You also set the number of replicates
                    and initial cases simulated at each R0 value."
        ),
        p(
          "As on the other pages, the ",
          tags$em("Show simulation parameter distributions"), " panel lets you
                  preview the incubation, onset-to-isolation and presymptomatic
                  distributions. There is no offspring tab here, because the
                  offspring distribution changes across the sweep, and the
                  onset-to-isolation tab is hidden when the ",
          tags$em("Isolate cases"), " switch is off."
        ),
        h3("Running the sweep", style = "margin-top: 2.5rem;"),
        p(
          "Click ", tags$b("'Simulate outbreaks'"), " to run the sweep. Because
                  a full set of replicates is simulated at every R0 value, the
                  total number of simulations is the number of replicates
                  multiplied by the number of R0 values. If the sweep is
                  expected to take more than 30 seconds, the app tells you how
                  long and asks you to confirm before it starts. While it runs,
                  a progress bar shows how far it has got, and 'Cancel' stops
                  it, keeping the previous results on the page. Click ",
          tags$b("'Reset Defaults'"), " to restore all parameters to their
                  default values."
        ),
        h3("Reading the results", style = "margin-top: 2.5rem;"),
        p("The results are shown as stacked bar charts, one bar per community R0
                  value. Each bar is split into coloured segments, and the
                  height of a segment is the fraction of outbreaks that fell
                  into that size (or length) band, so taller segments are
                  the more common outcomes."),
        tags$ul(
          tags$li(
            tags$b("Outbreak size by R0."),
            " Outbreak size is the total number of cases across all generations
                          of transmission. For each community R0 the simulated
                          outbreaks are binned into size categories and shown as
                          the proportion of outbreaks in each category (the bars
                          stack to 1). Outbreaks that reach the case or time
                          caps are truncated at the cap."
          ),
          tags$li(
            tags$b("Outbreak length by R0."),
            " The same stacked-proportion view for how long outbreaks
                          last. Use the tabs to switch between ",
            tags$em("Generations"), " (the number of branching-process
              generations until the outbreak ends) and ",
            tags$em("Time (weeks)"), " (the
                outbreak duration in weeks)."
          )
        ),
        p("Because interventions can be active, the effective reproduction
                  number actually realised in each outbreak may be lower than
                  the basic community R0 shown on the horizontal axis, so
                  outbreaks may stay small even at a community R0 above 1."),
        h3("Related work", style = "margin-top: 2.5rem;"),
        p(
          "Outbreak size and length distributions have long been used to
                  characterise transmissibility, particularly where a disease is
                  not sustaining transmission (an effective reproduction number
                  below 1). ",
          tags$a(
            href = "https://doi.org/10.1093/oxfordjournals.aje.a010145",
            target = "_blank",
            rel = "noopener noreferrer",
            "De Serres et al. (2000)"
          ),
          " showed that, once a disease has been eliminated, imported cases
                  cause self-limited outbreaks whose size and duration follow a
                  characteristic distribution that depends on the effective
                  reproduction number, and that the reproduction number can be
                  estimated from the observed distribution of outbreak sizes
                  (using measles as an example). The distributions this page
                  simulates are the model counterpart of those empirical
                  distributions."
        ),
        p(
          "A recent application of this kind of analysis is ",
          tags$a(
            href = "https://doi.org/10.1186/s12879-025-11933-z",
            target = "_blank",
            rel = "noopener noreferrer",
            "Ward et al. (2025)"
          ),
          ": a rapid review of epidemiological parameters for H5N1
                  influenza in humans. That study used a branching process model
                  (which did not include any interventions) to simulate the size
                  and length of outbreaks across a range of reproduction numbers
                  (0 to 1.1) and dispersion values, and compared the simulated
                  distributions with empirical H5N1 outbreak data from the
                  2024 - 2025 outbreak in the United States. The simulated
                  distributions matched the observed pattern of mostly small
                  clusters with no sustained transmission, supporting a low
                  estimate of the reproduction number (around 0.05) and limited
                  potential for large outbreaks."
        ),
        p("The ", tags$em("Outbreak Size & Length"), " page lets you run the
                  same kind of analysis interactively. It also goes a step
                  further: unlike the study above, you can switch on
                  interventions, such as isolating cases and tracing their
                  contacts, and set them to values of your choosing, then see
                  how they change the size and length of outbreaks. This makes
                  it easy to explore not only how an outbreak might spread on
                  its own, but how a public health response could help bring it
                  under control."),
        h3("References", style = "margin-top: 2.5rem;"),
        HTML(
          paste(
            format(
              read.bib(
                file.path("www", "references.bib")
              )[c("DeSerres2000", "Ward2025")],
              style = "html"
            ),
            collapse = ""
          )
        ),
        manual_page_nav(ns, "Outbreak Size & Length")
      ),
      "Help & Support",
      nav_panel(
        "Info",
        h2("Info"),
        h3("Information about ", propose_name(), style = "margin-top: 2.5rem;"),
        p(
          "See ",
          actionLink(ns("go_about"), "the About page"),
          " for general information on ",
          propose_name(".")
        ),
        h3("Docs & Case Studies", style = "margin-top: 2.5rem;"),
        p("Alongside this manual, more detailed documentation and worked
                  examples are available from the ", tags$b("Docs"), " menu in
                    the navigation bar:"),
        h4(ringbp_name(), " documentation", style = "margin-top: 1.5rem;"),
        p("Technical documentation for the ", ringbp_name(), " model that
                  powers ", propose_name("."), " These pages go into more depth
                    than this manual, and are aimed at users who want to
                    understand or use the model directly:"),
        tags$ul(
          tags$li(
            tags$b("Getting Started with ", ringbp_name()),
            ": an introduction to the ", ringbp_name(), " R package
                          and how to run outbreak simulations with it."
          ),
          tags$li(
            tags$b(ringbp_name(), " Model Description"),
            ": a detailed description of the branching process
                          model, including its assumptions and parameters."
          ),
          tags$li(
            tags$b("Parameter Sweep with ", ringbp_name()),
            ": a worked example of running the model across a range
                          of parameter values, much like the sweeps on the ",
            tags$em("Analyses"), " pages."
          )
        ),
        p(
          "These vignettes are embedded within ", propose_name(","), " so
                  if one does not render correctly it can also be read on the ",
          ringbp_name(), " package website: ",
          # nolint next: line_length_linter.
          HTML('<a href="https://epiforecasts.io/ringbp/articles/" target="_blank" rel="noopener noreferrer">epiforecasts.io/ringbp/articles</a>.')
        ),
        h4("Case studies", style = "margin-top: 1.5rem;"),
        p("Worked examples of how targeted interventions were used in response
          to real infectious disease outbreaks. Each case study covers the
          setting's contact tracing strategy, its notification and quarantine
          mechanism, and the key data and evidence behind it. Choose ",
          tags$b("Case studies"), " from the ", tags$b("Docs"), " menu, then
          the card of the one to read:"),
        tags$ul(
          tags$li(tags$b("COVID-19 Singapore"), ": Singapore's contact
                          tracing and quarantine response."),
          tags$li(tags$b("COVID-19 England"), ": England's contact tracing
                          and quarantine response.")
        ),
        p("For now, only responses to the COVID-19 epidemic are included,
                  but the plan is to expand to other outbreaks and a globally
                  diverse set of response strategies."),
        h3("Frequently Asked Questions", style = "margin-top: 2.5rem;"),
        p(
          "See ",
          actionLink(ns("go_faq"), "the FAQ page"),
          " for answers to common questions."
        ),
        h3("Citing ", propose_name(), style = "margin-top: 2.5rem;"),
        p(
          "To cite ", propose_name(","), " or the underlying epidemiological
            model, ", ringbp_name(","), " or
            see a list of papers that use the ", ringbp_name(), " model, see",
          actionLink(ns("go_citation"), "the Citation page.")
        ),
        h3("Funding", style = "margin-top: 2.5rem;"),
        p(
          "See ",
          actionLink(ns("go_funding"), "the funding page"),
          " for information on the project funders."
        ),
        h3(
          "Report an issue or contribute to the project",
          style = "margin-top: 2.5rem;"
        ),
        p("If you experience an issue that you'd like to report, or would like
                  to contribute to the development of ", propose_name(","), "
                  see the ", actionLink(ns("go_contact"), "the contact page.")),
        manual_page_nav(ns, "Info")
      )
    )
  )
}

#' Previous and next page links for a page of the manual
#'
#' @description
#' Builds the links at the bottom of a page of the manual: the previous page on
#' the left and the next page on the right, in the order of [MANUAL_PAGES]. The
#' first page has no previous link and the last no next link. A click is
#' handled in the browser (see [app_header()]), which opens that page in the
#' manual's menu and scrolls to the top.
#'
#' @param ns The manual module's namespace function, from [shiny::NS()].
#' @param page A `character` string: the page's name in the manual's menu,
#' which must be in [MANUAL_PAGES].
#'
#' @return A `<nav>` [htmltools::tag].
#' @keywords internal
#' @importFrom shiny tags
#' @importFrom bsicons bs_icon
manual_page_nav <- function(ns, page) {
  i <- match(page, MANUAL_PAGES)
  stopifnot("`page` must be one of `MANUAL_PAGES`" = !is.na(i))

  # a link to another page of the manual, or an empty placeholder that keeps
  # the next link on the right on the first page
  page_link <- function(to, direction) {
    if (is.na(to)) {
      return(tags$span())
    }
    tags$a(
      href = "#",
      class = paste0("manual-page-link manual-page-", tolower(direction)),
      `data-menu` = ns("pages"),
      `data-value` = to,
      `aria-label` = paste0(direction, " page: ", to),
      if (direction == "Previous") bs_icon("arrow-left-short"),
      # a small "Previous" or "Next" label above the page's name
      tags$span(
        tags$span(class = "manual-page-direction", direction),
        to
      ),
      if (direction == "Next") bs_icon("arrow-right-short")
    )
  }

  tags$nav(
    class = "manual-page-nav",
    `aria-label` = "Manual pages",
    # NA past either end: the first page has no previous page, the last no next
    page_link(if (i > 1) MANUAL_PAGES[i - 1] else NA, "Previous"),
    page_link(MANUAL_PAGES[i + 1], "Next")
  )
}

#' Shiny server for the ***propose*** manual page
#'
#' @description
#' The manual is otherwise static. This exists only so that the links in its
#' "Help & Support" section can move the user to another page, which
#' means updating the navbar in the *parent* session rather than the module's
#' own.
#'
#' @inheritParams shiny::moduleServer
#' @param parent_session The Shiny `session` of the calling application, needed
#' because [shiny::updateTabsetPanel()] must act on the navbar defined outside
#' this module.
#'
#' @return Output from [shiny::moduleServer()].
#' @keywords internal
#' @importFrom shiny moduleServer observeEvent updateTabsetPanel
manual_server <- function(id, parent_session) {
  moduleServer(id, function(input, output, session) {
    observeEvent(input$go_about, {
      updateTabsetPanel(parent_session, "navbarid", selected = "About")
    })
    observeEvent(input$go_faq, {
      updateTabsetPanel(parent_session, "navbarid", selected = "FAQs")
    })
    observeEvent(input$go_citation, {
      updateTabsetPanel(parent_session, "navbarid", selected = "Citation")
    })
    observeEvent(input$go_funding, {
      updateTabsetPanel(parent_session, "navbarid", selected = "Funding")
    })
    observeEvent(input$go_contact, {
      updateTabsetPanel(parent_session, "navbarid", selected = "Contact Us")
    })
  })
}
