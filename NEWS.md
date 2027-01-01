# propose (development version)

# propose v0.5.0

The fifth minor release of `{propose}`. This release incorporates feedback from the two stakeholder workshops, _Proposing solutions: Shaping a new pandemic decision-support tool_ and _Co-Developing Pandemic Tooling for Smarter Decision-Making_: all plots are now interactive, results can be exported as a report, and simulations show a progress bar and can be cancelled. It also takes pathogen parameters from published estimates using an external database of epidemiological parameters ([`{epiparameterDB}`](https://github.com/epiverse-trace/epiparameterDB)), reorganises the app's navigation, and opens the browser version on a Home page that appears straight away.

This release marks the completion of the [ESCAPE](https://www.escapepandemics.com/) project.

## Breaking changes

* Simulation results changed from v0.4.0 for the same parameters and seed: some pathogen presets changed to published estimates, the Basic mode now starts on each pathogen's own distributions, and every scenario in a run now starts from the run's seed, so scenarios differ only by their parameters.

## Features

* Made all plots interactive, drawn in the browser with [Observable Plot](https://observablehq.com/plot/) instead of `{tinyplot}` and base R graphics. Hovering over a plot shows its values. This update is in response to feedback at the _Co-Developing Pandemic Tooling for Smarter Decision-Making_ workshop (#73).

* Added an **Export results** button to the Explore and Tracing Effectiveness pages, which downloads a report of the last simulation as a single HTML file that can be opened in any browser, shared, or printed to PDF. It is disabled until a simulation has been run, and also works in the browser version. This update is in response to feedback at the _Proposing solutions: Shaping a new pandemic decision-support tool_ workshop (#60, #78, #80). Both reports include:
  - Simulation results and distribution figures
  - Explanations of the probability of outbreak control and 95% confidence interval
  - Methods Summary describing the simulated scenario, with the parameter distribution plots and tables of the parameters and simulation settings, including the seed
  - Metadata section recording how the results were produced: the R version, random number generator, `{propose}` and `{ringbp}` versions, and a collapsible table of every R package and JavaScript library used, with versions and citations
  - References

* Changed the pathogen presets to take parameters from [`{epiparameterDB}`](https://github.com/epiverse-trace/epiparameterDB) where it reports a fitted distribution, and added the source of each to the sidebar and to the parameter's plot caption on every modelling page (#39):
  - Incubation period: COVID-19 (Wild-type) (McAloon et al. 2020) and Influenza (H1N1pdm) (Nishiura & Inaba 2011).
  - Community offspring distribution (R0 and k): SARS, Ebola (Sudan) and Andes hantavirus (Lloyd-Smith et al. 2005). The asymptomatic offspring defaults, which match the community ones, changed likewise.
  - Outbreak Size & Length, which sweeps R0, cites k only.

  A parameter without an estimate shows "No estimate from literature available: Placeholder value used", and one the user has changed shows "User-defined value". The **Export results** report cites the sources of the parameters a simulation took from them.

* Added a progress bar to simulations on every modelling page (Explore, Compare, Tracing Effectiveness, Tracing Strategies and Outbreak Size & Length), showing how many outbreaks have been simulated and an estimate of the time left, with a Cancel button that stops the simulation and keeps the previous results on the page. The progress bar replaced the loading spinner. This update is in response to feedback at the _Proposing solutions: Shaping a new pandemic decision-support tool_ and _Co-Developing Pandemic Tooling for Smarter Decision-Making_ workshops (#65, #71).

* Added a **Default** variability to the Basic incubation period, onset-to-isolation delay and transmissibility controls, selected by default, which uses the pathogen's own distributions (for the onset-to-isolation delay, the app's default). The Basic and Advanced modes therefore start on the same distributions, and a pathogen's published estimates can be used in the Basic mode. Previously the Basic mode used Gamma delays and homogeneous transmission (k = Inf) for every pathogen (#39).

* Coloured the **Probability of outbreak control** value box on the Explore page by the simulated probability, from red (0, no outbreaks controlled) through orange to green (1, all outbreaks controlled), with white text. It starts as a plain card until the first simulation.

* Coloured each simulated outbreak's line in the **Trajectories** view of the Explore page's cumulative and weekly case plots green if the outbreak was controlled and red if it was not, using the two ends of the value box's colour scale.

## User interface

* Reduced the navbar's top-level items: the Citation, Funding and Contact Us pages moved into an **About** menu, and FAQs moved into the **Docs** menu.

* Added a **Case studies** page with a card linking to each case study, replacing the individual case studies in the **Docs** menu.

* Added the `{propose}` logo and links to every page, grouped under the same headings as the navbar, to the footer.

* Added links to the previous and next pages at the end of each page of the manual.

* Changed the directions on the **Contact Us** page to link to the relevant card, instead of describing its position, which was wrong on narrow screens.

* Made the results plots show empty axes with a prompt to run a simulation before the first simulation, so each page has its final layout from the start.

## Deployment

* Changed the browser (Shinylive) version to open on a static Home page that appears straight away, rather than waiting for the app to load. The full app starts in the background while the Home page is read, and choosing any page reveals the app on that page; once the app is ready, moving between pages is instant, as before. Visitors whose browser asks to save data start the app on their first click instead (#74).

* Gave each page of the browser version its own address (for example `#compare`), so the back button returns to the Home page and a link can open a given page.

## Bug fixes

* Fixed 'Load into sidebar' on the Compare page not setting the pathogen selector to the scenario's pathogen, which left the sidebar's parameters labelled with the wrong pathogen, named the next scenario added after it, and cited its sources in the captions. A scenario entered with the Basic mode's Default variability now loads back in the Basic mode, rather than being switched to the Advanced mode (#70).

* Fixed the seed on the Tracing Effectiveness page being ignored, so entering a seed did not make a run reproducible.

* Fixed choosing a pathogen on the Tracing Effectiveness page not setting its parameters in the sidebar.

* Fixed the dashed time and case cap lines on the Explore page's outbreak plots, and the case cap the plotted outbreaks are clipped at, following the cap inputs when a cap was changed after a simulation. They now show the caps the simulation ran with.

* Fixed the Explore and Compare pages refusing a Lognormal incubation period with a `meanlog` of 0 or less (a median of 1 day or less), and the Compare page refusing a Lognormal onset-to-isolation delay with one.

* Fixed a navbar menu being left open over the page when a page in it was opened from a link elsewhere, such as the Home page's tiles.

## Internal

**Package structure**

* Converted `{propose}` to an R package. This included:
  - Changing the `DESCRIPTION` `Type` from `Shiny` to `Package`
  - Removing `library()` calls from `app.R`
  - Loading `{propose}`'s code with `pkgload::load_all(export_all = FALSE)`, which applies the imports in `NAMESPACE`
  - Launching the app with the new exported `propose_app()`
  - Moving the server function from `app.R` into the new `propose_server()`
  - Adding `R/_disable_autoload.R`, which stops Shiny from also sourcing the files in `R/` itself
  - Copying `NAMESPACE` into the browser version in `deploy/build-site.sh`
  - Loading `{propose}` in `deploy/render-home.R` the same way as in `app.R`
  - Passing `R CMD check`

* Moved the app's UI into `propose_ui()` in `R/propose_ui.R`. The static Home page is rendered at build time from the same code (`propose_ui(static_home = TRUE)`), so the two cannot drift apart, and is run by the new `www/js/home.js` and `www/js/embed.js`. The site is built by `deploy/build-site.sh`, which exports the app with Shinylive into `_site/app/` and renders the Home page into `_site/index.html`; the deploy workflow runs the same script (#74).

* Organised the files in `www/` into folders by type: the app's JavaScript in `www/js/`, the static Home page's stylesheet in `www/css/`, and images in `www/images/`, split into `logos/`, `funders/`, `team/` and `manual/`. Third-party JavaScript stays in `www/lib/`, and the case studies and `references.bib`, which R reads rather than the browser, stay where they were. `deploy/render-home.R` copies the static Home page's files into the same folders in the built site.

* Imported functions from dependencies with `@importFrom` in the roxygen block of each function that uses them (instead of namespacing with `pkg::`).

* Generated `R/globals.R` from `@autoglobal` tags with [`{roxyglobals}`](https://github.com/anthonynorth/roxyglobals).

* Formatted the code to remove all `{lintr}` warnings (`lintr::lint_package()`), and added a `.lintr` config file.

* Replaced non-ASCII characters in the app's text with ASCII.

**Dependencies**

* Bundled D3 (v7.9.2) and Observable Plot (v0.6.19) with `{propose}` in `www/lib/`, with their ISC licences. Their copyright holders are added to `Authors@R` in the `DESCRIPTION` (role `cph`), and the README has a new **Third-party code** section (#73).

* Added `{epiparameterDB}` to `Imports`, pinned to version 0.1.0. Presets read their entry by index in a `local()` block and keep it as `incubation_source` or `offspring_source`, so updating `{epiparameterDB}` means checking each index (#39).

* Removed `{tinyplot}` from `Imports`, which also removes it from the browser version's download.

* Removed `{epiparameter}` from `Imports`: its `convert_params_to_summary_stats()`, the only function `{propose}` used, is replaced by new `convert_params_lnorm()`, `convert_params_gamma()` and `convert_params_weibull()` (#39).

* Removed `{waiter}` from `Imports`.

* Added `{pkgload}` and `{tools}` to `Imports`, and `{roxyglobals}` to `Suggests`.

**Running simulations**

* Added the internal `scenario_runner()`, which every modelling page runs its simulations through, in steps of at most `SIM_CHUNK_SIZE` (25) replicates with a pause of `SIM_STEP_PAUSE_MS` (200 ms) between steps, so the app can update the progress bar and handle Cancel. A step carries on the random number stream from where the last stopped, so running in steps gives the same results as running all the replicates at once. The progress bar is drawn by the new `www/js/propose_progress.js` (#65, #71).

* Changed every modelling page to build its scenarios from the shared canonical parameters (`canonical_params()` and `scenario_opts()`), as Explore and Compare already did, rather than Tracing Effectiveness, Tracing Strategies and Outbreak Size & Length each building their own `{ringbp}` options. New `shared_settings()` and `scenario_probe()` hold the settings and the runtime estimate's probe that every page shares. Tracing Strategies' own copy of `control_stats()` is removed.

* Resolved the Basic and Advanced modes of the incubation period, onset-to-isolation delay and offspring distribution each in one place, `delay_fields()` and new `offspring_settings()`, which the plots and the Tracing Effectiveness, Tracing Strategies and Outbreak Size & Length pages now use instead of their own copies. New helpers: `delay_inputs()`, `delay_input_sampler()`, `delay_density()`, `offspring_inputs()`, `offspring_setting_sampler()`, `incubation_matches_preset()`, `offspring_matches_preset()`, `format_citation()`, and `source_ui()` and `caption_source_ui()` (used by `incubation_source_ui()`, `offspring_source_ui()` and their caption versions) (#39).

* Added `set_sim_seed()`, which sets a simulation's seed (the one entered, or a random one if left blank) and returns the seed used, so it can be recorded.

**Plots and reports**

* Moved drawing the plots to the browser, in `www/js/propose_plots.js`. The R code still calculates each plot's data and sends it to the browser with `session$sendCustomMessage()` (#73).

* Split the parameter distribution plot functions each into a function that calculates the plot's data (`offspring_dist_data()`, `incubation_dist_data()`, `presymptomatic_dist_data()`, and the existing `onset_to_isolation_density()`) and one that sends it to the browser (`offspring_dist_plot()`, `incubation_dist_plot()`, `onset_to_isolation_dist_plot()`, `onset_to_isolation_dist_plot_combined()` and `presymptomatic_dist_plot()`). The latter now take the module's `session` and the id of the chart's `div`, and return an observer rather than a `renderPlot()`.

* Added `R/export.R`, which contains the helpers (`export_*()`) that build the report's content in R; each page builds its own report message from them. `export_methods()` and `export_params_table()` take a `sweep` argument to describe a parameter a page varies, worded by the new `sweep_levels()`. Each parameter distribution plot now has a `*_dist_message()` function (e.g. `incubation_dist_message()`) that builds the data sent to the browser, shared by the page's plot and the report. The report is built in the browser by the new `www/js/propose_export.js`, using the same plotting code as the app (#60).

* Changed `export_references()` to build every reference in a report from the inputs a simulation ran with: `{propose}`'s and `{ringbp}`'s, the page's own (`page`), then the sources of the parameters taken from published estimates (checked as in the sidebar), returning the numbers that cite them for `export_params_table()` (`citations`). New `as_bibentry()` formats a source as a reference (#39).

* Added `propose_description()`, which reads the app's `DESCRIPTION` and stops with an error if it is missing or is not `{propose}`'s. `propose_citation()` moved from `R/mod_citation.R` to `R/utils.R` and now uses `propose_description()`. The About page also uses it for the `{propose}` version.

* Added the internal `control_prob_to_hex()`, which sets the colour scale of the Explore page's probability of outbreak control value box and trajectories, keeping a fixed luminance so the white text stays readable at every probability.

**Navigation and pages**

* Added the internal `app_footer()`, which builds the footer, and `page_address()`, which gives each page its address in the browser version.

* Added the `CASE_STUDIES` constant, which lists the case studies, so adding one needs only its HTML file and an entry there.

* Added the `MANUAL_PAGES` constant, which sets the order of the manual's pages, and the internal `manual_page_nav()`, which builds the previous and next page links.

# propose 0.4.0

The fourth minor release of `{propose}`. This release adds a new **Compare** page to the app, deploys a serverless version of `{propose}` using [Shinylive](https://posit-dev.github.io/r-shinylive/), warns users before starting a long-running analysis, and makes several other minor improvements and bug fixes.

This release is for further beta testing at the **Co-Developing Pandemic Tooling for Smarter Decision-Making** workshop co-organised with the [World Health Organization (WHO) Collaboratory](https://www.who.int/initiatives/collaboratory). This workshop will demonstrate `{propose}` and be the second interactive stakeholder engagement session for feedback.

## Features

* Added a redesigned **Compare** page (rewritten `compare_ui()` and `compare_server()` module), and restored to the app navbar (#64, #26, #54). This feature is in response to feedback at the _Proposing Solutions_ workshop. The original Compare page was removed in v0.3.0:

  **Building a comparison**

  - Up to six scenarios can be layered in one comparison (rather than exactly two in the previous Compare page). The sidebar is the Explore page's sidebar, so both pages read the same way; pressing **Add scenario** records the parameters currently set in it, and scenarios are built up by changing one parameter at a time. Scenarios can be removed individually, cleared all at once, or loaded back into the sidebar for editing.
  - The number of replicates, number of initial cases, simulation caps and seed are shared across all scenarios. Nothing is simulated until **Run comparison** is pressed, so every scenario in a comparison is necessarily run under the same settings — which is what makes their probabilities of outbreak control comparable. One seed is drawn per comparison and reused for every scenario, which makes a comparison reproducible: the same settings give the same answer every time.
  - Scenarios whose parameters duplicate one already in the comparison are refused, as are scenarios with a parameter the simulation cannot accept. Duplicate detection compares the resolved parameters, so a scenario entered in Basic mode that is numerically identical to one entered in Advanced mode is caught.
  - When the scenarios or the shared settings change after a run, a full-width banner appears above the results and a badge appears in each results card header, until the comparison is run again.

  **Reading a comparison**

  - The probability of outbreak control is kept for every scenario, as one value box each with its own 95% confidence interval, plus a figure comparing those intervals side by side.
  - The cumulative and weekly case figures from the Explore page are layered with one colour per scenario. **Mean & CI** is the default view here, because trajectories become hard to read past two scenarios; the **Trajectories** view remains available.
  - A **Total outbreak size** card below the outbreak projections gives one value box per scenario, reporting the median number of cases reached by the end of the simulation (that is, after the shared maximum number of days) with a 95% interval. Where outbreaks reached the maximum-case cap and were still growing when counting stopped, the box says so rather than presenting the cap as a result.
  - A **What differs between the scenarios** table lists the parameters that differ, one row per parameter and one column per scenario, collapsing the rest into an expandable section. A parameter that cannot affect a given scenario — the contact tracing settings of a scenario where cases are never isolated, for example — is shown as `n/a` and left out of the comparison, so switching isolation off reports one difference rather than five.
  - Scenarios are named by a single schema that does not depend on when they were added: the pathogen they were built from, the contact tracing regime in play (`CT`, `CT 30%`, `no CT`, `no isolation`), then how they depart from that pathogen as the app supplies it — `SARS, CT`, `Disease X, CT 30%, R0 4`. Names describe the epidemiology, with delays as an average in days and transmission as `homogeneous`/`variable`/`superspreading` rather than distribution parameters, so a scenario is named the same way whether it was entered through the Basic or the Advanced controls. Adding or removing a scenario never renames the others, and numeric suffixes appear only where a name would otherwise become unreadable.
  - The number of replicates is a numeric input defaulting to 100, matching the Tracing Effectiveness page, because a comparison is read through the confidence intervals on each scenario and a handful of replicates leaves them too wide to separate anything. A confirmation is asked for above 500 simulations in total.

* Added a "Start Comparing" button to the Home page hero, beside "Start Exploring".

* Added a **Compare outbreak scenarios** section to the manual, replacing the placeholder removed in v0.3.0 (#54), and added the Compare page to the manual's Overview and Quick Start sections.

* Analyses that will take over 30 seconds to run now require confirmation (using a `modalDialog`) before they start (#65). This harmonises the `modalDialog` popup based on analysis runtime (`RUNTIME_WARN_SECONDS`), as opposed to previously when it was based on replicates and was inconsistently implemented across analysis pages. This update is in response to feedback at the _Proposing Solutions_ workshop, to provide the user more information on time duration of analysis and ensure the app has not stopped working:

  - The `modalDialog` popup reports both how many outbreak simulations will run and how long they are expected to take (in minutes). The estimate is measured rather than assumed. On pressing Run, the **Compare**, **Tracing Effectiveness**, **Tracing Strategies** and **Outbreak Size & Length** pages time a handful (5) of simulations at the settings actually chosen and scale up from those. This provides accurate runtime estimates across different outbreak parameterisations and computational hardware and environments.
  - The runtime measurement leaves the random number stream as it found it, so the seed controls on the **Explore** and **Compare** pages still make a run reproducible.
  - The **Explore** page no longer shows a confirmation `modalDialog`. Its replicates slider is capped at 100, so all parameterisation are expected to be less than the runtime threshold for confirmation (30 seconds, `RUNTIME_WARN_SECONDS`).

* Added 95% confidence intervals (Clopper-Pearson exact) to the **Outbreak Control** plot on the **Tracing Effectiveness** page, shown as a shaded ribbon.

* The embedded `{ringbp}` vignettes (using `iframe`s), each on a different page, has been replaced with a single page that links to each `{ringbp}` vignette in a card. This was due to the `iframe`s not rendering correctly in the browser with the Shinylive deployment (showing "Not found" instead of rendering the vignette). The links open in a new tab so that a simulation in progress is not lost. The **Docs** menu now contains a single `{ringbp}` documentation item.

* Added 'Disease X' explanation to FAQ (#61). Additionally, the ***propose*** manual is updated and the pathogen parameters tooltip (`patho_param_input()`) are updated to clarify what 'Disease X' is. These changes are in response to a question at the _Proposing Solutions_ workshop about whether its default pathogen parameters were based on a consensus of expert opinion or a prediction of a future pandemic's characteristics (#61).

## Deployment

* Added a serverless deployment of the app at <https://joshwlambert.github.io/propose/>, alongside the existing hosted deployment on [shinyapps.io](https://t3zjq0-joshua0lambert.shinyapps.io/propose/) (#66). The app is compiled to WebAssembly with [`{shinylive}`](https://posit-dev.github.io/r-shinylive/) and served as a static site from GitHub Pages, so it runs entirely in the visitor's browser rather than on a server:

  - Every visitor runs the outbreak simulations on their own machine, so any number of people can use the app at the same time without waiting for one another. This responds to the _Proposing Solutions_ workshop, where 15-20 concurrent users made the hosted app unresponsive: on a hosted deployment all users share a small number of R processes, and because R is single-threaded a long-running simulation blocks every other user until it finishes.
  - The trade-off is speed rather than availability. The first visit downloads the R runtime and the app's package dependencies before the app starts, after which they are served from the browser cache, and simulations then run in WebAssembly rather than natively.
  - Every dependency is available as a WebAssembly binary. `{ringbp}` is installed from the [epiforecasts R-universe](https://epiforecasts.r-universe.dev), currently the only repository that builds one for it.

* Added `.github/workflows/deploy-app.yaml`, which builds the WebAssembly bundle and publishes it to GitHub Pages on every push to `main`. Pull requests build the app without deploying it, so a broken build is caught before it reaches the live site.

* Fonts are now sourced from [Bunny Fonts](https://fonts.bunny.net) rather than Google Fonts in `_brand.yml`. Google Fonts are downloaded by R while the theme is built, which requires `curl` and is not possible in WebAssembly; Bunny Fonts are linked from the page and fetched by the browser instead. The typefaces themselves are unchanged.

* `README.md` now describes all three ways to use the app -- in the browser, hosted, or locally -- and adds a **Known issues** section covering the concurrency limits of the hosted deployment and what to do if the browser version fails to start. `_brand.yml` records both deployment URLs.

## Bug fixes

* The **Citation** and **About** pages resolved the app's own citation and version number from an *installed* `propose` package, using `citation(package = "propose")` and `packageVersion("propose")`. ***propose*** is served as a plain `app.R` and is never installed alongside itself, so these reported whatever stale copy happened to be in the library, or failed outright where none was installed, as in the serverless deployment. Both now read `DESCRIPTION`, which ships with the app, so the version reported is always the version running.

* "Reset Defaults" on the **Tracing Strategies** page set the number of simulation replicates to 5 rather than the 20 the page starts with. Every page now restores its own default.

## Internal

* Added `R/scenario.R`, which translates the sidebar inputs into `{ringbp}` option objects and runs a simulation (`canonical_params()`, `collect_params()`, `scenario_opts()`, `run_scenario()`), together with helpers for comparing and naming scenarios (`param_diff()`, `scenario_summary()`, `scenario_names()`, `format_param()`). The Explore page now uses this shared layer, removing the duplicated parameter-translation code from `explore_server()`.

* Moved `control_stats()`, `control_ci_caption()`, `cap_scenario()` and `reset_intervention_params()` into `R/utils.R`, where they are shared by the Explore and Compare pages rather than duplicated in each module.

* `PROPOSE_DEFAULTS$replicates` is now a list with an entry per page, replacing the single value and the separate `COMPARE_REPLICATES` constant. `replicates_input()` takes a `page` argument and looks the default up by name, and the Tracing Effectiveness, Tracing Strategies and Outbreak Size & Length pages now use that shared builder instead of hand-writing the same control.

* Added `R/constants.R`, collecting every load-time constant in the app — the simulation sentinel `NO_ISOLATION_DELAY`, the `PROPOSE_DEFAULTS` pathogen presets, the Basic-mode `BASIC_K` and `BASIC_DELAY_SHAPE` lookups, the offspring tooltip text, and the Compare page's palettes, thresholds and display labels — in one place rather than beside whichever function happened to use them first. Every other file in `R/` now contains only functions. Their documentation is grouped into six topics rather than one help page per constant.

* Added `PATHOGEN_LABELS` as the single source of the pathogen display names, which `patho_param_input()` now builds its dropdown from, so the selector and the Compare page's scenario names cannot drift apart.

* Added `utils` to `Imports` in `DESCRIPTION`, now used by `R/scenario.R`.

* Documented `manual_server()`, which had no roxygen block.

* Removed `R/event_prob_input.R`. `event_prob_input()` was superseded by `symptom_event_prob_input()` (#37) and the pages migrated away from it one by one; the two-scenario Compare page was its last remaining caller, so rewriting that page left it unreachable.

# propose v0.3.0

The third minor release of `{propose}`. This release adds several new pre-packaged analysis pages, expands the range of configurable epidemiological and intervention parameters, and extends the `{propose}` manual.

This release is for beta testing at the [Proposing solutions: Shaping a new pandemic decision-support tool](https://www.lshtm.ac.uk/newsevents/events/proposing-solutions-shaping-new-pandemic-decision-support-tool) workshop. This workshop aims to demonstrate `{propose}` and is the first time stakeholders will use the app and provide feedback.

## Features

* Added a set of pre-packaged analysis pages, grouped under an **Analyses** dropdown menu in the navbar and linked from a grid on the Home page:

  - **Contact Tracing Effectiveness**, which sweeps over a sequence of contact tracing values to show how outbreak control varies with tracing effectiveness (new `tracing_effectiveness_ui()` and `tracing_effectiveness_server()` module; #45).
  - **Tracing Strategies**, for comparing contact tracing strategies with different onset-to-isolation delays (new `tracing_strategies_ui()` and `tracing_strategies_server()` module; #46).
  - **Outbreak Size & Length**, which sweeps over a sequence of reproduction number values and summarises outbreak size and length (new `outbreak_size_ui()` and `outbreak_size_server()` module; #48).

* Added plots of the offspring, incubation period, onset-to-isolation and presymptomatic transmission distributions, shown in a **Show simulation parameter distributions** panel on the Explore, Contact Tracing Effectiveness, Tracing Strategies and Outbreak Size & Length pages, which update as the corresponding parameters change (#44).

* Added a Basic/Advanced toggle to the pathogen transmissibility (offspring), incubation period and onset-to-isolation delay inputs, allowing users to specify either summary values or the full distribution parameters (#31).

* Added an optional "Different asymptomatic transmissibility" toggle to the _Advanced_ Pathogen Transmissibility input. When enabled, asymptomatic cases are given a separate offspring distribution, reproduction number and dispersion (_k_); when disabled (the default), asymptomatic cases transmit identically to symptomatic community cases. The asymptomatic offspring distribution is overlaid on the offspring distribution plot while the toggle is on (#52).

* Added a non-pharmaceutical intervention (NPI) activation delay parameter, controlling the delay before interventions take effect (#53).

* Added a test sensitivity parameter to the intervention controls (#50).

* Added a master switch to turn case isolation on or off in the intervention controls, revealing the onset-to-isolation and quarantine controls only when isolation is enabled (#49).

* Added Case studies that describe real-world examples of targeted interventions in response to infectious disease epidemics. Two case studies are included in this release — COVID-19 in Singapore (Case 01) and England (Case 02) — which explore contact tracing strategies. Case studies are accessible from the Docs menu and a Home page banner (new `case_study_ui()` module; #51).

* Added confidence intervals to the outbreak control value boxes on the Explore and Tracing Strategies pages.

## User interface

* Expanded the in-app manual, adding and updating the Overview, Quick start, Explore outbreak scenarios, Tracing Effectiveness, Tracing Strategies, Outbreak Size & Length, and Docs & Case studies content, with figures redesigned to match the app theme (#54).

* Added figure legends beneath the plots on the Explore, Contact Tracing Effectiveness and Outbreak Size & Length pages, and, on the Explore page, only plot the un-capped portion of the outbreak, with a warning on the weekly cases plot when the outbreak is capped (#45, #48, #55).

* Updated the Home page with a **Pre-packaged outbreak analyses** section, a grid of clickable cards linking to the Contact Tracing Effectiveness, Tracing Strategies and Outbreak Size & Length pages, and a Case studies banner linking to the Singapore and England case studies (#45, #46, #48, #51).

* Scroll back to the top of the page when navigating to a page from a Home page link or button.

* Replaced the text navbar title with a `{propose}` name logo image and added a window title.

* Added consistently styled `{propose}` and `{ringbp}` names across the app.

* Updated the [`_brand.yml`](https://posit-dev.github.io/brand-yml/) theming with the `{propose}` colour palette and hex and name logo definitions.

* Added a Development team section to the About page, with profile cards, and added the team to the `DESCRIPTION` authors.

* Added the `{propose}` version number to the About page.

* Expressed the contact tracing, asymptomatic and presymptomatic transmission parameters as percentages in the UI.

* Removed the Compare page from the app and manual until it is redesigned (#54).

## Structure and internals

* Merged `incubation_input()` and `onset_to_isolation_input()` into a single `delays_input()` function, with an `accordion` argument controlling whether it returns individual controls or an accordion (#31, #49).

* Merged `contact_tracing_input()` and `delays_input()` into `intervention_input()`, which now also handles the test sensitivity and NPI activation delay parameters (#49, #50, #53).

* Organised input validation with `{shinyFeedback}` into `*_feedback_server()` functions (e.g. `r0_seq_feedback_server()`, `test_sensitivity_feedback_server()`, `npi_activation_day_feedback_server()`) shared across pages (#45, #50, #53).

* Added the `distribution_plots.R` module of reusable distribution plotting functions (`offspring_dist_plot()`, `incubation_dist_plot()`, `onset_to_isolation_dist_plot()`, `presymptomatic_dist_plot()`), handling both the Basic and Advanced input UIs and reused across the Explore and analysis pages (#44, #31).

* Added the `r0_seq_input()` and `contact_tracing_seq_input()` functions for the sequence-based analyses (#45, #48).

* Added the `patho_param_input()` function for the pathogen presets dropdown, shared across pages.

* Added the `propose_name()` and `ringbp_name()` helpers for styled package names, and the `profile_card()` helper for the Development team section.

* Added the `NO_ISOLATION_DELAY` and `npi_activation()` constants and defaults (#49, #53).

* Extended `PROPOSE_DEFAULTS` with additional pathogen parameters, including asymptomatic transmissibility, test sensitivity and NPI activation defaults (#50, #52, #53).

* Added `{sn}`, `{epiparameter}`, `{grDevices}` and `{stats}` to `Imports` (#44).

* Redocumented the package with `{roxygen2}` v8.0.0.

# propose v0.2.1

A patch release to fix a deployment error on shinyapps.io. The deployment of `{propose}` v0.2.0 errored because the `{brand.yml}` package was not installed in the deployment environment — `{rsconnect}` resolves only `Depends`/`Imports`/`LinkingTo` dependencies, and `{brand.yml}` is a suggested dependency of `{bslib}`. This has been resolved by adding `{brand.yml}` to `Imports` in the `DESCRIPTION`.

# propose v0.2.0

The second minor release of `{propose}`. This release is coupled with the release of [`{ringbp}` v1.0.0](https://github.com/epiforecasts/ringbp/releases/tag/v1.0.0).

This release contains several updates, many addressing feedback from the (pre-)alpha testing at the [ESCAPE](https://www.escapepandemics.com/) General Assembly 2026.

## Features

* Added selectable pathogen parameter presets (_Disease X_, _COVID-19_ and _Ebola_) to the Explore page, which populate the simulation parameters with values based on estimates from the literature (#33).

* Added a "Reset Defaults" button to the Explore page to restore all simulation parameters to their default values (#32).

* Improved the outbreak trajectory plot on the Explore page by only plotting times where the outbreak is active (i.e. not extinct or reached the maximum number of cases) (#43).

## User interface

* Reorganised the Explore sidebar into **Pathogen**, **Intervention** and **Simulation Control** parameter groups (#37).

* Added contextual tooltips to all parameter controls, including offspring distribution, incubation period, symptom event probability, onset-to-isolation, contact tracing, intervention and simulation control parameters (#42).

* Added a Docs menu providing the `{propose}` manual and the `{ringbp}` vignettes (#36, #38).

* Added a banner on the Home page linking to the `{propose}` manual (#36).

* Added an FAQ entry and manual content explaining the Negative binomial offspring distribution dispersion parameter (_k_) (#34).

* Added [theming](https://rstudio.github.io/bslib/articles/brand-yml/index.html) loaded from [`_brand.yml`](https://posit-dev.github.io/brand-yml/) (#19).

## Structure and internals

* Added the `PROPOSE_DEFAULTS` list of default simulation parameters, with per-pathogen presets, and the `reset_pathogen_params()` helper to reset the Explore page parameters (#32, #33).

* Added `*_input()` helper functions for shared parameter panels: `contact_tracing_input()`, `symptom_event_prob_input()`, `onset_to_isolation_input()` and `incubation_input()` (#37).

* Added the `shape_tip()` and `scale_tip()` helper functions for generating distribution parameter tooltips (#42).

* Added the Docs module (`docs_ui()`) and the manual module (`manual_ui()` and `manual_server()`) (#36, #38).

# propose v0.1.0

First minor release of `{propose}`, a Shiny application for exploring outbreak control with targeted, individual-level interventions using the branching process simulations from `{ringbp}`.

This release is the version for (pre-)alpha testing at the [ESCAPE](https://www.escapepandemics.com/) General Assembly 2026.

## Features

* Added an interactive Shiny interface for simulating outbreak scenarios using `ringbp::scenario_sim()`.

* Users can configure epidemiological parameters including reproduction number, offspring distributions, delays (e.g. incubation period and onset-to-isolation), intervention parameters, number of initial cases, and number of simulation replicates.

* Added visualisations of simulated outbreaks including epidemic trajectories and summaries of outbreak outcomes.

* Added a Compare page for running and comparing two scenarios side-by-side.

## User interface

* Pages:
  - Home
  - Explore
  - Compare
  - About
  - FAQ
  - Funding
  - Citations
  - Contact us

* Implemented the application using `{bslib}` components including `page_navbar()` and card-based layouts.

* Added parameter panels with contextual help and tooltips.

* Added loading indicators while simulations are running using `{waiter}`.

* Added modal dialog pop-up when simulations may take a long time to run.

* Added input checking of simulation parameters using `req()` and `{shinyFeedback}`.

* Added hex logo.

## Structure and internals

* The app is organised into [Shiny modules](https://mastering-shiny.org/scaling-modules.html).

* Shared UI components are organised into R functions (e.g. `page_title()`, `offspring_input()` and other `*_input()` functions).

* `www/` folder is used for static app assets (e.g. images).

* Modules and functions are documented using `{roxygen2}`, with `.Rd` files in `man/`.

## Project infrastructure

* Added package metadata (`DESCRIPTION`, `NAMESPACE`).

* Added project documentation including: `README`, `NEWS.md`, `CONTRIBUTING`, and `CODE_OF_CONDUCT`.

* Added repository configuration files (`.gitignore`, `.Rbuildignore`).
