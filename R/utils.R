#' Wrap an intervention value in a time-varying NPI-activation function
#'
#' @description
#' Non-pharmaceutical interventions (NPIs) are assumed to activate on a given
#' day of the outbreak. Before that day the intervention value is 0 (no
#' contact tracing / no test-driven isolation); on and after it the
#' user-specified value applies. This mirrors how the `symptomatic_traced`
#' argument in [ringbp::event_prob_opts()] and the `test_sensitivity` argument
#' in [ringbp::intervention_opts()] accept a function of time `t`.
#'
#' \pkg{ringbp} coerces scalar intervention values to constant functions of `t`
#' internally, and only ever evaluates them at the (continuous, strictly
#' positive) `onset` / `exposure` times of cases, so `activation_day = 0`
#' reproduces the original scalar behaviour exactly. The strict `t >`
#' comparison follows the same convention as upstream \pkg{ringbp} usage; it
#' would only differ from the scalar if the function were ever evaluated at a
#' discrete `t = 0`, which \pkg{ringbp} does not do.
#'
#' @param value A `numeric` scalar in `[0, 1]`: the intervention value applied
#' once NPIs are active.
#' @param activation_day A `numeric` scalar: the day of the outbreak on which
#' NPIs activate. `0` means active immediately.
#'
#' @return A `function` of a single `numeric` argument `t`.
#' @keywords internal
npi_activation <- function(value, activation_day) {
  # snapshot both args into the returned closure now, rather than capturing
  # promises that resolve lazily on first call (e.g. if called in a loop)
  force(value)
  force(activation_day)
  function(t) ifelse(t > activation_day, value, 0)
}

#' Reset the pathogen parameters in the ***Explore*** page to default values
#'
#' @inheritParams shiny::updateSelectInput
#' @param defaults A list of pathogen parameters, one of the sublist from
#' [PROPOSE_DEFAULTS].
#'
#' @return Nothing, called for side-effects from `shiny::update*()` functions.
#' @keywords internal
#' @importFrom shiny updateNumericInput updateRadioButtons updateSelectInput
#' @importFrom bslib update_switch
reset_pathogen_params <- function(session, defaults) {
  # update pathogen parameters
  updateSelectInput(
    session,
    "community_offspring_distribution",
    selected = defaults$community_offspring_distribution
  )
  updateNumericInput(
    session,
    "community_r0",
    value = defaults$community_r0
  )
  updateNumericInput(
    session,
    "community_disp",
    value = defaults$community_disp
  )
  updateSelectInput(
    session,
    "isolated_offspring_distribution",
    selected = defaults$isolated_offspring_distribution
  )
  updateNumericInput(
    session,
    "isolated_r0",
    value = defaults$isolated_r0
  )
  updateNumericInput(
    session,
    "isolated_disp",
    value = defaults$isolated_disp
  )
  # asymptomatic transmissibility: reset the toggle off (asymptomatic assumed
  # equal to community) and restore the (hidden) asymptomatic offspring inputs
  update_switch(
    "asymptomatic_transmissibility_different",
    value = FALSE,
    session = session
  )
  updateSelectInput(
    session,
    "asymptomatic_offspring_distribution",
    selected = defaults$asymptomatic_offspring_distribution
  )
  updateNumericInput(
    session,
    "asymptomatic_r0",
    value = defaults$asymptomatic_r0
  )
  updateNumericInput(
    session,
    "asymptomatic_disp",
    value = defaults$asymptomatic_disp
  )
  # basic transmissibility UI: R0s mirror the advanced defaults, variability
  # resets to homogeneous (the basic UI default)
  updateNumericInput(
    session,
    "basic_community_r0",
    value = defaults$community_r0
  )
  updateNumericInput(
    session,
    "basic_isolated_r0",
    value = defaults$isolated_r0
  )
  updateRadioButtons(
    session,
    "basic_transmission_variability",
    selected = "default"
  )
  updateSelectInput(
    session,
    "incubation_distribution",
    selected = defaults$incubation_distribution
  )
  updateNumericInput(
    session,
    "incubation_meanlog",
    value = defaults$incubation_meanlog
  )
  updateNumericInput(
    session,
    "incubation_sdlog",
    value = defaults$incubation_sdlog
  )
  updateNumericInput(
    session,
    "incubation_shape",
    value = defaults$incubation_shape
  )
  updateNumericInput(
    session,
    "incubation_scale",
    value = defaults$incubation_scale
  )
  # basic incubation UI: mean derived from the advanced default distribution
  incubation_mean <- round(
    switch(defaults$incubation_distribution,
      lnorm = convert_params_lnorm(
        meanlog = defaults$incubation_meanlog,
        sdlog = defaults$incubation_sdlog
      )$mean,
      gamma = convert_params_gamma(
        shape = defaults$incubation_shape,
        scale = defaults$incubation_scale
      )$mean,
      weibull = convert_params_weibull(
        shape = defaults$incubation_shape,
        scale = defaults$incubation_scale
      )$mean
    ),
    1
  )
  updateNumericInput(
    session,
    "basic_incubation_mean",
    value = incubation_mean
  )
  updateRadioButtons(
    session,
    "basic_incubation_variability",
    selected = "default"
  )
  updateNumericInput(
    session,
    "asymptomatic",
    value = defaults$asymptomatic
  )
  updateNumericInput(
    session,
    "presymptomatic_transmission",
    value = defaults$presymptomatic_transmission
  )
}

#' The display name of one pathogen preset
#'
#' @param key A `character` string naming a pathogen preset, such as `"sars"`.
#'
#' @return A `character` string. Falls back to `"Scenario"` when the key is
#' missing or unrecognised, so a scenario is always named something.
#' @keywords internal
pathogen_label <- function(key) {
  if (is.null(key) || length(key) != 1L || is.na(key) ||
        !key %in% names(PATHOGEN_LABELS)) {
    return("Scenario")
  }
  unname(PATHOGEN_LABELS[[key]])
}

#' Reset the intervention parameters to default values
#'
#' @description
#' The counterpart to [reset_pathogen_params()] for the parameters that describe
#' the response rather than the pathogen: the onset-to-isolation delay, contact
#' tracing, isolation, quarantine, test sensitivity and the NPI activation day.
#' Shared by the ***Explore*** and ***Compare*** pages, which offer the same
#' "Reset Defaults" action over the same sidebar.
#'
#' The simulation controls (`cap_max_days`, `cap_cases`, `replicates` and
#' `initial_cases`) are left to the caller, because pages differ in which of
#' them they expose and at what defaults.
#'
#' @inheritParams shiny::updateSelectInput
#'
#' @return Nothing, called for side-effects from `shiny::update*()` functions.
#' @keywords internal
#' @importFrom shiny updateCheckboxInput updateNumericInput updateRadioButtons
#' @importFrom shiny updateSelectInput
#' @importFrom bslib update_switch
reset_intervention_params <- function(session) {
  updateSelectInput(
    session,
    "onset_to_isolation_distribution",
    selected = PROPOSE_DEFAULTS$onset_to_isolation_distribution
  )
  updateNumericInput(
    session,
    "onset_to_isolation_meanlog",
    value = PROPOSE_DEFAULTS$onset_to_isolation_meanlog
  )
  updateNumericInput(
    session,
    "onset_to_isolation_sdlog",
    value = PROPOSE_DEFAULTS$onset_to_isolation_sdlog
  )
  # basic onset-to-isolation UI: mean derived from the advanced (lnorm)
  # default, variability resets to the default distribution
  updateNumericInput(
    session,
    "basic_onset_to_isolation_mean",
    value = round(
      convert_params_lnorm(
        meanlog = PROPOSE_DEFAULTS$onset_to_isolation_meanlog,
        sdlog = PROPOSE_DEFAULTS$onset_to_isolation_sdlog
      )$mean,
      1
    )
  )
  updateRadioButtons(
    session,
    "basic_onset_to_isolation_variability",
    selected = "default"
  )
  updateNumericInput(
    session,
    "symptomatic_traced",
    value = PROPOSE_DEFAULTS$symptomatic_traced
  )
  update_switch(
    "isolation_on",
    value = PROPOSE_DEFAULTS$isolation_on,
    session = session
  )
  updateCheckboxInput(
    session,
    "quarantine",
    value = PROPOSE_DEFAULTS$quarantine
  )
  updateNumericInput(
    session,
    "test_sensitivity",
    value = PROPOSE_DEFAULTS$test_sensitivity
  )
  updateNumericInput(
    session,
    "npi_activation_day",
    value = PROPOSE_DEFAULTS$npi_activation_day
  )
  invisible(NULL)
}

#' Probability that an outbreak is controlled, with a 95% confidence interval
#'
#' @description
#' The proportion of replicates in which the outbreak went extinct, with a
#' Clopper-Pearson exact 95% confidence interval.
#'
#' Must be called on the `scenario` exactly as [ringbp::scenario_sim()] returned
#' it. [ringbp::detect_extinct()] reads the `extinct` attribute the simulation
#' attaches, and that attribute is dropped by subsetting or row-binding — so on
#' the ***Compare*** page this is computed per scenario *before* scenarios are
#' combined for plotting.
#'
#' @param scenario A [data.table::data.table] returned by
#' [ringbp::scenario_sim()], or `NULL`.
#'
#' @return A `list` with elements `p`, `lower` and `upper`, or `NULL` if
#' `scenario` is `NULL`.
#' @keywords internal
#' @importFrom ringbp detect_extinct
#' @importFrom stats binom.test
control_stats <- function(scenario) {
  if (is.null(scenario)) {
    return(NULL)
  }
  n <- max(scenario$sim)
  k <- sum(detect_extinct(scenario)$extinct)
  ci <- binom.test(k, n)$conf.int
  list(p = k / n, lower = ci[1], upper = ci[2])
}

#' Convert a probability of outbreak control to a hex colour code
#'
#' @description
#' Maps a probability of outbreak control onto a red (0, no outbreaks
#' controlled) to green (1, all outbreaks controlled) scale.
#'
#' The hue is interpolated in HCL space (red, through orange and olive, to
#' green) at a fixed luminance, so no part of the scale looks lighter or
#' darker than another, and the value box's white text stays readable at every
#' probability (contrast against white between 4.8:1 and 5.0:1, above the WCAG
#' AA minimum of 4.5:1).
#'
#' @param p A `numeric` vector of probabilities of outbreak control, in
#' \[0, 1\]: the `$p` returned by [control_stats()], or `c(1, 0)` for the
#' ***Explore*** page's outbreak charts, which colour controlled outbreaks in
#' the scale's green and uncontrolled ones in its red.
#'
#' @return A `character` vector of hex colour codes (`"#RRGGBB"`), one per
#' element of `p`, as returned by [grDevices::hcl()].
#' @keywords internal
#' @importFrom grDevices hcl
control_prob_to_hex <- function(p) {
  hcl(
    # red (12) to green (130)
    h = 12 + p * (130 - 12),
    # vivid at both ends; fixup trims what sRGB can't show
    c = 110 - 20 * p,
    # fixed luminance
    l = 47,
    fixup = TRUE
  )
}

#' Caption reporting the confidence interval from [control_stats()]
#'
#' @param stats A `list` as returned by [control_stats()], or `NULL`.
#' @param class A `character` string of CSS classes for the caption. Defaults to
#' `"text-white-50"`, which suits the dark value box on the ***Explore*** page.
#' The ***Compare*** page's value boxes have a light background, where white
#' text would be unreadable, and pass `"text-muted"` instead.
#'
#' @return A [shiny::tags] `small` element, or `NULL`.
#' @keywords internal
#' @importFrom shiny tags
control_ci_caption <- function(stats, class = "text-white-50") {
  if (is.null(stats)) {
    return(NULL)
  }
  tags$small(
    class = class,
    sprintf(
      "95%% CI: %s - %s",
      signif(stats$lower, digits = 2),
      signif(stats$upper, digits = 2)
    )
  )
}

#' Total outbreak size across replicates, with the spread around it
#'
#' @description
#' The number of cases each replicate reached by the end of the simulation,
#' which is to say after `cap_max_days` days. Reported as a median with a 95%
#' interval rather than a mean: the distribution mixes outbreaks that were
#' controlled early with outbreaks that grew unchecked, so the mean sits between
#' the two and describes neither.
#'
#' Sizes are taken **uncapped**. A replicate can finish above `cap_cases`,
#' because the whole of the week in which it crosses the cap is generated before
#' the simulation stops, and clamping it would report the cap as though it were
#' a result. `capped` instead reports what proportion of replicates reached the
#' cap, so a caller can say that those outbreaks were still growing when
#' counting stopped rather than presenting a number the cap chose.
#'
#' @param scenario A [data.table::data.table] returned by
#' [ringbp::scenario_sim()], or `NULL`.
#' @param cap_cases A `numeric` scalar, the maximum cumulative cases the
#' simulation was run with.
#'
#' @return A `list` with elements `median`, `lower`, `upper` and `capped`, or
#' `NULL` if `scenario` is `NULL`.
#' @autoglobal
#' @keywords internal
#' @importFrom stats median quantile
outbreak_size_stats <- function(scenario, cap_cases) {
  if (is.null(scenario)) {
    return(NULL)
  }
  sizes <- scenario[, max(cumulative), by = sim]$V1
  list(
    median = median(sizes),
    lower = quantile(sizes, 0.025, names = FALSE),
    upper = quantile(sizes, 0.975, names = FALSE),
    capped = mean(sizes >= cap_cases)
  )
}

#' Format a case count for display
#'
#' @param x A `numeric` scalar.
#'
#' @return A `character` string, rounded to a whole case and
#'   thousands-separated.
#' @keywords internal
format_cases <- function(x) {
  format(round(x), big.mark = ",", scientific = FALSE, trim = TRUE)
}

#' Clamp a simulated outbreak at the maximum-cases cap for plotting
#'
#' @description
#' A replicate can overshoot `cap_cases` in the week it reaches the cap, because
#' the whole of that week's transmission is generated before the simulation
#' stops. Plotting the raw values would show trajectories rising above a cap the
#' plot also draws as a guide line. Extinct and uncapped replicates are
#' unchanged.
#'
#' Copies before mutating: `scenario` is normally a cached reactive value, and
#' \pkg{data.table} would otherwise modify it in place.
#'
#' @param scenario A [data.table::data.table] returned by
#' [ringbp::scenario_sim()].
#' @param cap_cases A `numeric` scalar, the maximum cumulative cases the
#' simulation was run with.
#'
#' @return A [data.table::data.table] with `cumulative` clamped and
#' `weekly_cases` recomputed to match.
#' @autoglobal
#' @keywords internal
#' @importFrom data.table := copy shift
cap_scenario <- function(scenario, cap_cases) {
  dt <- copy(scenario)
  dt[, cumulative := pmin(cumulative, cap_cases), by = sim]
  dt[, weekly_cases := cumulative - shift(
    cumulative,
    fill = 0
  ), by = sim]
  dt[]
}

#' The styled app name, ***propose***, for use in UI text
#'
#' @description
#' Returns the app name "propose" styled in bold italic, for use inline in UI
#' text. Bundling it here keeps the styling consistent across the app and makes
#' restyling a one-line change. Returning [htmltools::HTML()] (rather than
#' nested tags) also avoids the whitespace \pkg{htmltools} inserts between tag
#' children, so trailing punctuation can be attached with no rogue space.
#'
#' @param suffix A `character` string appended directly after the name with no
#' separating space, for punctuation such as `"?"`, `"."` or `","`. Defaults to
#' `""`.
#'
#' @return An [htmltools::HTML()] fragment.
#' @keywords internal
#' @importFrom shiny HTML
propose_name <- function(suffix = "") {
  HTML(paste0("<strong><em>propose</em></strong>", suffix))
}

#' The address of a page of the app
#'
#' @description
#' The `#` part of the address the browser version gives each page, e.g.
#' `#outbreak-size-length`. It must give the same result as `slug()` in
#' `www/js/home.js`, which opens the app on the page an address names.
#'
#' @param page A `character` string with the page's name (its `value` in the
#' navbar).
#'
#' @return A `character` string.
#' @keywords internal
page_address <- function(page) {
  paste0("#", gsub("^-|-$", "", gsub("[^a-z0-9]+", "-", tolower(page))))
}

#' The styled dependency name, `{ringbp}`, for use in UI text
#'
#' @description
#' Returns the \pkg{ringbp} package name in monospace (a `<code>` element, the
#' HTML equivalent of markdown backticks), keeping `{ringbp}` styled
#' consistently across the app's HTML and markdown UI text. Like
#' [propose_name()] it returns [htmltools::HTML()] so trailing punctuation can
#' be attached with no rogue whitespace.
#'
#' @param suffix A `character` string appended directly after the name with no
#' separating space, for punctuation such as `"."` or `","`. Defaults to `""`.
#'
#' @return An [htmltools::HTML()] fragment.
#' @keywords internal
#' @importFrom shiny HTML
ringbp_name <- function(suffix = "") {
  HTML(paste0("<code>{ringbp}</code>", suffix))
}

#' The running ***propose*** app's DESCRIPTION fields
#'
#' @description
#' Reads the `DESCRIPTION` file in the working directory, which is the app's
#' folder whenever the app runs: [shiny::runApp()] switches to it, and both
#' deployments ship `DESCRIPTION` with the app (shinyapps.io uploads the app
#' folder; the browser version's build, `deploy/build-site.sh`, copies it in).
#' ***propose*** is never installed as a package alongside the app, so this is
#' the only source of its details.
#'
#' Stops with an error if there is no ***propose*** `DESCRIPTION` in the
#' working directory, e.g. when ***propose***'s functions are called from a
#' console or test run from another folder.
#'
#' @return A named `list` of the DESCRIPTION's fields.
#' @keywords internal
propose_description <- function() {
  stopifnot(
    "propose must be run from its own folder (no DESCRIPTION file found)" =
      file.exists("DESCRIPTION")
  )
  # propose is never installed as a package alongside the app, so
  # packageVersion() and packageDescription() have nothing to find; read the
  # DESCRIPTION file that ships with the app instead
  desc <- as.list(read.dcf("DESCRIPTION")[1, ])
  stopifnot(
    "propose must be run from its own folder (DESCRIPTION is not propose's)" =
      identical(desc$Package, "propose")
  )
  desc
}

#' Set the random seed for a simulation
#'
#' @description
#' Sets the seed the user entered or, if they left it blank, a seed chosen at
#' random. The seed is chosen first and then set, rather than set from a
#' random number directly, so the seed used is known and can be recorded
#' and used to reproduce the results.
#'
#' @param seed The seed input's value: a `numeric` scalar, or `NA` (or
#' `NULL`) if left blank.
#'
#' @return Invisibly, a named `list`: `seed`, the `integer` seed set, and
#' `chosen`, `TRUE` if the user entered it, `FALSE` if it was chosen at random.
#' @keywords internal
#' @importFrom stats runif
set_sim_seed <- function(seed) {
  # a blank box is NA; NULL (no value at all) is treated the same
  chosen <- length(seed) == 1L && !is.na(seed)
  seed <- if (chosen) {
    as.integer(seed)
  } else {
    as.integer(runif(n = 1, min = 1, max = 1e5))
  }
  set.seed(seed)
  invisible(list(seed = seed, chosen = chosen))
}

#' Build the ***propose*** citation from `DESCRIPTION`
#'
#' @description
#' ***propose*** is never installed as a package alongside the app, so
#' `citation(package = "propose")` has nothing to find. Passing the app's own
#' `DESCRIPTION` (from [propose_description()], which checks it's
#' ***propose***'s) to [utils::citation()] through `auto` produces exactly the
#' auto-generated citation R would build for an installed package -- without
#' needing one, and without a second copy of the title, authors or URL to drift
#' out of step.
#'
#' `citation(package = "ringbp")` in [citation_server()] is left as it is:
#' \pkg{ringbp} *is* an installed package in every deployment.
#'
#' @return A [utils::bibentry()] object.
#' @keywords internal
#' @importFrom utils citation
propose_citation <- function() {
  meta <- propose_description()
  # A source DESCRIPTION has none of the fields utils::citation() reads a year
  # from: `Date/Publication`, `Date` and `Packaged` are all added when a package
  # is built or published. Without one the citation year renders as "(????)".
  meta$Date <- format(Sys.Date())
  citation(auto = meta)
}

#' Generate [bslib::tooltip()] message for delay distribution parameters
#'
#' @param distribution a `character` string for the distribution type, e.g.,
#' `"Gamma"` or `"Weibull"`.
#' @param epiparameter a `character` string for the name of the epidemiological
#' parameter, e.g. `"incubation period"` or `"onset-to-isolation delay"`.
#'
#' @return a `character` string
#' @keywords internal
#' @name tooltip
shape_tip <- function(distribution, epiparameter) {
  paste0(
    "Shape parameter of the ", distribution, " distribution for the ",
    epiparameter, "."
  )
}

#' @rdname tooltip
scale_tip <- function(distribution, epiparameter) {
  paste0(
    "Scale parameter of the ", distribution, " distribution for the ",
    epiparameter, ". Stretches the distribution along the time axis; ",
    "larger values produce longer ", epiparameter, "s."
  )
}

#' Format an \pkg{epiparameterDB} citation as authors and year
#'
#' @description
#' Write the short form of a study's citation, e.g. `"McAloon et al. (2020)"`,
#' from the `citation` of an \pkg{epiparameterDB} entry.
#'
#' @details
#' One author is written as their family name, two as both family names joined
#' by "&", and more as the first author's family name followed by "et al.". An
#' organisation author (e.g. "WHO Ebola Response Team") has no family name in
#' \pkg{epiparameterDB}, so its `given` name is used.
#'
#' @param citation The `citation` of an \pkg{epiparameterDB} entry: a `list`
#' with `author` (a `list` of authors, each with `given` and `family`) and
#' `year`.
#'
#' @return A `character` string.
#' @keywords internal
format_citation <- function(citation) {
  authors <- vapply(
    citation$author,
    function(a) if (is.null(a$family)) a$given else a$family,
    character(1)
  )
  author_text <- if (length(authors) == 1L) {
    authors
  } else if (length(authors) == 2L) {
    paste(authors, collapse = " & ")
  } else {
    paste(authors[1], "et al.")
  }
  sprintf("%s (%s)", author_text, citation$year)
}

#' Text saying where a pathogen parameter comes from
#'
#' @description
#' The text a modelling page shows to say where a parameter of the selected
#' pathogen comes from, shared by every parameter with a source (see
#' [incubation_source_ui()] and [offspring_source_ui()]). While the parameter
#' in use is the pathogen's (`matches`), it cites the \pkg{epiparameterDB}
#' entry's `citation`, or says it is a placeholder if there is none; once the
#' user changes it, it says it is user-defined.
#'
#' `source_ui()` is the sidebar's version: the authors, year, journal and DOI
#' (linked), e.g. "Source: McAloon et al. (2020) BMJ Open. DOI:
#' 10.1136/bmjopen-2020-039652".
#'
#' `caption_source_ui()` is a plot caption's version: the pathogen and the
#' authors and year (linked), e.g. "Pathogen: COVID-19 (Wild-type). Source:
#' McAloon et al. (2020)."
#'
#' @param citation The `citation` of the parameter's \pkg{epiparameterDB}
#' entry, or `NULL` if the parameter is a placeholder.
#' @param matches A `logical` scalar: whether the parameter in use is the
#' pathogen's.
#' @param what A `character` string saying which parameters the source covers,
#' shown after "Source", e.g. `"community R0 and k"`, or `NULL` (the default)
#' if that is clear from where the text is shown.
#' @param pathogen A `character` string: the pathogen's name, as shown to users
#' (see [PATHOGEN_LABELS]).
#'
#' @return A [shiny::tag] (`source_ui()`) or [shiny::tagList()]
#' (`caption_source_ui()`).
#' @name source_text
#' @keywords internal
NULL

#' @rdname source_text
#' @importFrom shiny a div
source_ui <- function(citation, matches, what = NULL) {
  source <- if (is.null(what)) "Source" else sprintf("Source (%s)", what)
  if (!matches) {
    return(div(class = "form-text text-body mt-0 mb-3", "User-defined value"))
  }
  if (is.null(citation)) {
    return(
      div(
        class = "form-text text-body mt-0 mb-3",
        "No estimate from literature available: Placeholder value used"
      )
    )
  }
  div(
    class = "form-text text-body mt-0 mb-3",
    sprintf(
      "%s: %s %s. DOI:",
      source,
      format_citation(citation),
      citation$journal
    ),
    a(
      citation$doi,
      href = paste0("https://doi.org/", citation$doi),
      target = "_blank",
      rel = "noopener noreferrer",
      title = citation$title
    )
  )
}

#' @rdname source_text
#' @importFrom shiny a tagList
caption_source_ui <- function(pathogen, citation, matches, what = NULL) {
  source <- if (is.null(what)) "Source" else sprintf("Source (%s)", what)
  if (!matches) {
    return(tagList(sprintf("Pathogen: %s. User-defined value.", pathogen)))
  }
  if (is.null(citation)) {
    return(
      tagList(
        sprintf("Pathogen: %s.", pathogen),
        "No estimate from literature available: Placeholder value used."
      )
    )
  }
  tagList(
    sprintf("Pathogen: %s. %s:", pathogen, source),
    a(
      format_citation(citation),
      href = paste0("https://doi.org/", citation$doi),
      target = "_blank",
      rel = "noopener noreferrer",
      title = citation$title,
      # no space between the link and the full stop
      .noWS = "after"
    ),
    "."
  )
}
