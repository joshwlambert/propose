#' Metadata for an exported results report
#'
#' @description
#' The details in a report's Metadata section, from the ***Export results***
#' button: the R version, random number generator and versions of
#' ***propose*** and \pkg{ringbp} it was produced with. The seed is reported
#' with the simulation settings (see [export_settings_table()]), and the R
#' packages in their own table (see [export_packages_table()]).
#'
#' @return A named `list` of `character` strings: `r_version`, `rng`,
#' `propose_version` and `ringbp_version` (with where it was installed from,
#' see [package_source()]).
#' @keywords internal
#' @importFrom utils packageDescription
export_metadata <- function() {
  list(
    r_version = as.character(getRversion()),
    # the random number generator, normal and sampling methods: a seed only
    # reproduces results with the same ones
    rng = paste(RNGkind(), collapse = ", "),
    propose_version = propose_description()$Version,
    ringbp_version = paste0(
      packageDescription("ringbp")$Version, " (",
      package_source("ringbp"), ")"
    )
  )
}

#' Where an installed R package was installed from
#'
#' @description
#' Reads the same information \pkg{renv} records in a lockfile: the repository a
#' package was installed from (e.g. `"CRAN"`), or, for a package installed from
#' GitHub, its repository and the commit it was installed at, since a
#' development version's number alone doesn't identify its code.
#'
#' @param package A `character` string, the package's name.
#'
#' @return A `character` string, e.g. `"CRAN"` or
#' `"GitHub (epiforecasts/ringbp@1a2b3c4)"`, or `"unknown"`.
#' @keywords internal
#' @importFrom utils packageDescription
package_source <- function(package) {
  desc <- suppressWarnings(packageDescription(package))
  if (!is.list(desc)) {
    return("unknown")
  }
  if (identical(tolower(desc$RemoteType), "github")) {
    return(sprintf(
      "GitHub (%s/%s@%s)",
      desc$RemoteUsername, desc$RemoteRepo, substr(desc$RemoteSha, 1, 7)
    ))
  }
  if (!is.null(desc$Repository)) desc$Repository else "unknown"
}

#' All the R packages some packages depend on, recursively
#'
#' @description
#' The packages, the packages they depend on, the packages those depend on,
#' and so on, as \pkg{renv} would record them in a lockfile. R's base
#' packages (such as \pkg{stats}) are left out, as they come with R and are
#' covered by the R version.
#'
#' @param packages A `character` vector of package names.
#' @param include A `logical`: whether to include `packages` themselves, as
#' well as their dependencies. Defaults to `FALSE`.
#'
#' @return A `character` vector of package names, in alphabetical order.
#' @keywords internal
#' @importFrom utils installed.packages
#' @importFrom tools package_dependencies
recursive_dependencies <- function(packages, include = FALSE) {
  installed <- installed.packages()
  deps <- package_dependencies(
    packages,
    db = installed,
    which = c("Depends", "Imports", "LinkingTo"),
    recursive = TRUE
  )
  deps <- unique(c(if (include) packages, unlist(deps, use.names = FALSE)))
  base <- rownames(installed)[installed[, "Priority"] %in% "base"]
  sort(setdiff(deps, c(base, "R")), method = "radix")
}

#' Short citation for an R package, for an exported report
#'
#' @description
#' A short author-year citation for an R package, e.g. "Hellewell et al.
#' (2026)", from its [utils::citation()] (its `CITATION` file, or one built
#' from its `DESCRIPTION`), with a link to the work cited: its DOI if it has
#' one, otherwise its URL, otherwise the package's first `DESCRIPTION` URL,
#' otherwise its CRAN page.
#'
#' @param package A `character` string, an installed package's name.
#'
#' @return A named `list` with elements `text` (e.g. `"Venables and Ripley
#' (2002)"`, or the package's name if it has no usable citation) and `url` (a
#' `character` string, or `NA`).
#' @keywords internal
#' @importFrom utils citation packageDescription
package_citation <- function(package) {
  # the first URL in a field that may list several
  first_url <- function(x) {
    if (is.null(x) || length(x) == 0 || is.na(x[1])) {
      return(NA_character_)
    }
    urls <- regmatches(x[1], gregexpr("https?://[^ ,\n<>]+", x[1]))[[1]]
    if (length(urls)) urls[1] else NA_character_
  }
  entry <- tryCatch(
    suppressWarnings(citation(package))[[1]],
    error = function(e) NULL
  )
  desc <- suppressWarnings(packageDescription(package))
  fallback_url <- first_url(desc$URL)
  if (is.na(fallback_url) && identical(desc$Repository, "CRAN")) {
    fallback_url <- paste0("https://CRAN.R-project.org/package=", package)
  }
  if (is.null(entry)) {
    return(list(text = package, url = fallback_url))
  }
  # authors' family names (or the whole name, for an organisation)
  authors <- vapply(entry$author, function(person) {
    if (length(person$family)) {
      paste(person$family, collapse = " ")
    } else {
      paste(person$given, collapse = " ")
    }
  }, character(1))
  who <- if (length(authors) == 0) {
    package
  } else if (length(authors) == 1) {
    authors
  } else if (length(authors) == 2) {
    paste(authors, collapse = " and ")
  } else {
    paste(authors[1], "et al.")
  }
  year <- if (length(entry$year) && !is.na(entry$year)) entry$year else "n.d."
  url <- if (length(entry$doi)) {
    paste0("https://doi.org/", entry$doi)
  } else {
    first_url(entry$url)
  }
  if (is.na(url)) url <- fallback_url
  list(text = paste0(who, " (", year, ")"), url = url)
}

#' Table of the R packages behind a report, for an exported report
#'
#' @description
#' Every R package needed to produce the report's results, as \pkg{renv} would
#' record them in a lockfile, with each one's version, where it was installed
#' from, and a short citation: the packages \pkg{ringbp} (the outbreak model)
#' depends on, and the packages the ***propose*** app depends on (its
#' `DESCRIPTION` Imports, from [propose_description()]), each including the
#' dependencies of their dependencies. \pkg{ringbp} itself is reported with the
#' other versions in [export_metadata()], and cited in [export_references()].
#'
#' R's base packages are left out, as they come with R and are covered by the
#' R version.
#'
#' @return A `data.frame` with `character` columns `Package`, `Version`,
#' `Source` (see [package_source()]) and `Citation` (see
#' [package_citation()]), and `citation_url` (the citation's link, which the
#' report shows as a link on `Citation` rather than as a column), one row per
#' package, in alphabetical order.
#' @keywords internal
#' @importFrom utils packageDescription
export_packages_table <- function() {
  # which packages: propose's Imports, without version requirements
  # ("ringbp (>= 1.0.0)" becomes "ringbp"), and their and {ringbp}'s
  # dependencies
  imports <- propose_description()$Imports
  imports <- if (is.null(imports)) {
    character(0)
  } else {
    trimws(sub("\\(.*", "", strsplit(imports, ",")[[1]]))
  }
  packages <- union(
    recursive_dependencies("ringbp"),
    recursive_dependencies(imports, include = TRUE)
  )
  packages <- sort(setdiff(packages, "ringbp"), method = "radix")

  # describe each package: its version, source and citation
  citations <- lapply(packages, package_citation)
  data.frame(
    Package = packages,
    # the version as written in the package's DESCRIPTION (e.g. "7.3-65"),
    # as {renv} records it; packageVersion() would give "7.3.65"
    Version = vapply(
      packages, function(p) packageDescription(p)$Version, character(1)
    ),
    Source = vapply(packages, package_source, character(1)),
    Citation = vapply(citations, `[[`, character(1), "text"),
    citation_url = vapply(citations, `[[`, character(1), "url"),
    row.names = NULL
  )
}

#' Describe the simulated pathogen, for an exported report
#'
#' @description
#' Names the pathogen preset a simulation started from, described as a novel,
#' pathogen-like outbreak: e.g. "novel SARS-like pathogen". "-like" makes clear
#' the simulation resembles that pathogen rather than reproducing it, since
#' the parameters may have been changed from the preset's literature
#' estimates. "Novel" reflects the model's assumption that the whole
#' population is susceptible. Disease X, a hypothetical pathogen by
#' definition, is described as "novel Disease X", without "-like".
#'
#' @param key A `character` string, the pathogen preset's key in
#' [PATHOGEN_LABELS] (the `pathogen_defaults` input), e.g. `"sars"`.
#'
#' @return A named `list` of `character` strings: `description` (e.g.
#' `"novel SARS-like pathogen"`) and `preset` (the preset's name, e.g.
#' `"SARS"`).
#' @keywords internal
export_pathogen <- function(key) {
  preset <- pathogen_label(key)
  description <- if (identical(key, "disease_x")) {
    paste("novel", preset)
  } else {
    # "-like" goes on the pathogen's name, before any variant in brackets:
    # "COVID-19 (Delta)" becomes "COVID-19-like (Delta)"
    paste(
      "novel", sub("^(.*?)( \\(.*\\))?$", "\\1-like\\2", preset), "pathogen"
    )
  }
  list(description = description, preset = preset)
}

#' Describe the values a swept parameter took, for an exported report
#'
#' @description
#' Describes the levels of a parameter a page sweeps (repeating the
#' simulation at each, with every other parameter fixed): as a range with a
#' step if they are evenly spaced, otherwise listed. Used by the report's
#' Methods text ([export_methods()]) and parameters table
#' ([export_params_table()]).
#'
#' @param x A `numeric` vector, the swept values in order, e.g. the
#' percentages of contacts traced.
#' @param suffix A `character` string written after each value. Defaults to
#' `"%"`.
#'
#' @return A `character` string: `"from 0% to 100% in steps of 20%"` for
#' evenly spaced values (three or more), `"over 0%, 50% and 90%"` otherwise,
#' or just the value, e.g. `"40%"`, for a single one.
#' @keywords internal
sweep_levels <- function(x, suffix = "%") {
  num <- function(x) format(signif(x, 3), big.mark = ",", trim = TRUE)
  values <- paste0(num(x), suffix)
  steps <- diff(x)
  if (length(x) == 1) {
    values
  } else if (length(x) >= 3 && all(abs(steps - steps[1]) < 1e-8)) {
    paste0(
      "from ", values[1], " to ", values[length(values)], " in steps of ",
      num(steps[1]), suffix
    )
  } else {
    paste(
      "over",
      paste(
        paste(values[-length(values)], collapse = ", "), "and",
        values[length(values)]
      )
    )
  }
}

#' Description of the simulation method, for an exported report
#'
#' @description
#' The paragraphs at the start of a report's Methods section: how \pkg{ringbp}
#' simulates outbreaks, written for the scenario that was run, with its
#' values (the initial cases, offspring distribution, delays, interventions
#' and caps) in the text. The full set of parameters is also in the report's
#' parameters table.
#'
#' Citations are written as numbered markers, e.g. `"[2]"`, which the report
#' shows as superscripts; the numbers refer to [export_references()].
#'
#' @param params A canonical parameter list. See [canonical].
#' @param shared A `list` with elements `replicates`, `initial_cases`,
#' `cap_max_days` and `cap_cases`, as passed to [run_scenario()].
#' @param pathogen A `list` describing the pathogen preset the simulation
#' started from, from [export_pathogen()].
#' @param sweep `NULL` (the default) for a single scenario, or, for a page
#' that sweeps a parameter (repeating the simulation at several of its
#' values, with every other parameter fixed), a named `list` with one
#' element: the swept parameter's values, named by its canonical parameter.
#' Supported: `symptomatic_traced`, the percentages of contacts traced
#' (***Tracing Effectiveness*** page), e.g.
#' `list(symptomatic_traced = c(0, 20, 40, 60, 80, 100))`. The text then
#' describes the sweep in place of the parameter's single value.
#'
#' @return A `character` vector, one element per paragraph.
#' @keywords internal
export_methods <- function(params, shared, pathogen, sweep = NULL) {
  s <- scenario_summary(params)
  num <- function(x) format(signif(x, 3), big.mark = ",")
  days <- function(x) sprintf("%.1f", x)
  pct <- function(name) format_param(name, params[[name]])
  dist <- function(x) tolower(unname(DISTRIBUTION_LABELS[x]))
  # the swept percentages of contacts traced, or NULL if not swept
  traced_levels <- sweep$symptomatic_traced

  # how the swept percentages were set, e.g. "was varied from 0% to 100% in
  # steps of 20%", or "was set to 40%" for a single level
  levels_text <- function(x) {
    if (length(x) == 1) {
      paste("was set to", sweep_levels(x))
    } else {
      paste("was varied", sweep_levels(x))
    }
  }

  # how variable transmission is, for a Negative Binomial offspring
  # distribution (its dispersion, k); other distributions have none
  dispersion <- function(distribution, disp) {
    if (identical(distribution, "nbinom") && is.finite(disp)) {
      paste0(" and dispersion (k) of ", num(disp))
    } else {
      ""
    }
  }

  transmission <- paste0(
    "Outbreaks of a ", pathogen$description, " were simulated with the ",
    "ringbp R package [2], an individual-based branching process model of an ",
    "emerging outbreak. The pathogen is assumed to be novel, so the whole ",
    "population is susceptible. The parameters started from propose's ",
    pathogen$preset, " presets and may have been changed from them; the ",
    "values used are given in the parameters table. ",
    "Each simulated outbreak started from ", num(shared$initial_cases),
    " initial cases. Each case infects a random number of new cases, drawn ",
    "from a ", dist(params$community_distribution), " offspring ",
    "distribution with a basic reproduction number (R0) of ", num(s$r0),
    dispersion(params$community_distribution, params$community_disp),
    ", at times relative to its own symptom onset. The incubation period ",
    "follows a ", dist(params$incubation_distribution), " distribution with ",
    "a mean of ", days(s$incubation_mean), " days (standard deviation ",
    days(s$incubation_sd), " days), and ", pct("presymptomatic_transmission"),
    " of transmission occurs before symptom onset. ",
    pct("asymptomatic_pct"), " of cases are asymptomatic",
    if (is.na(params$asymptomatic_r0)) {
      "."
    } else {
      paste0(", with an R0 of ", num(params$asymptomatic_r0), ".")
    }
  )

  interventions <- if (isFALSE(params$isolation_on)) {
    paste(
      "No interventions were applied: cases were not isolated, and no",
      "contacts were traced."
    )
  } else {
    paste0(
      "Symptomatic cases are isolated a mean of ", days(s$delay_mean),
      " days (standard deviation ", days(s$delay_sd), " days) after symptom ",
      "onset, after which they transmit with an R0 of ",
      num(params$isolated_r0), ". ",
      if (!is.null(traced_levels)) {
        paste0(
          "The percentage of each case's contacts that are traced ",
          levels_text(traced_levels), ", with every other parameter fixed. ",
          if (isTRUE(params$quarantine)) {
            "Traced contacts are quarantined before symptom onset. "
          } else {
            "Traced contacts who become cases are isolated sooner. "
          }
        )
      } else if (isTRUE(all.equal(params$symptomatic_traced, 0))) {
        "No contacts are traced. "
      } else {
        paste0(
          pct("symptomatic_traced"), " of each case's contacts are traced, ",
          if (isTRUE(params$quarantine)) {
            "and traced contacts are quarantined before symptom onset. "
          } else {
            "so traced contacts who become cases are isolated sooner. "
          }
        )
      },
      "The test sensitivity is ", num(params$test_sensitivity),
      ", and contact tracing and testing start on day ",
      num(params$npi_activation_day), " of the outbreak."
    )
  }

  outcome <- paste0(
    "Each simulated outbreak runs until it goes extinct or reaches ",
    num(shared$cap_cases), " cases or ", num(shared$cap_max_days), " days; ",
    "an outbreak is counted as controlled if it goes extinct before reaching ",
    "either cap. ",
    if (!is.null(traced_levels)) {
      paste0(
        "The simulation was repeated ", num(shared$replicates), " times at ",
        # a sweep can have a single level (when its from and to are equal)
        if (length(traced_levels) == 1) {
          "the one level of contact tracing, giving "
        } else {
          paste0(
            "each of the ", length(traced_levels), " levels of contact ",
            "tracing, giving, at each level, "
          )
        },
        "the probability of outbreak ",
        "control with a 95% confidence interval, the distribution of the ",
        "effective reproduction number, and the maximum weekly cases in the ",
        "outbreaks that were controlled."
      )
    } else {
      paste0(
        "The simulation was repeated ", num(shared$replicates),
        " times, giving the probability of outbreak control, with a 95% ",
        "confidence interval, and the range of outbreak trajectories."
      )
    }
  )

  c(transmission, interventions, outcome)
}

#' References for an exported report
#'
#' @description
#' Every numbered reference listed at the end of a report, and the numbers
#' that cite the parameters taken from published sources:
#'
#' * 1, the ***propose*** app ([propose_citation()]), and 2, the \pkg{ringbp}
#'   R package ([utils::citation()]), as cited on the ***Citation*** page;
#' * then any references the page adds (`page`), e.g. the analysis the page
#'   reproduces;
#' * then the published sources of the parameters the simulation ran with.
#'
#' The report's citation markers (e.g. `"[2]"`, see [export_methods()]) refer
#' to these numbers.
#'
#' @details
#' A parameter is cited if its value comes from a published source: the
#' pathogen preset in [PROPOSE_DEFAULTS] has an \pkg{epiparameterDB} entry for
#' it (`offspring_source`, `incubation_source`) and the user left it
#' unchanged, decided by the same functions the modelling pages use to cite a
#' source in the sidebar ([offspring_matches_preset()],
#' [incubation_matches_preset()]). The cited
#' parameters are the numeric ones: the community R0 and dispersion, and the
#' incubation period's parameters. Each source is numbered once, in the order
#' its parameters appear in the report's parameters table
#' ([export_params_table()]); a source giving several parameters, or the same
#' study giving two of them, shares one number.
#'
#' @param inputs A named `list` of the raw input values the simulation ran
#' with, as recorded by [shiny::reactiveValuesToList()] (`run$inputs`),
#' including the selected pathogen preset (`pathogen_defaults`).
#' @param page A `character` vector of HTML: the page's own references, which
#' follow ***propose*** and \pkg{ringbp}. Defaults to none.
#'
#' @return A `list` with elements `references`, a `character` vector of HTML,
#' one element per reference, in numbered order (formatted with the title in
#' italics and the URL or DOI as a link), and `citations`, a named `integer`
#' vector of each cited parameter's reference number, named by its canonical
#' parameter (for [export_params_table()]).
#' @keywords internal
#' @importFrom utils citation
export_references <- function(inputs, page = character()) {
  references <- c(
    format(propose_citation(), style = "html"),
    format(citation("ringbp"), style = "html"),
    page
  )

  # the parameters each published source gives, in the order of the
  # parameters table
  pathogen <- inputs$pathogen_defaults
  defaults <- PROPOSE_DEFAULTS[[pathogen]]
  sources <- list()
  if (!is.null(defaults$offspring_source) &&
        offspring_matches_preset(inputs, pathogen)) {
    sources <- c(sources, list(list(
      params = c("community_r0", "community_disp"),
      citation = defaults$offspring_source$citation
    )))
  }
  if (!is.null(defaults$incubation_source) &&
        incubation_matches_preset(inputs, pathogen)) {
    sources <- c(sources, list(list(
      params = c("incubation_par1", "incubation_par2"),
      citation = defaults$incubation_source$citation
    )))
  }

  # one number per study, in order of first appearance, after the other
  # references
  dois <- vapply(sources, function(source) source$citation$doi, character(1))
  studies <- unique(dois)
  citations <- integer()
  for (source in sources) {
    citations[source$params] <-
      length(references) + match(source$citation$doi, studies)
  }
  sources_html <- vapply(studies, function(doi) {
    format(as_bibentry(sources[[match(doi, dois)]]$citation), style = "html")
  }, character(1))

  list(references = c(references, unname(sources_html)), citations = citations)
}

#' An \pkg{epiparameterDB} citation as a bibliographic entry
#'
#' @description
#' Converts the `citation` of an \pkg{epiparameterDB} entry into a
#' [utils::bibentry()], so it is formatted in the same style as the report's
#' other references. An organisation author (e.g. "WHO Ebola Response Team")
#' has no family name in \pkg{epiparameterDB}, and is kept whole.
#'
#' @param citation The `citation` of an \pkg{epiparameterDB} entry: a `list`
#' with `author` (a `list` of authors, each with `given` and `family`),
#' `title`, `journal`, `year` and `doi`.
#'
#' @return A [utils::bibentry()] of type `"Article"`.
#' @keywords internal
#' @importFrom utils bibentry person
as_bibentry <- function(citation) {
  authors <- lapply(citation$author, function(a) {
    if (is.null(a$family)) {
      person(a$given)
    } else {
      person(given = a$given, family = a$family)
    }
  })
  bibentry(
    bibtype = "Article",
    author = do.call(c, authors),
    title = citation$title,
    journal = citation$journal,
    year = citation$year,
    doi = citation$doi
  )
}

#' Definitions behind the probability of outbreak control, for an exported
#' report
#'
#' @description
#' The notes in a report's Results section (under the results table, or
#' above the charts on a page that sweeps a parameter):
#' the technical definition of a controlled outbreak, matching how it is
#' counted (the extinction status [ringbp::scenario_sim()] records, read by
#' [ringbp::detect_extinct()] in [control_stats()]), and how the 95%
#' confidence interval is calculated (the Clopper-Pearson exact binomial
#' interval, from [stats::binom.test()]), with the run's numbers.
#'
#' @param controlled An `integer`, the number of simulated outbreaks that were
#' controlled, or `NULL` for a page that sweeps contact tracing, where each
#' level has its own number; the notes then describe the percentage
#' controlled at each level.
#' @param shared A `list` with elements `replicates`, `cap_max_days` and
#' `cap_cases`, as passed to [run_scenario()].
#'
#' @return A `list` of notes, each a `list` with elements `term` (what the note
#' defines) and `text`.
#' @keywords internal
export_control_notes <- function(controlled, shared) {
  num <- function(x) format(x, big.mark = ",")
  list(
    list(
      term = "Outbreak control",
      text = paste0(
        "A simulated outbreak is counted as controlled if it went extinct ",
        "within the simulation: when the simulation stopped, the onward ",
        "transmission of every case had been simulated and no infections ",
        "remained to be simulated (the extinction status recorded by ringbp). ",
        "The simulation stops when the outbreak goes extinct, reaches ",
        num(shared$cap_cases), " cases, or its next infection would occur ",
        "after day ", num(shared$cap_max_days), "; an outbreak stopped by ",
        "either cap is counted as not controlled. ",
        if (is.null(controlled)) {
          paste0(
            "At each level of contact tracing, the percentage of outbreaks ",
            "controlled is the percentage of that level's ",
            num(shared$replicates), " simulated outbreaks that were controlled."
          )
        } else {
          paste0(
            "The probability of outbreak control is the proportion of ",
            "simulated outbreaks that were controlled: ", num(controlled),
            " of ", num(shared$replicates), "."
          )
        }
      )
    ),
    list(
      term = "95% confidence interval",
      text = paste0(
        if (is.null(controlled)) {
          paste0(
            "In the outbreak control chart, the shaded band is the ",
            "Clopper-Pearson exact binomial 95% confidence interval for the ",
            "percentage controlled at each level ",
            "(the number controlled out of ", num(shared$replicates),
            " simulated outbreaks)"
          )
        } else {
          paste0(
            "The Clopper-Pearson exact binomial 95% confidence interval for ",
            "this proportion (", num(controlled), " controlled out of ",
            num(shared$replicates), " simulated outbreaks)"
          )
        },
        ", calculated with R's binom.test(). It reflects the uncertainty from ",
        "simulating a finite number of outbreaks: more simulation replicates ",
        "give a narrower interval."
      )
    )
  )
}

#' Parameter distribution charts for an exported report
#'
#' @description
#' The parameter distribution charts a report shows in its Methods section:
#' the offspring distribution, the incubation period, the onset-to-isolation
#' delay (only when cases are isolated) and the timing of presymptomatic
#' transmission. Each is built from the inputs the simulation ran with, by
#' the same functions that build the page's charts (e.g.
#' [incubation_dist_message()]), so the report matches the results even if
#' the inputs were changed afterwards.
#'
#' A chart whose inputs can't be drawn is left out rather than stopping the
#' export.
#'
#' @param inputs A named `list` of raw input values, recorded when the
#' simulation ran (from [shiny::reactiveValuesToList()]).
#' @param params The canonical parameter list for the same simulation (see
#' [canonical]), used to tell whether cases were isolated.
#'
#' @return A `list` of charts for the report, each a `list` with elements
#' `type` (`"offspring"` or `"density"`, which chart to draw), `title`,
#' `caption` and `message` (the chart's data, as the page's chart is sent it).
#' @keywords internal
export_distribution_charts <- function(inputs, params) {
  chart <- function(type, title, caption, message) {
    # req() stops with a (silent) error when an input is missing or invalid
    message <- tryCatch(message, error = function(e) NULL)
    if (is.null(message)) {
      return(NULL)
    }
    list(type = type, title = title, caption = caption, message = message)
  }
  charts <- list(
    chart(
      "offspring", "Offspring distribution",
      paste(
        "The probability distribution of the number of secondary cases each",
        "case causes. In the outbreak model, each case's number of new",
        "infections is sampled from this distribution: the community",
        "distribution for cases that are not isolated, and the isolated",
        "distribution for cases after they are isolated."
      ),
      offspring_dist_message(inputs)
    ),
    chart(
      "density", "Incubation period",
      paste(
        "The probability density of the incubation period: the delay from",
        "infection to symptom onset. In the outbreak model, each case's",
        "symptom onset time is sampled from this distribution, as a delay",
        "after the time it was infected."
      ),
      incubation_dist_message(inputs)
    ),
    if (!isFALSE(params$isolation_on)) {
      chart(
        "density", "Onset-to-isolation delay",
        paste(
          "The probability density of the delay from symptom onset to",
          "isolation. In the outbreak model, each symptomatic case's isolation",
          "time is sampled from this distribution, as a delay after its",
          "symptom onset; once isolated, a case transmits less (at the",
          "isolated R0). Cases found by contact tracing can be isolated",
          "sooner."
        ),
        onset_to_isolation_dist_message(inputs)
      )
    },
    chart(
      "density", "Presymptomatic transmission",
      paste(
        "The probability density of when transmission occurs relative to",
        "the infector's symptom onset (dashed line); transmission to its",
        "left is presymptomatic. In the outbreak model, the time of each new",
        "infection is sampled from this distribution, relative to its",
        "infector's symptom onset; its shape is set by the proportion of",
        "transmission that occurs before symptom onset."
      ),
      presymptomatic_dist_message(inputs)
    )
  )
  # drop the charts left out (NULL)
  Filter(Negate(is.null), charts)
}

#' Table of the parameters a simulation ran with, for an exported report
#'
#' @description
#' Turns a canonical parameter list into a two-column table of labelled,
#' formatted values, using the same labels ([param_label()]) and formatting
#' ([format_param()]) as the ***Compare*** page's parameter table. Parameters
#' that cannot affect the scenario (`NA`, see [canonical]) are reported as
#' "Not applicable".
#'
#' A value taken from a published source (see [export_references()])
#' is followed by its reference's number as a citation marker, e.g.
#' `"1.63 [3]"`, which the report shows as a superscript.
#'
#' @param params A canonical parameter list. See [canonical].
#' @param pathogen A `list` describing the pathogen preset the simulation
#' started from, from [export_pathogen()], shown as the table's first row.
#' @inheritParams export_methods
#' @param citations A named `integer` vector: for each parameter whose value
#' comes from a published source, named by its canonical parameter, the
#' number of its reference, as returned by [export_references()].
#' Defaults to `NULL` (no citations).
#'
#' @return A `data.frame` with `character` columns `Parameter` and `Value`, one
#' row per parameter. A swept parameter's value describes its levels, e.g.
#' "Varied from 0% to 100% in steps of 20%" (see [sweep_levels()]).
#' @keywords internal
export_params_table <- function(params,
                                pathogen,
                                sweep = NULL,
                                citations = NULL) {
  value <- vapply(names(params), function(nm) {
    x <- params[[nm]]
    if (!is.null(sweep[[nm]])) {
      levels <- sweep[[nm]]
      if (length(levels) == 1) {
        sweep_levels(levels)
      } else {
        paste("Varied", sweep_levels(levels))
      }
    } else if (length(x) != 1L || is.na(x)) {
      "Not applicable"
    } else if (nm %in% names(citations)) {
      # a value from a published source, with its citation marker
      sprintf("%s [%d]", format_param(nm, x), citations[[nm]])
    } else {
      format_param(nm, x)
    }
  }, character(1))
  data.frame(
    Parameter = c(
      "Pathogen",
      vapply(names(params), param_label, character(1), scenarios = list(params))
    ),
    Value = c(
      paste0(
        toupper(substr(pathogen$description, 1, 1)),
        substring(pathogen$description, 2),
        " (from the ", pathogen$preset, " presets)"
      ),
      unname(value)
    )
  )
}

#' Table of the simulation settings a run used, for an exported report
#'
#' @param shared A `list` with elements `replicates`, `initial_cases`,
#' `cap_max_days` and `cap_cases`, as passed to [run_scenario()].
#' @param seed An `integer`, the random seed the run used.
#' @param seed_chosen A `logical`: `TRUE` if the user entered the seed, `FALSE`
#' if it was chosen at random.
#'
#' @return A `data.frame` with `character` columns `Setting` and `Value`.
#' @keywords internal
export_settings_table <- function(shared, seed, seed_chosen) {
  data.frame(
    Setting = c(
      "Simulation replicates",
      "Initial cases",
      "Maximum simulation time",
      "Maximum number of cases",
      "Seed"
    ),
    Value = c(
      format(shared$replicates),
      format(shared$initial_cases),
      paste(format(shared$cap_max_days), "days"),
      format(shared$cap_cases, big.mark = ","),
      paste0(seed, if (seed_chosen) " (entered)" else " (chosen at random)")
    )
  )
}
