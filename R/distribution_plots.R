#' Offspring distribution probability mass at `x`
#'
#' Evaluate the offspring distribution probability mass function (PMF) at the
#' non-negative integer values in `x`. Handles the negative binomial, Poisson
#' and geometric parameterisations used in [ringbp::offspring_opts()].
#'
#' @param distribution A `character` string. One of `"nbinom"`, `"pois"` or
#' `"geom"`.
#' @param r0 A `numeric` value. Mean of the offspring distribution (R0).
#' @param disp A `numeric` value. Dispersion parameter (`k`) of the negative
#' binomial distribution. Ignored when `distribution` is `"pois"` or `"geom"`.
#' @param x A `numeric` vector of non-negative integers at which to evaluate
#' the PMF.
#'
#' @return A `numeric` vector of probabilities the same length as `x`.
#' @keywords internal
offspring_pmf <- function(distribution, r0, disp, x) {
  if (distribution == "nbinom") {
    dnbinom(x, mu = r0, size = disp)
  } else if (distribution == "pois") {
    dpois(x, lambda = r0)
  } else if (distribution == "geom") {
    dgeom(x, prob = 1 / (1 + r0))
  }
}

#' 99th percentile of the offspring distribution
#'
#' Compute the 99th percentile of the offspring distribution. Used to choose
#' a sensible upper limit for the x-axis of [offspring_dist_plot()].
#'
#' @inheritParams offspring_pmf
#'
#' @return A single `numeric` value.
#' @keywords internal
offspring_x_max <- function(distribution, r0, disp) {
  if (distribution == "nbinom") {
    qnbinom(0.99, mu = r0, size = disp)
  } else if (distribution == "pois") {
    qpois(0.99, lambda = r0)
  } else if (distribution == "geom") {
    qgeom(0.99, prob = 1 / (1 + r0))
  }
}

#' Offspring distribution probabilities for community and isolated cases
#'
#' Computes the offspring probability mass function for the community and
#' isolated settings (and asymptomatic cases when the advanced UI enables
#' them) from a module's inputs, for the offspring distribution plots. Uses
#' [shiny::req()] to stop silently while inputs are missing or invalid.
#'
#' @param input The Shiny `input` reactive of the calling module.
#'
#' @return A `data.frame` with columns `x` (number of secondary cases),
#' `density` (probability) and `setting` (a `factor`: Community, Isolated and,
#' when shown, Asymptomatic).
#' @keywords internal
offspring_dist_data <- function(input) {
  # asymptomatic cases are only drawn as a separate group when the advanced
  # UI toggle is enabled; otherwise they are assumed equal to community.
  show_asymptomatic <- FALSE
  # handle different parameterisation from basic and advanced UIs
  if (isTRUE(input$transmissibility_ui == "basic")) {
    # guard for startup where input is NULL before the radioButtons registers
    req(input$basic_transmission_variability)
    k <- BASIC_K[[input$basic_transmission_variability]]
    community_distribution <- "nbinom"
    isolated_distribution <- "nbinom"
    community_r0 <- input$basic_community_r0
    isolated_r0 <- input$basic_isolated_r0
    community_disp <- k
    isolated_disp <- k
  } else {
    community_distribution <- input$community_offspring_distribution
    isolated_distribution <- input$isolated_offspring_distribution
    community_r0 <- input$community_r0
    isolated_r0 <- input$isolated_r0
    community_disp <- input$community_disp
    isolated_disp <- input$isolated_disp
    if (isTRUE(input$asymptomatic_transmissibility_different)) {
      show_asymptomatic <- TRUE
      asymptomatic_distribution <- input$asymptomatic_offspring_distribution
      asymptomatic_r0 <- input$asymptomatic_r0
      asymptomatic_disp <- input$asymptomatic_disp
    }
  }

  # validate parameters shared by UI modes
  req(community_distribution, isolated_distribution)
  req(!is.na(community_r0), community_r0 >= 0)
  req(!is.na(isolated_r0), isolated_r0 >= 0)
  if (community_distribution == "nbinom") {
    req(!is.na(community_disp), community_disp > 0)
  }
  if (isolated_distribution == "nbinom") {
    req(!is.na(isolated_disp), isolated_disp > 0)
  }
  if (show_asymptomatic) {
    req(asymptomatic_distribution)
    req(!is.na(asymptomatic_r0), asymptomatic_r0 >= 0)
    if (asymptomatic_distribution == "nbinom") {
      req(!is.na(asymptomatic_disp), asymptomatic_disp > 0)
    }
  }

  x_max <- max(
    offspring_x_max(community_distribution, community_r0, community_disp),
    offspring_x_max(isolated_distribution, isolated_r0, isolated_disp),
    if (show_asymptomatic) {
      offspring_x_max(asymptomatic_distribution, asymptomatic_r0, asymptomatic_disp)
    } else {
      0
    },
    5
  )
  x <- 0:x_max
  df <- rbind(
    data.frame(
      x = x,
      density = offspring_pmf(
        community_distribution,
        community_r0,
        community_disp,
        x
      ),
      setting = "Community"
    ),
    data.frame(
      x = x,
      density = offspring_pmf(
        isolated_distribution,
        isolated_r0,
        isolated_disp,
        x
      ),
      setting = "Isolated"
    )
  )
  if (show_asymptomatic) {
    df <- rbind(
      df,
      data.frame(
        x = x,
        density = offspring_pmf(
          asymptomatic_distribution,
          asymptomatic_r0,
          asymptomatic_disp,
          x
        ),
        setting = "Asymptomatic"
      )
    )
  }
  # fix a stable group order (Community, Isolated, then Asymptomatic when
  # shown), which the chart uses for its bars, colours and legend
  df$setting <- droplevels(
    factor(df$setting, levels = c("Community", "Isolated", "Asymptomatic"))
  )
  df
}

#' Send the offspring distribution to the browser for an interactive chart
#'
#' Sends the offspring distribution probabilities to the browser whenever the
#' module's transmission inputs change, where the 'plotOffspringDist' handler
#' in `www/propose_plots.js` draws them as an interactive (Observable Plot)
#' grouped bar chart. Intended to be called inside a module
#' [shiny::moduleServer()] block.
#'
#' @param input The Shiny `input` reactive of the calling module.
#' @param session The Shiny `session` of the calling module.
#' @param box A `character` string: the (un-namespaced) id of the `div` the
#' chart is drawn into.
#'
#' @return Called for its side effect; an [shiny::observe()] observer.
#' @keywords internal
offspring_dist_plot <- function(input, session, box) {
  observe({
    session$sendCustomMessage(
      "plotOffspringDist",
      c(list(id = session$ns(box)), offspring_dist_message(input))
    )
  })
}

#' The offspring distribution chart's message, without its target div
#'
#' @description
#' What [offspring_dist_plot()] sends to the browser, apart from the id of the
#' div to draw into: shared with the ***Export results*** report, which draws
#' the chart from the inputs a simulation ran with.
#'
#' @inheritParams offspring_dist_data
#'
#' @return A `list` with element `data`, the distribution (see
#' [offspring_dist_data()]) with `setting` as `character`.
#' @keywords internal
offspring_dist_message <- function(input) {
  df <- offspring_dist_data(input)
  # factor to character: the settings, in their factor (and plot) order
  df$setting <- as.character(df$setting)
  list(data = df)
}

#' Incubation period probability density
#'
#' Computes the incubation period probability density under the
#' user-selected parametric distribution (`"lnorm"`, `"gamma"` or
#' `"weibull"`, or a gamma distribution from the basic UI's mean and
#' variability), from 0 to its 99th percentile, for the incubation period
#' plots. Uses [shiny::req()] to stop silently while inputs are missing or
#' invalid.
#'
#' @inheritParams offspring_dist_data
#'
#' @return A `data.frame` with columns `x` (days) and `y` (density), at 200
#' evenly spaced points.
#' @keywords internal
incubation_dist_data <- function(input) {
  # handle different parameterisation from basic and advanced UIs
  if (isTRUE(input$incubation_ui == "basic")) {
    # guard for startup where input is NULL before the radioButtons registers
    req(input$basic_incubation_variability)
    req(!is.na(input$basic_incubation_mean), input$basic_incubation_mean > 0)
    shape <- BASIC_DELAY_SHAPE[[input$basic_incubation_variability]]
    scale <- input$basic_incubation_mean / shape
    q_max <- qgamma(0.99, shape = shape, scale = scale)
    x <- seq(0, q_max, length.out = 200)
    y <- dgamma(x, shape = shape, scale = scale)
  } else {
    req(input$incubation_distribution)
    if (input$incubation_distribution == "lnorm") {
      req(!is.na(input$incubation_meanlog), !is.na(input$incubation_sdlog))
      req(input$incubation_sdlog > 0)
      q_max <- qlnorm(
        0.99,
        meanlog = input$incubation_meanlog,
        sdlog = input$incubation_sdlog
      )
      x <- seq(0, q_max, length.out = 200)
      y <- dlnorm(
        x,
        meanlog = input$incubation_meanlog,
        sdlog = input$incubation_sdlog
      )
    } else if (input$incubation_distribution == "gamma") {
      req(!is.na(input$incubation_shape), !is.na(input$incubation_scale))
      req(input$incubation_shape > 0, input$incubation_scale > 0)
      q_max <- qgamma(
        0.99,
        shape = input$incubation_shape,
        scale = input$incubation_scale
      )
      x <- seq(0, q_max, length.out = 200)
      y <- dgamma(
        x,
        shape = input$incubation_shape,
        scale = input$incubation_scale
      )
    } else if (input$incubation_distribution == "weibull") {
      req(!is.na(input$incubation_shape), !is.na(input$incubation_scale))
      req(input$incubation_shape > 0, input$incubation_scale > 0)
      q_max <- qweibull(
        0.99,
        shape = input$incubation_shape,
        scale = input$incubation_scale
      )
      x <- seq(0, q_max, length.out = 200)
      y <- dweibull(
        x,
        shape = input$incubation_shape,
        scale = input$incubation_scale
      )
    }
  }
  data.frame(x = x, y = y)
}

#' Send the incubation period density to the browser for an interactive chart
#'
#' Sends the incubation period density to the browser whenever the module's
#' incubation period inputs change, where the 'plotDensity' handler in
#' `www/propose_plots.js` draws it as an interactive (Observable Plot) line
#' chart. Intended to be called inside a module [shiny::moduleServer()] block.
#'
#' @inheritParams offspring_dist_plot
#'
#' @return Called for its side effect; an [shiny::observe()] observer.
#' @keywords internal
incubation_dist_plot <- function(input, session, box) {
  observe({
    session$sendCustomMessage(
      "plotDensity",
      c(list(id = session$ns(box)), incubation_dist_message(input))
    )
  })
}

#' The incubation period chart's message, without its target div
#'
#' @description
#' What [incubation_dist_plot()] sends to the browser, apart from the id of
#' the div to draw into: shared with the ***Export results*** report.
#'
#' @inheritParams offspring_dist_data
#'
#' @return A `list` with elements `data`, `xlab`, `ylab` and `colour`.
#' @keywords internal
incubation_dist_message <- function(input) {
  list(
    data = incubation_dist_data(input),
    xlab = "Incubation period (days)",
    ylab = "Density",
    colour = "#4682B4"
  )
}

#' Send the onset-to-isolation delay density to the browser for a chart
#'
#' Sends the onset-to-isolation delay probability density (from
#' [onset_to_isolation_density()]) to the browser whenever the delay inputs
#' change, where the 'plotDensity' handler in `www/propose_plots.js` draws it
#' as an interactive (Observable Plot) line chart. Intended to be called inside
#' a module [shiny::moduleServer()] block.
#'
#' @inheritParams offspring_dist_plot
#' @param id_prefix A `character` string prepended to the onset-to-isolation
#' input IDs read by this plot (e.g. `"dct_"`). Must match the `id_prefix`
#' passed to the corresponding [delays_input()]. Defaults to `""`
#' (no prefix).
#' @param col A `character` string: the line colour, as a hex code (the
#' chart is drawn in the browser, which does not know every R colour name).
#' Defaults to `"#4682B4"` (R's `"steelblue"`).
#'
#' @return Called for its side effect; an [shiny::observe()] observer.
#' @keywords internal
onset_to_isolation_dist_plot <- function(input,
                                         session,
                                         box,
                                         id_prefix = "",
                                         col = "#4682B4") {
  observe({
    session$sendCustomMessage(
      "plotDensity",
      c(
        list(id = session$ns(box)),
        onset_to_isolation_dist_message(input, id_prefix, col)
      )
    )
  })
}

#' The onset-to-isolation delay chart's message, without its target div
#'
#' @description
#' What [onset_to_isolation_dist_plot()] sends to the browser, apart from the
#' id of the div to draw into: shared with the ***Export results*** report.
#'
#' @inheritParams onset_to_isolation_dist_plot
#'
#' @return A `list` with elements `data`, `xlab`, `ylab` and `colour`.
#' @keywords internal
onset_to_isolation_dist_message <- function(input,
                                            id_prefix = "",
                                            col = "#4682B4") {
  list(
    data = onset_to_isolation_density(input, id_prefix = id_prefix),
    xlab = "Onset-to-isolation delay (days)",
    ylab = "Density",
    colour = col
  )
}

#' Evaluate the onset-to-isolation delay probability density
#'
#' Compute the onset-to-isolation delay probability density under the
#' user-selected parametric distribution (`"lnorm"`, `"gamma"` or `"weibull"`)
#' for a single contact tracing strategy, reading the strategy's prefixed
#' inputs. Reactive guards ([shiny::req()]) stop silently until the relevant
#' inputs are valid, so this is intended to be called from within a reactive
#' context, such as the [shiny::observe()] in [onset_to_isolation_dist_plot()].
#'
#' @inheritParams onset_to_isolation_dist_plot
#'
#' @return A `data.frame` with numeric columns `x` (delay in days) and `y`
#' (density).
#' @keywords internal
onset_to_isolation_density <- function(input, id_prefix = "") {
  # Read the prefixed onset-to-isolation inputs for this strategy
  iid <- function(suffix) input[[paste0(id_prefix, suffix)]]
  # basic UI: Gamma with the mean fixed and shape from the variability choice
  if (isTRUE(iid("onset_to_isolation_ui") == "basic")) {
    variability <- iid("basic_onset_to_isolation_variability")
    mean <- iid("basic_onset_to_isolation_mean")
    req(variability)
    req(!is.na(mean), mean > 0)
    shape <- BASIC_DELAY_SHAPE[[variability]]
    scale <- mean / shape
    q_max <- qgamma(0.99, shape = shape, scale = scale)
    x <- seq(0, q_max, length.out = 200)
    return(data.frame(x = x, y = dgamma(x, shape = shape, scale = scale)))
  }
  distribution <- iid("onset_to_isolation_distribution")
  req(distribution)
  if (distribution == "lnorm") {
    meanlog <- iid("onset_to_isolation_meanlog")
    sdlog <- iid("onset_to_isolation_sdlog")
    req(!is.na(meanlog), !is.na(sdlog))
    req(sdlog > 0)
    q_max <- qlnorm(0.99, meanlog = meanlog, sdlog = sdlog)
    x <- seq(0, q_max, length.out = 200)
    y <- dlnorm(x, meanlog = meanlog, sdlog = sdlog)
  } else if (distribution == "gamma") {
    shape <- iid("onset_to_isolation_shape")
    scale <- iid("onset_to_isolation_scale")
    req(!is.na(shape), !is.na(scale))
    req(shape > 0, scale > 0)
    q_max <- qgamma(0.99, shape = shape, scale = scale)
    x <- seq(0, q_max, length.out = 200)
    y <- dgamma(x, shape = shape, scale = scale)
  } else if (distribution == "weibull") {
    shape <- iid("onset_to_isolation_shape")
    scale <- iid("onset_to_isolation_scale")
    req(!is.na(shape), !is.na(scale))
    req(shape > 0, scale > 0)
    q_max <- qweibull(0.99, shape = shape, scale = scale)
    x <- seq(0, q_max, length.out = 200)
    y <- dweibull(x, shape = shape, scale = scale)
  }
  data.frame(x = x, y = y)
}

#' Send onset-to-isolation delay densities for several strategies together
#'
#' Sends the onset-to-isolation delay probability density of several contact
#' tracing strategies to the browser, where the 'plotDensity' handler in
#' `www/propose_plots.js` overlays them on one interactive (Observable Plot)
#' line chart with a legend. Reuses [onset_to_isolation_density()] to evaluate
#' each strategy's prefixed inputs.
#'
#' @inheritParams onset_to_isolation_dist_plot
#' @param id_prefixes A named `character` vector mapping legend labels (the
#' names) to input `id_prefix`es (the values), e.g.
#' `c(Digital = "dct_", Manual = "mct_", Informal = "ict_")`.
#' @param palette A `character` vector of colours, one per strategy in the same
#' order as `id_prefixes`, used to colour the lines. Pass the same colours used
#' for the individual per-strategy plots to keep them consistent. Defaults to
#' `NULL` (every line `"#4682B4"`, R's `"steelblue"`).
#' @param toggles An optional `character` vector, the same length and order as
#' `id_prefixes`, of checkbox input IDs that switch each strategy on. Only
#' strategies whose toggle is `TRUE` are drawn. Defaults to `NULL` (all drawn).
#'
#' @return Called for its side effect; an [shiny::observe()] observer.
#' @keywords internal
onset_to_isolation_dist_plot_combined <- function(input,
                                                  session,
                                                  box,
                                                  id_prefixes,
                                                  palette = NULL,
                                                  toggles = NULL) {
  observe({
    cols_all <- if (is.null(palette)) {
      rep_len("#4682B4", length(id_prefixes))
    } else {
      rep_len(palette, length(id_prefixes))
    }
    # Keep only the strategies whose checkbox is ticked (all, if no toggles)
    keep <- if (is.null(toggles)) {
      seq_along(id_prefixes)
    } else {
      which(vapply(toggles, function(tg) isTRUE(input[[tg]]), logical(1)))
    }
    id_prefixes <- id_prefixes[keep]
    # Density for each kept strategy from its prefixed inputs, stacked with a
    # `series` column naming the strategy (no rows if none is ticked, which
    # draws an empty chart)
    dens <- lapply(names(id_prefixes), function(label) {
      d <- onset_to_isolation_density(input, id_prefix = id_prefixes[[label]])
      d$series <- rep(label, nrow(d))
      d
    })
    data <- if (length(dens)) {
      do.call(rbind, dens)
    } else {
      data.frame(x = numeric(0), y = numeric(0), series = character(0))
    }
    session$sendCustomMessage("plotDensity", list(
      id = session$ns(box),
      data = data,
      xlab = "Onset-to-isolation delay (days)",
      ylab = "Density",
      # the strategies, in order, and their line colours, for the legend
      series = I(names(id_prefixes)),
      colours = I(cols_all[keep]),
      series_label = "Strategy"
    ))
  })
}

#' Evaluate the presymptomatic transmission probability density
#'
#' Computes the skew-normal probability density used by
#' [ringbp::scenario_sim()] to model the timing of transmission relative to
#' the infector's symptom onset. The skew-normal shape parameter `alpha` is
#' derived from the proportion of transmission that occurs before symptom
#' onset. Uses [shiny::req()] to stop silently while inputs are missing or
#' invalid, so it is intended to be called from within a reactive context,
#' such as the [shiny::observe()] in [presymptomatic_dist_plot()].
#'
#' @inheritParams offspring_dist_data
#'
#' @return A `data.frame` with numeric columns `x` (time since symptom onset,
#' in days) and `y` (density), with 200 rows.
#' @keywords internal
presymptomatic_dist_data <- function(input) {
  req(!is.na(input$presymptomatic_transmission))
  req(
    input$presymptomatic_transmission >= 0,
    input$presymptomatic_transmission <= 100
  )
  # Match ringbp's parameterisation: xi = 0, omega = 2, alpha derived from
  # the proportion of transmission that occurs before symptom onset.
  # UI collects percentages; the model expects proportions (0-1).
  opts <- ringbp::event_prob_opts(
    asymptomatic = if (!is.na(input$asymptomatic)) input$asymptomatic / 100 else 0,
    presymptomatic_transmission = input$presymptomatic_transmission / 100,
    # symptomatic_traced doesn't influence the skew-normal alpha used below;
    # supply any value in [0, 1] to satisfy event_prob_opts()'s checks.
    symptomatic_traced = 0
  )
  alpha <- opts$alpha
  x_min <- sn::qsn(0.001, xi = 0, omega = 2, alpha = alpha)
  x_max <- sn::qsn(0.999, xi = 0, omega = 2, alpha = alpha)
  x <- seq(x_min, x_max, length.out = 200)
  data.frame(x = x, y = sn::dsn(x, xi = 0, omega = 2, alpha = alpha))
}

#' Send the presymptomatic transmission density to the browser for a chart
#'
#' Sends the presymptomatic transmission probability density (from
#' [presymptomatic_dist_data()]) to the browser whenever the inputs change,
#' where the 'plotDensity' handler in `www/propose_plots.js` draws it as an
#' interactive (Observable Plot) line chart, with a dashed vertical line at
#' symptom onset (day 0). Intended to be called inside a module
#' [shiny::moduleServer()] block.
#'
#' @inheritParams offspring_dist_plot
#'
#' @return Called for its side effect; an [shiny::observe()] observer.
#' @keywords internal
presymptomatic_dist_plot <- function(input, session, box) {
  observe({
    session$sendCustomMessage(
      "plotDensity",
      c(list(id = session$ns(box)), presymptomatic_dist_message(input))
    )
  })
}

#' The presymptomatic transmission chart's message, without its target div
#'
#' @description
#' What [presymptomatic_dist_plot()] sends to the browser, apart from the id
#' of the div to draw into: shared with the ***Export results*** report.
#'
#' @inheritParams offspring_dist_data
#'
#' @return A `list` with elements `data`, `xlab`, `ylab`, `colour` and
#' `vline`.
#' @keywords internal
presymptomatic_dist_message <- function(input) {
  list(
    data = presymptomatic_dist_data(input),
    xlab = "Time since symptom onset (days)",
    ylab = "Density",
    colour = "#4682B4",
    # a dashed vertical line at symptom onset: transmission to its left
    # is presymptomatic
    vline = 0
  )
}
