# ***propose***: a web app for proposing and evaluating targeted intervention scenarios in an emerging epidemic or pandemic using the `{ringbp}` R package <img src="www/images/logos/hex_logo.svg" align="right" width="120" />

> [!WARNING]
> Under active development

<!-- badges: start -->

[![DOI](https://zenodo.org/badge/DOI/10.5281/zenodo.18979784.svg)](https://doi.org/10.5281/zenodo.18979784)
[![R-CMD-check](https://github.com/joshwlambert/propose/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/joshwlambert/propose/actions/workflows/R-CMD-check.yaml)
[![Deploy app to gh-pages](https://github.com/joshwlambert/propose/actions/workflows/deploy-app.yaml/badge.svg?branch=main)](https://github.com/joshwlambert/propose/actions/workflows/deploy-app.yaml)
<!-- badges: end -->

## About ***propose***

***propose*** is a web application built using the [Shiny](https://shiny.posit.co/)
web framework for R. It provides an interactive, point-and-click interface to the
branching process outbreak simulations in the [`{ringbp}`](https://github.com/epiforecasts/ringbp)
R package, allowing users to explore targeted, individual-level interventions
(such as contact tracing and case isolation) for an emerging epidemic or pandemic
without writing any code.

You can use ***propose*** in three ways:

* **In your browser** — <https://joshwlambert.github.io/propose/> runs the app
  entirely in your browser using [Shinylive](https://posit-dev.github.io/r-shinylive/),
  which compiles R to WebAssembly. Nothing runs on a server, so any number of
  people can use it simultaneously without waiting for each other. The Home
  page appears straight away and starts the app in the background while you
  read it; the first visit downloads the R runtime and packages, so the app can
  take up to a minute to be ready. After that every page opens instantly.
  Simulations run on your own machine and are slower than the version hosted
  on a Shiny server.
* **Hosted online** (Shiny server) — <https://t3zjq0-joshua0lambert.shinyapps.io/propose/>
  runs on a server, with no installation required. Simulations are faster, but
  only a limited number of people can use it at the same time.
* **Locally** — install the package (see below), then clone this repository and
  launch the app from the project root with `shiny::runApp()`. `app.R` loads
  the code from the cloned repository with `pkgload::load_all()`, so changes to
  it take effect when the app is restarted.

## Known issues

### ***propose*** hosted on the Shiny server (shinyapps.io) can become slow and unresponsive

On the hosted version every user shares a small number of R processes on the
server, and R runs one calculation at a time. While one person's simulation is
running, everyone else's clicks wait behind it. Most of the app is quick enough
that this goes unnoticed, but outbreak simulations are not, especially those
that take several minutes. When several people use the app at once, requests
arrive faster than they clear, and the app becomes slow or stops responding
altogether.

### The browser version can fail to start on the first visit

The browser version downloads the R runtime and the app's packages on the first
visit. If one of those downloads does not complete, the app stops with an error
such as `Error starting app!` or
`Can't download Emscripten filesystem image metadata`.

**Reload the page.** Whatever downloaded successfully is kept in the browser
cache, so a reload has less to fetch and usually starts the app, occasionally
after a second attempt. If it still will not load:

* Check your network connection. The first visit transfers a large amount of
  data, and a slow, intermittent or restricted network (some institutional
  networks and proxies included) can interrupt it.
* Try a hard reload — `Ctrl`/`Cmd` + `Shift` + `R` — to discard a partly
  cached state and start the download again.

If you cannot get the ***propose*** app to work after reloading, use the
[hosted version](https://t3zjq0-joshua0lambert.shinyapps.io/propose/)
instead — it runs on a server, so there is nothing to download. Please also
[open an issue](https://github.com/joshwlambert/propose/issues/new), including
the error message and the browser you are using.

## Install ***propose***

```r
# check whether {pak} is installed
if (!require("pak")) install.packages("pak")
pak::pak("joshwlambert/propose")
```

## `{ringbp}` R package

The epidemic simulation model used in ***propose*** is from the [`{ringbp}` R package](https://github.com/epiforecasts/ringbp). `{ringbp}` is an open source R package hosted on the [epiforecasts GitHub organisation](https://github.com/epiforecasts) and is available on CRAN. Installing ***propose*** also installs `{ringbp}`, so you only need to install it yourself to use it outside the app:

```r
install.packages("ringbp")
```

***Warning***: ***propose*** does not currently work with the development version of `{ringbp}` (1.0.0.9000). Use the CRAN version to run ***propose*** locally.

## Help

To report a bug please open an
[issue](https://github.com/joshwlambert/propose/issues/new).

## Related projects

* [DAEDALUS Explore](https://daedalus.jameel-institute.org/) and the epidemiological model [DAEDALUS](https://jameel-institute.github.io/daedalus/) are similar to ***propose*** and its epidemiological model `{ringbp}`. DAEDALUS is an integrated health-economics model, to model the health, education, and economic costs of directly transmitted respiratory virus pandemics, under different scenarios of prior vaccine investment, policy interventions, and public behavioural change. The website app allows for running scenarios and comparing scenarios across countries, disease, responses, and other factors.

* [exploreringbp](https://github.com/epiforecasts/exploreringbp/tree/master) is a Shiny app that was developed alongside the initial development of the `{ringbp}` package. It allowed for running scenarios under different parameterisations and plotting aspects of simulated outbreaks using `{ringbp}`. exploreringbp is not actively maintained and is not currently compatible with the recent updates in `{ringbp}`.

## Third-party code

***propose*** is released under the MIT licence. It also bundles two JavaScript libraries for its interactive plots, in `www/lib/`, which are not covered by that licence and keep their own:

* [D3](https://d3js.org/) (`www/lib/d3-7.9.2.min.js`), copyright Mike Bostock, under the ISC licence (`www/lib/LICENSE-d3.txt`).
* [Observable Plot](https://observablehq.com/plot/) (`www/lib/plot-0.6.19.umd.min.js`), copyright Observable, Inc., under the ISC licence (`www/lib/LICENSE-observable-plot.txt`).
