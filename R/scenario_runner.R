#' Run outbreak scenarios in steps, with a progress bar and Cancel
#'
#' @description
#' Every modelling page runs its simulations through one of these: Explore runs
#' one scenario, Compare up to six, and the pre-packaged analyses one per value
#' of the parameter they vary (each tracing level, R0 value or contact tracing
#' strategy). Create one per module, in its server, with
#' `runner <- scenario_runner(session, ...)`, start a run with
#' `runner$start(scenarios, shared, seed)`, and read the page's results from
#' `runner$result()`.
#'
#' A run is made in steps of at most [SIM_CHUNK_SIZE] replicates, one step
#' per pass of an observer, with a pause of [SIM_STEP_PAUSE_MS] between steps.
#' Between steps the app updates the progress overlay
#' (`www/js/propose_progress.js`) and handles a click on its Cancel button,
#' which stops the run at the end of the step being run, closes the overlay and
#' keeps the previous results on the page. An error in a step stops the run
#' and is shown as a notification.
#'
#' Every scenario starts from the run's seed, so scenarios differ only by their
#' parameters, whichever order they run in. Within a scenario, each step
#' carries on the random number stream from where the last stopped, so a
#' scenario run in steps gives the same simulations as one
#' [ringbp::scenario_sim()] call with all its replicates, straight after
#' `set.seed(seed)`. A scenario's \pkg{ringbp} options are built at its first
#' step, after the seed is set, as building them draws random numbers.
#'
#' @param session The Shiny `session` of the calling module.
#' @param title A `character` string: the progress overlay's heading, e.g.
#' `"Running contact tracing sweep"`.
#' @param on_finish A `function` of two arguments, called when a run finishes,
#' that returns the page's results from the simulations: `simulations`, a
#' `list` with one [data.table::data.table] per scenario (the combined output
#' of [ringbp::scenario_sim()], carrying its `extinct` and `cap_cases`
#' attributes), and `info`, the `info` given to `start()`.
#' @param cancelled A `character` string: the notification shown when a run is
#' cancelled.
#'
#' @return A `list` with:
#' * `start`: a `function(scenarios, shared, seed, info = NULL)` that starts a
#'   run: `scenarios` is a `list` of canonical parameter lists (see
#'   [canonical]), `shared` the settings every scenario shares (see
#'   [shared_settings()]), `seed` the run's seed (an `integer`, e.g. from
#'   [set_sim_seed()]) and `info` anything to pass on to `on_finish`. Ignored
#'   while a run is in progress (the progress overlay covers the page, but this
#'   also guards against a run being started from the keyboard).
#' * `result`: a reactive returning what `on_finish` returned for the last run
#'   that finished; it waits ([shiny::req()]) until a run has finished.
#' * `count`: a reactive returning how many runs have finished, 0 before the
#'   first, so a page can show a prompt until there are results.
#' * `clear`: a `function()` that discards the results, as if no run had
#'   finished (e.g. when the Compare page's scenarios are cleared).
#' * `confirm`: a `function(n_sims, probe, start_run)` that estimates how long
#'   a run of `n_sims` simulations will take ([estimate_runtime()], timing
#'   `probe`, e.g. from [scenario_probe()]) and calls `start_run()` (which
#'   should call `start()`) straight away if it is quick, or after the user
#'   confirms in a pop-up ([runtime_modal()]) if it is expected to take more
#'   than [RUNTIME_WARN_SECONDS]. The pop-up's Run and Cancel buttons are
#'   handled here.
#' @keywords internal
#' @importFrom shiny invalidateLater isolate observe observeEvent reactive
#' @importFrom shiny reactiveVal removeModal req showModal showNotification
#' @importFrom ringbp scenario_sim sim_opts
#' @importFrom data.table rbindlist setattr
scenario_runner <- function(session,
                            title,
                            on_finish,
                            cancelled = "Analysis cancelled.") {
  # the run in progress (empty when none is): an environment, so the steps can
  # update it in place
  job <- new.env(parent = emptyenv())
  running <- reactiveVal(FALSE)
  # the page's results from the last run that finished, and how many have
  result <- reactiveVal(NULL)
  count <- reactiveVal(0L)

  # the run waiting for the user to confirm it in the runtime pop-up, if any
  pending <- new.env(parent = emptyenv())

  # start a run now if it is quick, or once the user confirms it if not
  confirm <- function(n_sims, probe, start_run) {
    seconds <- estimate_runtime(n_sims, probe = probe)
    if (seconds > RUNTIME_WARN_SECONDS) {
      pending$start_run <- start_run
      showModal(runtime_modal(session$ns, n_sims, seconds))
    } else {
      start_run()
    }
  }
  # the runtime pop-up's buttons (runtime_modal())
  observeEvent(session$input$ok, {
    removeModal()
    start_run <- pending$start_run
    rm(list = ls(pending), envir = pending)
    if (is.function(start_run)) start_run()
  })
  observeEvent(session$input$cancel, {
    rm(list = ls(pending), envir = pending)
    removeModal()
  })

  # close the progress overlay and stop running steps
  stop_run <- function() {
    running(FALSE)
    rm(list = ls(job), envir = job)
    session$sendCustomMessage("progressHide", list())
  }

  # start a run: plan its steps and open the progress overlay
  start <- function(scenarios, shared, seed, info = NULL) {
    # nothing to run, or a run already in progress
    if (isolate(running()) || length(scenarios) == 0L) {
      return(invisible())
    }
    # each scenario's replicates, split into steps of at most SIM_CHUNK_SIZE:
    # one row per step, in the order they are run
    n_chunks <- ceiling(shared$replicates / SIM_CHUNK_SIZE)
    chunk_sizes <- rep(SIM_CHUNK_SIZE, n_chunks)
    chunk_sizes[n_chunks] <-
      shared$replicates - SIM_CHUNK_SIZE * (n_chunks - 1)

    list2env(envir = job, list(
      scenarios = scenarios,
      shared = shared,
      seed = seed,
      info = info,
      steps = data.frame(
        scenario = rep(seq_along(scenarios), each = n_chunks),
        size = rep(chunk_sizes, times = length(scenarios))
      ),
      pos = 0L,
      # the simulations so far for each scenario, a list of steps each
      sims = vector("list", length(scenarios)),
      # the current scenario's {ringbp} options, built at its first step
      opts = NULL,
      # the random number generator's state after the last step
      rng = NULL
    ))

    session$sendCustomMessage("progressShow", list(
      title = title,
      total = shared$replicates * length(scenarios),
      cancelId = session$ns("stop_run")
    ))
    running(TRUE)
  }

  # run the next step, and finish the run after its last step
  run_step <- function() {
    job$pos <- job$pos + 1L
    step <- job$steps[job$pos, ]
    earlier <- seq_len(job$pos - 1L)
    earlier_here <- earlier[job$steps$scenario[earlier] == step$scenario]

    if (length(earlier_here) == 0L) {
      # a scenario's first step: start from the run's seed, then build its
      # options (which draws random numbers)
      set.seed(job$seed)
      job$opts <- scenario_opts(job$scenarios[[step$scenario]])
    } else {
      # carry on the random number stream from where the last step stopped
      # nolint next: object_name_linter.
      assign(".Random.seed", job$rng, envir = globalenv())
    }

    sim <- scenario_sim(
      n = step$size,
      initial_cases = job$shared$initial_cases,
      offspring = job$opts$offspring,
      delays = job$opts$delays,
      event_probs = job$opts$event_probs,
      interventions = job$opts$interventions,
      sim = sim_opts(
        cap_max_days = job$shared$cap_max_days,
        cap_cases = job$shared$cap_cases
      )
    )
    job$rng <- get(".Random.seed", envir = globalenv())
    # number this step's replicates on from the scenario's earlier steps
    sim$sim <- sim$sim + sum(job$steps$size[earlier_here])
    job$sims[[step$scenario]] <- c(job$sims[[step$scenario]], list(sim))

    session$sendCustomMessage("progressUpdate", list(
      done = sum(job$steps$size[seq_len(job$pos)])
    ))

    if (job$pos == nrow(job$steps)) {
      simulations <- lapply(job$sims, function(steps) {
        combined <- rbindlist(steps)
        # rbindlist() drops the attributes scenario_sim() sets, which
        # detect_extinct() reads: whether each replicate went extinct, and the
        # case cap
        setattr(combined, "extinct", unlist(lapply(steps, attr, "extinct")))
        setattr(combined, "cap_cases", attr(steps[[1]], "cap_cases"))
        combined
      })
      # hand the results to the page, then close the overlay, so the results
      # are already on the page when it closes
      result(on_finish(simulations, job$info))
      count(count() + 1L)
      stop_run()
    }
  }

  # one step per pass; invalidateLater() hands control back to the app for
  # SIM_STEP_PAUSE_MS between steps, so it can handle a click on Cancel and
  # update the progress overlay, then runs the next
  observe({
    req(running())
    isolate(tryCatch(run_step(), error = function(e) {
      stop_run()
      showNotification(
        paste("The simulation stopped with an error:", conditionMessage(e)),
        type = "error"
      )
    }))
    if (isolate(running())) invalidateLater(SIM_STEP_PAUSE_MS)
  })

  # Cancel, in the progress overlay
  observeEvent(session$input$stop_run, {
    req(running())
    stop_run()
    showNotification(cancelled, type = "message")
  })

  list(
    start = start,
    confirm = confirm,
    result = reactive(req(result())),
    # read-only for the page: only a run or clear() changes it
    count = reactive(count()),
    clear = function() {
      result(NULL)
      count(0L)
    }
  )
}
