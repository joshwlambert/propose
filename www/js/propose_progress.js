// The progress overlay shown while outbreaks are simulated.
//
// It covers the page while a simulation runs, with a progress bar, how many
// outbreaks have been simulated, an estimate of the time left, and a Cancel
// button. Every modelling page runs its simulations in steps through
// scenario_runner() (R/scenario_runner.R), which sends a message after each
// one, so the bar moves as the work is done. There is also a "busy" mode, for
// work with nothing to count: a moving bar, no count and no Cancel button. No
// page uses it at present, as scenario_runner() always sends a count and a
// Cancel id.
//
// R controls it with three messages, sent with session$sendCustomMessage():
//   progressShow    { title, total, unit, cancelId }  open it; total and
//                   cancelId are left out for the busy mode
//   progressUpdate  { done }  the number of outbreaks simulated so far
//   progressHide    {}        close it
// Clicking Cancel sets the input named cancelId (the page's own namespaced
// id), which scenario_runner() watches to stop the run.
(function () {
  var overlay = null;   // the overlay element, built on first use
  var run = null;       // the run being shown: total, unit, cancelId, start
  var returnFocus = null;  // what had focus before the overlay opened

  var css =
    '.propose-progress { position: fixed; inset: 0; z-index: 1040;' +
    '  display: flex; align-items: center; justify-content: center;' +
    '  padding: 1rem; background: rgba(255, 255, 255, 0.85); }' +
    '.propose-progress[hidden] { display: none; }' +
    '.propose-progress-card { width: 100%; max-width: 30rem; padding: 2rem;' +
    '  background: var(--bs-body-bg, #fff); border-radius: 0.75rem;' +
    '  box-shadow: 0 0.5rem 2rem rgba(0, 0, 0, 0.15); text-align: center; }' +
    '.propose-progress-title { font-size: 1.25rem; margin: 0 0 1.25rem;' +
    '  color: var(--bs-primary); }' +
    '.propose-progress .progress { height: 1.25rem; }' +
    '.propose-progress-status { margin: 0.75rem 0 1.25rem;' +
    '  color: var(--bs-secondary-color); min-height: 1.5em; }';

  /**
   * Build the overlay and add it to the page, hidden.
   *
   * Called once, the first time a progress overlay is shown. Adds the
   * overlay's stylesheet to the page's head, and the overlay (a card with a
   * title, a progress bar, a status line and a Cancel button) to its body.
   * The Cancel button sets the run's `cancelId` input, and then shows
   * "Cancelling…" until the page's server closes the overlay, as the run only
   * stops at the end of the step it is on.
   *
   * @returns {void} Nothing: called for its side effect of setting `overlay`.
   */
  function build() {
    var style = document.createElement('style');
    style.textContent = css;
    document.head.appendChild(style);

    overlay = document.createElement('div');
    overlay.className = 'propose-progress';
    overlay.hidden = true;
    overlay.setAttribute('role', 'dialog');
    overlay.setAttribute('aria-modal', 'true');
    overlay.setAttribute('aria-labelledby', 'propose-progress-title');
    overlay.innerHTML =
      '<div class="propose-progress-card">' +
      '  <h2 class="propose-progress-title" id="propose-progress-title"></h2>' +
      '  <div class="progress" role="progressbar" aria-valuemin="0"' +
      '       aria-valuemax="100" aria-labelledby="propose-progress-title">' +
      '    <div class="progress-bar progress-bar-striped progress-bar-animated"></div>' +
      '  </div>' +
      // aria-live: screen readers announce the status as it changes
      '  <p class="propose-progress-status" aria-live="polite"></p>' +
      '  <button type="button" class="btn btn-outline-secondary">Cancel</button>' +
      '</div>';
    document.body.appendChild(overlay);

    // Cancel: tell the page's server, and show that it was heard, as the run
    // stops at the end of the step it is on
    overlay.querySelector('button').addEventListener('click', function () {
      if (!run || !run.cancelId) return;
      Shiny.setInputValue(run.cancelId, Date.now(), { priority: 'event' });
      this.disabled = true;
      this.textContent = 'Cancelling\u2026';
    });
  }

  // the page's elements setPageInert() made inert, to restore when it closes
  var madeInert = [];

  /**
   * Make the rest of the page inert while the overlay is open, or restore it.
   *
   * An inert element can't be clicked or focused, and screen readers skip it,
   * so while the overlay is open its Cancel button is the only control
   * reachable, by mouse or keyboard. Only the elements this made inert are
   * restored, so any already inert for another reason stay so.
   *
   * @param {boolean} inert - `true` to make every element of the page's body
   *   except the overlay inert, `false` to restore them.
   *
   * @returns {void} Nothing: called for its side effect on the page.
   */
  function setPageInert(inert) {
    if (inert) {
      Array.prototype.forEach.call(document.body.children, function (el) {
        if (el !== overlay && !el.inert) {
          el.inert = true;
          madeInert.push(el);
        }
      });
    } else {
      madeInert.forEach(function (el) { el.inert = false; });
      madeInert = [];
    }
  }

  /**
   * Describe the time left in words, rounded so it doesn't jump around.
   *
   * @param {number} seconds - The estimated time left, in seconds.
   *
   * @returns {string} "a few seconds left" under 10 seconds, the seconds to
   *   the nearest 5 under a minute (e.g. "about 40 seconds left"), otherwise
   *   the minutes (e.g. "about 3 minutes left").
   */
  function timeLeft(seconds) {
    if (seconds < 10) return 'a few seconds left';
    if (seconds < 60) return 'about ' + Math.round(seconds / 5) * 5 + ' seconds left';
    var minutes = Math.round(seconds / 60);
    return 'about ' + minutes + (minutes === 1 ? ' minute' : ' minutes') + ' left';
  }

  /**
   * Show how much of the run is done.
   *
   * Moves the bar to the percentage done, and sets the status line to the
   * count (e.g. "120 of 600 outbreaks simulated") and, part-way through, the
   * time left. The time left assumes the rest of the run goes at the same
   * pace as the steps so far.
   *
   * @param {number} done - The number simulated so far, out of the run's
   *   `total`.
   *
   * @returns {void} Nothing: called for its side effect on the overlay.
   */
  function setProgress(done) {
    var percent = Math.round(100 * done / run.total);
    var bar = overlay.querySelector('.progress-bar');
    bar.style.width = percent + '%';
    bar.textContent = percent + '%';
    overlay.querySelector('.progress').setAttribute('aria-valuenow', percent);

    var status = done.toLocaleString() + ' of ' + run.total.toLocaleString() +
      ' ' + run.unit + ' simulated';
    // the time left, from how long the steps so far have taken
    if (done > 0 && done < run.total) {
      var elapsed = (Date.now() - run.start) / 1000;
      status += ' \u00B7 ' + timeLeft(elapsed / done * (run.total - done));
    }
    overlay.querySelector('.propose-progress-status').textContent = status;
  }

  // Open the overlay at the start of a run (sent by a page's server). R sends:
  //   x.title      the heading, e.g. "Running contact tracing sweep"
  //   x.total      how many will be simulated, for the count and the bar;
  //                left out for the busy mode (a moving bar and no count)
  //   x.unit       what is counted, "outbreaks" if left out
  //   x.cancelId   the page's namespaced input id that Cancel sets; left out
  //                for no Cancel button
  Shiny.addCustomMessageHandler('progressShow', function (x) {
    if (!overlay) build();
    run = {
      total: x.total || null,
      unit: x.unit || 'outbreaks',
      cancelId: x.cancelId || null,
      start: Date.now()
    };
    overlay.querySelector('.propose-progress-title').textContent = x.title;

    var bar = overlay.querySelector('.progress-bar');
    var button = overlay.querySelector('button');
    button.disabled = false;
    button.textContent = 'Cancel';
    button.hidden = !run.cancelId;

    if (run.total) {
      setProgress(0);
    } else {
      // busy mode: a full, moving bar with no count
      bar.style.width = '100%';
      bar.textContent = '';
      overlay.querySelector('.progress').removeAttribute('aria-valuenow');
      overlay.querySelector('.propose-progress-status').textContent =
        'Simulating ' + run.unit + '\u2026';
    }

    if (overlay.hidden) returnFocus = document.activeElement;
    setPageInert(true);
    overlay.hidden = false;
    // keyboard users land on Cancel, which is the only thing they can do
    if (run.cancelId) button.focus();
  });

  // Update the bar after each step (sent by a page's server). R sends x.done,
  // the number simulated so far. Ignored in the busy mode, or once closed.
  Shiny.addCustomMessageHandler('progressUpdate', function (x) {
    if (overlay && run && run.total) setProgress(x.done);
  });

  // Close the overlay when the run finishes, is cancelled or fails (sent by a
  // page's server). R sends an empty list. Restores the page and returns focus
  // to the control the user was on, if it's still there.
  Shiny.addCustomMessageHandler('progressHide', function (x) {
    if (!overlay || overlay.hidden) return;
    overlay.hidden = true;
    setPageInert(false);
    run = null;
    // back to the control the user was on (e.g. the Simulate button)
    if (returnFocus && document.contains(returnFocus)) returnFocus.focus();
    returnFocus = null;
  });
})();
