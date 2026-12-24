// Lets the propose app run inside the static Home page (index.html, see
// www/js/home.js). The static Home page starts this app in a hidden frame while the
// visitor reads it, and reveals it when a page is chosen.
//
// Does nothing unless the app is inside the static Home page: when the app is
// opened on its own (shiny::runApp(), or the Shinylive app at app/), the Home
// link and everything else behave as normal.
(function () {
  // Shinylive puts the app one frame below its own page, so look up the chain
  // of frames for the static Home page rather than at the parent only. Stop at the
  // first frame from another site (the static Home page may itself be embedded in
  // someone else's page), which cannot be read.
  var home = null;
  var w = window;
  while (w !== w.parent) {
    w = w.parent;
    try {
      if (w.proposeHome) {
        home = w;
        break;
      }
    } catch (e) {
      break;
    }
  }
  if (!home) return;

  var origin = window.location.origin;
  function post(msg) {
    msg.source = 'propose-app';
    home.postMessage(msg, origin);
  }

  // ready: the app's server is running and its pages are drawn
  $(document).on('shiny:connected', function () {
    post({ type: 'ready' });
  });

  // open the page the static Home page asks for (handled in propose_server())
  window.addEventListener('message', function (e) {
    if (e.origin !== origin || !e.data || e.data.source !== 'propose-home') return;
    if (e.data.type === 'show' && window.Shiny && Shiny.setInputValue) {
      Shiny.setInputValue('requested_tab', e.data.tab, { priority: 'event' });
    }
  });

  // report page changes, so the static Home page's address bar follows the app
  $(document).on('shown.bs.tab', function (e) {
    var tab = $(e.target).attr('data-value');
    if (tab && tab !== 'Home') post({ type: 'tab', tab: tab });
  });

  // Home: the static Home page is the Home page, so go back to it (the app keeps
  // running underneath) instead of showing the app's own copy
  document.addEventListener('click', function (e) {
    var el = e.target.closest('#go_home, a[data-bs-toggle="tab"][data-value="Home"]');
    if (!el) return;
    e.preventDefault();
    e.stopPropagation();
    post({ type: 'home' });
  }, true);
})();
