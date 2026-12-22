// The static Home page (index.html) for the propose website.
//
// The page is the app's own Home tab and navbar, rendered to static HTML at
// build time, so it appears instantly. Once it has drawn, it starts the full
// propose Shiny app (Shinylive, in app/) in a hidden full-screen frame while the
// visitor reads. Choosing any page (navbar item, footer link or Home page
// button) reveals the app on that page. The app keeps running when the visitor
// returns here, so moving between pages stays instant, as in the app itself.
//
// The app side of the conversation is www/js/embed.js.
(function () {
  window.proposeHome = true;

  var APP_URL = 'app/';

  // Home page buttons and the app page each one opens (see the server in app.R)
  var BUTTON_TABS = {
    go_explore: 'Explore',
    go_compare: 'Compare',
    go_manual: 'manual',
    go_tracing_effectiveness: 'Tracing Effectiveness',
    go_tracing_strategies: 'Tracing Strategies',
    go_outbreak_size: 'Outbreak Size & Length',
    go_case_singapore: 'COVID-19 Singapore',
    go_case_england: 'COVID-19 England'
  };

  // Links to app pages carry data-bs-toggle="tab"; the "Analyses", "Docs" and
  // "About" menu toggles also have a data-value but carry
  // data-bs-toggle="dropdown", so they are left to open their menus as normal.
  var PAGE_LINK = 'a[data-bs-toggle="tab"][data-value]';

  var frame = null;      // the app's frame
  var appWindow = null;  // the app's window, known once it reports ready
  var ready = false;
  var current = 'Home';  // the page the app is showing
  var wanted = null;     // the page the visitor asked for
  var revealTimer = null;
  var stuckTimer = null;

  // If the app has not reported ready this long after a visitor chose a page,
  // show the app's frame anyway: Shinylive's own progress or error screen is
  // more useful than an endless spinner.
  var STUCK_AFTER_MS = 60000;
  var tabsBySlug = {};   // address-bar names (#compare) -> app page names

  function slug(tab) {
    return tab.toLowerCase().replace(/[^a-z0-9]+/g, '-').replace(/^-|-$/g, '');
  }

  function isOpen() {
    return document.documentElement.classList.contains('propose-app-open');
  }

  function startApp() {
    if (frame) return;
    document.documentElement.setAttribute('data-propose-app', 'starting');
    frame = document.createElement('iframe');
    frame.src = APP_URL;
    frame.title = 'propose';
    frame.className = 'propose-app-frame';
    frame.setAttribute('aria-hidden', 'true');
    document.body.appendChild(frame);
  }

  function setLoading(show) {
    var el = document.getElementById('propose-loading');
    if (!el) {
      el = document.createElement('div');
      el.id = 'propose-loading';
      el.className = 'propose-loading';
      el.setAttribute('role', 'status');
      el.innerHTML =
        '<div class="propose-loading-spinner" aria-hidden="true"></div>' +
        '<p class="propose-loading-title">Starting propose&hellip;</p>' +
        '<p class="propose-loading-note">The first visit downloads the app, ' +
        'so this can take a minute. After that, every page opens instantly.</p>';
      document.body.appendChild(el);
    }
    el.classList.toggle('show', show);
  }

  function closeMenus() {
    document.querySelectorAll('.dropdown-menu.show, .navbar-collapse.show').forEach(function (m) {
      m.classList.remove('show');
    });
    document.querySelectorAll('[data-bs-toggle="dropdown"][aria-expanded="true"]').forEach(function (t) {
      t.setAttribute('aria-expanded', 'false');
    });
    // the narrow-screen menu button ({bslib} renders it as .navbar-toggle)
    document.querySelectorAll('[data-bs-toggle="collapse"]').forEach(function (t) {
      t.setAttribute('aria-expanded', 'false');
      t.classList.add('collapsed');
    });
  }

  // show the app's frame (and drop the loading screen)
  // the static Home page's own content, which must not take focus or clicks while
  // the app is shown over it
  function setHomeInert(inert) {
    Array.prototype.forEach.call(document.body.children, function (el) {
      if (el !== frame && el.id !== 'propose-loading') el.inert = inert;
    });
  }

  function reveal() {
    clearTimeout(revealTimer);
    clearTimeout(stuckTimer);
    document.documentElement.classList.add('propose-app-open');
    frame.setAttribute('aria-hidden', 'false');
    setHomeInert(true);
    setLoading(false);
  }

  // ask the app for a page, and reveal the frame once the app has switched to
  // it, so the page it was on before never flashes up (1 s fallback)
  function switchTo(tab) {
    if (tab === current) {
      reveal();
      return;
    }
    appWindow.postMessage({ source: 'propose-home', type: 'show', tab: tab }, window.location.origin);
    clearTimeout(revealTimer);
    revealTimer = setTimeout(reveal, 1000);
  }

  function showApp(tab, push) {
    startApp();
    closeMenus();
    wanted = tab;
    // one history entry per page change, never two for the same page
    if (push && !(history.state && history.state.tab === tab)) {
      history.pushState({ tab: tab }, '', '#' + slug(tab));
    }
    if (ready) {
      switchTo(tab);
    } else {
      setLoading(true);  // switchTo() runs when the app reports ready
      clearTimeout(stuckTimer);
      stuckTimer = setTimeout(reveal, STUCK_AFTER_MS);
    }
  }

  function showHome(push) {
    wanted = null;
    clearTimeout(revealTimer);
    clearTimeout(stuckTimer);
    document.documentElement.classList.remove('propose-app-open');
    if (frame) frame.setAttribute('aria-hidden', 'true');
    setHomeInert(false);
    setLoading(false);
    if (push) history.pushState({}, '', window.location.pathname + window.location.search);
    window.scrollTo(0, 0);
  }

  // messages from the app (www/js/embed.js)
  window.addEventListener('message', function (e) {
    if (e.origin !== window.location.origin || !e.data || e.data.source !== 'propose-app') return;
    if (e.data.type === 'ready') {
      ready = true;
      appWindow = e.source;
      document.documentElement.setAttribute('data-propose-app', 'ready');
      if (wanted) switchTo(wanted);
    } else if (e.data.type === 'home') {
      showHome(true);
    } else if (e.data.type === 'tab') {
      current = e.data.tab;
      if (wanted && current === wanted) {
        reveal();
      } else if (isOpen()) {
        // the visitor moved to another page inside the app
        wanted = current;
        history.replaceState({ tab: current }, '', '#' + slug(current));
      }
    }
  });

  // back and forward buttons
  // (also fires when the visitor edits the #page part of the address)
  window.addEventListener('popstate', function (e) {
    var tab = (e.state && e.state.tab) || linkedTab();
    if (tab) {
      if (!e.state) history.replaceState({ tab: tab }, '', window.location.hash);
      showApp(tab, false);
    } else {
      showHome(false);
    }
  });

  // the app page named in the address (#compare), if any
  function linkedTab() {
    var tab = tabsBySlug[window.location.hash.replace(/^#/, '')];
    return tab && tab !== 'Home' ? tab : null;
  }

  // navbar items, footer links and Home page buttons open the app on their page
  document.addEventListener('click', function (e) {
    var el = e.target.closest(PAGE_LINK + ', .open-page, [id^="go_"]');
    if (!el) return;
    var tab = BUTTON_TABS[el.id] || el.getAttribute('data-value');
    e.preventDefault();
    e.stopPropagation();
    if (el.id === 'go_home' || tab === 'Home' || !tab) {
      closeMenus();
      return;
    }
    showApp(tab, true);
  }, true);

  // Keyboard users can switch navbar tabs with the arrow keys, which Bootstrap
  // handles without a click: stop it showing one of this page's empty tabs and
  // open the app on that page instead.
  // Bootstrap also raises this after a click the handler above has already
  // dealt with, so only act when that page is not already being opened.
  document.addEventListener('show.bs.tab', function (e) {
    var tab = e.target.getAttribute('data-value');
    e.preventDefault();
    if (tab && tab !== 'Home' && tab !== wanted) showApp(tab, true);
  }, true);

  window.addEventListener('DOMContentLoaded', function () {
    document.querySelectorAll(PAGE_LINK).forEach(function (el) {
      tabsBySlug[slug(el.getAttribute('data-value'))] = el.getAttribute('data-value');
    });
    Object.keys(BUTTON_TABS).forEach(function (id) {
      tabsBySlug[slug(BUTTON_TABS[id])] = BUTTON_TABS[id];
    });

    // a link to a page (for example index.html#compare) opens the app there
    var linked = linkedTab();
    if (linked) {
      history.replaceState({ tab: linked }, '', window.location.hash);
      showApp(linked, false);
      return;
    }

    // otherwise start the app in the background once the page has drawn,
    // unless the browser asks to save data (then the first click starts it)
    var connection = navigator.connection;
    if (connection && connection.saveData) return;
    window.addEventListener('load', function () {
      var idle = window.requestIdleCallback || function (fn) { return setTimeout(fn, 200); };
      idle(startApp, { timeout: 2000 });
    });
  });
})();
