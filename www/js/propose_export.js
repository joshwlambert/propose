// Export results: download a report of a page's last simulation as a
// self-contained HTML file, which can be opened in any browser, shared, or
// printed to PDF.
//
// R sends the report's content that depends on the simulation or that only
// R can know (the results, methods, parameter tables, versions, packages and
// references) when the Export results button is pressed; this file adds the
// charts, which are drawn in the browser, and the fixed content that's the
// same in every report (e.g. the links for more information), builds the
// HTML file and downloads it.


/**
 * Escape text for use in HTML.
 *
 * Replaces the characters that have a meaning in HTML (`&`, `<`, `>`, `"` and
 * `'`) with their HTML codes, so text from R, such as a user-entered scenario
 * name, is shown as written and can't add HTML to the report.
 *
 * @param {*} text - The text to escape (converted to a string first).
 *
 * @returns {string} The escaped text.
 */
function escapeHtml(text) {
  const codes = { '&': '&amp;', '<': '&lt;', '>': '&gt;', '"': '&quot;', "'": '&#39;' };
  // replace each special character with its code; /[&<>"']/g matches any of
  // them, everywhere in the text (g, "global")
  return String(text).replace(/[&<>"']/g, character => codes[character]);
}


/**
 * Escape text for use in HTML, showing its citation markers as superscripts.
 *
 * Text from R marks a citation with its reference's number in square
 * brackets, e.g. `[2]`. The text is escaped first (see {@link escapeHtml}),
 * then each marker, with the space before it, becomes a superscript number,
 * e.g. `ringbp R package [2]` becomes `ringbp R package<sup>2</sup>`.
 *
 * @param {string} text - The text, with citation markers.
 *
 * @returns {string} The escaped text, as HTML.
 */
function citationsHtml(text) {
  // / ?\[(\d+)\]/g matches an optional space, then [ digits ], everywhere in
  // the text; $1 in the replacement is the digits matched inside ( )
  return escapeHtml(text).replace(/ ?\[(\d+)\]/g, '<sup>$1</sup>');
}


/**
 * Build an HTML table from a data frame sent from R.
 *
 * Optionally makes a column's cells links: `links` maps a column to the
 * column holding each cell's URL, e.g. `{ Citation: 'citation_url' }`. The
 * URL columns are used for the links and not shown. A cell without a URL is
 * shown as plain text.
 *
 * @param {Object<string, Array>} columns - The data frame as R sends it: one
 *   array per column. The column names are used as the table's headings.
 * @param {Object<string, string>} [links] - Which columns are links, and the
 *   column holding each one's URLs. Defaults to none.
 * @param {boolean} [citations] - Whether the cells may hold citation markers,
 *   e.g. `1.63 [3]`, to show as superscripts (see {@link citationsHtml}), as
 *   in the parameters table. Defaults to false.
 *
 * @returns {string} The table's HTML.
 */
function tableHtml(columns, links = {}, citations = false) {
  // the columns to show: all except the URL columns
  const urlColumns = Object.values(links);
  const names = Object.keys(columns).filter(name => !urlColumns.includes(name));
  const rows = columnsToRows(columns);
  // one cell: its text, as a link if its column has URLs and this row has one
  const cell = (row, name) => {
    const text = citations ? citationsHtml(row[name]) : escapeHtml(row[name]);
    const url = links[name] ? row[links[name]] : null;
    return url ? '<a href="' + escapeHtml(url) + '">' + text + '</a>' : text;
  };
  const head = '<tr>' + names.map(name => '<th>' + escapeHtml(name) + '</th>').join('') + '</tr>';
  const body = rows.map(row =>
    '<tr>' + names.map(name => '<td>' + cell(row, name) + '</td>').join('') + '</tr>'
  ).join('');
  return '<table><thead>' + head + '</thead><tbody>' + body + '</tbody></table>';
}


/**
 * The JavaScript libraries propose bundles (in `www/lib/`), for the report's
 * dependencies section. Each library's version is read from the library
 * itself when the report is built, so it can't go out of date when a library
 * is updated; the rest has to be kept up to date by hand.
 *
 * @constant
 * @type {Array<{name: string, version: function(): string, source: string, citation: string, url: string}>}
 */
const JS_LIBRARIES = [
  {
    name: 'D3',
    version: () => d3.version,
    source: 'Bundled with propose (www/lib)',
    citation: 'Bostock et al. (2011)',
    url: 'https://doi.org/10.1109/TVCG.2011.185'
  },
  {
    name: 'Observable Plot',
    version: () => Plot.version,
    source: 'Bundled with propose (www/lib)',
    citation: 'Observable, Inc. (2025)',
    url: 'https://observablehq.com/plot/'
  }
];


/**
 * The JavaScript libraries table, as a data frame like those R sends.
 *
 * @returns {Object<string, Array>} The table as columns: `Library`,
 *   `Version`, `Source`, `Citation` and `citation_url`.
 */
function jsLibrariesTable() {
  return {
    Library: JS_LIBRARIES.map(lib => lib.name),
    Version: JS_LIBRARIES.map(lib => lib.version()),
    Source: JS_LIBRARIES.map(lib => lib.source),
    Citation: JS_LIBRARIES.map(lib => lib.citation),
    citation_url: JS_LIBRARIES.map(lib => lib.url)
  };
}


/**
 * The links for more information that end a report's Methods Summary: on the
 * outbreak model ({ringbp}'s website) and on the propose app (its online Manual
 * page, and its GitHub repository for the source code, version history and
 * issues).
 *
 * The same in every report, so kept here rather than sent by R, which sends
 * the report's content that depends on the simulation.
 *
 * @constant
 * @type {Array<{text: string, links: string[]}>}
 */
const INFO_LINKS = [
  {
    text: 'For more information on the outbreak model see:',
    links: ['https://epiforecasts.io/ringbp/']
  },
  {
    text: 'For more information on the propose app used to generate this report please see:',
    links: [
      'https://joshwlambert.github.io/propose/#manual',
      'https://github.com/joshwlambert/propose'
    ]
  }
];


/**
 * The function that draws each type of chart, by the `type` R gives a chart
 * in the report (see {@link chartFigures}).
 *
 * @constant
 * @type {Object<string, Function>}
 */
const CHART_DRAWERS = {
  outbreak: drawOutbreakChart,
  offspring: drawOffspringDist,
  density: drawDensity,
  lineBands: drawLineBands,
  boxes: drawBoxes
};


/**
 * Draw a chart off screen, for the report.
 *
 * Draws the chart into a temporary div, 800 pixels wide, using the same
 * function that draws it on the page. The div is placed off screen, so it
 * has a width but isn't seen, and removed afterwards.
 *
 * @param {Function} draw - The function that draws the chart into a box,
 *   e.g. {@link drawOutbreakChart}.
 * @param {Object} data - The chart's data, as its handler keeps it on its box
 *   (`box.plotData`).
 *
 * @returns {string} The chart's HTML (its SVG, and legend if it has one).
 */
function chartHtml(draw, data) {
  const temp = document.createElement('div');
  temp.style.position = 'absolute';
  temp.style.left = '-10000px';
  temp.style.width = '800px';
  document.body.appendChild(temp);
  temp.plotData = data;
  draw(temp);
  const html = temp.innerHTML;
  temp.remove();
  return html;
}


/**
 * Get a chart's figures for the report.
 *
 * Each chart is redrawn off screen by {@link chartHtml}, from the data R sent
 * with it (`message`) or, if none, the data its chart on the page already
 * has. A chart with `views` (an outbreak chart) gives one figure per view,
 * whichever is on screen.
 *
 * @param {Object} chart - One chart from the message R sent.
 * @param {string} chart.type - Which chart to draw: a name in
 *   {@link CHART_DRAWERS}, e.g. `'outbreak'`.
 * @param {string} chart.title - The chart's title.
 * @param {Object} [chart.message] - The chart's data, as its handler would
 *   be sent it.
 * @param {string} [chart.id] - The id of the chart's div on the page, whose
 *   data is used if `message` isn't sent.
 * @param {string[]} [chart.views] - The views to include, for an outbreak
 *   chart: `'indiv'` and/or `'summary'`.
 * @param {string} chart.caption - The chart's caption.
 * @param {Object<string, string>} [chart.view_captions] - A sentence for each
 *   view, explaining how to read it, added to the caption.
 *
 * @returns {Array<{title: string, html: string, caption: string}>} One figure
 *   per view (or one figure), with its title, HTML and caption.
 */
function chartFigures(chart) {
  const draw = CHART_DRAWERS[chart.type];
  const data = chart.message || document.getElementById(chart.id).plotData;
  const viewNames = { indiv: 'Trajectories', summary: 'Mean & 95% CI' };
  if (chart.views) {
    return chart.views.map(view => ({
      title: chart.title + ': ' + viewNames[view],
      // a copy of the data with the view replaced; `...` copies the data's
      // fields into the new object, then `view` overrides one
      html: chartHtml(draw, { ...data, view: view }),
      // the chart's caption, then how to read this view, if R sent it
      caption: chart.caption +
        (chart.view_captions && chart.view_captions[view] ? ' ' + chart.view_captions[view] : '')
    }));
  }
  return [{ title: chart.title, html: chartHtml(draw, data), caption: chart.caption }];
}


/**
 * Build the HTML for a list of charts, each figure with its title and
 * caption.
 *
 * @param {Object[]} charts - The charts, in order (see {@link chartFigures}),
 *   each with a `caption`.
 * @param {string} heading - The heading element for each figure's title, e.g.
 *   `'h3'`.
 *
 * @returns {string} The figures' HTML.
 */
function figuresHtml(charts, heading) {
  return charts.map(chart =>
    chartFigures(chart).map(figure =>
      '<figure><' + heading + '>' + escapeHtml(figure.title) + '</' + heading + '>' +
      figure.html + '<figcaption>' + escapeHtml(figure.caption) + '</figcaption></figure>'
    ).join('')
  ).join('');
}


/**
 * Build the report as a complete, self-contained HTML file.
 *
 * The report has a centred title and subtitle, when it was generated, the
 * results (with definitions) and charts (each chart with its caption), the
 * methods summary (a description of the model, the parameter distribution
 * charts, the parameters, the simulation settings and links for more
 * information, {@link INFO_LINKS}), the metadata (the R version, random
 * number generator, and versions of propose and {ringbp}, with the R packages
 * and JavaScript libraries they depend on, each with a short citation), and
 * the references. Its styles are included in the file, and print rules keep
 * each figure and table on one page when printed to PDF.
 *
 * @param {Object} x - The message R sent (see {@link exportReport}).
 * @param {string} generated - When the report was generated, in the user's
 *   local time (see {@link reportTimes}).
 *
 * @returns {string} The report's HTML.
 */
function buildReportHtml(x, generated) {
  // the title starts the same in every report; R sends the page's analysis
  const title = 'Early Outbreak Control Report: ' + x.analysis;
  const m = x.metadata;
  // the definitions under the results table, each starting with its term in
  // bold
  const resultsNotes = x.results_notes.map(note =>
    '<p><b>' + escapeHtml(note.term) + ':</b> ' + escapeHtml(note.text) + '</p>'
  ).join('');
  // the results charts, and the parameter distribution charts in Methods
  const figures = figuresHtml(x.charts, 'h3');
  const distributions = figuresHtml(x.distributions, 'h4');
  // the methods description, one paragraph per element, with its citation
  // markers shown as superscripts (see citationsHtml())
  const methods = x.methods.map(paragraph => '<p>' + citationsHtml(paragraph) + '</p>').join('');
  // the references, as a numbered list. They're HTML already (formatted by
  // R's citation tools, with the title in italics and a link), so they're
  // added as they are, not escaped
  const references = '<ol>' + x.references.map(ref => '<li>' + ref + '</li>').join('') + '</ol>';
  // the lines ending the Methods Summary (INFO_LINKS): each line's text, then
  // its links, separated by ' and '
  const moreInfo = INFO_LINKS.map(line =>
    '<p>' + escapeHtml(line.text) + ' ' +
    line.links.map(url => '<a href="' + escapeHtml(url) + '">' + escapeHtml(url) + '</a>').join(' and ') +
    '</p>'
  ).join('');

  // a template literal (`...`, with ${} for values) keeps the HTML readable
  return `<!doctype html>
<html lang="en">
<head>
<meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<title>${escapeHtml(title)}</title>
<style>
  body { font-family: system-ui, sans-serif; max-width: 860px; margin: 2em auto; padding: 0 1em; color: #222; line-height: 1.45; }
  h1 { text-align: center; margin-bottom: 0.2em; }
  .subtitle { text-align: center; font-size: 1.2em; margin-top: 0; }
  .generated { color: #555; }
  ol p { margin: 0 0 0.5em; }
  summary { cursor: pointer; font-weight: bold; margin: 0.5em 0; }
  table { border-collapse: collapse; margin: 0.5em auto 1.5em; break-inside: avoid; }
  th, td { border-bottom: 1px solid #ddd; padding: 0.3em 1em 0.3em 0; text-align: left; vertical-align: top; }
  figure { margin: 0 0 2em; break-inside: avoid; }
  figure svg { max-width: 100%; height: auto; }
  figcaption { color: #555; font-size: 0.9em; }
</style>
</head>
<body>
<h1>${escapeHtml(title)}</h1>
<p class="subtitle">Produced by <b><i>propose</i></b><sup>1</sup></p>
<p class="generated">Report generated: ${escapeHtml(generated)}</p>
<h2>Results</h2>
${x.results ? tableHtml(x.results) : ''}
${resultsNotes}
${figures}
<h2>Methods Summary</h2>
${methods}
<h3>Parameter distributions</h3>
${distributions}
<h3>Parameters</h3>
${tableHtml(x.params, {}, true)}
<h3>Simulation settings</h3>
${tableHtml(x.settings)}
${moreInfo}
<h2>Metadata</h2>
<p>R version: ${escapeHtml(m.r_version)}<br>
Random number generator: ${escapeHtml(m.rng)}<br>
propose version: ${escapeHtml(m.propose_version)}<br>
ringbp version: ${escapeHtml(m.ringbp_version)}</p>
<details>
<summary>Software dependencies (${x.packages.Package.length} R packages, ${JS_LIBRARIES.length} JavaScript libraries)</summary>
<h3>R packages propose and ringbp depend on</h3>
${tableHtml(x.packages, { Citation: 'citation_url' })}
<h3>JavaScript libraries</h3>
${tableHtml(jsLibrariesTable(), { Citation: 'citation_url' })}
</details>
<h2>References</h2>
${references}
</body>
</html>
`;
}


/**
 * When a report was generated, in the user's local time.
 *
 * The time comes from the browser, which knows the user's clock and time
 * zone; R's clock is the server's, which on shinyapps.io is in UTC. The date
 * is written year-month-day, so it reads the same in every country.
 *
 * @param {Date} [date] - The time, by default now.
 *
 * @returns {{generated: string, file: string}} The time for the report, e.g.
 *   `'2026-12-07 16:42:10 GMT'` (with the time zone's short name), and for
 *   its file name, e.g. `'20261207-164210'`.
 */
function reportTimes(date = new Date()) {
  // two digits, with a leading zero: 7 becomes '07'
  const pad = n => String(n).padStart(2, '0');
  // getMonth() counts from 0 (January), so 1 is added
  const ymd = [date.getFullYear(), pad(date.getMonth() + 1), pad(date.getDate())];
  const hms = [pad(date.getHours()), pad(date.getMinutes()), pad(date.getSeconds())];
  // the time zone's short name (e.g. 'GMT' or 'GMT+1'), from the parts the
  // browser's date formatting splits a date into
  const zone = new Intl.DateTimeFormat(undefined, { timeZoneName: 'short' })
    .formatToParts(date)
    .find(part => part.type === 'timeZoneName').value;
  return {
    generated: ymd.join('-') + ' ' + hms.join(':') + ' ' + zone,
    file: ymd.join('') + '-' + hms.join('')
  };
}


/**
 * Download text as a file.
 *
 * Puts the text in a `Blob` (file contents held in the browser), links to it
 * with a temporary link whose `download` attribute gives the file's name,
 * clicks the link, then frees the memory.
 *
 * @param {string} filename - The file's name, e.g.
 *   `'propose-explore-20261207-164210.html'`.
 * @param {string} text - The file's contents.
 * @param {string} type - The file's type, e.g. `'text/html'`.
 *
 * @returns {void} Nothing: called for its side effect of downloading the
 *   file.
 */
function downloadFile(filename, text, type) {
  const blob = new Blob([text], { type: type });
  const url = URL.createObjectURL(blob);
  const link = document.createElement('a');
  link.href = url;
  link.download = filename;
  document.body.appendChild(link);
  link.click();
  link.remove();
  // free the Blob's memory once the download has started
  setTimeout(() => URL.revokeObjectURL(url), 1000);
}


/**
 * Build a results report and download it.
 *
 * Called when R sends an `exportReport` message, after the Export results
 * button is pressed.
 *
 * @param {Object} x - The message R sent (from `R/mod_explore.R`).
 * @param {string} x.filename_prefix - The start of the report's file name,
 *   e.g. `'propose-explore'`; the local date and time are added to it (see
 *   {@link reportTimes}).
 * @param {string} x.analysis - The page's analysis, which ends the report's
 *   title, e.g. `'Exploratory analysis'` gives "Early Outbreak Control
 *   Report: Exploratory analysis".
 * @param {Object<string, string>} x.metadata - The R version and random
 *   number generator, and the versions of propose and {ringbp} (see
 *   `export_metadata()` in `R/export.R`).
 * @param {Object<string, Array>} [x.results] - The results table, as
 *   columns: a page's value box, e.g. Explore's probability of outbreak
 *   control. Left out by a page without one.
 * @param {Array<{term: string, text: string}>} x.results_notes - Definitions
 *   shown at the start of the Results section, under the results table if
 *   there is one, e.g. of outbreak control (see `export_control_notes()` in
 *   `R/export.R`).
 * @param {string[]} x.methods - The methods description, one paragraph per
 *   element, with citation markers such as `[2]` (see `export_methods()` in
 *   `R/export.R`).
 * @param {string[]} x.references - The references, as HTML, one per element,
 *   in numbered order (see `export_references()` in `R/export.R`).
 * @param {Object[]} x.charts - The results charts, in order (see
 *   {@link chartFigures}), each with a `caption`.
 * @param {Object[]} x.distributions - The parameter distribution charts, in
 *   order, each with its data (`message`) and a `caption` (see
 *   `export_distribution_charts()` in `R/export.R`).
 * @param {Object<string, Array>} x.params - The parameters table, as columns.
 * @param {Object<string, Array>} x.settings - The simulation settings table,
 *   as columns.
 * @param {Object<string, Array>} x.packages - The R packages propose and
 *   {ringbp} depend on, as columns, with a citation for each (see
 *   `export_packages_table()` in `R/export.R`). Shown, with the JavaScript
 *   libraries ({@link JS_LIBRARIES}), in a collapsible section, closed by
 *   default.
 *
 * @returns {void} Nothing: called for its side effect of downloading the
 *   report.
 */
function exportReport(x) {
  // one time for both, so the file name and report agree
  const times = reportTimes();
  downloadFile(
    x.filename_prefix + '-' + times.file + '.html',
    buildReportHtml(x, times.generated),
    'text/html'
  );
}

Shiny.addCustomMessageHandler('exportReport', exportReport);
