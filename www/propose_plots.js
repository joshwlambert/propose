// Interactive plots for propose, drawn in the browser with Observable Plot
// (https://observablehq.com/plot/).
//
// Each plot works the same way: after a simulation, the app's R code sends the
// plot's data with session$sendCustomMessage(), and a handler here draws the
// chart into an empty div on the page.

// A data frame sent from R arrives column by column:
//   { sim: [1, 1, 2, ...], week: [0, 1, 0, ...], cases: [5, 21, 5, ...] }
// Observable Plot works with an array of rows instead:
//   [{ sim: 1, week: 0, cases: 5 }, { sim: 1, week: 1, cases: 21 }, ...]
function columnsToRows(columns) {
  const names = Object.keys(columns);     // the column names, e.g. ['sim', 'week', 'cases']
  const nRows = columns[names[0]].length;  // every column has the same length
  const rows = [];
  for (let i = 0; i < nRows; i++) {        // for each row number i (counting from 0)...
    const row = {};
    for (const name of names) {            // ...take the i-th value of every column
      row[name] = columns[name][i];
    }
    rows.push(row);                        // and add the row to the end of the array
  }
  return rows;
}

// Redraw a chart whenever its box changes width: when the browser window is
// resized, or when the tab the chart is on is shown (a hidden box has no
// width, so its chart was drawn at a fallback size). `draw` is the function
// that draws the chart. A ResizeObserver is a browser feature that calls a
// function each time an element changes size.
function redrawOnResize(box, draw) {
  if (box.resizeObserver) return;          // already watching this box
  box.resizeObserver = new ResizeObserver(function () {
    // redraw only when the box is visible (width above 0) and its chart was
    // drawn at a different width (box.chartWidth, recorded by drawChart()).
    // Comparing with the chart's own width also catches a chart redrawn
    // while its tab was hidden; and redrawing at the box's width makes them
    // equal, so a redraw that changes the box's height doesn't trigger another.
    if (box.clientWidth > 0 && box.clientWidth !== box.chartWidth) {
      draw();
    }
  });
  box.resizeObserver.observe(box);
}

// Draw a chart into `box`, as wide as the box (640 pixels if the box is
// hidden, e.g. on another tab, so has no width; redrawOnResize() redraws it
// at full width once shown). `options` are the chart's Plot.plot() options;
// `...options` copies them into this object, after the width. Records the
// width used, for redrawOnResize().
function drawChart(box, options) {
  const width = box.clientWidth || 640;
  const chart = Plot.plot({ width: width, ...options });
  box.replaceChildren(chart);              // replace the previous chart
  box.chartWidth = width;
}

// Outbreak charts, cumulative cases and weekly cases, on the Explore and
// Compare pages (sent by send_outbreak_chart() in R/mod_explore.R and
// R/mod_compare.R). All four charts use this code: R sends the plotted column
// as 'cases', with the chart's axis title and caps, and what to colour the
// lines by: a 'group' column, with x.groups (the groups, in order), x.colours
// (a colour for each), x.groupLabel (what a group is, for the tooltip) and
// x.legend (whether to show a colour legend). Explore colours by whether each
// outbreak was controlled ('Yes'/'No'), Compare by scenario.
// The handler keeps the data on the box, so the chart can be redrawn at a new
// width without asking R for the data again.
Shiny.addCustomMessageHandler('plotOutbreakChart', function (x) {
  // x is what R sent: list(id = ..., data = ...) arrives as { id: ..., data: ... }
  console.log('plotOutbreakChart received:', x);

  const box = document.getElementById(x.id);
  box.plotData = x;                        // keep this simulation's data on the box
  drawOutbreakChart(box);
  redrawOnResize(box, function () { drawOutbreakChart(box); });
});

// Draw an outbreak chart into `box`, from the data kept on it: empty before
// the first simulation (x.empty), otherwise in the view chosen with the
// Trajectories / Mean & CI buttons (x.view)
function drawOutbreakChart(box) {
  const x = box.plotData;

  // the marks to draw, and the largest value they reach (used below to decide
  // whether to draw the case cap line); the empty chart also sets the axis
  // ranges, as it has no data for Plot to fit them to
  let view;
  if (x.empty) {
    view = emptyMarks(x);
  } else if (x.view === 'summary') {
    view = summaryMarks(x);
  } else {
    view = trajectoryMarks(x);
  }

  // dashed grey cap lines, as in the old plot
  const capStyle = { stroke: 'grey', strokeDasharray: '4,4' };

  drawChart(box, {
    height: 400,                                   // as tall as the old plot
    marginLeft: 60,                                // room for the y-axis title
    marginBottom: 45,                              // room for the x-axis title
    marginTop: 20,                                 // so the top dot isn't clipped

    // axes: titles in words, light grid lines like the old plot
    // (domain is the axis range: set only for the empty chart; when it is
    // undefined, Plot fits the axis to the data as usual)
    x: { label: 'Week', labelAnchor: 'center', grid: true, domain: view.xDomain },
    y: { label: x.ylab, labelAnchor: 'center', grid: true, domain: view.yDomain },

    // the colour scale: which colour each group gets (e.g. Explore's
    // ['Yes', 'No'] get [green, red]), with a legend above the chart if R
    // asked for one (not on the empty chart, which has no lines to explain)
    color: { domain: x.groups, range: x.colours, legend: !x.empty && x.legend },

    marks: [
      // the time cap: a vertical line at the simulation's maximum time
      Plot.ruleX([x.cap_weeks], capStyle),
      // the case cap: a horizontal line, if the chart has one (x.cap_cases is
      // null for weekly cases) and the data reach it, because Plot fits the
      // axes around every mark and a cap far above the data would squash
      // them (in the old plot it is simply out of view). `&&` means "and";
      // `test ? a : b` means "if test then a, else b"; Plot ignores a null mark.
      x.cap_cases !== null && view.max >= x.cap_cases ? Plot.ruleY([x.cap_cases], capStyle) : null,
      // then the view's own marks; `...` spreads an array's items into this
      // one, like c() joining two vectors in R
      ...view.marks
    ]
  });
}

// Empty chart, before the first simulation: the axes run from 0 to the
// current caps, with a message in the middle of the plotting area
function emptyMarks(x) {
  return {
    max: x.y_max,
    xDomain: [0, x.cap_weeks],
    yDomain: [0, x.y_max],
    marks: [
      // frameAnchor 'middle' places the text in the centre of the plotting
      // area, whatever the axis ranges
      // the message R sent (it differs between pages)
      Plot.text([x.emptyText], {
        frameAnchor: 'middle', fontSize: 14, fill: 'grey'
      })
    ]
  };
}

// Trajectories view: one line per simulated outbreak, coloured by its group
// (on Explore green if controlled and red if not; on Compare its scenario),
// with a dot at its end and a hover tooltip
function trajectoryMarks(x) {
  const rows = columnsToRows(x.data);
  return {
    // the largest case count in any outbreak: d3.max() is like max() in R,
    // and `row => row.cases` is a small function (an "arrow function", like
    // \(row) row$cases in R) that picks the value to use
    max: d3.max(rows, row => row.cases),
    marks: [
      // one line per simulated outbreak: z splits the rows into separate
      // lines, and stroke colours each line by its group. Compare's scenarios
      // each number their outbreaks from 1, so a line is identified by its
      // group and its sim together
      Plot.line(rows, {
        x: 'week', y: 'cases', z: lineId, stroke: 'group',
        strokeWidth: 3
      }),
      // a dot at the end of each outbreak: the selectLast transform keeps
      // only the last row of each 'sim' (each line), so R sends no extra data
      Plot.dot(rows, Plot.selectLast({
        x: 'week', y: 'cases', z: lineId, fill: 'group',
        r: 4                                       // dot radius, in pixels
      })),
      // hover tooltip: the pointer transform keeps only the row nearest the
      // mouse, and the tip mark shows that row's values in a box. Listed last
      // so it is drawn on top of everything else.
      Plot.tip(rows, Plot.pointer({
        x: 'week', y: 'cases',
        // extra rows in the tooltip, as label: value. `[x.groupLabel]` uses
        // the label R sent ('Controlled' or 'Scenario') as the name
        channels: {
          Outbreak: 'sim',
          [x.groupLabel]: 'group'
        }
      }))
    ]
  };
}

// a line's identity in the Trajectories view: its group and its sim
function lineId(row) {
  return row.group + ' ' + row.sim;
}

// Mean & CI view: the mean across replicates each week, with a shaded band
// for the 95% interval, and a hover tooltip. Explore has one band and mean;
// Compare has one of each per scenario, coloured by scenario (its summary
// has a 'group' column)
function summaryMarks(x) {
  const rows = columnsToRows(x.summary);           // columns week, mean, lwr, upr (, group)
  // one band and line per group? (`in` checks whether R sent a 'group' column)
  const grouped = 'group' in x.summary;
  // the tooltip's lines, in order, as label: column (plus the group, if any)
  const channels = { Week: 'week', Mean: 'mean', 'Lower 95%': 'lwr', 'Upper 95%': 'upr' };
  if (grouped) channels[x.groupLabel] = 'group';
  return {
    max: d3.max(rows, row => row.upr),             // the top of the band
    marks: [
      // the 95% interval band: areaY fills between a lower edge (y1) and an
      // upper edge (y2) at each x, like a tinyplot "ribbon". Grouped, fill
      // colours a band per group (and splits the rows into one band each);
      // otherwise one sky-blue band. fillOpacity makes it pale and
      // see-through, like the old ribbons
      Plot.areaY(rows, grouped
        ? { x: 'week', y1: 'lwr', y2: 'upr', z: 'group', fill: 'group', fillOpacity: 0.2 }
        : { x: 'week', y1: 'lwr', y2: 'upr', fill: 'skyblue', fillOpacity: 0.25 }),
      // the mean, drawn over the band: a line per group, or one steel blue
      Plot.line(rows, {
        x: 'week', y: 'mean', stroke: grouped ? 'group' : 'steelblue', strokeWidth: 3
      }),
      // hover tooltip. One mean: pointerX picks the row nearest the mouse
      // along the x axis only, so hovering anywhere above or below a week
      // shows that week. Several: pointer picks the nearest in both
      // directions, so moving towards a line picks that scenario
      Plot.tip(rows, (grouped ? Plot.pointer : Plot.pointerX)({
        x: 'week', y: 'mean',
        channels: channels,
        format: {
          // hide the automatic x and y lines (they repeat Week and Mean, with
          // the long axis titles as labels)
          x: false, y: false,
          // the tooltip lists rows with a format first, so Week needs one
          // (true: the default format) to stay at the top
          Week: true,
          // ',.0f' is a d3 number format: "thousands separators, no
          // decimals" (like format(round(x), big.mark = ",") in R)
          Mean: ',.0f', 'Lower 95%': ',.0f', 'Upper 95%': ',.0f'
        }
      }))
    ]
  };
}

// Parameter distributions: the offspring distribution, a grouped bar chart of
// the probability of each number of secondary cases, for community, isolated
// and (when shown) asymptomatic cases (sent by offspring_dist_plot() in
// R/distribution_plots.R whenever the transmission inputs change)
Shiny.addCustomMessageHandler('plotOffspringDist', function (x) {
  const box = document.getElementById(x.id);
  box.plotData = x;
  drawOffspringDist(box);
  redrawOnResize(box, function () { drawOffspringDist(box); });
});

// the settings' colours, as in the old (tinyplot) plot's default palette
const SETTING_COLOURS = {
  Community: '#4E79A7',
  Isolated: '#F28E2B',
  Asymptomatic: '#E15759'
};

function drawOffspringDist(box) {
  const rows = columnsToRows(box.plotData.data);
  // the settings present, in the order R sent them (Community, Isolated,
  // then Asymptomatic if shown): `new Set()` keeps the unique values in order
  // of first appearance, and `[...set]` turns them back into an array
  const settings = [...new Set(rows.map(row => row.setting))];

  drawChart(box, {
    height: 400,
    marginLeft: 60, marginBottom: 45, marginTop: 20,

    // grouped bars: fx ("facet x") makes one group per number of secondary
    // cases, along the bottom; x places one bar per setting inside each group
    // (no axis of its own, as the legend names the settings)
    fx: { label: 'Number of secondary cases', labelAnchor: 'center', axis: 'bottom', padding: 0.2 },
    x: { axis: null, domain: settings },
    y: { label: 'Probability', labelAnchor: 'center', grid: true },

    // a colour per setting, with a legend above the chart; `.map()` makes a
    // new array by applying a function to each element, like lapply() in R
    color: { domain: settings, range: settings.map(s => SETTING_COLOURS[s]), legend: true },

    marks: [
      Plot.barY(rows, { fx: 'x', x: 'setting', y: 'density', fill: 'setting' }),
      Plot.ruleY([0]),                             // a baseline at 0
      // hover tooltip for the bar under the mouse, at any height. The pointer
      // normally measures distance to a bar's top, partly vertically, and
      // only within 40 pixels (maxRadius). py: 0 measures every bar from the
      // same height, so only the horizontal distance counts (otherwise a tall
      // bar in the next group can win), and maxRadius: Infinity drops the
      // 40-pixel limit. The tip still sits at the bar's top (y: 'density').
      Plot.tip(rows, Plot.pointerX({
        fx: 'x', x: 'setting', y: 'density',
        py: () => 0,
        maxRadius: Infinity,
        channels: { Setting: 'setting', Probability: 'density' },
        format: { x: false, y: false, Probability: '.3f' }   // 3 decimal places
      }))
    ]
  });
}


// Parameter distributions: probability density curves, such as the
// incubation period or the onset-to-isolation delay (sent by
// incubation_dist_plot() and onset_to_isolation_dist_plot() in
// R/distribution_plots.R whenever their inputs change). R sends the curve
// (columns x and y) with the axis titles and the line colour, so every
// density plot uses this code (presymptomatic_dist_plot() also sends
// x.vline, the x position of a dashed vertical line). For several curves on one chart (such as
// onset_to_isolation_dist_plot_combined()), R also sends a 'series' column
// naming each row's curve, with x.series (the names, in order), x.colours
// (a colour for each) and x.series_label (what a series is, for the
// tooltip), and the chart draws one line per series with a legend.
Shiny.addCustomMessageHandler('plotDensity', function (x) {
  const box = document.getElementById(x.id);
  box.plotData = x;
  drawDensity(box);
  redrawOnResize(box, function () { drawDensity(box); });
});

function drawDensity(box) {
  const x = box.plotData;
  const rows = columnsToRows(x.data);
  // several curves on one chart, or just one? (`!!` turns a value into
  // true or false: x.series is only sent for several curves)
  const multi = !!x.series;

  drawChart(box, {
    height: 400,
    marginLeft: 60, marginBottom: 45, marginTop: 20,
    x: { label: x.xlab, labelAnchor: 'center', grid: true },
    y: { label: x.ylab, labelAnchor: 'center', grid: true },
    // several curves: a colour per series, with a legend above the chart
    color: multi ? { domain: x.series, range: x.colours, legend: true } : undefined,
    marks: [
      Plot.ruleY([0]),                             // a baseline at 0
      // an optional dashed vertical line, e.g. at symptom onset (day 0) for
      // presymptomatic transmission; R sends x.vline only when it wants one.
      // `x.vline != null` is false for both null and undefined (not sent).
      // strokeDasharray '6,4' draws 6 pixels of line then a 4 pixel gap
      x.vline != null ? Plot.ruleX([x.vline], { stroke: 'grey', strokeDasharray: '6,4' }) : null,
      // one line, or one per series (a stroke channel also splits the rows
      // into separate lines, like z did in the outbreak charts)
      Plot.line(rows, { x: 'x', y: 'y', stroke: multi ? 'series' : x.colour, strokeWidth: 3 }),
      // hover tooltip, to 1 and 3 decimal places (x is the days, y the
      // density), at any distance (maxRadius: Infinity; by default only
      // within 40 pixels). One curve: pointerX shows the point nearest the
      // mouse along the x axis, so anywhere above or below the curve works.
      // Several curves: pointer shows the point nearest the mouse in both
      // directions, so moving towards a line picks that line, and the tooltip
      // also names its series.
      Plot.tip(rows, (multi ? Plot.pointer : Plot.pointerX)({
        x: 'x', y: 'y',
        maxRadius: Infinity,
        // `[name]: value` uses the value of `name` as the label (here the
        // label R sent, e.g. 'Strategy')
        channels: multi ? { [x.series_label]: 'series' } : {},
        format: { x: '.1f', y: '.3f', stroke: false }
      }))
    ]
  });
}

// A line with points over one or more shaded bands (e.g. confidence
// intervals), with an optional dashed horizontal reference line, such as the
// Tracing Effectiveness results by level of contact tracing (sent by
// R/mod_tracing_effectiveness.R after each simulation). R sends:
//   x.data     columns x and y (the line), plus each band's lower and upper
//   x.bands    an array of bands, drawn in order (widest first), each
//              { lower: column, upper: column, label: '95%', opacity: 0.15 }
//   x.xlab, x.ylab, x.xDomain, x.yDomain   axis titles and ranges
//   x.colour   the line, point and band colour (a hex code)
//   x.hline    optional: the y position of a dashed reference line
//   x.yFormat  optional: how the tooltip rounds y and the bands, e.g. '.2f'
//              for 2 decimal places (default '.1f', 1 decimal place)
//   x.empty    true before the first simulation, with x.emptyText, a prompt
Shiny.addCustomMessageHandler('plotLineBands', function (x) {
  const box = document.getElementById(x.id);
  box.plotData = x;
  drawLineBands(box);
  redrawOnResize(box, function () { drawLineBands(box); });
});

function drawLineBands(box) {
  const x = box.plotData;
  // before the first simulation: axes and a prompt in the middle
  const marks = x.empty ? [
    Plot.text([x.emptyText], { frameAnchor: 'middle', fontSize: 14, fill: 'grey' })
  ] : lineBandsMarks(x, columnsToRows(x.data));

  drawChart(box, {
    height: 400,
    // marginRight leaves room for the last tick label and the last point
    marginLeft: 60, marginRight: 25, marginBottom: 45, marginTop: 20,
    x: { label: x.xlab, labelAnchor: 'center', grid: true, domain: x.xDomain },
    y: { label: x.ylab, labelAnchor: 'center', grid: true, domain: x.yDomain },
    marks: marks
  });
}

function lineBandsMarks(x, rows) {
  // each band: an area filled between y1 (its lower column) and y2 (its
  // upper column). map() turns the array of bands into an array of marks
  const bandMarks = x.bands.map(band => Plot.areaY(rows, {
    x: 'x', y1: band.lower, y2: band.upper,
    fill: x.colour, fillOpacity: band.opacity
  }));

  // the tooltip's extra rows: a lower and upper value for each band, e.g.
  // { 'Lower 95%': 'lwr', 'Upper 95%': 'upr' }, each rounded to 1 decimal
  // place. forEach runs the code once for each band
  // (or x.yFormat, if R sent one; || uses the right-hand value when the
  // left-hand one is missing)
  const yFormat = x.yFormat || '.1f';
  const channels = {};
  const format = { x: '.0f', y: yFormat };
  x.bands.forEach(band => {
    channels['Lower ' + band.label] = band.lower;
    channels['Upper ' + band.label] = band.upper;
    format['Lower ' + band.label] = yFormat;
    format['Upper ' + band.label] = yFormat;
  });

  return [
    // ... spreads the band marks into this array, one element each
    ...bandMarks,
    // optional dashed reference line (R sends x.hline only when it wants one)
    x.hline != null ? Plot.ruleY([x.hline], { stroke: 'grey', strokeDasharray: '6,4' }) : null,
    // the estimate: a line joining the points, with a point at each
    Plot.line(rows, { x: 'x', y: 'y', stroke: x.colour, strokeWidth: 3 }),
    Plot.dot(rows, { x: 'x', y: 'y', fill: x.colour, r: 5 }),
    // hover tooltip: the point nearest the mouse, shown only within 30
    // pixels of it. Plot.pointer measures the distance in both directions
    // (pointerX would mostly ignore height, showing the tooltip far above or
    // below a point). format rounds x to a whole number and the rest as
    // set above. lineWidth (in characters, default 20) fits long axis
    // titles such as 'Median effective reproduction number' on one line
    Plot.tip(rows, Plot.pointer({
      x: 'x', y: 'y',
      maxRadius: 30,
      lineWidth: 45,
      channels: channels,
      format: format
    }))
  ];
}

// Box plots, one per x category, shaded and labelled by a percentage, such
// as the maximum weekly cases in controlled outbreaks at each tracing level
// on Tracing Effectiveness (sent by R/mod_tracing_effectiveness.R after each
// simulation). R calculates each box's statistics, so the chart only draws
// them. R sends:
//   x.data     columns x (the category), lower, q1, median, q3, upper (the
//              whiskers and quartiles), n (the number of values) and
//              control_pct (the % that shades and labels the box)
//   x.xlab, x.ylab, x.xDomain (the categories, in order), x.yMax
//   x.empty    true before the first simulation, with x.emptyText, a prompt
Shiny.addCustomMessageHandler('plotBoxes', function (x) {
  const box = document.getElementById(x.id);
  box.plotData = x;
  drawBoxes(box);
  redrawOnResize(box, function () { drawBoxes(box); });
});

function drawBoxes(box) {
  const x = box.plotData;
  const marks = x.empty ? [
    Plot.text([x.emptyText], { frameAnchor: 'middle', fontSize: 14, fill: 'grey' })
  ] : boxesMarks(columnsToRows(x.data));

  drawChart(box, {
    height: 400,
    marginLeft: 60, marginBottom: 45, marginTop: 20,
    // x is a band scale: one equal-width slot per category, in the order R
    // sent. padding 0.4 leaves 40% of each slot as space between boxes
    x: {
      type: 'band', domain: x.xDomain, padding: 0.4,
      label: x.xlab, labelAnchor: 'center', tickFormat: d => d + '%'
    },
    // 10% headroom above the highest whisker for the percentage labels
    y: { label: x.ylab, labelAnchor: 'center', grid: true, domain: [0, x.yMax * 1.1] },
    // box fill: a gradient from white (0% controlled) to steel blue (100%)
    color: { type: 'linear', domain: [0, 100], range: ['white', '#4682B4'] },
    marks: marks
  });
}

function boxesMarks(rows) {
  // only the categories with a box (at least one value)
  const boxes = rows.filter(d => d.n > 0);
  return [
    // the whiskers: a vertical line from the lower to the upper whisker,
    // drawn first so the box covers its middle
    Plot.ruleX(boxes, { x: 'x', y1: 'lower', y2: 'upper', stroke: '#4D4D4D' }),
    // the box: a bar from the lower to the upper quartile, filled by the %
    // controlled through the colour scale above
    Plot.barY(boxes, { x: 'x', y1: 'q1', y2: 'q3', fill: 'control_pct', stroke: '#4D4D4D' }),
    // the median: a horizontal tick across the box
    Plot.tickY(boxes, { x: 'x', y: 'median', stroke: '#4D4D4D', strokeWidth: 3 }),
    // the % controlled above each box (above the upper whisker, or on the
    // x axis where no outbreak was controlled). dy shifts it 10 pixels up
    Plot.text(rows, {
      x: 'x',
      y: d => d.n > 0 ? d.upper : 0,
      text: d => Math.round(d.control_pct) + '%',
      dy: -10, fontSize: 12
    }),
    // hover tooltip: anywhere over a box's slot shows that box's statistics
    // (pointerX picks the slot nearest the mouse along the x axis). The
    // tooltip points at the median. y: false hides the y value, which would
    // be labelled with the long y axis title, and a 'Median' row replaces it.
    // ',.1~f' shows up to 1 decimal place, dropping a trailing .0
    // (quartiles can fall halfway between two counts)
    Plot.tip(boxes, Plot.pointerX({
      x: 'x', y: 'median',
      lineWidth: 30,
      channels: {
        'Upper whisker': 'upper',
        'Upper quartile': 'q3',
        'Median': 'median',
        'Lower quartile': 'q1',
        'Lower whisker': 'lower',
        'Outbreaks controlled (%)': 'control_pct'
      },
      format: {
        // the tooltip lists rows with a format first, in this order, so
        // every row has one here
        x: true, y: false,
        'Upper whisker': ',.1~f', 'Upper quartile': ',.1~f', 'Median': ',.1~f',
        'Lower quartile': ',.1~f', 'Lower whisker': ',.1~f',
        'Outbreaks controlled (%)': '.1f'
      }
    }))
  ];
}

// Stacked bars: one column per x value, split into categories that stack to
// 1, such as the proportion of outbreaks in each size or length category at
// each R0 on Outbreak Size & Length (sent by R/mod_outbreak_size.R after each
// simulation). R sends:
//   x.data         columns x, category, n (the count) and prop (the
//                  proportion of that x's total), one row per x and category
//   x.categories   the categories, bottom to top, with x.colours (one each)
//                  and x.legendTitle
//   x.xlab, x.ylab, x.xDomain (the x values, in order)
//   x.empty        true before the first simulation, with x.emptyText
Shiny.addCustomMessageHandler('plotStackedBars', function (x) {
  const box = document.getElementById(x.id);
  box.plotData = x;
  drawStackedBars(box);
  redrawOnResize(box, function () { drawStackedBars(box); });
});

function drawStackedBars(box) {
  const x = box.plotData;
  const marks = x.empty ? [
    Plot.text([x.emptyText], { frameAnchor: 'middle', fontSize: 14, fill: 'grey' })
  ] : stackedBarsMarks(x, columnsToRows(x.data));

  drawChart(box, {
    height: 400,
    marginLeft: 60, marginBottom: 45, marginTop: 20,
    // one equal-width slot per x value, in the order R sent
    x: { type: 'band', domain: x.xDomain, padding: 0.2, label: x.xlab, labelAnchor: 'center' },
    y: { label: x.ylab, labelAnchor: 'center', grid: true, domain: [0, 1] },
    // a colour per category, with a legend above the chart. label titles
    // the category in the tooltip
    color: {
      domain: x.categories, range: x.colours,
      legend: true, label: x.legendTitle
    },
    marks: marks
  });

  // Plot's category legends (swatches) have no title, so add one: find the
  // legend in the drawn chart (the element whose class contains
  // '-swatches'; *= means 'contains') and put a bold <span> with the title
  // at its start
  const legend = box.querySelector('[class*="-swatches"]');
  if (legend) {
    const title = document.createElement('span');
    title.textContent = x.legendTitle;
    title.style.fontWeight = 'bold';
    title.style.marginRight = '0.5em';
    legend.prepend(title);
  }
}

function stackedBarsMarks(x, rows) {
  return [
    // barY stacks bars that share an x automatically, one segment per
    // category. order: x.categories stacks them in that order, bottom to
    // top. Categories with no outbreaks have zero height, so they're
    // dropped (filter) to keep them out of the tooltip
    Plot.barY(rows.filter(d => d.n > 0), {
      x: 'x', y: 'prop', fill: 'category',
      order: x.categories,
      stroke: 'white',
      // hover tooltip on each segment (tip adds one). format shows the
      // proportion as a percentage
      tip: { format: { x: true, fill: true, y: '.0%' } }
    }),
    Plot.ruleY([0])
  ];
}

// Point ranges: a point estimate with an interval for each category, such as
// the probability of outbreak control for each scenario on Compare (sent by
// R/mod_compare.R after each comparison). R sends:
//   x.data         columns category, value, lower and upper
//   x.categories   the categories, in order, with x.colours (a colour for
//                  each; without them, every category is steel blue)
//   x.horizontal   true: categories down the side, values along the bottom
//                  (the first category at the top); false: categories along
//                  the bottom
//   x.valueAxis, x.valueDomain   the value axis title and range, and
//                  x.categoryAxis, an optional category axis title
//   x.categoryName, x.valueName, x.valueFormat   tooltip labels and rounding
//   x.empty        true before the first run, with x.emptyText, a prompt
Shiny.addCustomMessageHandler('plotPointRange', function (x) {
  const box = document.getElementById(x.id);
  box.plotData = x;
  drawPointRange(box);
  redrawOnResize(box, function () { drawPointRange(box); });
});

function drawPointRange(box) {
  const x = box.plotData;
  const marks = x.empty ? [
    Plot.text([x.emptyText], { frameAnchor: 'middle', fontSize: 14, fill: 'grey' })
  ] : pointRangeMarks(x, columnsToRows(x.data));

  // the two axes: the categories (a band scale, one slot each, in the order
  // R sent) and the values. Which is x and which is y depends on direction
  // (labelAnchor centres the optional title, like the value axis; it only
  // shows when R sends x.categoryAxis, as Tracing Strategies will)
  const categoryScale = {
    type: 'band', domain: x.categories, label: x.categoryAxis || null, labelAnchor: 'center'
  };
  // inset: 10 leaves 10 pixels inside each end of the value axis, so a point
  // at the end of the range (e.g. a probability of 0) clears the category
  // names
  const valueScale = {
    domain: x.valueDomain, label: x.valueAxis, labelAnchor: 'center', grid: true,
    inset: 10
  };
  // horizontal: room on the left for the category names, roughly 6 pixels
  // per character of the longest one (d3.max, like max() in R)
  const longest = x.categories ? d3.max(x.categories, c => c.length) : 0;

  drawChart(box, {
    height: 400,
    marginLeft: x.horizontal ? Math.max(60, longest * 6 + 20) : 60,
    marginRight: 25, marginBottom: 45, marginTop: 20,
    x: x.horizontal ? valueScale : categoryScale,
    y: x.horizontal ? categoryScale : valueScale,
    // a colour per category, if R sent them (no legend: the axis names them)
    color: x.colours ? { domain: x.categories, range: x.colours } : undefined,
    marks: marks
  });
}

function pointRangeMarks(x, rows) {
  // each category's colour: from the colour scale if R sent colours,
  // otherwise steel blue
  const colour = x.colours ? 'category' : '#4682B4';
  // the tooltip's rows: the category and value (labelled for the tooltip),
  // then the interval, rounded as R asked
  const channels = {
    [x.categoryName]: 'category',
    [x.valueName]: 'value',
    'Lower 95%': 'lower',
    'Upper 95%': 'upper'
  };
  const format = {
    x: false, y: false, stroke: false,
    [x.categoryName]: true,
    [x.valueName]: x.valueFormat,
    'Lower 95%': x.valueFormat,
    'Upper 95%': x.valueFormat
  };

  if (x.horizontal) {
    return [
      // the interval: a horizontal line from lower to upper (x1 to x2) in
      // each category's row
      Plot.ruleY(rows, { y: 'category', x1: 'lower', x2: 'upper', stroke: colour, strokeWidth: 3 }),
      // the estimate: a point on the line
      Plot.dot(rows, { y: 'category', x: 'value', fill: colour, r: 6 }),
      // hover tooltip: anywhere along a category's row shows it (pointerY
      // picks the row nearest the mouse vertically)
      Plot.tip(rows, Plot.pointerY({ y: 'category', x: 'value', channels: channels, format: format }))
    ];
  }
  return [
    // the same, upright: a vertical line from lower to upper (y1 to y2)
    Plot.ruleX(rows, { x: 'category', y1: 'lower', y2: 'upper', stroke: colour, strokeWidth: 3 }),
    Plot.dot(rows, { x: 'category', y: 'value', fill: colour, r: 6 }),
    Plot.tip(rows, Plot.pointerX({ x: 'category', y: 'value', channels: channels, format: format }))
  ];
}
