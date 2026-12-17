# Render the static Home page (index.html) from the app's own UI code.
#
# propose_ui(static_home = TRUE) builds the app's navbar and Home tab with every
# other page empty; this saves it as static HTML, with its CSS and JavaScript
# in lib/, plus the static Home page's own script, stylesheet and images. Run from
# the staged app directory (see deploy/build-site.sh).
#
# Usage: Rscript render-home.R <output_dir>

out <- commandArgs(trailingOnly = TRUE)[1]
stopifnot(!is.na(out))
dir.create(out, showWarnings = FALSE, recursive = TRUE)

# load propose's code as a package, with its imports (NAMESPACE), as app.R
# does; propose_ui() is internal, hence :::
pkgload::load_all(".", export_all = FALSE, quiet = TRUE)

htmltools::save_html(
  propose:::propose_ui(static_home = TRUE),
  file = file.path(out, "index.html"),
  libdir = "lib"
)

assets <- file.path("www", c("home.js", "home.css", "hex_logo.png", "name_logo.png"))
stopifnot(all(file.copy(assets, out, overwrite = TRUE)))
message("Static Home page written to ", file.path(out, "index.html"))
