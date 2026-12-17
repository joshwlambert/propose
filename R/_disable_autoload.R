# Stops Shiny (>= v1.5.0) from sourcing the files in R/ itself when the app
# starts (see ?shiny::loadSupport): app.R loads them as a package with
# pkgload::load_all(), which also applies the imports in NAMESPACE. pkgload
# does not load this file, as its name does not start with a letter or digit.
