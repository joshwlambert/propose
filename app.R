# Load propose's code as a package, with its imports (NAMESPACE), then launch
# the app. Shiny's own sourcing of R/ is turned off (R/_disable_autoload.R).
pkgload::load_all(".", export_all = FALSE)
propose_app()
