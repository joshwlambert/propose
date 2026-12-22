#!/usr/bin/env sh
# Build the propose website into _site/:
#   _site/index.html  static Home page: the app's Home tab as plain HTML, which starts
#                     the app in the background (www/js/home.js)
#   _site/app/        the full propose app, exported with Shinylive
#
# Run from the repository root. Needs {shinylive}, and {ringbp} installed from
# the epiforecasts r-universe so that {shinylive} bundles its WebAssembly
# binary.
set -eu

# Preflight: the two set-ups that otherwise give a silently broken app
Rscript -e '
  stopifnot(
    "shinylive >= 0.5.0 is needed (its webR runs R 4.6, which ringbp needs); install it from source" =
      packageVersion("shinylive") >= "0.5.0",
    "install ringbp from https://epiforecasts.r-universe.dev, which has its WebAssembly binary" =
      grepl("r-universe.dev", packageDescription("ringbp")$Repository, fixed = TRUE)
  )'

rm -rf _stage _site
mkdir -p _stage
cp app.R _brand.yml DESCRIPTION NAMESPACE _stage/
cp -R R www _stage/

# the app
Rscript -e 'shinylive::export("_stage", "_site", subdir = "app")'

# {shinylive} only warns when a package has no WebAssembly binary, and the app
# then fails in the browser, so stop here instead
Rscript -e '
  m <- readRDS("_site/shinylive/webr/packages/metadata.rds")
  missing <- names(m)[vapply(m, function(p) length(p$assets) == 0, logical(1))]
  if (length(missing)) stop("No WebAssembly binary for: ", toString(missing))'

# the static Home page, rendered from the same UI code as the app's Home tab
(cd _stage && Rscript ../deploy/render-home.R ../_site)

# Hygiene: no local-only artefacts in the published site
if find _site \( -name '*.dcf' -o -name '.Rhistory' -o -name '.DS_Store' -o -path '*rsconnect*' \) | grep -q .; then
  echo "local-only artefact leaked into the site" >&2
  exit 1
fi
echo "Site built in _site/ (static Home page at _site/index.html, app at _site/app/)"
