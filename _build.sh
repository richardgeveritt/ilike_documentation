#!/bin/sh
# Renders the HTML book into docs/, then the files for AI assistants and the redirects from old addresses.
set -e
python3 tools/make_names.py
Rscript -e "bookdown::render_book('index.Rmd', 'bookdown::gitbook', quiet = TRUE)"
Rscript _llms.R
Rscript _redirects.R
