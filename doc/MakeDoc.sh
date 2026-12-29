#!/bin/bash

# This script export the markdown documentation to standalone HTML
# Run Jekyll in the ../docs directory with:
#    bundle exec jekyll serve --config _config_export.yml

rm -rf doc-html

wget --convert-links -r -nH -P doc-html http://127.0.0.1:4000/

# command to create pdf from md:
# pandoc  --pdf-engine=xelatex   $(find . -type f -name "*.md") -o doc.pdf

