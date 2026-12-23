#!/bin/sh
# Render the manuscript and the combined supplement to Word and/or PDF,
# for editing with tracked changes or sharing outside the website.
#
# Usage:  sh render-docs.sh [docx|pdf|all]     (default: all)
# Output: outputs/docs/manuscript_<date>.<ext>, outputs/docs/supplement_<date>.<ext>
#
# Reads the saved model outputs (output/log/), as the website render does;
# refit first if the model changed. Takes several minutes per format, so run
# it detached and follow the log:
#   mkdir -p outputs/logs
#   nohup caffeinate -is sh render-docs.sh docx \
#     > outputs/logs/render-docs_$(date +%F-%H%M).log 2>&1 &

set -e
cd "$(dirname "$0")"

case "${1:-all}" in
  all) formats="docx pdf" ;;
  docx|pdf) formats="$1" ;;
  *) echo "Usage: sh render-docs.sh [docx|pdf|all]" >&2; exit 1 ;;
esac

out=outputs/docs
stamp=$(date +%F)
mkdir -p "$out"

for fmt in $formats; do
  if [ "$fmt" = pdf ]; then extra="--pdf-engine xelatex"; else extra=""; fi

  # Manuscript: index.qmd, not report/manuscript.qmd, whose includes only
  # resolve from the repo root
  echo "== manuscript ($fmt)"
  quarto render index.qmd --to "$fmt" $extra
  cp "_site/index.$fmt" "$out/manuscript_$stamp.$fmt"

  # Supplement: all seven fragments in one document
  echo "== supplement ($fmt)"
  quarto render report/supplement.qmd --to "$fmt" --toc $extra
  cp "_site/report/supplement.$fmt" "$out/supplement_$stamp.$fmt"
done

echo "== done"
ls -l "$out"/*"_$stamp".*
