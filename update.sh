#!/bin/sh
# One command to update the Times poll tracker:
#   ./update.sh            get the latest copy from GitHub, check every pollster, add new polls, rebuild the
#                          average, widget data and chart, then commit and push the outputs to GitHub
#   ./update.sh --no-push  the same, without committing or pushing
# Set DW_KEY in your shell first if you also want the Datawrapper chart's data refreshed (draft, not published).
set -e
cd "$(dirname "$0")"
PUSH=1
for a in "$@"; do [ "$a" = "--no-push" ] && PUSH=0; done

count_polls() { Rscript R/summary.R --count; }

echo "== Getting the latest copy from GitHub"
git pull -q --rebase --autostash || echo "   (couldn't reach GitHub; carrying on with the local copy)"
BEFORE=$(count_polls)

echo "== Checking pollsters for new polls"
Rscript R/update.R
echo "== Rebuilding the average, momentum check, group averages, pollster leans, undecided and widget data"
Rscript R/average.R
Rscript R/momentum.R
Rscript R/widget_data.R
Rscript R/groups.R > /dev/null
Rscript R/leans.R > /dev/null
Rscript R/undecided.R > /dev/null
Rscript R/chart_average.R > /dev/null
if [ -n "$DW_KEY" ]; then Rscript R/datawrapper_tracker.R --data-only; fi

AFTER=$(count_polls)
echo "== Summary"
echo "   New polls added: $((AFTER - BEFORE)) (total $AFTER)"
Rscript R/summary.R

if [ "$PUSH" = "1" ]; then
  git add outputs registry
  if git diff --cached --quiet; then echo "== Nothing new to commit"; else
    git commit -q -m "Update polls $(date +%Y-%m-%d)" && git push -q && echo "== Pushed to GitHub"; fi
fi
