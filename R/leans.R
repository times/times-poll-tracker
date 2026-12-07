# outputs/leans.json for the pollster-leans widget: how far each pollster's figures sit from the other
# pollsters', by party, as estimated by the average (outputs/average_house_effects.csv).
#
#   Rscript R/leans.R
#
# A lean is a pollster's house effect relative to the mean of all pollsters (positive = it tends to show the
# party higher), with a margin of error from the filter; 'clear' means the lean is bigger than its margin.

source("R/common.R")

main <- function() {
  he <- read_chr(outp("average_house_effects.csv"))
  lean <- num(he$lean); sd <- num(he$lean_sd)
  as_of <- he$as_of[nrow(he)]
  end <- as.Date(as_of)
  inp <- read_chr(outp("average_inputs.csv"))
  inp <- inp[inp$included == "True", ]
  ids <- unique(he$pollster_id)
  ids <- ids[order(crank(firm_name(ids)))]
  firms <- list()
  for (f in ids) {
    i <- which(he$pollster_id == f)
    leans <- setNames(lapply(i, function(j) list(lean = pyround(lean[j], 1), margin = pyround(1.96 * sd[j], 1),
                                                 clear = abs(lean[j]) > 1.96 * sd[j])), he$party[i])
    mine <- inp$fieldwork_end[inp$pollster_id == f]
    firms[[length(firms) + 1]] <- list(
      id = f, name = unname(firm_name(f)),
      polls_12m = sum(as.numeric(end - as.Date(mine)) <= 365),
      last_poll = if (length(mine)) max(mine) else NULL, leans = leans)
  }
  out <- list(updated = now_utc(), as_of = as_of, parties = widget_parties_json(), firms = firms)
  write_json_py(out, outp("leans.json"))
  big <- NULL
  for (f in firms) for (k in names(f$leans)) {
    v <- f$leans[[k]]
    if (v$clear && (is.null(big) || abs(v$lean) > abs(big$lean))) big <- list(name = f$name, party = k, lean = v$lean)
  }
  cat(sprintf("leans.json: %d pollsters as of %s; biggest clear lean: %s\n", length(firms), as_of,
              if (is.null(big)) "None" else sprintf("('%s', '%s', %s)", big$name, big$party, pyfloat(big$lean))))
}

if (sys.nframe() == 0) main()
