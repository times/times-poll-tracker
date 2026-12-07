# Build outputs/widget.json: everything the homepage widget needs, in one small file.
#
#   Rscript R/widget_data.R
#
# Contents: the latest average per party (with its change over 7 and 30 days), a weekly series for the chart
# (smoothed history ending at the live estimate), the latest polls, momentum flags, and metadata.

source("R/common.R")

METHOD <- paste("The average adjusts each poll for its pollster's usual lean and updates as new polls arrive,",
                "moving steadily when the polls are stable and quickly when several show the same shift.")
N_POLLS <- 25

main <- function() {
  a <- read_chr(outp("average_daily.csv"))
  a$share <- num(a$share); a$sd <- num(a$sd)
  days <- sort(unique(a$date), method = "radix")
  last <- days[length(days)]
  get <- function(day, code, what = "share") a[[what]][a$date == day & a$party == code]
  # the average `delta` days before the latest (or the nearest day we have)
  at <- function(delta) {
    target <- as.Date(last) - delta
    if (iso(target) %in% days) return(iso(target))
    days[which.min(abs(as.numeric(as.Date(days) - target)))]
  }
  w7 <- at(7); w30 <- at(30)
  parties <- list()
  for (i in seq_len(nrow(WIDGET_PARTIES))) {
    code <- WIDGET_PARTIES$code[i]
    s <- get(last, code); sd <- get(last, code, "sd")
    parties[[i]] <- c(as.list(WIDGET_PARTIES[i, ]),
                      list(share = pyround(s, 1), margin = pyround(1.96 * sd, 1),
                           change_7d = pyround(s - get(w7, code), 1), change_30d = pyround(s - get(w30, code), 1)))
  }
  # weekly series: every 7th day back from the latest, so the last point is today's estimate
  pick <- weekly(days)
  series <- list(dates = as.list(pick))
  for (code in WIDGET_PARTIES$code) {
    v <- a[a$party == code, ]
    series[[code]] <- as.list(pyround(v$share[match(pick, v$date)], 1))
  }

  polls <- read_chr(outp("polls.csv"))
  polls <- polls[!duplicated(polls$poll_id, fromLast = TRUE), ]
  rownames(polls) <- polls$poll_id
  inputs <- read_chr(outp("average_inputs.csv"))
  inputs <- inputs[!duplicated(inputs$poll_id, fromLast = TRUE), ]
  included <- inputs$poll_id[inputs$included == "True"]
  wide <- read_chr(outp("headlines_wide.csv"))
  wide <- wide[wide$poll_id %in% included, ]
  # newest first: by fieldwork end, then publication date (both descending; ties keep file order)
  wide <- wide[order(-crank(wide$fieldwork_end), -crank(wide$published_date), seq_len(nrow(wide))), ]
  latest <- list()
  for (j in seq_len(min(N_POLLS, nrow(wide)))) {
    r <- wide[j, ]
    p <- polls[r$poll_id, ]
    n <- if (p$sample_size_total != "") p$sample_size_total else p$sample_size_vi_unweighted
    shares <- lapply(WIDGET_PARTIES$code, function(code) if (r[[code]] != "") as.integer(pyround(num(r[[code]]))) else NULL)
    names(shares) <- WIDGET_PARTIES$code
    latest[[j]] <- list(
      pollster = firm_name(r$pollster_id), pollster_id = r$pollster_id,
      fieldwork_start = if (r$fieldwork_start != "") r$fieldwork_start else r$fieldwork_end,
      fieldwork_end = r$fieldwork_end, client = if (r$client != "") r$client else NULL,
      sample = if (n != "") as.integer(trunc(num(n))) else NULL,
      area = if (r$geography_vi_base != "") r$geography_vi_base else "GB",
      shares = shares,
      source_url = if (p$source_page_url != "") p$source_page_url else p$tables_url)
  }

  mom <- read_json_file(outp("momentum_latest.json"))
  moving <- list()
  for (k in names(mom$parties)) {
    v <- mom$parties[[k]]
    if (isTRUE(v$flag_on) && !is.null(v$sentence)) moving[[length(moving) + 1]] <- list(code = k, sentence = v$sentence)
  }

  out <- list(updated = now_utc(), latest_date = last, parties = parties, series = series, polls = latest,
              moving = moving, method = METHOD, n_polls_in_average = length(included),
              pollsters = as.list(sort(unname(NAMES), method = "radix")))
  write_json_py(out, outp("widget.json"))
  cat(sprintf("widget.json: latest %s, %s; %d weekly points; %d polls; %d moving\n", last,
              paste(vapply(parties, function(p) paste(p$code, pyfloat(p$share)), ""), collapse = ", "),
              length(pick), length(latest), length(moving)))
}

if (sys.nframe() == 0) main()
