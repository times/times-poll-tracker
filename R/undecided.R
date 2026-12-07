# Undecided voters: how many there are, and which way they lean when pushed.
#
#   Rscript R/undecided.R
#
# 1. Undecided share: from each poll's first voting intention question (before don't knows are squeezed or
#    dropped), 'don't know' as a share of people who'd vote: DK / (all parties + DK). 'Won't vote' and 'refused'
#    are left out, so pollsters that count non-voters differently are comparable. Pollsters still ask and prompt
#    differently (Find Out Now's DK is about three times Freshwater's), so the same Kalman filter as the headline
#    average, with a lean per pollster, gives the line.
# 2. Which way they lean: the follow-up ('squeeze') question put only to the undecided, e.g. 'which party are you
#    most inclined to support?'. Used only where the follow-up was asked of a minority of the first question's
#    sample (so it really is the undecided); YouGov asks its follow-up of everyone, so isn't used. Pooled over the
#    last six months, weighted by sample size.
#
# Writes outputs/undecided_inputs.csv, outputs/undecided_daily.csv and outputs/undecided.json.

source("R/common.R")
source("R/methods.R")

PARTY <- c("CON", "LAB", "LD", "REF", "GRN", "SNP", "PC", "OTH", "RB", "YP")
# the first voting intention question, per pollster: question_ref and table_base, in order of preference
FIRST <- list(
  bmg = list(c("Table2_WouldVoteTodayRevised", "vi_first")), findoutnow = list(c("Voting", "vi_first")),
  ipsos = list(c("V1AB", "vi_first")),
  moreincommon = list(c("votingintention (raw)", "vi_first"), c("votingintention", "vi_first"), c("votingintention(raw)", "vi_first")),
  opinium = list(c("V003", "vi_first")),
  survation = list(c("Table_V2_1", "vi_first"), c("Table_GEVI", "vi_first"), c("Table_V2", "vi_first")),
  freshwater = list(c("and_if_you_were_to_vote_who_would_you_v", "vi_first")), trajectory = list(c("TABLE1", "as_published")),
  yougov = list(c("YG_GENERIC", "as_published")))
# BMG's follow-up table ('WouldVoteTodayUnsure') is misread (SNP at 25% of GB undecideds, rows summing to 125%),
# so it isn't used until its parser is fixed
SQUEEZE <- list(ipsos = c("V2"), moreincommon = c("votingforced", "votingforced (squeeze)"))
SQUEEZE_MAX_SHARE <- 0.5    # follow-up sample must be under half the first question's (asked of the undecided only)
POOL_DAYS <- 182            # few polls ask the follow-up, so pool six months
KALMAN_Q <- 0.08

# poll_id -> list of tables (key "question_ref\x1ftable_base", in file order) -> list(sh = party shares, n)
load_totals <- function(poll_ids) {
  files <- sort(Sys.glob(outp("crosstabs", "*.csv")), method = "radix")
  cols <- c("poll_id", "question_ref", "table_base", "break_std", "party_code", "pct", "n_unweighted_col", "n_weighted_col")
  ct <- rbindlist(lapply(files, function(f) fread(f, colClasses = "character", na.strings = NULL, select = cols,
                                                  encoding = "UTF-8", showProgress = FALSE)))
  ct <- ct[poll_id %chin% poll_ids & break_std == "total" & party_code != ""]
  ct[, q := trimws(question_ref)]
  ct[, v := num(pct)]
  ct[, nu := num(n_unweighted_col)]
  ct[, nv := ifelse(!is.na(nu) & nu != 0, nu, num(n_weighted_col))]
  tabs <- ct[, .(n = { i <- which(!is.na(nv) & nv != 0); if (length(i)) nv[i[1]] else NA_real_ }), by = .(poll_id, q, table_base)]
  sh <- ct[!is.na(v), .(v = sum(v)), by = .(poll_id, q, table_base, party_code)]
  tkey <- function(d) paste(d$poll_id, d$q, d$table_base, sep = "\x1f")
  shares <- split(setNames(sh$v, sh$party_code), factor(tkey(sh), levels = tkey(tabs)))
  out <- list()
  for (i in seq_len(nrow(tabs))) {
    pid <- tabs$poll_id[i]
    if (is.null(out[[pid]])) out[[pid]] <- list()
    out[[pid]][[paste(tabs$q[i], tabs$table_base[i], sep = "\x1f")]] <- list(sh = shares[[i]], n = tabs$n[i])
  }
  out
}

main <- function() {
  polls <- load_tracker()
  tabs <- load_totals(polls$poll_id)
  end <- max(polls$published)
  inputs <- list(); und <- list()
  pool <- list(w = 0, still = 0, polls = 0, lean = setNames(numeric(6), c(MAIN, "OTH")))
  pool_year <- pool
  add <- function(pl, w, still_pct, s, named) {
    pl$w <- pl$w + w
    pl$still <- pl$still + w * still_pct
    for (k in PARTY) if (named) {
      kk <- if (k %in% MAIN) k else "OTH"
      pl$lean[[kk]] <- pl$lean[[kk]] + w * get0(s, k) / named * 100
    }
    pl$polls <- pl$polls + 1
    pl
  }
  get0 <- function(v, k) if (k %in% names(v)) v[[k]] else 0
  for (i in seq_len(nrow(polls))) {
    p <- polls[i, ]
    t <- tabs[[p$poll_id]]
    first <- NULL
    for (k in FIRST[[p$firm]]) {
      key <- paste(k[1], k[2], sep = "\x1f")
      if (!is.null(t[[key]]) && "DK" %in% names(t[[key]]$sh)) { first <- t[[key]]; break }
    }
    if (is.null(first)) next
    sh <- first$sh
    parties <- sum(sh[names(sh) %in% PARTY])
    if (parties + sh[["DK"]] <= 0) next
    u <- sh[["DK"]] / (parties + sh[["DK"]]) * 100
    n <- if (truthy(first$n)) as.integer(trunc(first$n)) else p$n
    und[[length(und) + 1]] <- data.frame(poll_id = p$poll_id, firm = p$firm, end = p$end, published = p$published,
                                         n = n, UND = u, stringsAsFactors = FALSE)
    row <- list(poll_id = p$poll_id, pollster_id = p$firm, published = iso(p$published), undecided = pyround(u, 1),
                n = if (truthy(n)) n else NA_integer_, squeeze_n = NA_integer_, squeeze_still_dk = NA_real_)
    for (k in MAIN) row[[paste0("lean_", k)]] <- NA_real_
    # the follow-up put to the undecided
    sq <- NULL
    for (key in names(t)) {
      parts <- strsplit(key, "\x1f", fixed = TRUE)[[1]]
      if (parts[1] %in% SQUEEZE[[p$firm]] && identical(parts[2], "vi_squeeze")) { sq <- t[[key]]; break }
    }
    if (!is.null(sq) && truthy(sq$n) && truthy(first$n) && sq$n < SQUEEZE_MAX_SHARE * first$n) {
      s <- sq$sh
      named <- sum(s[names(s) %in% PARTY])
      still <- get0(s, "DK")
      age <- as.numeric(end - p$published)
      if (named + still > 0) {
        row$squeeze_n <- as.integer(trunc(sq$n))
        row$squeeze_still_dk <- pyround(still / (named + still) * 100, 1)
        for (k in MAIN) row[[paste0("lean_", k)]] <- if (named) pyround(get0(s, k) / named * 100, 1) else NA_real_
        still_pct <- still / (named + still) * 100
        if (age <= POOL_DAYS) pool <- add(pool, sq$n, still_pct, s, named)
        else if (age >= 365 && age <= 365 + POOL_DAYS) pool_year <- add(pool_year, sq$n, still_pct, s, named)
      }
    }
    inputs[[length(inputs) + 1]] <- as.data.frame(row, stringsAsFactors = FALSE)
  }
  inputs <- do.call(rbind, inputs)
  write_pycsv(inputs, outp("undecided_inputs.csv"))

  und <- do.call(rbind, und)
  und <- und[order(und$published, crank(und$firm)), ]
  r <- kalman_run(und, START, end, "UND", q = KALMAN_Q, smooth = TRUE)
  s <- r$smoothed
  write_pycsv(data.frame(date = iso(s$date), undecided = pyround(s$level, 2), sd = pyround(s$sd, 2)),
              outp("undecided_daily.csv"))

  pooled <- function(pl) {
    if (!pl$w) return(NULL)
    list(polls = as.integer(pl$polls), still_undecided = pyround(pl$still / pl$w, 1),
         lean = lapply(as.list(pl$lean), function(v) pyround(v / pl$w, 1)))
  }
  days <- iso(s$date)
  last <- days[length(days)]
  pick <- weekly(days)
  pick <- pick[pick >= iso(START + 35)]
  lv <- setNames(s$level, days)
  year_ago <- days[which.min(abs(as.numeric(s$date - (s$date[length(days)] - 365))))]
  recent <- !is.na(inputs$squeeze_n) & as.numeric(end - as.Date(inputs$published)) <= POOL_DAYS
  sq_firms <- sort(unique(inputs$pollster_id[recent]), method = "radix")
  a <- read_chr(outp("average_daily.csv"))
  a <- a[a$date == max(a$date), ]
  allv <- setNames(num(a$share), a$party)
  all_voters <- c(lapply(setNames(MAIN, MAIN), function(k) pyround(allv[[k]], 1)),
                  list(OTH = pyround(100 - sum(allv[MAIN]), 1)))
  out <- list(updated = now_utc(), latest_date = last, all_voters = all_voters, parties = widget_parties_json(),
              latest = pyround(lv[[last]], 1), year_ago = pyround(lv[[year_ago]], 1),
              dates = as.list(pick), series = as.list(pyround(unname(lv[pick]), 1)),
              n_polls = nrow(und), pollsters = as.list(sort(unique(und$firm), method = "radix")),
              lean_now = pooled(pool), lean_year_ago = pooled(pool_year), lean_pollsters = as.list(sq_firms),
              lean_months = as.integer(POOL_DAYS %/% 30))
  write_json_py(out, outp("undecided.json"))
  fmt_pool <- function(x) if (is.null(x)) "None" else
    sprintf("%d polls, %s%% still undecided, lean %s", x$polls, pyfloat(x$still_undecided),
            paste(sprintf("%s %s", names(x$lean), vapply(x$lean, pyfloat, "")), collapse = ", "))
  cat(sprintf("undecided: %d polls from %d firms; latest %s%% (a year ago %s%%); lean (last %d days, %s): %s; a year earlier: %s\n",
              nrow(und), length(out$pollsters), pyfloat(out$latest), pyfloat(out$year_ago), POOL_DAYS,
              paste(sq_firms, collapse = ", "), fmt_pool(out$lean_now), fmt_pool(out$lean_year_ago)))
}

if (sys.nframe() == 0) main()
