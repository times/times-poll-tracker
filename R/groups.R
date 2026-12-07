# Voting intention by group (sex, age, social grade, EU referendum vote, 2024 vote), smoothed the same way as the
# main average.
#
#   Rscript R/groups.R
#
# For every poll in the main average, the crosstab table whose Total column matches the poll's headline figures
# (within 1.5 points, after taking out don't knows) is the source; its breaks are mapped to common groups.
# Pollsters cut age differently, so age bands are built only where a pollster's own bands add up exactly (e.g.
# 18-24 + 25-34 = 18-34); a pollster whose bands don't fit a group simply doesn't count towards it.
#
# Groups are measured against their own poll, not on their own: for each poll, a group's share is taken as its
# gap to that poll's total, added to the headline average on the poll's publication date (group - poll total +
# average). That cancels each pollster's general lean and stops a pollster joining or leaving a group (YouGov's
# class question changed in March 2026; YouGov's age bands only fit 65+) from moving the line. Each group and
# party then gets the same Kalman filter as the headline average (history smoothed with later polls), weighted
# by the group's own sample size, without the momentum fast mode (subgroups are too noisy for it).
#
# Writes outputs/groups_inputs.csv (one row per poll x group), outputs/groups_daily.csv and outputs/groups.json
# (for the demographics and flows widgets).

source("R/common.R")
source("R/methods.R")

KALMAN_Q <- 0.08            # same day-to-day flexibility as the headline average's normal mode
COUNTED <- c("CON", "LAB", "LD", "REF", "GRN", "SNP", "PC", "OTH", "RB", "YP")   # shares re-based on these
MATCH_TOL <- 1.5            # max gap (points) between a table's Total and the poll's headline
MIN_N <- 40                 # skip a group in a poll if fewer respondents than this

# order = order in the widget
GROUPS <- data.frame(
  id = c("sex:male", "sex:female", "age:18-34", "age:35-64", "age:65+", "grade:abc1", "grade:c2de",
         "euref:remain", "euref:leave", "ge2024:LAB", "ge2024:CON", "ge2024:REF", "ge2024:LD", "ge2024:GRN"),
  category = c("Sex", "Sex", "Age", "Age", "Age", "Class", "Class", "2016 vote", "2016 vote",
               "2024 vote", "2024 vote", "2024 vote", "2024 vote", "2024 vote"),
  label = c("Men", "Women", "18-34", "35-64", "65+", "Middle class (ABC1)", "Working class (C2DE)", "Remain", "Leave",
            "Labour", "Conservative", "Reform", "Lib Dem", "Green"),
  short = c("Men", "Women", "18-34", "35-64", "65+", "ABC1", "C2DE", "Remain", "Leave", "Lab", "Con", "Ref", "LD", "Grn"),
  phrase = c("men", "women", "18 to 34-year-olds", "35 to 64-year-olds", "over-65s", "middle-class (ABC1) voters",
             "working-class (C2DE) voters", "Remain voters", "Leave voters", "2024 Labour voters",
             "2024 Conservative voters", "2024 Reform voters", "2024 Lib Dem voters", "2024 Green voters"),
  stringsAsFactors = FALSE)
# 2024 general election, Great Britain vote shares (%), to size the 2024-vote groups in the flows chart
GE2024_GB <- list(LAB = 34.7, CON = 24.4, REF = 14.7, LD = 12.6, GRN = 6.9)
AGE_TARGETS <- list("age:18-34" = c(18, 34), "age:35-64" = c(35, 64), "age:65+" = c(65, 200))
GRADE_KEYS <- c("social_grade", "seg", "seg_1", "socioeconomic_group")

# '18-24', '18 to 24', 'aged 18-24' -> c(18, 24); '65+', '55 +' -> c(65, 200); '<35' -> c(18, 34). Else NULL
# (so generation labels like 'gen z (18 - 28)' are ignored).
age_band <- function(label) {
  s <- tolower(trimws(label))
  s <- sub("^aged\\s+", "", s, perl = TRUE)
  m <- regmatches(s, regexec("^(\\d+)\\s*(?:-|to)\\s*(\\d+)$", s, perl = TRUE))[[1]]
  if (length(m)) return(as.integer(m[2:3]))
  m <- regmatches(s, regexec("^(\\d+)\\s*\\+$", s, perl = TRUE))[[1]]
  if (length(m)) return(c(as.integer(m[2]), 200L))
  m <- regmatches(s, regexec("^<\\s*(\\d+)$", s, perl = TRUE))[[1]]
  if (length(m)) return(c(18L, as.integer(m[2]) - 1L))
  NULL
}

# bands (a list of c(lo, hi)) that exactly cover lo..hi without overlap, preferring the fewest pieces; NULL if none
tile <- function(bands, lo, hi) {
  inside <- Filter(function(b) b[1] >= lo && b[2] <= hi, bands)
  if (length(inside)) inside <- inside[order(vapply(inside, `[`, 0, 1), -vapply(inside, `[`, 0, 2))]
  out <- list(); at <- lo
  while (at <= hi) {
    nxt <- Filter(function(b) b[1] == at, inside)
    if (!length(nxt)) return(NULL)
    b <- nxt[[1]]                  # the widest band starting here
    out[[length(out) + 1]] <- b
    at <- b[2] + 1
    if (b[2] >= hi) break
  }
  if (length(out) && out[[length(out)]][2] == hi) out else NULL
}

# shares re-based to 100 over the counted parties (NULL if there are none)
rebase <- function(shares) {
  s <- shares[names(shares) %in% COUNTED & !is.na(shares)]
  tot <- sum(s)
  if (!length(s) || tot == 0) return(NULL)
  s / tot * 100
}
get0 <- function(v, k) if (!is.null(v) && k %in% names(v)) v[[k]] else 0

first_truthy <- function(x) { i <- which(!is.na(x) & x != 0); if (length(i)) x[i[1]] else NA_real_ }

# poll_id -> list of tables (in file order), each a named list of breaks (break_std -> list(shares, n, w))
load_tables <- function(poll_ids) {
  files <- sort(Sys.glob(outp("crosstabs", "*.csv")), method = "radix")
  cols <- c("poll_id", "question_ref", "table_base", "break_std", "party_code", "pct", "n_unweighted_col", "n_weighted_col")
  ct <- rbindlist(lapply(files, function(f) fread(f, colClasses = "character", na.strings = NULL, select = cols,
                                                  encoding = "UTF-8", showProgress = FALSE)))
  ct <- ct[poll_id %chin% poll_ids & party_code != ""]
  # a cell = one break of one table; its shares keep the first-seen party order, and the last value seen
  sh <- ct[, .(pct = num(pct)[.N]), by = .(poll_id, question_ref, table_base, break_std, party_code)]
  cells <- ct[, .(n = first_truthy(num(n_unweighted_col)), w = first_truthy(num(n_weighted_col))),
              by = .(poll_id, question_ref, table_base, break_std)]
  ckey <- function(d) paste(d$poll_id, d$question_ref, d$table_base, d$break_std, sep = "\x1f")
  cid <- factor(ckey(sh), levels = ckey(cells))
  shares <- unname(Map(setNames, split(sh$pct, cid), split(sh$party_code, cid)))
  cells <- as.data.frame(cells)
  tkey <- paste(cells$question_ref, cells$table_base, sep = "\x1f")
  out <- list()
  for (idx in split(seq_len(nrow(cells)), factor(cells$poll_id, levels = unique(cells$poll_id)))) {
    tabs <- list()
    for (tk in unique(tkey[idx])) {
      ii <- idx[tkey[idx] == tk]
      tabs[[tk]] <- setNames(lapply(ii, function(i) list(shares = shares[[i]], n = cells$n[i], w = cells$w[i])),
                             cells$break_std[ii])
    }
    out[[cells$poll_id[idx[1]]]] <- tabs
  }
  out
}

# the table whose (re-based) Total matches the poll's headline, or NULL
headline_table <- function(tables, headline) {
  best <- NULL; best_gap <- Inf
  for (key in names(tables)) {
    breaks <- tables[[key]]
    tot <- breaks[["total"]]
    sh <- if (!is.null(tot)) rebase(tot$shares) else NULL
    if (is.null(sh) || !all(MAIN %in% names(sh))) next
    gap <- max(abs(sh[MAIN] - headline[MAIN]))
    if (gap <= MATCH_TOL && (is.null(best) || gap < best_gap) && length(breaks) > 1) { best <- key; best_gap <- gap }
  }
  if (is.null(best)) NULL else tables[[best]]
}

# one table's breaks -> list(group id -> list(shares, n))
groups_for <- function(breaks) {
  out <- list()
  put <- function(g, cells) {
    cells <- Filter(function(c) !is.null(c) && !is.null(rebase(c$shares)), cells)
    if (!length(cells)) return()
    wts <- vapply(cells, function(c) if (truthy(c$w)) c$w else if (truthy(c$n)) c$n else 0, 0)
    if (!sum(wts)) return()
    sh <- numeric(0)
    for (i in seq_along(cells)) {
      r <- rebase(cells[[i]]$shares)
      for (k in names(r)) sh[k] <- (if (k %in% names(sh)) sh[[k]] else 0) + r[[k]] * wts[i] / sum(wts)
    }
    n <- sum(vapply(cells, function(c) or0(c$n), 0))
    if (!n) { n <- sum(vapply(cells, function(c) or0(c$w), 0)); if (!n) n <- NA_real_ }
    if (is.na(n) || n >= MIN_N) out[[g]] <<- list(shares = sh, n = n)
  }
  for (g in c("sex:male", "sex:female", "euref:remain", "euref:leave")) put(g, list(breaks[[g]]))
  for (p in MAIN) put(paste0("ge2024:", p), list(breaks[[paste0("ge2024:", p)]]))
  ages <- list(); age_keys <- character(0)
  for (k in names(breaks)) {
    if (startsWith(k, "age:")) {
      b <- age_band(substring(k, 5))
      bk <- paste(b, collapse = "-")
      if (!is.null(b) && !(bk %in% age_keys)) { ages[[length(ages) + 1]] <- list(band = b, cell = breaks[[k]]); age_keys <- c(age_keys, bk) }
    }
  }
  for (g in names(AGE_TARGETS)) {
    rng <- AGE_TARGETS[[g]]
    cover <- tile(lapply(ages, `[[`, "band"), rng[1], rng[2])
    if (!is.null(cover)) put(g, lapply(cover, function(b) ages[[match(paste(b, collapse = "-"), age_keys)]]$cell))
  }
  grade <- list()
  for (k in names(breaks)) {
    var <- sub(":.*$", "", k); val <- if (grepl(":", k, fixed = TRUE)) sub("^[^:]*:", "", k) else ""
    if (var %in% GRADE_KEYS && !(val %in% names(grade))) grade[[val]] <- breaks[[k]]
  }
  for (spec in list(list("grade:abc1", "abc1", c("ab", "c1")), list("grade:c2de", "c2de", c("c2", "de")))) {
    if (spec[[2]] %in% names(grade)) put(spec[[1]], list(grade[[spec[[2]]]]))
    else if (all(spec[[3]] %in% names(grade))) put(spec[[1]], unname(grade[spec[[3]]]))
  }
  out
}

main <- function() {
  polls <- load_tracker()
  tabs <- load_tables(polls$poll_id)
  avg <- read_chr(outp("average_daily.csv"))
  avg$share <- num(avg$share)
  adays <- sort(unique(avg$date), method = "radix")
  avg_on <- function(day) { a <- avg[avg$date == day, ]; setNames(a$share, a$party) }
  base_cache <- list()
  gpolls <- list(); rows <- list(); unmatched <- integer(0)
  for (i in seq_len(nrow(polls))) {
    p <- polls[i, ]
    head <- unlist(p[ALL_PARTIES])
    t <- if (!is.null(tabs[[p$poll_id]])) headline_table(tabs[[p$poll_id]], head) else NULL
    if (is.null(t)) { unmatched[p$firm] <- (if (p$firm %in% names(unmatched)) unmatched[[p$firm]] else 0L) + 1L; next }
    total <- rebase(t[["total"]]$shares)
    day <- iso(p$published)
    if (is.null(base_cache[[day]])) {
      d <- if (day %in% adays) day else adays[which.min(abs(as.numeric(as.Date(adays) - p$published)))]
      base_cache[[day]] <- avg_on(d)
    }
    base <- base_cache[[day]]
    for (g in names(gr <- groups_for(t))) {
      sh <- gr[[g]]$shares; n <- gr[[g]]$n
      # the group's gap to its own poll's total, placed on the headline average for that day
      adj <- vapply(MAIN, function(k) base[[k]] + get0(sh, k) - get0(total, k), 0)
      # everyone else (SNP, Plaid, Restore Britain, others): 100 minus the five, the same way
      oth <- (100 - sum(base[MAIN])) + (100 - sum(vapply(MAIN, function(k) get0(sh, k), 0))) -
        (100 - sum(vapply(MAIN, function(k) get0(total, k), 0)))
      nn <- if (truthy(n)) as.integer(trunc(n)) else NA_integer_
      gpolls[[length(gpolls) + 1]] <- data.frame(group = g, poll_id = p$poll_id, firm = p$firm, end = p$end,
                                                 published = p$published, n = nn, t(adj), OTH = oth, stringsAsFactors = FALSE)
      rows[[length(rows) + 1]] <- data.frame(
        poll_id = p$poll_id, pollster_id = p$firm, published = day, group = g, n = nn,
        t(setNames(pyround(vapply(MAIN, function(k) get0(sh, k), 0), 1), MAIN)),
        t(setNames(pyround(vapply(MAIN, function(k) get0(sh, k) - get0(total, k), 0), 1), paste0(MAIN, "_gap"))),
        stringsAsFactors = FALSE, check.names = FALSE)
    }
  }
  rows <- do.call(rbind, rows)
  rows <- rows[order(crank(rows$group), crank(rows$published), crank(rows$poll_id)), ]
  write_pycsv(rows, outp("groups_inputs.csv"))
  gpolls <- do.call(rbind, gpolls)

  end <- max(polls$published)
  daily <- list()
  for (g in GROUPS$id) {
    ps <- gpolls[gpolls$group == g, ]
    if (nrow(ps) < 20) next
    for (party in c(MAIN, "OTH")) {
      r <- kalman_run(ps, START, end, party, q = KALMAN_Q, smooth = TRUE)
      s <- r$smoothed
      daily[[length(daily) + 1]] <- data.frame(date = iso(s$date), group = g, party = party,
                                               share = pyround(s$level, 2), sd = pyround(s$sd, 2), stringsAsFactors = FALSE)
    }
  }
  daily <- do.call(rbind, daily)
  write_pycsv(daily, outp("groups_daily.csv"))

  # widget file: weekly points ending on the latest day, as in widget.json
  days <- sort(unique(daily$date), method = "radix")
  last <- days[length(days)]
  pick <- weekly(days)
  pick <- pick[pick >= iso(START + 35)]
  groups <- list()
  for (gi in seq_len(nrow(GROUPS))) {
    g <- GROUPS$id[gi]
    dg <- daily[daily$group == g, ]
    if (!nrow(dg)) next
    ps <- gpolls[gpolls$group == g, ]
    recent <- ps[as.numeric(end - ps$published) <= 90, ]
    val <- function(k, d) { v <- dg$share[dg$party == k & dg$date == d]; if (length(v)) pyround(v, 1) else NA_real_ }
    latest <- lapply(setNames(c(MAIN, "OTH"), c(MAIN, "OTH")), function(k) val(k, last))
    series <- lapply(setNames(c(MAIN, "OTH"), c(MAIN, "OTH")), function(k) {
      x <- dg[dg$party == k, ]; as.list(pyround(x$share[match(pick, x$date)], 1)) })
    ns <- sort(recent$n[truthy(recent$n)])
    groups[[length(groups) + 1]] <- list(
      id = g, category = GROUPS$category[gi], label = GROUPS$label[gi], short = GROUPS$short[gi], phrase = GROUPS$phrase[gi],
      latest = latest, series = series, first = min(dg$date),
      n_polls = nrow(ps), n_polls_90d = nrow(recent),
      pollsters = as.list(sort(unique(ps$firm), method = "radix")),
      typical_n = if (length(ns)) as.integer(ns[length(ns) %/% 2 + 1]) else NULL)
  }
  allv <- avg_on(if (last %in% adays) last else max(adays))
  out <- list(updated = now_utc(), latest_date = last, parties = widget_parties_json(),
              all_voters = lapply(setNames(MAIN, MAIN), function(k) pyround(allv[[k]], 1)),
              ge2024_gb = GE2024_GB, dates = as.list(pick), categories = as.list(unique(GROUPS$category)), groups = groups)
  write_json_py(out, outp("groups.json"))

  cat(sprintf("groups: %d poll x group rows; polls without a usable crosstab table: %s\n", nrow(rows),
              if (length(unmatched)) paste(sprintf("%s %d", names(unmatched)[order(names(unmatched))],
                                                   unmatched[order(names(unmatched))]), collapse = ", ") else "none"))
  for (gr in groups) {
    cat(sprintf("  %-13s %4d polls (%3d in 90d, typical n %s), %d firms | %s\n", gr$id, gr$n_polls, gr$n_polls_90d,
                if (is.null(gr$typical_n)) "None" else gr$typical_n, length(gr$pollsters),
                paste(sprintf("%s %.1f", MAIN, unlist(gr$latest[MAIN])), collapse = ", ")))
  }
}

if (sys.nframe() == 0) main()
