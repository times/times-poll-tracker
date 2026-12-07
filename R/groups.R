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
  s <- label %>% str_trim() %>% str_to_lower() %>% str_remove("^aged\\s+")
  m <- str_match(s, "^(\\d+)\\s*(?:-|to)\\s*(\\d+)$")
  if (!is.na(m[1])) return(as.integer(m[2:3]))
  m <- str_match(s, "^(\\d+)\\s*\\+$")
  if (!is.na(m[1])) return(c(as.integer(m[2]), 200L))
  m <- str_match(s, "^<\\s*(\\d+)$")
  if (!is.na(m[1])) return(c(18L, as.integer(m[2]) - 1L))
  NULL
}

# bands (a list of c(lo, hi)) that exactly cover lo..hi without overlap, preferring the fewest pieces; NULL if none
tile <- function(bands, lo, hi) {
  inside <- keep(bands, ~ .x[1] >= lo && .x[2] <= hi)
  if (length(inside)) inside <- inside[order(map_dbl(inside, 1), -map_dbl(inside, 2))]
  out <- list(); at <- lo
  while (at <= hi) {
    nxt <- keep(inside, ~ .x[1] == at)
    if (!length(nxt)) return(NULL)
    b <- nxt[[1]]                  # the widest band starting here
    out[[length(out) + 1]] <- b
    at <- b[2] + 1
    if (b[2] >= hi) break
  }
  if (length(out) && out[[length(out)]][2] == hi) out else NULL
}

# ---------------------------------------------------------------- crosstab cells

# every crosstab cell (one break of one table) of these polls, long: one row per cell x party with its share
# re-based to 100 over the counted parties, plus the cell's unweighted (n) and weighted (w) size
load_cells <- function(poll_ids) {
  ct <- Sys.glob(outp("crosstabs", "*.csv")) %>%
    sort(method = "radix") %>%
    map_dfr(read_chr) %>%
    filter(poll_id %in% poll_ids, party_code != "") %>%
    mutate(table = str_c(question_ref, "\x1f", table_base))
  sizes <- ct %>%
    mutate(n = num(n_unweighted_col), w = num(n_weighted_col)) %>%
    summarise(n = first(n[nonzero(n)]), w = first(w[nonzero(w)]), .by = c(poll_id, table, break_std))
  shares <- ct %>%
    summarise(pct = last(num(pct)), .by = c(poll_id, table, break_std, party_code)) %>%
    filter(party_code %in% COUNTED, !is.na(pct)) %>%
    mutate(total = sum(pct), .by = c(poll_id, table, break_std)) %>%
    filter(total != 0) %>%
    transmute(poll_id, table, break_std, party_code, share = pct / total * 100)
  list(sizes = sizes, shares = shares)
}

# for each poll, the table whose (re-based) Total matches the poll's headline: the closest within MATCH_TOL,
# first in file order on a tie, and only tables with more than a Total column
headline_tables <- function(cells, polls) {
  headline <- polls %>%
    select(poll_id, all_of(MAIN)) %>%
    pivot_longer(-poll_id, names_to = "party_code", values_to = "headline")
  n_breaks <- cells$sizes %>% count(poll_id, table, name = "n_breaks")
  cells$shares %>%
    filter(break_std == "total", party_code %in% MAIN) %>%
    inner_join(headline, by = c("poll_id", "party_code")) %>%
    summarise(n_main = n(), gap = max(abs(share - headline)), .by = c(poll_id, table)) %>%
    filter(n_main == length(MAIN), gap <= MATCH_TOL) %>%
    inner_join(n_breaks, by = c("poll_id", "table")) %>%
    filter(n_breaks > 1) %>%
    slice_min(gap, n = 1, with_ties = FALSE, by = poll_id) %>%
    select(poll_id, table)
}

# which breaks of a table make up each group: one break each for sex, EU referendum and 2024 vote; age bands
# that tile 18-34, 35-64 and 65+ exactly; ABC1 / C2DE, or AB + C1 / C2 + DE
group_members <- function(breaks) {
  direct <- c("sex:male", "sex:female", "euref:remain", "euref:leave", str_c("ge2024:", MAIN))
  out <- tibble(group = direct, break_std = direct) %>% filter(break_std %in% breaks)

  ages <- tibble(break_std = breaks) %>%
    filter(str_starts(break_std, "age:")) %>%
    mutate(band = map(str_sub(break_std, 5), age_band)) %>%
    filter(!map_lgl(band, is.null)) %>%
    filter(!duplicated(map_chr(band, str_c, collapse = "-")))
  for (g in names(AGE_TARGETS)) {
    cover <- tile(ages$band, AGE_TARGETS[[g]][1], AGE_TARGETS[[g]][2])
    if (!is.null(cover)) {
      keys <- map_chr(ages$band, str_c, collapse = "-")
      out <- bind_rows(out, tibble(group = g, break_std = ages$break_std[match(map_chr(cover, str_c, collapse = "-"), keys)]))
    }
  }

  grade <- tibble(break_std = breaks) %>%
    mutate(var = str_remove(break_std, ":.*$"),
           val = if_else(str_detect(break_std, fixed(":")), str_remove(break_std, "^[^:]*:"), "")) %>%
    filter(var %in% GRADE_KEYS, !duplicated(val))
  for (spec in list(list("grade:abc1", "abc1", c("ab", "c1")), list("grade:c2de", "c2de", c("c2", "de")))) {
    if (spec[[2]] %in% grade$val) {
      out <- bind_rows(out, tibble(group = spec[[1]], break_std = grade$break_std[grade$val == spec[[2]]]))
    } else if (all(spec[[3]] %in% grade$val)) {
      out <- bind_rows(out, tibble(group = spec[[1]], break_std = grade$break_std[match(spec[[3]], grade$val)]))
    }
  }
  out %>% mutate(member = row_number())
}

# each poll's groups: their breaks' shares averaged by weighted size (unweighted if that's all there is), and
# the group's size (unweighted n, else weighted); groups with fewer than MIN_N respondents are dropped
poll_groups <- function(cells, tables) {
  table_cells <- cells$sizes %>% semi_join(tables, by = c("poll_id", "table"))
  members <- table_cells %>%
    group_by(poll_id) %>%
    group_modify(~ group_members(.x$break_std)) %>%
    ungroup() %>%
    left_join(table_cells %>% select(-table), by = c("poll_id", "break_std")) %>%
    semi_join(cells$shares %>% semi_join(tables, by = c("poll_id", "table")), by = c("poll_id", "break_std")) %>%
    mutate(wt = case_when(nonzero(w) ~ w, nonzero(n) ~ n, TRUE ~ 0)) %>%
    mutate(total_wt = sum(wt), .by = c(poll_id, group)) %>%
    filter(total_wt != 0)
  sizes <- members %>%
    summarise(n = sum(if_else(nonzero(n), n, 0)), w = sum(if_else(nonzero(w), w, 0)), .by = c(poll_id, group)) %>%
    mutate(n = case_when(n != 0 ~ n, w != 0 ~ w, TRUE ~ NA_real_)) %>%
    filter(is.na(n) | n >= MIN_N) %>%
    select(poll_id, group, n)
  members %>%
    inner_join(cells$shares %>% semi_join(tables, by = c("poll_id", "table")) %>% select(-table),
               by = c("poll_id", "break_std"), relationship = "many-to-many") %>%
    arrange(poll_id, group, member) %>%
    summarise(share = sum(share * wt / total_wt), .by = c(poll_id, group, party_code)) %>%
    inner_join(sizes, by = c("poll_id", "group"))
}

# ---------------------------------------------------------------- main

main <- function() {
  polls <- load_tracker() %>% mutate(order = row_number())
  cells <- load_cells(polls$poll_id)
  tables <- headline_tables(cells, polls)
  unmatched <- polls %>% anti_join(tables, by = "poll_id") %>% count(firm)

  # the headline average on each poll's publication day (or the nearest day we have)
  avg <- read_chr(outp("average_daily.csv")) %>% mutate(share = num(share))
  adays <- sort(unique(avg$date), method = "radix")
  nearest <- function(d) adays[map_int(d, ~ which.min(abs(as.numeric(as.Date(adays) - .x))))]
  base <- polls %>%
    distinct(published) %>%
    mutate(day = nearest(published)) %>%
    inner_join(avg %>% filter(party %in% MAIN) %>% select(day = date, party_code = party, base = share),
               by = "day", relationship = "many-to-many")

  # each group's gap to its own poll's total, placed on the headline average for that day; everyone else (SNP,
  # Plaid, Restore Britain, others) is 100 minus the five, the same way
  totals <- cells$shares %>%
    semi_join(tables, by = c("poll_id", "table")) %>%
    filter(break_std == "total") %>%
    select(poll_id, party_code, total = share)
  groups <- poll_groups(cells, tables)
  gpolls <- groups %>%
    distinct(poll_id, group, n) %>%
    inner_join(polls %>% select(order, poll_id, firm, end, published), by = "poll_id") %>%
    cross_join(tibble(party_code = MAIN)) %>%
    left_join(groups %>% select(poll_id, group, party_code, share), by = c("poll_id", "group", "party_code")) %>%
    left_join(totals, by = c("poll_id", "party_code")) %>%
    left_join(base, by = c("published", "party_code")) %>%
    mutate(share = coalesce(share, 0), total = coalesce(total, 0), adj = base + share - total)
  inputs <- gpolls %>%
    summarise(OTH = (100 - sum(base)) + (100 - sum(share)) - (100 - sum(total)),
              .by = c(order, group, poll_id, firm, end, published, n)) %>%
    left_join(gpolls %>% select(order, group, party_code, adj) %>% pivot_wider(names_from = party_code, values_from = adj),
              by = c("order", "group")) %>%
    mutate(n = if_else(nonzero(n), as.integer(trunc(n)), NA_integer_)) %>%
    arrange(order, match(group, GROUPS$id))

  gpolls %>%
    transmute(order, poll_id, pollster_id = firm, published = iso(published), group,
              n = if_else(nonzero(n), as.integer(trunc(n)), NA_integer_), party_code,
              gap = round_to(share - total, 1), share = round_to(share, 1)) %>%
    pivot_wider(names_from = party_code, values_from = c(share, gap), names_glue = "{party_code}_{.value}") %>%
    rename_with(~ str_remove(.x, "_share$")) %>%
    arrange(byte_rank(group), byte_rank(published), byte_rank(poll_id)) %>%
    select(poll_id, pollster_id, published, group, n, all_of(MAIN), all_of(str_c(MAIN, "_gap"))) %>%
    save_csv(outp("groups_inputs.csv"))

  # each group and party through the same Kalman filter as the headline average
  end <- max(polls$published)
  daily <- GROUPS$id %>%
    keep(~ sum(inputs$group == .x) >= 20) %>%
    map_dfr(function(g) {
      ps <- inputs %>% filter(group == g)
      map_dfr(c(MAIN, "OTH"), function(party) {
        kalman_run(ps, START, end, party, q = KALMAN_Q, smooth = TRUE)$smoothed %>%
          transmute(date = iso(date), group = g, party = party, share = round_to(level, 2), sd = round_to(sd, 2))
      })
    })
  save_csv(daily, outp("groups_daily.csv"))
  groups <- write_groups_json(daily, inputs, avg, end)

  cat(sprintf("groups: %d poll x group rows; polls without a usable crosstab table: %s\n", nrow(inputs),
              if (nrow(unmatched)) str_c(unmatched$firm, " ", unmatched$n, collapse = ", ") else "none"))
  print_groups(groups)
}

# the demographics and flows widgets' file: weekly points ending on the latest day, as in widget.json
write_groups_json <- function(daily, inputs, avg, last_published) {
  days <- sort(unique(daily$date), method = "radix")
  last_day <- last(days)
  pick <- weekly(days) %>% keep(~ .x >= iso(START + 35))
  parties <- c(MAIN, "OTH")
  groups <- GROUPS %>%
    filter(id %in% daily$group) %>%
    pmap(function(id, category, label, short, phrase) {
      dg <- daily %>% filter(group == id)
      ps <- inputs %>% filter(group == id)
      recent <- ps %>% filter(as.numeric(last_published - published) <= 90)
      ns <- sort(recent$n[nonzero(recent$n)])
      share_on <- function(k, d) dg %>% filter(party == k) %>% slice(match(d, date)) %>% pull(share)
      list(id = id, category = category, label = label, short = short, phrase = phrase,
           latest = map(set_names(parties), ~ round_to(share_on(.x, last_day), 1)),
           series = map(set_names(parties), function(k) {
             x <- dg %>% filter(party == k)
             as.list(round_to(x$share[match(pick, x$date)], 1))
           }),
           first = min(dg$date), n_polls = nrow(ps), n_polls_90d = nrow(recent),
           pollsters = as.list(sort(unique(ps$firm), method = "radix")),
           typical_n = if (length(ns)) as.integer(ns[length(ns) %/% 2 + 1]))
    })
  all_voters <- avg %>% filter(date == if (last_day %in% avg$date) last_day else max(avg$date))
  list(updated = now_utc(), latest_date = last_day, parties = widget_parties_json(),
       all_voters = map(set_names(MAIN), ~ round_to(all_voters$share[all_voters$party == .x], 1)),
       ge2024_gb = GE2024_GB, dates = as.list(pick), categories = as.list(unique(GROUPS$category)), groups = groups) %>%
    save_json(outp("groups.json"))
  groups
}

print_groups <- function(groups) {
  walk(groups, function(gr) {
    cat(sprintf("  %-13s %4d polls (%3d in 90d, typical n %s), %d firms | %s\n", gr$id, gr$n_polls, gr$n_polls_90d,
                if (is.null(gr$typical_n)) "None" else gr$typical_n, length(gr$pollsters),
                str_c(sprintf("%s %.1f", MAIN, unlist(gr$latest[MAIN])), collapse = ", ")))
  })
}

if (sys.nframe() == 0) main()
