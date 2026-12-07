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

# the Total column of every crosstab table of these polls: each table's size (unweighted, else weighted) and
# its shares by party
load_totals <- function(poll_ids) {
  ct <- Sys.glob(outp("crosstabs", "*.csv")) %>%
    sort(method = "radix") %>%
    map_dfr(read_chr) %>%
    filter(poll_id %in% poll_ids, break_std == "total", party_code != "") %>%
    mutate(q = trimws(question_ref), v = num(pct), nu = num(n_unweighted_col),
           nv = if_else(nonzero(nu), nu, num(n_weighted_col)))
  list(tables = ct %>% summarise(n = first(nv[nonzero(nv)]), .by = c(poll_id, q, table_base)) %>%
         mutate(order = row_number()),
       shares = ct %>% filter(!is.na(v)) %>% summarise(v = sum(v), .by = c(poll_id, q, table_base, party_code)))
}

# per table: the parties' total, don't know, and each party's share of those naming a party
table_sums <- function(shares) {
  shares %>%
    summarise(parties = sum(v[party_code %in% PARTY]), dk = sum(v[party_code == "DK"]), has_dk = any(party_code == "DK"),
              .by = c(poll_id, q, table_base))
}

main <- function() {
  polls <- load_tracker() %>% mutate(order = row_number())
  totals <- load_totals(polls$poll_id)
  sums <- table_sums(totals$shares)
  end <- max(polls$published)

  # 1. each poll's first voting intention question: the pollster's first table in FIRST with a don't know
  first_spec <- imap_dfr(FIRST, ~ tibble(firm = .y, q = map_chr(.x, 1), table_base = map_chr(.x, 2), pref = seq_along(.x)))
  und <- polls %>%
    select(order, poll_id, firm, end, published, poll_n = n) %>%
    inner_join(first_spec, by = "firm", relationship = "many-to-many") %>%
    inner_join(totals$tables %>% select(-order), by = c("poll_id", "q", "table_base")) %>%
    inner_join(sums %>% filter(has_dk), by = c("poll_id", "q", "table_base")) %>%
    slice_min(pref, n = 1, by = poll_id) %>%
    filter(parties + dk > 0) %>%
    arrange(order) %>%
    mutate(table_n = n, UND = dk / (parties + dk) * 100,
           n = if_else(nonzero(table_n), as.integer(trunc(table_n)), poll_n))

  # 2. the follow-up put to the undecided, used only if asked of under half the first question's sample
  squeeze_spec <- imap_dfr(SQUEEZE, ~ tibble(firm = .y, q = .x))
  squeeze <- und %>%
    select(order, poll_id, firm, published, table_n) %>%
    inner_join(squeeze_spec, by = "firm", relationship = "many-to-many") %>%
    inner_join(totals$tables %>% filter(table_base == "vi_squeeze"), by = c("poll_id", "q"),
               suffix = c("", "_sq")) %>%
    slice_min(order_sq, n = 1, by = poll_id) %>%
    filter(nonzero(n), nonzero(table_n), n < SQUEEZE_MAX_SHARE * table_n) %>%
    inner_join(sums, by = c("poll_id", "q", "table_base")) %>%
    mutate(named = parties, still = dk, age = as.numeric(end - published)) %>%
    filter(named + still > 0) %>%
    arrange(order)
  leans <- squeeze %>%
    select(poll_id, q, table_base, named) %>%
    cross_join(tibble(party_code = MAIN)) %>%
    left_join(totals$shares, by = c("poll_id", "q", "table_base", "party_code")) %>%
    transmute(poll_id, party_code, lean = if_else(named != 0, round_to(coalesce(v, 0) / named * 100, 1), NA_real_)) %>%
    pivot_wider(names_from = party_code, values_from = lean, names_prefix = "lean_")

  und %>%
    left_join(squeeze %>% transmute(poll_id, squeeze_n = as.integer(trunc(n)),
                                    squeeze_still_dk = round_to(still / (named + still) * 100, 1)), by = "poll_id") %>%
    left_join(leans, by = "poll_id") %>%
    mutate(pollster_id = firm, published = iso(published), undecided = round_to(UND, 1),
           n = if_else(nonzero(n), n, NA_integer_)) %>%
    select(poll_id, pollster_id, published, undecided, n, squeeze_n, squeeze_still_dk, all_of(str_c("lean_", MAIN))) %>%
    save_csv(outp("undecided_inputs.csv"))

  # the undecided line: the same Kalman filter as the headline average, with a lean per pollster
  und <- und %>% arrange(published, byte_rank(firm))
  smoothed <- kalman_run(und, START, end, "UND", q = KALMAN_Q, smooth = TRUE)$smoothed
  smoothed %>%
    transmute(date = iso(date), undecided = round_to(level, 2), sd = round_to(sd, 2)) %>%
    save_csv(outp("undecided_daily.csv"))

  # which way the undecided lean: the follow-ups pooled over the last six months (and the same six months a year
  # earlier), weighted by sample size; parties other than the five go into OTH
  pool <- function(rows) {
    if (!nrow(rows)) return(NULL)
    weight <- sum(rows$n)
    lean <- rows %>%
      select(order, poll_id, q, table_base, n, named) %>%
      filter(named != 0) %>%
      cross_join(tibble(party_code = PARTY, k = seq_along(PARTY))) %>%
      left_join(totals$shares %>% select(poll_id, q, table_base, party_code, v),
                by = c("poll_id", "q", "table_base", "party_code")) %>%
      arrange(order, k) %>%
      mutate(group = if_else(party_code %in% MAIN, party_code, "OTH"), add = n * coalesce(v, 0) / named * 100) %>%
      summarise(lean = sum(add), .by = group)
    lean <- set_names(lean$lean, lean$group)[c(MAIN, "OTH")]
    list(polls = nrow(rows), still_undecided = round_to(sum(rows$n * (rows$still / (rows$named + rows$still) * 100)) / weight, 1),
         lean = map(as.list(coalesce(lean, 0)), ~ round_to(.x / weight, 1)))
  }
  lean_now <- pool(squeeze %>% filter(age <= POOL_DAYS))
  lean_year_ago <- pool(squeeze %>% filter(age >= 365, age <= 365 + POOL_DAYS))

  days <- iso(smoothed$date)
  last_day <- last(days)
  pick <- weekly(days) %>% keep(~ .x >= iso(START + 35))
  level <- set_names(smoothed$level, days)
  year_ago <- days[which.min(abs(as.numeric(smoothed$date - (last(smoothed$date) - 365))))]
  avg <- read_chr(outp("average_daily.csv")) %>% filter(date == max(date))
  shares <- set_names(num(avg$share), avg$party)
  out <- list(updated = now_utc(), latest_date = last_day,
              all_voters = c(map(set_names(MAIN), ~ round_to(shares[[.x]], 1)), list(OTH = round_to(100 - sum(shares[MAIN]), 1))),
              parties = widget_parties_json(),
              latest = round_to(level[[last_day]], 1), year_ago = round_to(level[[year_ago]], 1),
              dates = as.list(pick), series = as.list(round_to(unname(level[pick]), 1)),
              n_polls = nrow(und), pollsters = as.list(sort(unique(und$firm), method = "radix")),
              lean_now = lean_now, lean_year_ago = lean_year_ago,
              lean_pollsters = as.list(sort(unique(squeeze$firm[squeeze$age <= POOL_DAYS]), method = "radix")),
              lean_months = as.integer(POOL_DAYS %/% 30))
  save_json(out, outp("undecided.json"))

  pool_text <- function(x) if (is.null(x)) "None" else
    sprintf("%d polls, %s%% still undecided, lean %s", x$polls, num_str(x$still_undecided),
            str_c(names(x$lean), " ", map_chr(x$lean, num_str), collapse = ", "))
  cat(sprintf("undecided: %d polls from %d firms; latest %s%% (a year ago %s%%); lean (last %d days, %s): %s; a year earlier: %s\n",
              nrow(und), length(out$pollsters), num_str(out$latest), num_str(out$year_ago), POOL_DAYS,
              str_c(unlist(out$lean_pollsters), collapse = ", "), pool_text(lean_now), pool_text(lean_year_ago)))
}

if (sys.nframe() == 0) main()
