# YouGov / Sky / Times weekly voting intention.
#
# Permission: the user confirmed on 13 Nov 2026 that the Times' agreement with YouGov
# permits scraping (YouGov's public licence otherwise forbids automated extraction).
#
# Discovery: YouGov's public content API, politics category, articles whose slug starts
# 'voting-intention-'. Each article links a results PDF (VotingIntention_Results_YYMMDD_w.pdf; Mar-Sep 2026
# VotingIntention_MRP[_Results]_YYMMDD_w.pdf).
#
# PDF layout varies by week, so each page's columns are read from the header words above the
# 'Weighted Sample' row (by position). Question rows carry [previous-wave Total,] this-wave Total,
# then one value per break column. The headline block is 'projected by YouGov MRP model'.
# Weeks with no results PDF are backfilled, headline only, from YouGov's tracker spreadsheet.

yougov <- local({
  PID <- "yougov"
  SCRAPER <- "yougov@0.1"
  API <- str_c("https://api-test.yougov.com/public-content/content?type=article&limit=50&offset=%d",
               "&site=yougov.com&language=en-gb&article_type=ArticlePage&category=politics")
  ARTICLE <- "https://yougov.com/en-gb/articles/%s-%s"

  GROUP_OF <- c(
    "Con" = "Vote in 2024 GE", "Lab" = "Vote in 2024 GE", "Lib Dem" = "Vote in 2024 GE",
    "Reform UK" = "Vote in 2024 GE", "Green" = "Vote in 2024 GE", "Other" = "Vote in 2024 GE",
    "Remain" = "EU Ref 2016", "Leave" = "EU Ref 2016", "Male" = "Gender", "Female" = "Gender",
    "Higher" = "Socio-economic classification (NS-SEC)",
    "Intermediate" = "Socio-economic classification (NS-SEC)",
    "Routine" = "Socio-economic classification (NS-SEC)",
    "ABC1" = "Social grade", "C2DE" = "Social grade",
    "England" = "Country", "Wales" = "Country", "Scotland" = "Country",
    "North" = "Region in England", "Midlands" = "Region in England", "London" = "Region in England",
    "Rest of South" = "Region in England")
  AGES <- c("18-24", "25-49", "50-64", "65+", "18-29", "30-39", "40-49", "50-59", "60+", "25-34", "35-44",
            "45-54", "55-64", "65-74", "75+", "16-24", "18-34", "35-54", "55+", "35-49")
  VOCAB <- c("Total", names(GROUP_OF), AGES)
  # column labels with spaces removed -> label, longest first ('UK' can wrap away from 'Reform')
  KEYS <- set_names(c(VOCAB, "Reform UK"), c(str_remove_all(VOCAB, " "), "Reform"))
  KEYS <- KEYS[order(-str_length(names(KEYS)), method = "radix")]
  # group headings printed above the column labels, longest first
  HEADS <- str_split(c("Region in England", "Vote in 2024 GE", "EU Ref 2016", "Gender", "Age", "Country",
                       "Socio-economic classification", "(NS-SEC)", "Westminster VI", "Social Grade"), " ")
  HEADS <- HEADS[order(-lengths(HEADS))]

  group_ <- function(tok) if (tok %in% names(GROUP_OF)) GROUP_OF[[tok]] else if (str_detect(tok, "^\\d+(-\\d+|\\+)$")) "Age" else "?"

  MISSING_PDF <- character(0)   # VI articles found with no results PDF (update.R then reads the tracker download)

  # an article's results PDF, or NULL (noted in MISSING_PDF)
  article_pdf <- function(it) {
    page <- sprintf(ARTICLE, it$id, it$slug)
    pdfs <- str_extract_all(resp_body_string(http_get(page)), "https://[^\"'\\\\ ]+/VotingIntention[^\"'\\\\ /]*\\.pdf")[[1]]
    if (!length(pdfs)) {
      cat(sprintf("  yougov: no results PDF on %s\n", page))
      MISSING_PDF <<- c(MISSING_PDF, page)
      return(NULL)
    }
    list(url = pdfs[1], page_url = page, published_at = str_sub(it$published_at, 1, 10), title = it$title)
  }

  # the API lists newest first, 50 at a time: page back until articles are older than since
  discover <- function(since) {
    off <- 0; out <- list()
    repeat {
      items <- resp_body_json(http_get(sprintf(API, off)))$data
      if (!length(items)) return(out)
      out <- items %>%
        keep(~ str_starts(.x$slug, "voting-intention") && str_sub(.x$published_at, 1, 10) >= since) %>%
        map(article_pdf) %>%
        compact() %>%
        c(out, .)
      if (min(map_chr(items, ~ str_sub(.x$published_at, 1, 10))) < since) return(out)
      off <- off + 50
    }
  }

  QUESTION_STARTS <- c("HEADLINE" = "YG_HEADLINE", "If there were a general election held" = "YG_GENERIC",
                       "Now, thinking specifically about your own" = "YG_CONSTITUENCY",
                       "And which of these parties would you vote" = "YG_OTHER_FOLLOWUP")
  STAGE <- c(YG_HEADLINE = "vi_headline_derived", YG_GENERIC = "vi_first", YG_CONSTITUENCY = "vi_first",
             YG_OTHER_FOLLOWUP = "vi_second_screen")
  KNOWN_WORDING <- c(
    YG_HEADLINE = "HEADLINE VOTING INTENTION Westminster Voting Intention",
    YG_GENERIC = "If there were a general election held tomorrow, which party would you vote for?",
    YG_CONSTITUENCY = str_c("Now, thinking specifically about your own constituency, if there were a general ",
                            "election held tomorrow and these were the parties standing, which party would you vote for?"),
    YG_OTHER_FOLLOWUP = "And which of these parties would you vote for?")
  SAMPLE <- "(?i)(un)?weighted\\s*sample"
  TEXT_ONLY <- "(?i)^(\\*|\\[|Fieldwork|Sample size|\\d{1,2}\\s*-\\s*\\d{1,2}$)"
  NUMROW <- "^(.*?[A-Za-z)\\]].*?)\\s+((?:(?:\\d+|\\*|-)\\s*)+)$"
  collapse_ <- function(s) str_to_lower(str_remove_all(s %||% "", "[\\W_]"))
  # a run of values: '-' is blank, '*' is under 0.5%
  nums_ <- function(s) {
    t <- str_split_1(trim(s), "\\s+")
    case_when(t == "-" ~ NA_real_, t == "*" ~ 0, .default = suppressWarnings(as.numeric(t)))
  }

  # each line as list(label, nums): text only, a label with values, or values only
  rows_ <- function(lines) map(lines, function(l) {
    l <- trim(l)
    if (str_detect(l, TEXT_ONLY)) return(list(label = l, nums = NULL))
    m <- re_search(NUMROW, l)
    if (!is.null(m)) return(list(label = trim(m[2]), nums = nums_(m[3])))
    if (str_detect(l, "^(?:(?:\\d+|\\*|-)\\s*)+$")) return(list(label = NULL, nums = nums_(l)))
    list(label = l, nums = NULL)
  })

  # Group rows into question blocks. Walked in order: a question's text can run over several lines
  # until its first option row, and a '*' note ends the block.
  split_questions <- function(rows) {
    blocks <- list(); cur <- 0
    for (r in rows) {
      if (is.null(r$nums) && !is.null(r$label) && r$label != "") {
        st <- names(QUESTION_STARTS)[str_starts(collapse_(r$label), fixed(collapse_(names(QUESTION_STARTS))))]
        if (length(st)) { blocks[[length(blocks) + 1]] <- list(ref = QUESTION_STARTS[[st[1]]], text = r$label, rows = list()); cur <- length(blocks) }
        else if (cur > 0 && !length(blocks[[cur]]$rows)) blocks[[cur]]$text <- c(blocks[[cur]]$text, r$label)
        else if (str_starts(r$label, fixed("*"))) cur <- 0
        next
      }
      if (cur > 0 && !is.null(r$label) && r$label != "" && !str_detect(r$label, SAMPLE))
        blocks[[cur]]$rows[[length(blocks[[cur]]$rows) + 1]] <- r
    }
    blocks
  }

  # column labels from the header words above the first sample row, by position
  columns_ <- function(pg, pno) {
    L <- pg$lines; W <- pg$words
    si <- which(str_detect(L$text, SAMPLE) & str_detect(L$text, "\\d"))[1]
    if (is.na(si)) stop(sprintf("p%d: no sample rows", pno))
    fi <- which(seq_len(nrow(L)) < si & str_detect(L$text, "(?i)^(Fieldwork|Sample size)"))
    top <- if (length(fi)) max(fi) + 1 else 1
    values <- W %>% filter(line == L$id[si], str_detect(text, "^\\d+$")) %>% arrange(x)
    cx <- values$x + values$width / 2                   # column centres, from the sample row
    hw <- filter(W, line %in% L$id[seq_len(nrow(L)) >= top & seq_len(nrow(L)) < si])
    if (nrow(hw)) hw <- split(hw, hw$line) %>% map(drop_phrases, HEADS) %>% bind_rows()
    left_edge <- cx[1] - (if (length(cx) > 1) (cx[2] - cx[1]) / 2 else 20)
    hw <- hw %>%
      filter(x + width > left_edge) %>%
      mutate(col = map_int(x + width / 2, ~ which.min(abs(cx - .x))))
    labs <- map_chr(seq_along(cx), function(j) {
      k <- hw %>% filter(col == j) %>% arrange(line, x)
      m <- unname(KEYS[greedy_keys(str_remove_all(str_c(k$text, collapse = ""), "\\s+"), names(KEYS))])
      if (length(m) != 1) stop(sprintf("p%d: column %d header '%s' not read", pno, j, str_c(k$text, collapse = " ")))
      m
    })
    if (labs[1] != "Total") stop(sprintf("p%d: first column is '%s', not Total", pno, labs[1]))
    list(labels = labs, nw = nums_(str_remove(L$text[si], "^[^\\d]*")), si = si)
  }

  # one page: its new questions and options, its crosstab results, and headline values
  page_ <- function(pg, pno, poll_id, state) {
    rows <- rows_(pg$lines$text)
    blocks <- split_questions(rows)
    if (!length(blocks)) return(NULL)
    new_blocks <- blocks %>%
      discard(~ .x$ref %in% state$seen_q) %>%
      { .[!duplicated(map_chr(., "ref"))] }
    qs <- imap(new_blocks, function(b, i) {
      qtext <- str_c(b$text, collapse = " ")
      base <- re_search("\\[(.*?)\\]", qtext)
      wording <- trim(str_replace_all(qtext, "\\s*\\[.*?\\]\\s*", " "))
      if (collapse_(wording) == collapse_(KNOWN_WORDING[[b$ref]])) wording <- KNOWN_WORDING[[b$ref]]
      list(poll_id = poll_id, question_ref = b$ref, stage = STAGE[[b$ref]], wording = wording,
           base_text = if (is.null(base)) NULL else str_squish(base[2]),
           order_in_questionnaire = length(state$questions) + i)
    })
    opts <- new_blocks %>%
      map(function(b) imap(b$rows, ~ list(poll_id = poll_id, question_ref = b$ref, position = .y, label = .x$label,
                                          party_code = or_null(party_code1(.x$label))))) %>%
      concat()

    cs <- columns_(pg, pno)
    ncols <- length(cs$labels)
    spec <- tibble(label = cs$labels, group = if_else(label == "Total", "Total", map_chr(label, group_)))
    # 2025 layout: a current-VI block (Con Lab Lib Dem Reform UK) precedes the 2024-vote block
    party <- which(spec$group == "Vote in 2024 GE")
    first_repeat <- which(duplicated(spec$label[party]))[1]
    if (!is.na(first_repeat)) spec$group[party[seq_len(first_repeat - 1)]] <- "Voting intention"
    samp <- rows %>% keep(~ !is.null(.x$label) && str_detect(.x$label, SAMPLE) && length(.x$nums) >= 1)
    unw <- map_lgl(samp, ~ str_starts(str_to_lower(.x$label), "unw"))
    nu <- last(map(samp[unw], "nums")) %||% rep(NA_real_, ncols)
    nw <- last(map(samp[!unw], "nums")) %||% rep(NA_real_, ncols)
    if (length(nu) != ncols || length(nw) != ncols) stop(sprintf("p%d: sample rows don't match %d columns", pno, ncols))

    # every option row of every block; the Total column repeats on later pages, so it is kept once
    opt_rows <- blocks %>%
      map(function(b) map(b$rows, ~ list(ref = b$ref, label = .x$label, v = .x$nums))) %>%
      concat() %>%
      map(function(r) {
        if (length(r$v) == ncols + 1) r$v <- r$v[-1]          # drop previous-wave Total
        else if (length(r$v) != ncols) stop(sprintf("p%d %s %s: %d values, %d cols", pno, r$ref, r$label, length(r$v), ncols))
        r$key <- str_c(r$ref, "\r", r$label)
        r
      })
    keys <- map_chr(opt_rows, "key")
    total_done <- keys %in% state$total_done | duplicated(keys)
    res <- map2(opt_rows, total_done, function(r, done) {
      keep(seq_len(ncols), ~ !is.na(r$v[.x]) && !(.x == 1 && done)) %>%
        map(~ list(poll_id = poll_id, question_ref = r$ref, table_base = "as_published",
                   break_var = spec$group[.x], break_label = spec$label[.x], break_std = break_std(spec$group[.x], spec$label[.x]),
                   option_label = r$label, party_code = or_null(party_code1(r$label)), pct = r$v[.x], n_weighted = NULL,
                   n_unweighted_col = or_null(nu[.x]), n_weighted_col = or_null(nw[.x])))
    }) %>%
      concat()
    head_ <- opt_rows %>%
      keep(~ .x$ref == "YG_HEADLINE") %>%
      reduce(function(acc, r) {
        code <- coalesce(party_code1(r$label), "\001")
        acc[[code]] <- (acc[[code]] %||% 0) + r$v[1]
        acc
      }, .init = list())
    list(results = res, options = opts, questions = qs, headline = head_, total_done = c(state$total_done, keys))
  }

  parse <- function(path, meta) {
    lay <- pdf_layout(path)
    pages <- map_chr(lay, ~ str_c(.x$lines$text, collapse = "\n"))
    first <- pages[1]
    m <- re_search("(?i)Sample size:\\s*([\\d,]+)\\s+(?:adults in (\\w+)|(\\w+) adults)", first)
    n_total <- if (is.null(m)) NULL else as.integer(str_remove_all(m[2], ","))
    geo <- if (is.null(m)) "GB" else if (m[3] != "") m[3] else m[4]
    fw <- trim(re_search("Fieldwork:\\s*(.+)", first)[2])
    d <- parse_fieldwork(fw)
    poll_id <- sprintf("%s-%s", PID, iso(d$end))
    client <- re_search("(?m)^(YouGov[^\\n]*Survey Results)", first)

    # pages in order: a question is read once (its first page), and so is each option's Total
    tables_page <- str_detect(pages, "(?i)Sample\\s*size:") & !str_detect(pages, fixed("Weighting Data")) &
      !str_detect(pages, fixed("YouGov weights"))
    state <- reduce(which(tables_page), function(state, pg) {
      upd <- page_(lay[[pg]], pg, poll_id, state)
      if (is.null(upd)) return(state)
      list(results = c(state$results, upd$results), options = c(state$options, upd$options),
           questions = c(state$questions, upd$questions),
           headline = if (length(upd$headline) && !length(state$headline)) upd$headline else state$headline,
           seen_q = c(state$seen_q, map_chr(upd$questions, "question_ref")), total_done = upd$total_done)
    }, .init = list(results = list(), options = list(), questions = list(), headline = list(),
                    seen_q = character(0), total_done = character(0)))
    method_page <- pages[str_detect(pages, fixed("YouGov weights"))][1]
    wt <- if (is.na(method_page)) NULL else re_search("(?s)(YouGov weights GB political surveys.*?carried out online\\.)", method_page)
    bpc <- re_search("(YouGov is a member of the British Polling Council[^\\n]*)", str_c(pages, collapse = "\n"))
    hl_note <- state$questions %>% keep(~ .x$question_ref == "YG_HEADLINE") %>% pluck(1, "base_text")
    poll <- new_poll(
      PID, poll_id = poll_id, client = if (!is.null(client) && str_detect(client[2], "Times")) "Sky / The Times" else NULL,
      commissioner_type = "media", fieldwork_start = iso(d$start), fieldwork_end = iso(d$end),
      published_date = meta$published_at, geography_sampled = geo, geography_vi_base = geo,
      panel_provider = "YouGov panel", sample_size_total = n_total,
      weighting_text = if (is.null(wt)) NULL else str_squish(wt[2]),
      headline_table_ref = "YG_HEADLINE", headline_definition_text = hl_note,
      headline_method = if (!is.null(hl_note) && str_detect(hl_note, "MRP")) "mrp_modelled" else "direct",
      bpc_statement = if (is.null(bpc)) NULL else trim(bpc[2]),
      source_page_url = meta$page_url, tables_url = meta$url, raw_file = meta$path,
      raw_sha256 = meta$sha256, scraper = SCRAPER, fieldwork_text = fw,
      notes = "Headline shares are YouGov's MRP projection from the constituency question, not a direct tabulation.")
    if (!length(state$headline)) poll$extraction_status <- "auto_no_headline"
    list(poll = poll, questions = state$questions, options = state$options, results = state$results,
         headline = headline_records(poll_id, state$headline))
  }

  # ---------------------------------------------------------------- tracker spreadsheet backfill

  TRACKER <- "https://api-test.yougov.com/public-data/v5/uk/trackers/voting-intention/download/"
  TRACKER_PAGE <- "https://yougov.com/en-gb/trackers/voting-intention"

  fetch_tracker <- function() {
    today <- format(Sys.Date(), "%Y-%m-%d")
    archive(PID, sprintf("%s#asof=%s", TRACKER, today), TRACKER_PAGE, today,
            filename = sprintf("tracker_voting-intention_%s.xlsx", today), fetch_url = TRACKER)
  }

  # a row's label (column A), or NULL if blank
  lab <- function(S, i) { v <- cell_value(S, i, 1); if (is.null(v) || identical(v, "")) NULL else v }

  # label -> value down one date column (a later row with the same label wins; a blank one drops it)
  column_values <- function(S, j) {
    reduce(seq_len(nrow(S$type))[-1], function(acc, i) {
      k <- lab(S, i)
      if (!is.null(k)) acc[[as.character(k)]] <- cell_value(S, i, j)
      acc
    }, .init = list())
  }

  # crosstab records for one date column, from every sheet (one sheet per break)
  tracker_results <- function(sheets, j, poll_id) {
    imap(sheets, function(S, sh) {
      gv <- case_when(sh == "All adults" ~ "Total",
                      sh %in% c("Conservative", "Labour", "Liberal Democrat", "Reform UK") ~ "Vote in 2024 GE",
                      str_detect(sh, "Remain|Leave") ~ "EU Ref 2016",
                      sh %in% c("Male", "Female") ~ "Gender",
                      str_detect(sh, "^\\d") ~ "Age",
                      sh %in% c("ABC1", "C2DE") ~ "Social grade",
                      .default = "Region")
      ub <- detect_index(seq_len(nrow(S$type)), ~ identical(lab(S, .x), "Unweighted base"))
      nb <- if (ub) cell_value(S, ub, j)
      seq_len(nrow(S$type))[-1] %>%
        map(function(i) {
          k <- lab(S, i); v <- cell_value(S, i, j)
          if (is.null(k) || k %in% c("Unweighted base", "Base") || is.null(v)) return(NULL)
          list(poll_id = poll_id, question_ref = "YG_TRACKER", table_base = "tracker_headline",
               break_var = gv, break_label = sh, break_std = break_std(gv, sh), option_label = k,
               party_code = or_null(party_code1(k)), pct = round_to(v * 100, 2), n_weighted = NULL,
               n_unweighted_col = nb, n_weighted_col = NULL)
        }) %>%
        compact()
    }) %>%
      unname() %>%
      concat()
  }

  # Headline-only polls from YouGov's tracker download for weeks with no results PDF. Columns are
  # dated by fieldwork end; values are rounded headline shares (the MRP headline: they match the
  # PDFs), with 'Other' including Restore Britain and Your Party. `have` = fieldwork_end dates
  # already covered by a PDF, whose headlines are returned as checks instead. Returns list(polls, checks).
  parse_tracker <- function(path, meta, have) {
    wb <- xl_open(path); on.exit(xl_close(wb))
    sheets <- map(set_names(wb$sheets), ~ xl_sheet(wb, .x))
    A <- sheets[["All adults"]]
    question <- cell_value(A, 1, 1)
    dcols <- which(A$type[1, ] != "")[-1]
    weeks <- map2(dcols, str_sub(A$str[1, dcols], 1, 10), function(j, dte) {
      rows <- column_values(A, j)
      shares <- rows %>%
        keep(is.numeric) %>%
        discard_at(c("Unweighted base", "Base")) %>%
        { reduce2(names(.), unname(.), function(acc, k, v) {
            acc[[coalesce(party_code1(k), "\001")]] <- round_to(v * 100, 2)
            acc
          }, .init = list()) }
      list(j = j, date = dte, rows = rows, shares = shares)
    })
    checks <- weeks %>%
      keep(~ .x$date %in% have) %>%
      reduce(function(acc, w) { acc[[w$date]] <- w$shares; acc }, .init = list())
    polls <- weeks %>%
      discard(~ .x$date %in% have) %>%
      map(function(w) {
        poll_id <- sprintf("%s-%s", PID, w$date)
        poll <- new_poll(
          PID, poll_id = poll_id, client = "Sky / The Times", commissioner_type = "media",
          fieldwork_start = NULL, fieldwork_end = w$date, published_date = NULL, panel_provider = "YouGov panel",
          sample_size_vi_unweighted = w$rows[["Unweighted base"]], headline_table_ref = "YG_TRACKER",
          headline_definition_text = "YouGov voting intention tracker download (headline figures, rounded)",
          headline_method = "mrp_modelled_assumed", source_page_url = TRACKER_PAGE, tables_url = TRACKER,
          raw_file = meta$path, raw_sha256 = meta$sha256, scraper = str_c(SCRAPER, "+tracker"),
          extraction_status = "headline_only",
          notes = str_c("From YouGov's tracker spreadsheet: headline only, rounded, no fieldwork start or ",
                        "question detail; Other includes Restore Britain and Your Party. Column date taken ",
                        "as fieldwork end. Headline method before 10 Mar 2026 not confirmed."))
        list(poll = poll,
             questions = list(list(poll_id = poll_id, question_ref = "YG_TRACKER", stage = "vi_headline_derived",
                                   wording = question, base_text = NULL, order_in_questionnaire = 1L)),
             options = list(), results = tracker_results(sheets, w$j, poll_id),
             headline = headline_records(poll_id, w$shares))
      })
    list(polls = polls, checks = checks)
  }
  environment()
})
