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
  API <- paste0("https://api-test.yougov.com/public-content/content?type=article&limit=50&offset=%d",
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
  KEYS <- setNames(c(VOCAB, "Reform UK"), c(gsub(" ", "", VOCAB, fixed = TRUE), "Reform"))  # 'UK' can wrap away
  KEYS <- KEYS[order(-nchar(names(KEYS)), method = "radix")]
  HEADS <- strsplit(c("Region in England", "Vote in 2024 GE", "EU Ref 2016", "Gender", "Age", "Country",
                      "Socio-economic classification", "(NS-SEC)", "Westminster VI", "Social Grade"), " ", fixed = TRUE)
  HEADS <- HEADS[order(-lengths(HEADS))]

  group_ <- function(tok) if (tok %in% names(GROUP_OF)) GROUP_OF[[tok]] else if (grepl("^\\d+(-\\d+|\\+)$", tok, perl = TRUE)) "Age" else "?"

  MISSING_PDF <- character(0)   # VI articles found with no results PDF (update.R then reads the tracker download)

  discover <- function(since) {
    off <- 0; out <- list()
    repeat {
      d <- resp_body_json(http_get(sprintf(API, off)))
      items <- d$data
      if (!length(items)) return(out)
      for (it in items) {
        pub <- substr(it$published_at, 1, 10)
        if (startsWith(it$slug, "voting-intention") && pub >= since) {
          page <- sprintf(ARTICLE, it$id, it$slug)
          html <- resp_body_string(http_get(page))
          pdfs <- regmatches(html, gregexpr("https://[^\"'\\\\ ]+/VotingIntention[^\"'\\\\ /]*\\.pdf", html, perl = TRUE))[[1]]
          if (length(pdfs)) out[[length(out) + 1]] <- list(url = pdfs[1], page_url = page, published_at = pub, title = it$title)
          else { cat(sprintf("  yougov: no results PDF on %s\n", page)); MISSING_PDF <<- c(MISSING_PDF, page) }
        }
      }
      if (min(vapply(items, function(it) substr(it$published_at, 1, 10), "")) < since) return(out)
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
    YG_CONSTITUENCY = paste("Now, thinking specifically about your own constituency, if there were a general",
                            "election held tomorrow and these were the parties standing, which party would you vote for?"),
    YG_OTHER_FOLLOWUP = "And which of these parties would you vote for?")
  SAMPLE <- "(?i)(un)?weighted\\s*sample"
  TEXT_ONLY <- "(?i)^(\\*|\\[|Fieldwork|Sample size|\\d{1,2}\\s*-\\s*\\d{1,2}$)"
  NUMROW <- "^(.*?[A-Za-z)\\]].*?)\\s+((?:(?:\\d+|\\*|-)\\s*)+)$"
  collapse_ <- function(s) tolower(gsub("[\\W_]", "", if (is.null(s)) "" else s, perl = TRUE))
  nums_ <- function(s) { t <- strsplit(py_strip(s), "\\s+", perl = TRUE)[[1]]; ifelse(t == "-", NA_real_, ifelse(t == "*", 0, suppressWarnings(as.numeric(t)))) }

  rows_ <- function(lines) lapply(lines, function(l) {
    l <- py_strip(l)
    if (grepl(TEXT_ONLY, l, perl = TRUE)) return(list(label = l, nums = NULL))
    m <- re_search(NUMROW, l)
    if (!is.null(m)) return(list(label = py_strip(m[2]), nums = nums_(m[3])))
    if (grepl("^(?:(?:\\d+|\\*|-)\\s*)+$", l, perl = TRUE)) return(list(label = NULL, nums = nums_(l)))
    list(label = l, nums = NULL)
  })

  split_questions <- function(rows) {
    blocks <- list(); cur <- 0
    for (r in rows) {
      if (is.null(r$nums) && !is.null(r$label) && nzchar(r$label)) {
        st <- names(QUESTION_STARTS)[startsWith(collapse_(r$label), collapse_(names(QUESTION_STARTS)))]
        if (length(st)) { blocks[[length(blocks) + 1]] <- list(ref = QUESTION_STARTS[[st[1]]], text = r$label, rows = list()); cur <- length(blocks) }
        else if (cur > 0 && !length(blocks[[cur]]$rows)) blocks[[cur]]$text <- c(blocks[[cur]]$text, r$label)
        else if (startsWith(r$label, "*")) cur <- 0
        next
      }
      if (cur > 0 && !is.null(r$label) && nzchar(r$label) && !grepl(SAMPLE, r$label, perl = TRUE))
        blocks[[cur]]$rows[[length(blocks[[cur]]$rows) + 1]] <- r
    }
    blocks
  }

  greedy <- function(sq) {
    out <- character(0); i <- 1; n <- nchar(sq)
    while (i <= n) {
      rest <- substring(sq, i); k <- names(KEYS)[startsWith(rest, names(KEYS))][1]
      if (is.na(k)) { i <- i + 1; next }
      out <- c(out, KEYS[[k]]); i <- i + nchar(k)
    }
    out
  }

  drop_heads <- function(k) {
    k <- k[order(k$x), ]; keep <- rep(TRUE, nrow(k)); i <- 1
    while (i <= nrow(k)) {
      hit <- 0
      for (g in HEADS) { n <- length(g); if (i + n - 1 <= nrow(k) && all(k$text[i:(i + n - 1)] == g)) { hit <- n; break } }
      if (hit) { keep[i:(i + hit - 1)] <- FALSE; i <- i + hit } else i <- i + 1
    }
    k[keep, ]
  }

  # column labels from the header words above the first sample row, by position
  columns_ <- function(pg, pno) {
    L <- pg$lines; W <- pg$words
    si <- which(grepl(SAMPLE, L$text, perl = TRUE) & grepl("\\d", L$text, perl = TRUE))[1]
    if (is.na(si)) stop(sprintf("p%d: no sample rows", pno))
    fi <- which(seq_len(nrow(L)) < si & grepl("(?i)^(Fieldwork|Sample size)", L$text, perl = TRUE))
    top <- if (length(fi)) max(fi) + 1 else 1
    vw <- W[W$line == L$id[si] & grepl("^\\d+$", W$text, perl = TRUE), ]; vw <- vw[order(vw$x), ]
    cx <- vw$x + vw$width / 2
    hw <- W[W$line %in% L$id[seq_len(nrow(L)) >= top & seq_len(nrow(L)) < si], ]
    if (nrow(hw)) hw <- do.call(rbind, lapply(split(hw, hw$line), drop_heads))
    hw <- hw[hw$x + hw$width > cx[1] - (if (length(cx) > 1) (cx[2] - cx[1]) / 2 else 20), ]
    col <- vapply(hw$x + hw$width / 2, function(c) which.min(abs(cx - c)), 1L)
    labs <- vapply(seq_along(cx), function(j) {
      k <- hw[col == j, ]; k <- k[order(k$line, k$x), ]
      m <- greedy(gsub("\\s+", "", paste(k$text, collapse = ""), perl = TRUE))
      if (length(m) != 1) stop(sprintf("p%d: column %d header '%s' not read", pno, j, paste(k$text, collapse = " ")))
      m
    }, "")
    if (labs[1] != "Total") stop(sprintf("p%d: first column is '%s', not Total", pno, labs[1]))
    list(labels = labs, nw = nums_(sub("^[^\\d]*", "", L$text[si], perl = TRUE)), si = si)
  }

  page_ <- function(pg, pno, poll_id, state) {
    res <- list(); opts <- list(); qs <- list(); head_ <- list()
    rows <- rows_(pg$lines$text)
    blocks <- split_questions(rows)
    if (!length(blocks)) return(NULL)
    for (b in blocks) {
      if (b$ref %in% c(state$seen_q, vapply(qs, `[[`, "", "question_ref"))) next
      qtext <- paste(b$text, collapse = " ")
      base <- re_search("\\[(.*?)\\]", qtext)
      wording <- py_strip(gsub("\\s*\\[.*?\\]\\s*", " ", qtext, perl = TRUE))
      if (collapse_(wording) == collapse_(KNOWN_WORDING[[b$ref]])) wording <- KNOWN_WORDING[[b$ref]]
      q <- list(poll_id = poll_id, question_ref = b$ref, stage = STAGE[[b$ref]], wording = wording)
      q <- pyset(q, "base_text", if (is.null(base)) NULL else paste(strsplit(py_strip(base[2]), "\\s+", perl = TRUE)[[1]], collapse = " "))
      q$order_in_questionnaire <- length(state$questions) + length(qs) + 1L
      qs[[length(qs) + 1]] <- q
      for (pos in seq_along(b$rows))
        opts[[length(opts) + 1]] <- pyset(list(poll_id = poll_id, question_ref = b$ref, position = pos, label = b$rows[[pos]]$label),
                                          "party_code", or_null(party_code1(b$rows[[pos]]$label)))
    }
    cs <- columns_(pg, pno)
    cols <- cs$labels; ncols <- length(cols)
    colspec <- lapply(cols, function(c) if (c == "Total") c("Total", "Total") else c(group_(c), c))
    # 2025 layout: a current-VI block (Con Lab Lib Dem Reform UK) precedes the 2024-vote block
    party <- which(vapply(colspec, `[`, "", 1) == "Vote in 2024 GE")
    labs <- vapply(colspec[party], `[`, "", 2)
    if (anyDuplicated(labs)) {
      seen_l <- character(0)
      for (i in party) {
        if (colspec[[i]][2] %in% seen_l) break
        seen_l <- c(seen_l, colspec[[i]][2]); colspec[[i]][1] <- "Voting intention"
      }
    }
    samp <- Filter(function(r) !is.null(r$label) && grepl(SAMPLE, r$label, perl = TRUE) && length(r$nums) >= 1, rows)
    nu <- nw <- rep(NA_real_, ncols)
    for (r in samp) if (startsWith(tolower(r$label), "unw")) nu <- r$nums else nw <- r$nums
    if (length(nu) != ncols || length(nw) != ncols) stop(sprintf("p%d: sample rows don't match %d columns", pno, ncols))
    done <- state$total_done
    for (b in blocks) for (r in b$rows) {
      v <- r$nums
      if (length(v) == ncols + 1) v <- v[-1]          # drop previous-wave Total
      else if (length(v) != ncols) stop(sprintf("p%d %s %s: %d values, %d cols", pno, b$ref, r$label, length(v), ncols))
      key <- paste(b$ref, r$label, sep = "\r")
      for (j in seq_len(ncols)) {
        if (is.na(v[j]) || (j == 1 && key %in% done)) next   # Total columns repeat on later pages
        rec <- list(poll_id = poll_id, question_ref = b$ref, table_base = "as_published",
                    break_var = colspec[[j]][1], break_label = colspec[[j]][2], break_std = break_std(colspec[[j]][1], colspec[[j]][2]),
                    option_label = r$label)
        rec <- pyset(rec, "party_code", or_null(party_code1(r$label)))
        rec$pct <- v[j]; rec <- pyset(rec, "n_weighted", NULL)
        rec <- pyset(rec, "n_unweighted_col", or_null(nu[j])); rec <- pyset(rec, "n_weighted_col", or_null(nw[j]))
        res[[length(res) + 1]] <- rec
      }
      done <- c(done, key)
      if (b$ref == "YG_HEADLINE") {
        code <- party_code1(r$label); key2 <- if (is.na(code)) "\001" else code
        head_[[key2]] <- (if (is.null(head_[[key2]])) 0 else head_[[key2]]) + v[1]
      }
    }
    list(results = res, options = opts, questions = qs, headline = head_, total_done = done)
  }

  parse <- function(path, meta) {
    lay <- pdf_layout(path)
    pages <- vapply(lay, function(p) paste(p$lines$text, collapse = "\n"), "")
    first <- pages[1]
    m <- re_search("(?i)Sample size:\\s*([\\d,]+)\\s+(?:adults in (\\w+)|(\\w+) adults)", first)
    n_total <- if (is.null(m)) NULL else as.integer(gsub(",", "", m[2], fixed = TRUE))
    geo <- if (is.null(m)) "GB" else if (nzchar(m[3])) m[3] else m[4]
    fw <- py_strip(re_search("Fieldwork:\\s*(.+)", first)[2])
    d <- parse_fieldwork(fw)
    poll_id <- sprintf("%s-%s", PID, iso(d$end))
    client <- re_search("(?m)^(YouGov[^\\n]*Survey Results)", first)

    state <- list(results = list(), options = list(), questions = list(), headline = list(), seen_q = character(0), total_done = character(0))
    for (pg in seq_along(pages)) {
      t <- pages[pg]
      if (!grepl("(?i)Sample\\s*size:", t, perl = TRUE) || grepl("Weighting Data", t, fixed = TRUE) || grepl("YouGov weights", t, fixed = TRUE)) next
      upd <- page_(lay[[pg]], pg, poll_id, state)
      if (is.null(upd)) next
      state$results <- c(state$results, upd$results); state$options <- c(state$options, upd$options)
      state$questions <- c(state$questions, upd$questions)
      state$seen_q <- c(state$seen_q, vapply(upd$questions, `[[`, "", "question_ref"))
      state$total_done <- upd$total_done
      if (length(upd$headline) && !length(state$headline)) state$headline <- upd$headline
    }
    method_page <- pages[grepl("YouGov weights", pages, fixed = TRUE)][1]
    wt <- if (is.na(method_page)) NULL else re_search("(?s)(YouGov weights GB political surveys.*?carried out online\\.)", method_page)
    bpc <- re_search("(YouGov is a member of the British Polling Council[^\\n]*)", paste(pages, collapse = "\n"))
    hq <- Filter(function(q) q$question_ref == "YG_HEADLINE", state$questions)
    hl_note <- if (length(hq)) hq[[1]]$base_text else NULL
    poll <- new_poll(
      PID, poll_id = poll_id, client = if (!is.null(client) && grepl("Times", client[2], fixed = TRUE)) "Sky / The Times" else NULL,
      commissioner_type = "media", fieldwork_start = iso(d$start), fieldwork_end = iso(d$end),
      published_date = meta$published_at, geography_sampled = geo, geography_vi_base = geo,
      panel_provider = "YouGov panel", sample_size_total = n_total,
      weighting_text = if (is.null(wt)) NULL else paste(strsplit(py_strip(wt[2]), "\\s+", perl = TRUE)[[1]], collapse = " "),
      headline_table_ref = "YG_HEADLINE", headline_definition_text = hl_note,
      headline_method = if (!is.null(hl_note) && grepl("MRP", hl_note, fixed = TRUE)) "mrp_modelled" else "direct",
      bpc_statement = if (is.null(bpc)) NULL else py_strip(bpc[2]),
      source_page_url = meta$page_url, tables_url = meta$url, raw_file = meta$path,
      raw_sha256 = meta$sha256, scraper = SCRAPER, fieldwork_text = fw,
      notes = "Headline shares are YouGov's MRP projection from the constituency question, not a direct tabulation.")
    if (!length(state$headline)) poll$extraction_status <- "auto_no_headline"
    list(poll = poll, questions = state$questions, options = state$options, results = state$results,
         headline = lapply(names(state$headline), function(k) list(poll_id = poll_id, party_code = if (k == "\001") NULL else k,
                                                                   pct_from_tables = state$headline[[k]])))
  }

  # ---------------------------------------------------------------- tracker spreadsheet backfill

  TRACKER <- "https://api-test.yougov.com/public-data/v5/uk/trackers/voting-intention/download/"
  TRACKER_PAGE <- "https://yougov.com/en-gb/trackers/voting-intention"

  fetch_tracker <- function() {
    today <- format(Sys.Date(), "%Y-%m-%d")
    archive(PID, sprintf("%s#asof=%s", TRACKER, today), TRACKER_PAGE, today,
            filename = sprintf("tracker_voting-intention_%s.xlsx", today), fetch_url = TRACKER)
  }

  # Headline-only polls from YouGov's tracker download for weeks with no results PDF. Columns are
  # dated by fieldwork end; values are rounded headline shares (the MRP headline: they match the
  # PDFs), with 'Other' including Restore Britain and Your Party. `have` = fieldwork_end dates
  # already covered by a PDF. Returns list(polls, checks).
  parse_tracker <- function(path, meta, have) {
    wb <- xl_open(path); on.exit(xl_close(wb))
    sheets <- setNames(lapply(wb$sheets, function(n) xl_sheet(wb, n)), wb$sheets)
    A <- sheets[["All adults"]]
    lab <- function(S, i) { v <- cell_value(S, i, 1); if (is.null(v) || identical(v, "")) NULL else v }
    question <- cell_value(A, 1, 1)
    dcols <- which(A$type[1, ] != "")[-1]
    dates <- substr(A$str[1, dcols], 1, 10)
    polls <- list(); checks <- list()
    for (q in seq_along(dates)) {
      j <- dcols[q]; dte <- dates[q]
      rows <- list()
      for (i in seq_len(nrow(A$type))[-1]) { k <- lab(A, i); if (!is.null(k)) rows[[as.character(k)]] <- cell_value(A, i, j) }
      head_ <- list()
      for (k in names(rows)) {
        v <- rows[[k]]
        if (is.numeric(v) && !(k %in% c("Unweighted base", "Base"))) {
          code <- party_code1(k); head_[[if (is.na(code)) "\001" else code]] <- pyround(v * 100, 2)
        }
      }
      if (dte %in% have) { checks[[dte]] <- head_; next }
      poll_id <- sprintf("%s-%s", PID, dte)
      results <- list()
      for (sh in names(sheets)) {
        S <- sheets[[sh]]
        gv <- if (sh == "All adults") "Total" else if (sh %in% c("Conservative", "Labour", "Liberal Democrat", "Reform UK")) "Vote in 2024 GE"
          else if (grepl("Remain", sh, fixed = TRUE) || grepl("Leave", sh, fixed = TRUE)) "EU Ref 2016"
          else if (sh %in% c("Male", "Female")) "Gender" else if (grepl("^\\d", sh, perl = TRUE)) "Age"
          else if (sh %in% c("ABC1", "C2DE")) "Social grade" else "Region"
        ub <- which(vapply(seq_len(nrow(S$type)), function(i) identical(lab(S, i), "Unweighted base"), TRUE))[1]
        nb <- if (is.na(ub)) NULL else cell_value(S, ub, j)
        for (i in seq_len(nrow(S$type))[-1]) {
          k <- lab(S, i); v <- cell_value(S, i, j)
          if (is.null(k) || k %in% c("Unweighted base", "Base") || is.null(v)) next
          rec <- list(poll_id = poll_id, question_ref = "YG_TRACKER", table_base = "tracker_headline",
                      break_var = gv, break_label = sh, break_std = break_std(gv, sh), option_label = k)
          rec <- pyset(rec, "party_code", or_null(party_code1(k)))
          rec$pct <- pyround(v * 100, 2); rec <- pyset(rec, "n_weighted", NULL)
          rec <- pyset(rec, "n_unweighted_col", nb); rec <- pyset(rec, "n_weighted_col", NULL)
          results[[length(results) + 1]] <- rec
        }
      }
      poll <- new_poll(
        PID, poll_id = poll_id, client = "Sky / The Times", commissioner_type = "media",
        fieldwork_start = NULL, fieldwork_end = dte, published_date = NULL, panel_provider = "YouGov panel",
        sample_size_vi_unweighted = rows[["Unweighted base"]], headline_table_ref = "YG_TRACKER",
        headline_definition_text = "YouGov voting intention tracker download (headline figures, rounded)",
        headline_method = "mrp_modelled_assumed", source_page_url = TRACKER_PAGE, tables_url = TRACKER,
        raw_file = meta$path, raw_sha256 = meta$sha256, scraper = paste0(SCRAPER, "+tracker"),
        extraction_status = "headline_only",
        notes = paste0("From YouGov's tracker spreadsheet: headline only, rounded, no fieldwork start or ",
                       "question detail; Other includes Restore Britain and Your Party. Column date taken ",
                       "as fieldwork end. Headline method before 10 Mar 2026 not confirmed."))
      polls[[length(polls) + 1]] <- list(
        poll = poll, questions = list(pyset(list(poll_id = poll_id, question_ref = "YG_TRACKER", stage = "vi_headline_derived",
                                                 wording = question), "base_text", NULL) |> c(list(order_in_questionnaire = 1L))),
        options = list(), results = results,
        headline = lapply(names(head_), function(k) list(poll_id = poll_id, party_code = if (k == "\001") NULL else k, pct_from_tables = head_[[k]])))
    }
    list(polls = polls, checks = checks)
  }
  environment()
})
