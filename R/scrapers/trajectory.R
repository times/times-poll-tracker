# Trajectory Partnership monthly voting intention (Optimism Index).
#
# Discovery: WordPress posts API (search 'optimism index'); each monthly post links
# /mp-files/voting-intention-<month>-<year>.pdf/.
#
# The PDF (2 pages, exported from Excel) has one question in two crossbreak tables. Text
# extraction drops empty cells, so a row is only used where its value count equals the column
# count (party rows always are; 'Would not vote'/'Don't know' rows have blanks under the VI-base
# columns and are kept for the Total column only). Each option is a counts line followed by a
# percentages line. Column order is fixed (validated by count and by Male+Female ~= Total).
# Headline = 'All likely to vote (6/10+)', the figure Trajectory and Wikipedia report.

trajectory <- local({
  PID <- "trajectory"
  SCRAPER <- "trajectory@0.1"
  POSTS <- paste0("https://trajectorypartnership.com/wp-json/wp/v2/posts?search=optimism%%20index&per_page=100",
                  "&page=%d&after=%sT00:00:00&_fields=date,slug,link,content")

  cols <- function(...) { x <- matrix(c(...), ncol = 2, byrow = TRUE); list(g = x[, 1], l = x[, 2]) }
  COLS1 <- cols("Base", "All giving voting intention", "Base", "All likely to vote (6/10+)", "Total", "Total",
                "Likelihood to vote", "Registered to vote", "Likelihood to vote", "Certain to vote (10/10)",
                "Likelihood to vote", "8 to 10", "Likelihood to vote", "6-10", "Gender", "Male",
                "Gender", "Female", "Age", "18-24", "Age", "25-34", "Age", "35-44", "Age", "45-54",
                "Age", "55-64", "Age", "65+", "Social grade", "AB", "Social grade", "C1",
                "Social grade", "C2", "Social grade", "DE", "Ethnicity", "White", "Ethnicity", "Ethnic minority")
  keep <- COLS1$g != "Base"
  COLS1_EARLY <- list(g = COLS1$g[keep], l = COLS1$l[keep])   # Feb-Apr 2026: no VI-base columns
  COLS2 <- cols("Total", "Total", "Region", "London", "Region", "South (ex. London)", "Region", "Midlands",
                "Region", "North", "Region", "Scotland", "Region", "Wales", "Employment", "FT/PT",
                "Employment", "Retired", "Employment", "Not working", "Vote in 2024", "Conservative",
                "Vote in 2024", "Labour", "Vote in 2024", "Liberal Democrat", "Vote in 2024", "Reform",
                "Vote in 2024", "Green", "Vote in 2024", "SNP", "Vote in 2024", "Plaid Cymru",
                "Vote in 2024", "Other", "Vote in 2024", "Didn't vote / DK / Won't say")
  NUM <- "^([A-Za-z(][^\\d%]*?)\\s+((?:\\d+\\s*)+)$"
  PCT <- "^(?:\\d+%\\s*)+$"
  col_index <- function(cl, g, l) which(cl$g == g & cl$l == l)[1]

  discover <- function(since) {
    page <- 1; out <- list(); seen <- character(0)
    repeat {
      r <- http_get(sprintf(POSTS, page, since))
      items <- tryCatch(resp_body_json(r), error = function(e) NULL)
      if (!is.list(items) || !length(items) || !is.null(names(items))) return(out)
      for (it in items) {
        for (u in regex_all('href="([^"]*voting-intention[^"]*\\.pdf/?)"', it$content$rendered)) {
          if (!(u %in% seen)) {
            seen <- c(seen, u)
            out[[length(out) + 1]] <- list(url = u, page_url = it$link, published_at = substr(it$date, 1, 10))
          }
        }
      }
      tp <- suppressWarnings(as.integer(resp_header(r, "X-WP-TotalPages"))); if (is.na(tp)) tp <- 1
      if (page >= tp) return(out)
      page <- page + 1
    }
  }

  nums_of <- function(s) as.numeric(strsplit(py_strip(s), "\\s+", perl = TRUE)[[1]])

  table_ <- function(text, layouts, page_no) {
    lines <- py_strip(strsplit(text, "\n", fixed = TRUE)[[1]])
    lines <- lines[nzchar(lines)]
    q <- lines[startsWith(lines, "Voting Intention")][1]
    out <- list(); n_unw <- NULL; n_w <- NULL
    for (i in seq_along(lines)) {
      m <- re_search(NUM, lines[i])
      if (is.null(m)) next
      label <- py_strip(m[2]); nums <- nums_of(m[3])
      pct <- NULL
      if (i < length(lines) && grepl(PCT, lines[i + 1], perl = TRUE))
        pct <- as.numeric(sub("%$", "", strsplit(lines[i + 1], "\\s+", perl = TRUE)[[1]]))
      if (startsWith(label, "Total (unweighted)")) n_unw <- nums
      else if (startsWith(label, "Total (weighted)")) n_w <- nums
      else if (!is.null(pct)) out[[length(out) + 1]] <- list(label = label, nums = nums, pct = pct)
    }
    cl <- NULL
    for (L in layouts) if (length(L$g) == length(n_unw)) cl <- L
    if (length(layouts) > 1 && is.null(cl))
      stop(sprintf("p%d: %d sample values, no known layout", page_no, length(n_unw)))
    if (is.null(cl)) cl <- layouts[[1]]
    if (!length(n_unw) || length(n_unw) != length(cl$g))
      stop(sprintf("p%d: %d sample values, expected %d", page_no, length(n_unw), length(cl$g)))
    list(q = q, rows = out, nu = n_unw, nw = if (length(n_w)) n_w else n_unw, cols = cl)
  }

  parse <- function(path, meta) {
    pages <- pdf_pages(path)
    if (!length(pages) || !grepl("Voting Intention", pages[1], fixed = TRUE)) return(NULL)
    fw <- py_strip(re_search("Fieldwork:\\s*(.+)", pages[1])[2])
    d <- parse_fieldwork(fw, default_year = as.integer(substr(meta$published_at, 1, 4)))
    samp <- re_search("([\\d,]+) GB Adults[^\\n]*", pages[1])
    method <- re_search("([\\d,]+ GB Adults.*?)(?:\\n|$)", pages[1])
    poll_id <- sprintf("%s-%s", PID, iso(d$end))

    unweighted <- grepl("Unweighted\\.", pages[1], perl = TRUE)
    t1 <- table_(pages[1], list(COLS1, COLS1_EARLY), 1)
    cols1 <- t1$cols; nu1 <- t1$nu
    gi <- col_index(cols1, "Total", "Total"); mi <- col_index(cols1, "Gender", "Male")
    if (abs(nu1[mi] + nu1[mi + 1] - nu1[gi]) > 15)
      stop(sprintf("column check failed: Male+Female %s vs Total %s", pyfloat(nu1[mi] + nu1[mi + 1]), pyfloat(nu1[gi])))
    tables <- list(t1)
    if (length(pages) > 1 && grepl("Voting Intention", pages[2], fixed = TRUE)) {
      t2 <- tryCatch(table_(pages[2], list(COLS2), 2), error = function(e) NULL)
      if (!is.null(t2)) tables[[2]] <- t2
    }

    wording <- py_strip(sub("^Voting Intention\\s*-\\s*", "", if (is.na(t1$q)) "" else t1$q, perl = TRUE))
    questions <- list(list(poll_id = poll_id, question_ref = "TABLE1", stage = "vi_first", wording = wording,
                           base_text = "All GB adults; columns give the VI bases (all giving VI; likely to vote 6/10+)",
                           order_in_questionnaire = 1L))
    options <- list(); results <- list(); seen_opt <- character(0); partial <- character(0)
    for (t in tables) {
      cl <- t$cols
      for (r in t$rows) {
        code <- or_null(party_code1(r$label))
        if (!(r$label %in% seen_opt)) {
          seen_opt <- c(seen_opt, r$label)
          options[[length(options) + 1]] <- pyset(list(poll_id = poll_id, question_ref = "TABLE1",
            position = length(seen_opt), label = r$label), "party_code", code)
        }
        if (length(r$pct) != length(cl$g)) { partial <- c(partial, r$label); next }
        cnts <- if (length(r$nums) == length(cl$g)) r$nums else rep(NA_real_, length(cl$g))
        n <- min(length(cl$g), length(t$nu), length(t$nw))
        for (j in seq_len(n)) {
          gv <- cl$g[j]; gl <- cl$l[j]
          base <- if (gl == "All likely to vote (6/10+)") "vi_headline_derived" else "as_published"
          rec <- list(poll_id = poll_id, question_ref = "TABLE1", table_base = base,
                      break_var = gv, break_label = gl, break_std = break_std(gv, gl),
                      option_label = r$label)
          rec <- pyset(rec, "party_code", code)
          rec$pct <- r$pct[j]
          rec <- pyset(rec, "n_weighted", or_null(cnts[j]))
          rec$n_unweighted_col <- t$nu[j]; rec$n_weighted_col <- t$nw[j]
          results[[length(results) + 1]] <- rec
        }
      }
    }
    # headline: party shares of the party counts in the likely-to-vote column
    has_base <- !is.na(col_index(cols1, "Base", "All likely to vote (6/10+)"))
    hcol <- if (has_base) c("Base", "All likely to vote (6/10+)") else c("Likelihood to vote", "6-10")
    acol <- if (!is.na(col_index(cols1, "Base", "All giving voting intention"))) c("Base", "All giving voting intention") else c("Total", "Total")
    shares <- function(col) {
      j <- col_index(cols1, col[1], col[2])
      codes <- character(0); vals <- numeric(0)
      for (r in t1$rows) {
        code <- party_code1(r$label)
        if (length(r$nums) == length(cols1$g) && !is.na(code) && !(code %in% c("DK", "WNV", "REFUSED"))) {
          codes <- c(codes, code); vals <- c(vals, r$nums[j])
        }
      }
      tot <- 0; for (v in vals) tot <- tot + v
      out <- list()
      for (k in seq_along(codes)) {
        prev <- if (is.null(out[[codes[k]]])) 0 else out[[codes[k]]]
        out[[codes[k]]] <- pyround(prev + vals[k] / tot * 100, 4)
      }
      list(out = out, tot = tot)
    }
    h <- shares(hcol); head_ <- h$out
    head_all <- shares(acol)$out
    hi <- col_index(cols1, hcol[1], hcol[2])
    ha <- unlist(head_all); ha <- ha[order(-ha, method = "radix")]
    partial <- sort(unique(partial), method = "radix")

    poll <- new_poll(
      PID, poll_id = poll_id, fieldwork_start = iso(d$start), fieldwork_end = iso(d$end), fieldwork_text = fw,
      published_date = meta$published_at, panel_provider = "Potentia",
      sample_size_total = if (!is.null(samp)) as.integer(gsub(",", "", samp[2], fixed = TRUE)) else NULL,
      sample_size_vi_unweighted = as.integer(nu1[hi]), sample_size_vi_weighted = h$tot,
      weighting_text = if (!is.null(method)) py_strip(method[2]) else NULL,
      turnout_text = sprintf("Headline column: %s", hcol[2]),
      headline_table_ref = "TABLE1", headline_definition_text = sprintf("%s, party shares (DK/WNV/refused excluded)", hcol[2]),
      headline_method = "ltv_threshold_exclude_dk", methodology_text = substr(paste(pages, collapse = "\n"), 1, 4000),
      bpc_statement = NULL, source_page_url = meta$page_url, tables_url = meta$url,
      raw_file = meta$path, raw_sha256 = meta$sha256, scraper = SCRAPER,
      weighted = !unweighted,
      notes = paste0(if (unweighted) "UNWEIGHTED DATA (tables say 'Data are collected using quotas. Unweighted.'). " else "",
                     sprintf("Headline computed from counts in the '%s' column. ", hcol[2]),
                     sprintf("Alternative headline (%s): ", acol[2]),
                     paste(sprintf("%s %.1f", names(ha), ha), collapse = ", "),
                     if (length(partial)) sprintf(". Rows with blank cells kept out of crossbreaks: %s.", py_repr_list(partial)) else "."))
    list(poll = poll, questions = questions, options = options, results = results,
         headline = lapply(names(head_), function(k) list(poll_id = poll_id, party_code = k, pct_from_tables = head_[[k]])))
  }
  environment()
})
