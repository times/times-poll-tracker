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
  POSTS <- str_c("https://trajectorypartnership.com/wp-json/wp/v2/posts?search=optimism%%20index&per_page=100",
                 "&page=%d&after=%sT00:00:00&_fields=date,slug,link,content")

  # column layouts (group g, label l) of the two tables
  COLS1 <- tribble(
    ~g,                  ~l,
    "Base",              "All giving voting intention",
    "Base",              "All likely to vote (6/10+)",
    "Total",             "Total",
    "Likelihood to vote", "Registered to vote",
    "Likelihood to vote", "Certain to vote (10/10)",
    "Likelihood to vote", "8 to 10",
    "Likelihood to vote", "6-10",
    "Gender",            "Male",
    "Gender",            "Female",
    "Age",               "18-24",
    "Age",               "25-34",
    "Age",               "35-44",
    "Age",               "45-54",
    "Age",               "55-64",
    "Age",               "65+",
    "Social grade",      "AB",
    "Social grade",      "C1",
    "Social grade",      "C2",
    "Social grade",      "DE",
    "Ethnicity",         "White",
    "Ethnicity",         "Ethnic minority")
  COLS1_EARLY <- filter(COLS1, g != "Base")      # Feb-Apr 2026: no VI-base columns
  COLS2 <- tribble(
    ~g,             ~l,
    "Total",        "Total",
    "Region",       "London",
    "Region",       "South (ex. London)",
    "Region",       "Midlands",
    "Region",       "North",
    "Region",       "Scotland",
    "Region",       "Wales",
    "Employment",   "FT/PT",
    "Employment",   "Retired",
    "Employment",   "Not working",
    "Vote in 2024", "Conservative",
    "Vote in 2024", "Labour",
    "Vote in 2024", "Liberal Democrat",
    "Vote in 2024", "Reform",
    "Vote in 2024", "Green",
    "Vote in 2024", "SNP",
    "Vote in 2024", "Plaid Cymru",
    "Vote in 2024", "Other",
    "Vote in 2024", "Didn't vote / DK / Won't say")
  NUM <- "^([A-Za-z(][^\\d%]*?)\\s+((?:\\d+\\s*)+)$"     # a label, then counts
  PCT <- "^(?:\\d+%\\s*)+$"                              # a line of percentages
  col_index <- function(cols, g, l) which(cols$g == g & cols$l == l)[1]

  discover <- function(since) {
    wp_items(~ sprintf(POSTS, .x, since)) %>%
      map(function(it) {
        regex_all('href="([^"]*voting-intention[^"]*\\.pdf/?)"', it$content$rendered) %>%
          map(~ list(url = .x, page_url = it$link, published_at = str_sub(it$date, 1, 10)))
      }) %>%
      concat() %>%
      { .[!duplicated(map_chr(., "url"))] }
  }

  nums_of <- function(s) as.numeric(str_split_1(trim(s), "\\s+"))

  # one page's table: rows of (label, counts, percentages; the percentages are the next line), the
  # sample-size rows, and which column layout fits their length
  table_ <- function(text, layouts, page_no) {
    lines <- str_split_1(text, "\n") %>% trim() %>% discard(~ .x == "")
    rows <- tibble(line = lines, next_line = lead(lines)) %>%
      mutate(m = map(line, ~ re_search(NUM, .x))) %>%
      filter(!map_lgl(m, is.null)) %>%
      mutate(label = trim(map_chr(m, 2)),
             nums = map(m, ~ nums_of(.x[3])),
             pct = map(next_line, ~ if (!is.na(.x) && str_detect(.x, PCT)) as.numeric(str_remove(str_split_1(.x, "\\s+"), "%$"))))
    n_unw <- rows %>% filter(str_starts(label, fixed("Total (unweighted)"))) %>% pull(nums) %>% last()
    n_w <- rows %>% filter(str_starts(label, fixed("Total (weighted)"))) %>% pull(nums) %>% last()
    options <- rows %>%
      filter(!str_starts(label, fixed("Total (unweighted)")), !str_starts(label, fixed("Total (weighted)")),
             !map_lgl(pct, is.null)) %>%
      select(label, nums, pct) %>%
      pmap(list)
    cols <- layouts %>% keep(~ length(.x$g) == length(n_unw)) %>% last()
    if (length(layouts) > 1 && is.null(cols))
      stop(sprintf("p%d: %d sample values, no known layout", page_no, length(n_unw)))
    cols <- cols %||% layouts[[1]]
    if (!length(n_unw) || length(n_unw) != length(cols$g))
      stop(sprintf("p%d: %d sample values, expected %d", page_no, length(n_unw), length(cols$g)))
    list(q = lines[str_starts(lines, "Voting Intention")][1], rows = options, nu = n_unw,
         nw = if (length(n_w)) n_w else n_unw, cols = cols)
  }

  # crosstab records of one table; rows with blank cells (fewer percentages than columns) are left out
  table_results <- function(t, poll_id) {
    t$rows %>%
      keep(~ length(.x$pct) == length(t$cols$g)) %>%
      map(function(r) {
        cnts <- if (length(r$nums) == length(t$cols$g)) r$nums else rep(NA_real_, length(t$cols$g))
        map(seq_len(min(length(t$cols$g), length(t$nu), length(t$nw))), function(j) {
          gv <- t$cols$g[j]; gl <- t$cols$l[j]
          list(poll_id = poll_id, question_ref = "TABLE1",
               table_base = if (gl == "All likely to vote (6/10+)") "vi_headline_derived" else "as_published",
               break_var = gv, break_label = gl, break_std = break_std(gv, gl), option_label = r$label,
               party_code = or_null(party_code1(r$label)), pct = r$pct[j], n_weighted = or_null(cnts[j]),
               n_unweighted_col = t$nu[j], n_weighted_col = t$nw[j])
        })
      }) %>%
      concat()
  }

  # party shares of the party counts in one column of table 1 (DK/WNV/refused left out)
  column_shares <- function(t1, col) {
    j <- col_index(t1$cols, col[1], col[2])
    party <- t1$rows %>%
      keep(~ length(.x$nums) == length(t1$cols$g) && !party_code1(.x$label) %in% c(NA, "DK", "WNV", "REFUSED"))
    codes <- map_chr(party, ~ party_code1(.x$label))
    counts <- map_dbl(party, ~ .x$nums[j])
    total <- sum(counts)
    shares <- reduce2(codes, counts, function(acc, code, n) {
      acc[[code]] <- round_to((acc[[code]] %||% 0) + n / total * 100, 4)
      acc
    }, .init = list())
    list(shares = shares, total = total)
  }

  parse <- function(path, meta) {
    pages <- pdf_pages(path)
    if (!length(pages) || !str_detect(pages[1], fixed("Voting Intention"))) return(NULL)
    fw <- trim(re_search("Fieldwork:\\s*(.+)", pages[1])[2])
    d <- parse_fieldwork(fw, default_year = as.integer(str_sub(meta$published_at, 1, 4)))
    samp <- re_search("([\\d,]+) GB Adults[^\\n]*", pages[1])
    method <- re_search("([\\d,]+ GB Adults.*?)(?:\\n|$)", pages[1])
    poll_id <- sprintf("%s-%s", PID, iso(d$end))
    unweighted <- str_detect(pages[1], "Unweighted\\.")

    t1 <- table_(pages[1], list(COLS1, COLS1_EARLY), 1)
    cols1 <- t1$cols; nu1 <- t1$nu
    gi <- col_index(cols1, "Total", "Total"); mi <- col_index(cols1, "Gender", "Male")
    if (abs(nu1[mi] + nu1[mi + 1] - nu1[gi]) > 15)
      stop(sprintf("column check failed: Male+Female %s vs Total %s", num_str(nu1[mi] + nu1[mi + 1]), num_str(nu1[gi])))
    tables <- list(t1)
    if (length(pages) > 1 && str_detect(pages[2], fixed("Voting Intention"))) {
      t2 <- tryCatch(table_(pages[2], list(COLS2), 2), error = function(e) NULL)
      if (!is.null(t2)) tables[[2]] <- t2
    }

    wording <- trim(str_remove(coalesce(t1$q, ""), "^Voting Intention\\s*-\\s*"))
    questions <- list(list(poll_id = poll_id, question_ref = "TABLE1", stage = "vi_first", wording = wording,
                           base_text = "All GB adults; columns give the VI bases (all giving VI; likely to vote 6/10+)",
                           order_in_questionnaire = 1L))
    options <- concat(map(tables, "rows")) %>%
      map_chr("label") %>%
      unique() %>%
      imap(~ list(poll_id = poll_id, question_ref = "TABLE1", position = .y, label = .x, party_code = or_null(party_code1(.x))))
    partial <- tables %>%
      map(function(t) keep(t$rows, ~ length(.x$pct) != length(t$cols$g)) %>% map_chr("label")) %>%
      list_c() %>%
      unique() %>%
      sort(method = "radix")

    # headline: party shares of the party counts in the likely-to-vote column
    has_base <- !is.na(col_index(cols1, "Base", "All likely to vote (6/10+)"))
    hcol <- if (has_base) c("Base", "All likely to vote (6/10+)") else c("Likelihood to vote", "6-10")
    acol <- if (!is.na(col_index(cols1, "Base", "All giving voting intention"))) c("Base", "All giving voting intention") else c("Total", "Total")
    h <- column_shares(t1, hcol)
    alt <- unlist(column_shares(t1, acol)$shares) %>% { .[order(-., method = "radix")] }

    poll <- new_poll(
      PID, poll_id = poll_id, fieldwork_start = iso(d$start), fieldwork_end = iso(d$end), fieldwork_text = fw,
      published_date = meta$published_at, panel_provider = "Potentia",
      sample_size_total = if (!is.null(samp)) as.integer(str_remove_all(samp[2], ",")) else NULL,
      sample_size_vi_unweighted = as.integer(nu1[col_index(cols1, hcol[1], hcol[2])]), sample_size_vi_weighted = h$total,
      weighting_text = if (!is.null(method)) trim(method[2]) else NULL,
      turnout_text = sprintf("Headline column: %s", hcol[2]),
      headline_table_ref = "TABLE1", headline_definition_text = sprintf("%s, party shares (DK/WNV/refused excluded)", hcol[2]),
      headline_method = "ltv_threshold_exclude_dk", methodology_text = str_sub(str_c(pages, collapse = "\n"), 1, 4000),
      bpc_statement = NULL, source_page_url = meta$page_url, tables_url = meta$url,
      raw_file = meta$path, raw_sha256 = meta$sha256, scraper = SCRAPER,
      weighted = !unweighted,
      notes = str_c(if (unweighted) "UNWEIGHTED DATA (tables say 'Data are collected using quotas. Unweighted.'). " else "",
                    sprintf("Headline computed from counts in the '%s' column. ", hcol[2]),
                    sprintf("Alternative headline (%s): ", acol[2]),
                    str_c(sprintf("%s %.1f", names(alt), alt), collapse = ", "),
                    if (length(partial)) sprintf(". Rows with blank cells kept out of crossbreaks: %s.", quote_list(partial)) else "."))
    list(poll = poll, questions = questions, options = options,
         results = concat(map(tables, ~ table_results(.x, poll_id))), headline = headline_records(poll_id, h$shares))
  }
  environment()
})
