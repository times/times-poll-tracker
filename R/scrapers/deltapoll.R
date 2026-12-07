# Deltapoll voting intention (relaunched May 2026).
#
# Discovery: https://deltapoll.co.uk/polls-library (paginated /page/N, not in date order); VI polls are
# /polls/voteint-YYMMDD (plus occasional variants such as vi-ar-...). Each poll page gives
# 'Date Published', 'Client', a methodology sentence and a 'Download PDF' link.
#
# The PDF publishes only the headline ('General Election Voting Intention [Excluding 'Don't know'
# and 'Would not vote']'), as whole-number percentages, with crossbreaks over several pages, each
# page a Total column plus a few break columns. Column labels are read from the words' positions
# above each column. The raw question wording and full option list are not published.
#
# The weighted sample exceeds the unweighted one (e.g. 2,773 v 2,023): Deltapoll blends earlier
# waves into each poll (method note, May 2026), so consecutive polls are not independent.

deltapoll <- local({
  PID <- "deltapoll"
  # the site gives no usable publication date (blank, or before fieldwork), so the end of the PDF's upload
  # month is used as an upper bound for the year check, then dropped (the average assumes end + 2 days)
  PUBLISHED_IS_BOUND <- TRUE
  SCRAPER <- "deltapoll@0.2"   # 0.2: later-page columns named from the page's own header, never by count
  LIB <- "https://deltapoll.co.uk/polls-library"

  # Deltapoll crossbreak labels: squashed form -> group, label
  VOCAB <- tribble(
    ~key,                         ~group,         ~label,
    "Male",                       "Gender",       "Male",
    "Female",                     "Gender",       "Female",
    "18to24",                     "Age",          "18 to 24",
    "25to34",                     "Age",          "25 to 34",
    "35to54",                     "Age",          "35 to 54",
    "55to64",                     "Age",          "55 to 64",
    "65+",                        "Age",          "65+",
    "GenerationZ",                "Generation",   "Generation Z",
    "GenZ",                       "Generation",   "Generation Z",
    "Millennials",                "Generation",   "Millennials",
    "Mille-nnials",               "Generation",   "Millennials",
    "GenerationX",                "Generation",   "Generation X",
    "GenX",                       "Generation",   "Generation X",
    "BabyBoomers",                "Generation",   "Baby Boomers",
    "London",                     "Region",       "London",
    "RestofSouth",                "Region",       "Rest of South",
    "Midlands",                   "Region",       "Midlands",
    "North",                      "Region",       "North",
    "Wales",                      "Region",       "Wales",
    "Scotland",                   "Region",       "Scotland",
    "England(LocalElectionArea)", "Region",       "England (Local Election Area)",
    "England(Other)",             "Region",       "England (Other)",
    "NotUniversity",              "Education",    "Not University",
    "University",                 "Education",    "University",
    "Remain",                     "EU Ref Vote",  "Remain",
    "Leave",                      "EU Ref Vote",  "Leave",
    "Con",                        "GE 2024 Vote", "Con",
    "Lab",                        "GE 2024 Vote", "Lab",
    "LibDem",                     "GE 2024 Vote", "Lib Dem",
    "Reform",                     "GE 2024 Vote", "Reform",
    "ABC1",                       "Social Grade", "ABC1",
    "C2DE",                       "Social Grade", "C2DE",
    "Green",                      "GE 2024 Vote", "Green",
    "Other",                      "GE 2024 Vote", "Other",
    "Conservative",               "GE 2024 Vote", "Con",
    "Labour",                     "GE 2024 Vote", "Lab",
    "ReformUK",                   "GE 2024 Vote", "Reform",
    "White",                      "Ethnicity",    "White",
    "Non-White",                  "Ethnicity",    "Non-White",
    "Under\u{a3}14k",             "Income",       "Under \u{a3}14k",
    "\u{a3}14kto\u{a3}21k",       "Income",       "\u{a3}14k to \u{a3}21k",
    "\u{a3}21kto\u{a3}34k",       "Income",       "\u{a3}21k to \u{a3}34k",
    "\u{a3}34kto\u{a3}48k",       "Income",       "\u{a3}34k to \u{a3}48k",
    "Morethan\u{a3}48k",          "Income",       "More than \u{a3}48k")
  # group headings can be printed among the labels; skipped when matching
  SKIP <- c("Generation", "EURefVote", "GE2024Vote", "Region", "SocialGrade", "VotingIntention", "Education", "Gender", "Age")
  # group headings printed above the column labels
  GROUP_HEADS <- c("Gender", "Age", "Generation", "EU Ref Vote", "GE 2024 Vote", "Region", "Social Grade",
                   "Voting Intention", "Education")
  PARTY_LABELS <- c("Con", "Lab", "Lib Dem", "Reform", "Green", "Other")
  by_len <- function(k) k[order(-str_length(k), method = "radix")]
  KEYS_VOCAB <- by_len(VOCAB$key)
  KEYS_ALL <- by_len(c(VOCAB$key, SKIP))

  ROW <- "^([A-Za-z][A-Za-z ’'()]*?)\\s*((?:\\d+%?\\s*)+)$"   # % absent in 2024 PDFs
  NUMS <- "^(?:\\d+\\s+)*\\d+$"
  SAMPLE_W <- "^(Weighted Sample|All GB Adults|All Adults in Great Britain[^\\d]*?|Vote(?: \\(Weighted N\\))?)\\s*(\\d[\\d ]*)$"
  SAMPLE_U <- "^(Unweighted[^\\d]*?Sample)\\s*(\\d[\\d ]*)$"
  CNT_ROW <- "^[^\\d%]*?\\s*(\\d+(?:\\s+\\d+){2,})$"
  is_sample <- function(l) str_detect(l, SAMPLE_W) | str_detect(l, SAMPLE_U)
  ints <- function(s) as.numeric(str_split_1(trim(s), "\\s+"))

  # the date in a poll's slug (voteint-YYMMDD), or NA
  slug_date <- function(link) {
    m <- str_match(basename_url(str_remove(link, "/+$")), "(\\d{6})")[, 2]
    if (is.na(m)) NA_character_ else sprintf("20%s-%s-%s", str_sub(m, 1, 2), str_sub(m, 3, 4), str_sub(m, 5, 6))
  }

  # one poll page: its PDF and what the page says about it, or NULL if it isn't a VI poll
  poll_page <- function(link, since) {
    ph <- tryCatch(resp_body_string(http_get(link)), error = function(e) {
      cat(sprintf("  deltapoll: could not open %s: %s\n", link, conditionMessage(e)))
      NULL
    })
    if (is.null(ph)) return(NULL)
    txt <- ph %>%
      str_replace_all("<[^>]+>", " ") %>%
      str_replace_all("\\s+", " ") %>%
      html_unescape()
    tags <- re_search("Tags\\s+(.+?)\\s+Client", txt)[2]
    if (!(str_detect(basename_url(str_remove(link, "/+$")), "(?i)^(voteint|vi-)") ||
          str_detect(tags %||% "", "(?i)voting intention|politics|labour|burnham|election"))) return(NULL)
    pdf <- regex_all('href="([^"]+\\.pdf)"', ph)
    if (!length(pdf)) { cat(sprintf("  deltapoll: no PDF on %s\n", link)); return(NULL) }
    pub <- re_search("Date Published\\s+(\\d{2})/(\\d{2})/(\\d{4})", txt)
    pub <- if (is.null(pub)) NULL else sprintf("%s-%s-%s", pub[4], pub[3], pub[2])
    page_date <- NULL
    up <- re_search("/uploads/(\\d{4})/(\\d{2})/", pdf[1])
    if (!is.null(up)) {   # 'Date Published' on the page can precede fieldwork; the upload month can't
      page_date <- pub
      pub <- iso(as.Date(sprintf("%s-%s-01", up[2], up[3])) + months(1) - 1)
    }
    if (!is.null(pub) && pub < since) return(NULL)
    list(url = pdf[1], page_url = link, published_at = pub, page_date = page_date, tags = tags,
         client = trim(re_search("Client\\s+(.+?)\\s+Methodology", txt)[2]) %>% { if (length(.)) . },
         method = trim(re_search("Methodology\\s+(.+?)\\s+Download PDF", txt)[2]) %>% { if (length(.)) . })
  }

  # the library isn't in date order, so walk every page until one is wholly older than since
  discover <- function(since) {
    page <- 1; seen <- character(0); out <- list()
    repeat {
      url <- if (page == 1) LIB else sprintf("%s/page/%d", LIB, page)
      h <- tryCatch(resp_body_string(http_get(url)), error = function(e) NULL)
      if (is.null(h)) return(out)
      links <- unique(regex_all('href="(https://deltapoll\\.co\\.uk/polls/[^"]+)"', h))
      if (!length(links)) return(out)
      dates <- discard(map_chr(links, slug_date), is.na)
      if (length(dates) && max(dates) < since) return(out)
      new <- links %>%
        discard(~ !is.na(slug_date(.x)) && slug_date(.x) < since) %>%
        discard(~ .x %in% seen)
      seen <- c(seen, new)
      out <- c(out, compact(map(new, poll_page, since = since)))
      page <- page + 1
    }
  }

  # Column labels of a crossbreak table, from the words above each column of the first sample row.
  # Returns tibble(group, label) for the break columns (Total excluded), no rows if any column can't
  # be read. With assign_heads, party-name columns take their group ('GE 2024 Vote' or 'Voting
  # Intention') from the group headings, in the order those are printed.
  header_cols <- function(pg, strict, assign_heads) {
    none <- tibble(group = character(0), label = character(0))
    L <- pg$lines; W <- pg$words
    fw <- which(str_detect(L$text, fixed("Fieldwork:")))[1]
    if (is.na(fw)) return(none)
    after <- seq_len(nrow(L)) > fw
    sl <- which(after & (is_sample(L$text) | str_starts(L$text, "General Election")))[1]
    if (is.na(sl) || !is_sample(L$text[sl])) return(none)
    nw <- filter(W, line == L$id[sl], num)
    if (nrow(nw) < 2) return(none)
    cx <- nw$x + nw$width / 2                            # column centres, from the sample row
    hw <- W %>%
      filter(line %in% L$id[after & seq_len(nrow(L)) < sl],
             x + width >= cx[1] - (cx[2] - cx[1]) / 2) %>%  # drop the row-label area on the left
      # spreadsheet column letters (a run of 3+ words like L, M, ... AA, AB on one line)
      mutate(letter = str_detect(text, "^[A-Z]{1,2}$") & text != "UK") %>%
      mutate(run = consecutive_id(letter), .by = line) %>%
      filter(!(letter & n() >= 3), .by = c(line, run))
    if (!"Total" %in% hw$text) return(none)
    ty <- hw$y[hw$text == "Total"][1]
    # group headings: the top header line, when it sits above 'Total' (labels can start above it too);
    # phrases of closely spaced words
    is_head <- hw$line == min(hw$line) & hw$y < ty - 2
    heads <- hw[is_head, ] %>%
      arrange(line, x) %>%
      mutate(phrase = cumsum(x - lag(as.numeric(x + width), default = -Inf) > 8), .by = line) %>%
      summarise(text = str_c(text, collapse = " "), .by = c(line, phrase)) %>%
      pull(text) %>%
      keep(~ .x %in% GROUP_HEADS)
    lab_w <- hw[!is_head & hw$text != "Total", ]
    if (!nrow(lab_w)) return(none)
    lab_w <- mutate(lab_w, col = map_int(x + width / 2, ~ which.min(abs(cx[-1] - .x))))
    cols <- map(seq_len(length(cx) - 1), function(j) {
      k <- lab_w %>% filter(col == j) %>% arrange(y, x)
      if (!nrow(k)) return(NULL)
      m <- greedy_keys(str_remove_all(str_c(k$text, collapse = ""), "\\s+"), if (strict) KEYS_ALL else KEYS_VOCAB, strict)
      m <- m[m %in% VOCAB$key]
      if (length(m) != 1) NULL else filter(VOCAB, key == m) %>% select(group, label)
    })
    if (some(cols, is.null)) return(none)
    cols <- bind_rows(cols)
    party_groups <- heads[heads %in% c("GE 2024 Vote", "Voting Intention")]
    if (assign_heads && length(party_groups)) {
      cols <- cols %>%
        mutate(is_party = label %in% PARTY_LABELS,
               run = cumsum(is_party & !lag(is_party, default = FALSE)),
               group = if_else(is_party, party_groups[pmax(pmin(run, length(party_groups)), 1)], group)) %>%
        select(group, label)
    }
    cols
  }

  # VI blocks on a page: list(q, rows, excl) in order. A block starts after an '[Excluding ...]' line
  # (or a 'Voting Intention' / '... vote for?' line); its question text is the text since the previous
  # block, leaving out the column header and sample rows. The lines are walked in order because a
  # block's rows run on until the first line that isn't an option row.
  blocks_ <- function(lines, skip = integer(0)) {
    blocks <- list(); i <- 1; prev_end <- 1
    starts <- function(k) {
      l <- lines[k]; nxt <- if (k < length(lines)) lines[k + 1] else ""
      str_detect(nxt, ROW) && (str_starts(l, fixed("[Excluding")) || str_detect(l, fixed("Voting Intention")) ||
                                 str_ends(trim(l), fixed("vote for?")))
    }
    while (i <= length(lines)) {
      if (!starts(i)) { i <- i + 1; next }
      ql <- lines[setdiff(seq_len(i - 1)[seq_len(i - 1) >= prev_end], skip)]
      # a sample row's label can name the population ('All Adults ... Who Intend to Vote if ...'): keep that text
      pop <- str_detect(ql, SAMPLE_W) & str_starts(ql, "All ")
      ql[pop] <- trim(str_remove(ql[pop], "[\\d ]+$"))
      ql <- ql[pop | !(is_sample(ql) | str_detect(ql, NUMS) | str_detect(ql, "^[% ]+$") |
                       str_detect(ql, "^(Deltapoll Survey|Sample|New Sample|Fieldwork|New Fieldwork|Prepared)"))]
      rows <- list(); j <- i + 1
      while (j <= length(lines) && str_detect(lines[j], ROW) && !is_sample(lines[j])) {
        m <- re_search(ROW, lines[j])
        rows[[length(rows) + 1]] <- list(label = trim(m[2]), vals = as.numeric(regex_all("(\\d+)", m[3])),
                                         pct = str_detect(m[3], fixed("%")))
        j <- j + 1
      }
      blocks[[length(blocks) + 1]] <- list(q = trim(str_c(ql, collapse = " ")), rows = rows,
                                           excl = if (str_starts(lines[i], fixed("["))) lines[i] else NULL)
      prev_end <- j; i <- j
    }
    blocks
  }

  # lines between 'Fieldwork:' and the first sample row
  header_lines <- function(lines) {
    fw <- which(str_detect(lines, fixed("Fieldwork:")))[1]
    if (is.na(fw)) return(integer(0))
    sl <- which(seq_along(lines) > fw & (is_sample(lines) | str_starts(lines, "General Election")))[1]
    if (is.na(sl)) integer(0) else seq_len(sl - 1)[seq_len(sl - 1) > fw]
  }

  res <- function(poll_id, group, label, lab, v, a, w, ref = "GEVI", stage = "vi_headline_derived") {
    list(poll_id = poll_id, question_ref = ref, table_base = stage, break_var = group, break_label = label,
         break_std = break_std(group, label), option_label = lab, party_code = or_null(party_code1(lab)),
         pct = v, n_weighted = NULL, n_unweighted_col = or_null(a), n_weighted_col = or_null(w))
  }

  # sample sizes from page 1's weighted / unweighted rows, one vector per table
  sample_rows <- function(lines, rx) {
    m <- str_match(lines, rx)
    map(m[!is.na(m[, 1]), 3], ints)
  }

  # page 1's VI tables: question, options and results for each (the first is the headline)
  block_records <- function(bk, bi, cols_hdr, su, sw, poll_id) {
    ref <- if (bi == 1) "GEVI" else sprintf("GEVI_ALT%d", bi - 1)
    stage <- if (bi == 1) "vi_headline_derived" else "vi_hypothetical"
    nvals <- length(bk$rows[[1]]$vals)
    matched <- nrow(cols_hdr) == nvals - 1
    cols <- bind_rows(tibble(group = "Total", label = "Total"), if (matched) cols_hdr)
    note <- if (!matched) sprintf("%s: %d crossbreak columns not matched to labels (%d found); Total only", ref, nvals - 1, nrow(cols_hdr))
    a <- if (bi <= length(su)) su[[bi]] else rep(NA_real_, nvals)
    w <- if (bi <= length(sw)) sw[[bi]] else rep(NA_real_, nvals)
    k <- str_locate(bk$q, fixed("If there were"))[1]
    qbase <- if (!is.na(k)) str_sub(bk$q, 1, k - 1) else bk$q
    qword <- if (!is.na(k)) trim(str_sub(bk$q, k)) else bk$q
    question <- list(poll_id = poll_id, question_ref = ref, stage = stage,
                     wording = if (bi == 1 || qword == "") NULL else qword,
                     population_text = if (trim(qbase) != "") trim(qbase) else NULL,
                     base_text = if (!is.null(bk$excl)) str_remove_all(bk$excl, "^[\\[\\]]+|[\\[\\]]+$")
                                 else "All adults in GB who intend to vote (no exclusion note printed)",
                     order_in_questionnaire = as.integer(bi))
    options <- imap(bk$rows, ~ list(poll_id = poll_id, question_ref = ref, position = .y, label = .x$label,
                                    party_code = or_null(party_code1(.x$label))))
    results <- bk$rows %>%
      map(function(r) map(seq_len(min(nrow(cols), length(r$vals), length(a), length(w))),
                          ~ res(poll_id, cols$group[.x], cols$label[.x], r$label, r$vals[.x], a[.x], w[.x], ref, stage))) %>%
      concat()
    list(question = question, options = options, results = results, note = note)
  }

  # a later page: a Total column plus break columns (percentages), the options in the same order as page 1
  later_page <- function(pg, lay, order, poll_id) {
    lines <- lay[[pg]]$lines$text
    if (!str_detect(str_c(lines, collapse = "\n"), fixed("General Election Voting Intention"))) return(NULL)
    bl <- blocks_(lines, skip = header_lines(lines))
    if (length(bl) != 1 || !identical(map_chr(bl[[1]]$rows, "label"), order)) return(NULL)
    pct <- map(bl[[1]]$rows, ~ .x$vals[-1])            # drop the Total column
    if (length(pct[[1]]) < 2 || !all(map_lgl(bl[[1]]$rows, "pct"))) return(NULL)
    cnt <- str_match(lines, CNT_ROW)[, 2] %>%
      discard(is.na) %>%
      map(~ ints(.x)[-1])
    cols <- header_cols(lay[[pg]], strict = TRUE, assign_heads = TRUE)
    if (!nrow(cols) || length(pct) != length(order) || any(lengths(pct) != nrow(cols)))
      return(list(note = sprintf("page %d: %d crossbreak columns, %d labels read; columns skipped", pg, length(pct[[1]]), nrow(cols))))
    a <- if (length(cnt) >= 2) cnt[[2]] else rep(NA_real_, nrow(cols))
    w <- if (length(cnt) >= 2) cnt[[1]] else rep(NA_real_, nrow(cols))
    results <- map2(order, pct, function(lab, p) {
      map(seq_len(min(nrow(cols), length(p), length(a), length(w))),
          ~ res(poll_id, cols$group[.x], cols$label[.x], lab, p[.x], a[.x], w[.x]))
    }) %>%
      concat()
    list(results = results)
  }

  parse <- function(path, meta) {
    lay <- pdf_layout(path)
    lines0 <- if (length(lay)) lay[[1]]$lines$text else character(0)
    p0 <- str_c(lines0, collapse = "\n")
    if (!length(lay) || !str_detect(p0, fixed("Voting Intention"))) return(NULL)
    fw <- trim(re_search("Fieldwork:\\s*(.+)", p0)[2])
    d <- parse_fieldwork(fw, default_year = as.integer(str_sub(meta$published_at %||% "2026", 1, 4)))
    n <- re_search("Sample [Ss]ize:\\s*([\\d,]+)\\s+[Aa]dults in (?:the )?(.+)", p0)
    client <- re_search("Prepared by Deltapoll for (?:the )?(.+)", p0)
    poll_id <- sprintf("%s-%s", PID, iso(d$end))

    # keep only Westminster VI tables (a US-election or leader question can sit under a
    # 'Voting Intention' crossbreak heading)
    blocks <- blocks_(lines0, skip = header_lines(lines0)) %>%
      keep(~ length(intersect(party_code(map_chr(.x$rows, "label")), c("CON", "LAB", "LD", "REF", "GRN"))) >= 3)
    if (!length(blocks) || !length(blocks[[1]]$rows)) return(NULL)
    cols_hdr <- header_cols(lay[[1]], strict = FALSE, assign_heads = FALSE)
    sw <- sample_rows(lines0, SAMPLE_W)
    su <- sample_rows(lines0, SAMPLE_U)
    page1 <- imap(blocks, ~ block_records(.x, .y, cols_hdr, su, sw, poll_id))
    order <- map_chr(blocks[[1]]$rows, "label")
    later <- seq_along(lay)[-1] %>%
      map(later_page, lay = lay, order = order, poll_id = poll_id) %>%
      compact()
    notes <- c(as.character(list_c(map(page1, "note"))), as.character(list_c(map(later, "note"))))
    # headline: page 1's first table, Total column, DK / would not vote / refused left out
    head_ <- blocks[[1]]$rows %>%
      discard(~ party_code1(.x$label) %in% c("DK", "WNV", "REFUSED")) %>%
      reduce(function(acc, r) {
        key <- coalesce(party_code1(r$label), "\001")
        acc[[key]] <- (acc[[key]] %||% 0) + r$vals[1]
        acc
      }, .init = list())
    w_n <- if (length(sw)) sw[[1]][1] else NULL
    u_n <- if (length(su)) su[[1]][1] else NULL
    cl <- if (!is.null(client)) trim(client[2]) else if ((meta$client %||% "Internal") == "Internal") NULL else meta$client
    poll <- new_poll(
      PID, poll_id = poll_id, client = cl, commissioner_type = if (has_value(cl)) "media" else "self",
      fieldwork_start = iso(d$start), fieldwork_end = iso(d$end), fieldwork_text = fw,
      published_date = meta$published_at, pooled_waves = TRUE,
      geography_sampled = if (!is.null(n) && str_detect(n[3], "United Kingdom")) "UK" else "GB", geography_vi_base = "GB",
      sample_size_total = if (!is.null(n)) as.integer(str_remove_all(n[2], ",")) else NULL,
      sample_size_vi_unweighted = u_n, sample_size_vi_weighted = w_n,
      weighting_text = meta$method, headline_table_ref = "GEVI",
      headline_definition_text = "Excluding 'Don't know' and 'Would not vote'", headline_method = "pooled_waves_exclude_dk",
      methodology_text = meta$method, source_page_url = meta$page_url, tables_url = meta$url,
      raw_file = meta$path, raw_sha256 = meta$sha256, scraper = SCRAPER,
      notes = trim(str_c(
        "Headline-only tables (whole numbers); raw question wording and option list not published; ",
        "Restore Britain not shown separately (in Other). ",
        if (has_value(w_n) && has_value(u_n) && w_n > u_n * 1.05)
          sprintf("Weighted base %.0f vs unweighted %.0f: Deltapoll blends earlier waves into each poll. ", w_n, u_n) else "",
        if (length(blocks) > 1) sprintf("%d hypothetical VI table(s) stored separately. ", length(blocks) - 1) else "",
        str_c(notes, collapse = "; "))))
    list(poll = poll, questions = map(page1, "question"),
         options = concat(map(page1, "options")),
         results = c(concat(map(page1, "results")), concat(map(later, "results"))),
         headline = headline_records(poll_id, head_))
  }
  environment()
})
