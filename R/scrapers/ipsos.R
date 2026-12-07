# Ipsos UK Political Monitor (KnowledgePanel, monthly).
#
# Discovery: the ipsos.com search page (server-rendered) for 'voting intention'; each release page
# links 'Political Monitor Tables <Month YYYY>.pdf'. Ipsos's site search misses some releases, so
# tables PDFs cited on Wikipedia's polling page are used as extra seeds (only to find Ipsos's own
# file; all figures come from that file).
#
# The tables PDF (~60-150 pages, rotated landscape) has every VI table as banner pages of weighted
# counts. Each page is read from word positions: column labels are the text runs above each
# column of the 'Unweighted Total' row; rows are a label followed by one count per column (the
# percentage line under each row is skipped and percentages recomputed: parties over 'Total
# voting (sub-base)', other answers over the weighted total). If the crosstabs can't be read,
# only the Total column of the likely-to-vote table is used (extraction_status 'headline_only').

ipsos <- local({
  PID <- "ipsos"
  SCRAPER <- "ipsos@0.2"
  SEARCH <- "https://www.ipsos.com/en-uk/search?search=voting%%20intention&page=%d"
  SKIP <- "(?i)/en-uk/(search|about|contact|our-|careers|news-and-events|insights-hub|solutions|products|privacy|legal|cookie|terms|people|sectors|topics)"
  WIKI <- "https://en.wikipedia.org/wiki/Opinion_polling_for_the_next_United_Kingdom_general_election"
  NOT_GB <- "(?i)scot|wales|welsh|london"

  month_end <- function(ym) iso(as.Date(str_c(ym, "-01")) + months(1) - 1)

  PAGES_FILE <- file.path(REPO, "registry", "pages_seen.txt")
  USE_PAGES_SEEN <- FALSE   # update.R turns this on so release pages aren't re-opened
  pages_seen <- NULL
  seen_pages <- function() {
    if (is.null(pages_seen))
      pages_seen <<- if (file.exists(PAGES_FILE)) discard(read_lines(PAGES_FILE), ~ .x == "") else character(0)
    pages_seen
  }
  save_pages_seen <- function() {
    if (!is.null(pages_seen)) write_text(str_c(str_c(sort(unique(pages_seen), method = "radix"), collapse = "\n"), "\n"), PAGES_FILE)
  }

  # a release page's tables PDF (GB only) and publication date, or NULL
  release_tables <- function(url, since) {
    art <- resp_body_string(http_get(url))
    pages_seen <<- unique(c(seen_pages(), url))
    pdf <- regex_all('href="([^"]*Political[^"]*Monitor[^"]*Tables[^"]*\\.pdf)"', art) %>%
      discard(~ str_detect(.x, NOT_GB))
    if (!length(pdf)) return(NULL)
    pub <- re_search('"datePublished"\\s*:\\s*"(\\d{4}-\\d{2}-\\d{2})', art) %||%
      re_search("(\\d{4}-\\d{2}-\\d{2})T\\d{2}:\\d{2}", art)
    pub <- pub[2]
    if (!is.null(pub) && pub < since) return(NULL)
    list(url = html_unescape(pdf[1]), page_url = url, published_at = pub)
  }

  discover_search <- function(since, pages) {
    (seq_len(pages) - 1) %>%
      map(~ regex_all('href="(/en-uk/[a-z0-9-]{20,})"', resp_body_string(http_get(sprintf(SEARCH, .x))))) %>%
      list_c() %>%
      unique() %>%
      discard(~ str_detect(.x, SKIP)) %>%
      str_c("https://www.ipsos.com", .) %>%
      discard(~ USE_PAGES_SEEN && .x %in% seen_pages()) %>%
      map(release_tables, since = since) %>%
      compact()
  }

  # the site search plus tables PDFs cited on Wikipedia (dated by the upload month)
  discover <- function(since, pages = 15) {
    out <- discover_search(since, pages)
    w <- resp_body_string(http_get(WIKI))
    cited <- str_extract_all(w, 'https://www\\.ipsos\\.com/sites/default/files/ct/news/documents/[^"\\s<>]+\\.pdf')[[1]] %>%
      map_chr(html_unescape) %>%
      unique() %>%
      discard(~ .x %in% map_chr(out, "url") || str_detect(.x, NOT_GB)) %>%
      map(~ list(url = .x, page_url = str_c(WIKI, " (citation)"), published_at = month_end(re_search("/documents/(\\d{4}-\\d{2})/", .x)[2]))) %>%
      discard(~ .x$published_at < since)
    c(out, cited)
  }

  # ---------------------------------------------------------------- crosstabs (positional)

  GROUP_WORDS <- c("Ethnicity", "Social grade", "Age", "Gender", "Qualifications", "Past vote",
                   "(2024 General Election)", "ONS Regions", "Tenure", "Work sector", "Government",
                   "Working status", "Voting", "(Weighted)", "Total", "UnW", "Tot.", "UnWgt", "Likelihood",
                   "to vote", "(General Election)", "Total (W'td)")
  GW_SPLIT <- str_split(GROUP_WORDS, " ")
  GW_SPLIT <- GW_SPLIT[order(-lengths(GW_SPLIT))]
  # group of a column from its label; a label matching none keeps the group of the column before it
  GROUP_RULES <- tribble(
    ~pattern,                                                   ~group,
    "Ethnic|White",                                             "Ethnicity",
    "^(AB|C1|C2|DE|ABC1|C2DE)$",                                "Social grade",
    "^\\d+(-\\d+|\\+)$",                                        "Age",
    "^(Men|Women)$",                                            "Gender",
    "Would NOT vote|to 10\\)|certain|likelihood|depends",       "Likelihood to vote",
    "Degree|qual'",                                             "Qualifications",
    "Did not vote",                                             "Past vote (2024 General Election)",
    "^(Wales|Scotland|England|Greater London|South|Midlands|North)", "ONS Regions",
    "owner|Owned|Mortgage|renter",                              "Tenure",
    "^(Private|Public)$",                                       "Work sector",
    "satisfied",                                                "Government satisfaction",
    "Not working|Full-time|full-time",                          "Working status",
    "^Green Party$",                                            "Voting intention")
  TOKEN <- "^(\\d+|-|\\*)$"

  # a column label from its words: hyphenated breaks rejoined, a few split words mended
  join_ <- function(parts) {
    s <- reduce(parts, function(s, p) {
      if (str_ends(s, "-") && !str_ends(s, " -")) str_c(str_sub(s, 1, -2), p)
      else if (str_starts(p, "-") && s != "") str_c(s, str_sub(p, 2))
      else trim(str_c(s, " ", p))
    }, .init = "") %>%
      str_replace_all(fixed("Absol utely"), "Absolutely") %>%
      str_replace_all(fixed("Mort gage"), "Mortgage") %>%
      str_replace_all(fixed("work ing"), "working") %>%
      str_replace("^Not full-?time/ ?Not working$", "Not full-time/ Not working")
    case_when(s == "Scot" ~ "Scotland", s == "Liberal Democrats (Lib Dem)" ~ "Liberal Democrats", .default = s)
  }

  # one crosstab page -> list(title, base, columns = tibble(group, label) right to left, rows) or NULL
  page_table <- function(pg) {
    L <- pg$lines; W <- pg$words
    if (!nrow(L)) return(NULL)
    ti <- which(str_detect(L$text, "^(V\\d|V1AB)"))[1]
    bi <- which(str_starts(L$text, "Base"))[1]
    ui <- which(str_starts(L$text, "Unweighted Total"))[1]
    if (is.na(ti) || is.na(ui) || ti > ui) return(NULL)
    title_end <- if (!is.na(bi) && bi > ti && bi < ui) bi - 1 else ti
    vw <- W %>% filter(line == L$id[ui], str_detect(text, TOKEN)) %>% arrange(x)
    if (nrow(vw) < 2) return(NULL)
    cx <- vw$x + vw$width / 2                            # column centres, from the 'Unweighted Total' row
    n <- length(cx)
    first_hdr <- if (!is.na(bi) && bi < ui) bi + 1 else title_end + 1
    hw <- filter(W, line %in% (if (first_hdr <= ui - 1) L$id[first_hdr:(ui - 1)] else integer(0)))
    has_unw <- any(hw$text %in% c("UnW", "UnWgt", "Tot."))
    mid <- if (has_unw) 2:(n - 1) else 2:n
    if (nrow(hw)) hw <- split(hw, hw$line) %>% map(drop_phrases, GW_SPLIT) %>% bind_rows()
    # Words are grouped into runs (gap under ~0.6 of the font height). A run is kept together
    # and placed by its centre, unless its words clearly sit over different columns (nearest
    # column under half the distance to the next nearest), when it is split between them.
    near <- function(c) { d <- abs(cx[mid] - c); o <- order(d); list(col = mid[o[1]], sure = length(o) < 2 || d[o[1]] < 0.5 * d[o[2]]) }
    place_run <- function(x, width) {
      if (!length(x)) return(integer(0))
      sure <- map_int(x + width / 2, function(c) { z <- near(c); if (z$sure) z$col else NA_integer_ })
      if (n_distinct(na.omit(sure)) > 1) vctrs::vec_fill_missing(sure, "downup")   # unsure words follow the sure word before them
      else rep(near((min(x) + max(x + width)) / 2)$col, length(x))
    }
    hw <- filter(hw, x + width > vw$x[1] - 2)            # leave out the row-label area on the left
    hw <- if (!nrow(hw)) mutate(hw, col = integer(0)) else hw %>%
      arrange(line, x) %>%
      mutate(run = cumsum(c(TRUE, (x - lag(x + width))[-1] > 0.6 * pmax(height[-1], 1))), .by = line) %>%
      mutate(col = place_run(x, width), .by = c(line, run))
    names_ <- character(n)
    names_[mid] <- map_chr(mid, ~ hw %>% filter(col == .x) %>% arrange(line, x) %>% pull(text) %>% join_())
    names_[1] <- "Total (W'td)"
    if (has_unw) names_[n] <- "Total (unweighted)"
    rule_group <- function(nm) GROUP_RULES$group[str_detect(nm, GROUP_RULES$pattern)][1]
    columns <- tibble(label = rev(names_)) %>%                # the rotated page reads right to left
      mutate(total = str_starts(label, fixed("Total (")),
             rule = if_else(total, NA_character_, map_chr(label, rule_group)),
             group = case_when(total ~ "Total", .default = coalesce(vctrs::vec_fill_missing(rule, "down"), "Crossbreak"))) %>%
      select(group, label)
    # rows: a label, then one count per column ('-' and '*' read as 0); percentage lines skipped
    stop_i <- which(seq_len(nrow(L)) > ui & str_detect(L$text, "^(Fieldwork dates|Respondent Type|Source :)"))[1]
    last_i <- if (is.na(stop_i)) nrow(L) else stop_i - 1
    rows <- L$id[ui:last_i] %>%
      map(function(id) {
        k <- W %>% filter(line == id) %>% arrange(x)
        if (any(str_detect(k$text, fixed("%")))) return(NULL)
        tok <- str_detect(k$text, TOKEN)
        f <- which(tok)[1]
        if (is.na(f) || f == 1 || !all(tok[f:nrow(k)])) return(NULL)
        v <- k$text[f:nrow(k)]
        list(label = str_c(k$text[seq_len(f - 1)], collapse = " "),
             vals = rev(if_else(v %in% c("-", "*"), 0, suppressWarnings(as.numeric(v)))))
      }) %>%
      compact()
    list(title = str_c(L$text[ti:title_end], collapse = " "), base = if (!is.na(bi) && bi < ui) L$text[bi] else NULL,
         columns = columns, rows = rows)
  }

  # one VI page's table: its rows as options and results (percentages recomputed from counts), or the
  # problems that stopped it
  table_records <- function(t, stage, poll_id) {
    cols <- t$columns
    labs <- map_chr(t$rows, "label")
    bases <- t$rows[str_detect(labs, fixed("Total"))] %>%
      set_names(labs[str_detect(labs, fixed("Total"))]) %>%
      { .[!duplicated(names(.))] }
    blen <- map_int(bases, ~ length(.x$vals))
    if (any(blen != nrow(cols)))
      return(list(problems = sprintf("%s: base rows [%s] v %d columns", t$ref, str_c(blen, collapse = ", "), nrow(cols))))
    unw <- bases[["Unweighted Total"]]$vals
    wtd <- bases[["Weighted Total"]]$vals
    sk <- which(str_starts(names(bases), "Total voting"))[1]
    sub_base <- if (is.na(sk)) NULL else bases[[sk]]$vals
    rows <- discard(t$rows, ~ str_detect(.x$label, fixed("Total")))
    fits <- map_lgl(rows, ~ length(.x$vals) == nrow(cols))
    list(problems = map_chr(rows[!fits], ~ sprintf("%s %s: %d values v %d columns", t$ref, .x$label, length(.x$vals), nrow(cols))),
         rows = map(rows[fits], function(r) {
           code <- party_code1(str_replace(r$label, fixed("(Lib"), "(Lib Dem)"))
           # parties over 'Total voting (sub-base)', other answers over the weighted total
           denom <- if (!is.null(sub_base) && !code %in% c(NA, "DK", "WNV", "REFUSED")) sub_base else wtd
           recs <- map(seq_len(nrow(cols)), function(k) {
             d <- if (length(denom)) denom[k] else NA
             list(poll_id = poll_id, question_ref = t$ref, table_base = stage, break_var = cols$group[k], break_label = cols$label[k],
                  break_std = break_std(cols$group[k], cols$label[k]), option_label = r$label, party_code = or_null(code),
                  pct = if (!is.na(d) && d != 0) round_to(r$vals[k] / d * 100, 4) else NULL, n_weighted = r$vals[k],
                  n_unweighted_col = if (length(unw)) unw[k] else NULL, n_weighted_col = if (!is.na(d)) d else NULL)
           })
           list(ref = t$ref, label = r$label, code = code, recs = recs,
                keys = str_c(t$ref, r$label, cols$group, cols$label, sep = "\r"))
         }))
  }

  crosstabs <- function(lay, poll_id) {
    tabs <- lay %>%
      map(page_table) %>%
      compact() %>%
      keep(~ str_detect(.x$title, "(?i)VOTING INTENTION|General Election|vote")) %>%
      map(function(t) {
        m <- re_search("^(\\S+)\\.\\s+(.*)", t$title)
        t$code <- if (!is.null(m)) m[2] else str_sub(t$title, 1, 20)
        t$wording <- if (!is.null(m)) m[3] else t$title
        variant <- if (str_detect(t$wording, fixed("LIKELY TO VOTE"))) "LIKELY" else if (str_detect(t$wording, fixed(" - ALL - "))) "ALL" else ""
        t$ref <- str_c(t$code, if (variant != "") str_c("_", variant) else "")
        t
      })
    # a question per table code, from its first page
    questions <- tabs[!duplicated(map_chr(tabs, "ref"))] %>%
      imap(function(t, i) {
        bt <- trim(str_remove(t$base %||% "", "^Base\\s*:\\s*"))
        list(poll_id = poll_id, question_ref = t$ref,
             stage = case_when(t$ref == "V1AB/V2_LIKELY" ~ "vi_headline_derived", t$code == "V1AB" ~ "vi_first",
                               t$code == "V2" ~ "vi_squeeze", t$ref == "V1AB/V2_ALL" ~ "vi_combined_all", .default = "other"),
             wording = t$wording, base_text = if (bt != "") bt else NULL, order_in_questionnaire = i)
      })
    stage_of <- set_names(map_chr(questions, "stage"), map_chr(questions, "question_ref"))
    per_table <- map(tabs, ~ table_records(.x, stage_of[[.x$ref]], poll_id))
    rows <- concat(map(per_table, "rows"))
    options <- tibble(ref = map_chr(rows, "ref"), label = map_chr(rows, "label"), code = map_chr(rows, "code")) %>%
      distinct(ref, label, .keep_all = TRUE) %>%
      mutate(position = row_number(), .by = ref) %>%
      pmap(function(ref, label, code, position) list(poll_id = poll_id, question_ref = ref, position = position,
                                                    label = label, party_code = or_null(code)))
    # Total columns repeat on every banner page: each (question, option, column) is kept once
    keys <- as.character(list_c(map(rows, "keys")))
    list(questions = questions, options = options, results = concat(map(rows, "recs"))[!duplicated(keys)],
         problems = as.character(list_c(map(per_table, "problems"))))
  }

  # differences as {'LAB': (24.5, 24.4), ...} for the notes
  pairs_text <- function(d) str_c("{", str_c(sprintf("'%s': (%s, %s)", names(d), map_chr(d, ~ num_str(.x[1])),
                                                     map_chr(d, ~ num_str(.x[2]))), collapse = ", "), "}")

  parse <- function(path, meta) {
    lay <- pdf_layout(path)
    pages <- map_chr(lay, ~ str_c(.x$lines$text, collapse = "\n"))
    pg <- which(str_detect(pages, "COMBINED VOTING INTENTION\\s*-\\s*LIKELY TO VOTE"))[1]
    if (is.na(pg)) return(NULL)
    first3 <- str_c(pages[seq_len(min(3, length(pages)))], collapse = "\n")
    fwl <- re_search("Fieldwork dates\\s*-\\s*(.+?)\\s*(?:\\(Base|\\.\\s*\\n|\\n)", first3)
    fw <- if (is.null(fwl)) NULL else str_squish(fwl[2])
    d <- parse_fieldwork(str_remove_all(fw %||% "", "\\(am\\)|\\(pm\\)"),
                         default_year = as.integer(str_sub(meta$published_at %||% "2026", 1, 4)))
    nbase <- re_search("Base total\\s*=\\s*([\\d,]+)", first3)
    poll_id <- sprintf("%s-%s", PID, iso(d$end))

    # quick headline: the Total (W'td) column of the likely-to-vote table (first page)
    quick <- (page_table(lay[[pg]])$rows %||% list()) %>%
      keep(~ !str_ends(.x$label, "Total") && str_detect(.x$label, "^[A-Z][A-Za-z ()'-]+$") && last(.x$vals) != 0) %>%
      map(~ list(label0 = .x$label, label = trim(str_replace(.x$label, fixed("(Lib"), "(Lib Dem)")), v = last(.x$vals))) %>%
      keep(~ !is.na(party_code1(.x$label))) %>%
      { .[!duplicated(map_chr(., "label0"))] }
    codes <- map_chr(quick, ~ party_code1(.x$label))
    v <- map_dbl(quick, "v")
    denom <- sum(v[!codes %in% c("DK", "WNV", "REFUSED")])
    if (!length(quick) || !denom) stop("no Total (W'td) party values found on the likely-to-vote page")
    options <- imap(quick, ~ list(poll_id = poll_id, question_ref = "V1AB/V2", position = .y, label = .x$label, party_code = codes[.y]))
    results <- imap(quick, ~ list(poll_id = poll_id, question_ref = "V1AB/V2", table_base = "vi_headline_derived",
                                  break_var = "Total", break_label = "Total (W'td)", break_std = "total",
                                  option_label = .x$label, party_code = codes[.y], pct = round_to(.x$v / denom * 100, 4),
                                  n_weighted = .x$v, n_unweighted_col = NULL, n_weighted_col = denom))
    head_ <- reduce2(codes, v, function(acc, code, n) {
      if (!code %in% c("DK", "WNV", "REFUSED")) acc[[code]] <- round_to((acc[[code]] %||% 0) + n / denom * 100, 4)
      acc
    }, .init = list())
    alltext <- str_c(pages, collapse = "\n")
    q <- function(code) {
      m <- re_search(sprintf("(?<![\\w/])%s\\.\\s+(.+?)(?:\\n|$)", str_replace_all(code, "([/.])", "\\\\$1")), alltext)
      if (is.null(m)) NULL else trim(m[2])
    }
    squash <- function(m) if (is.null(m)) NULL else str_squish(m[2])
    base_ltv <- squash(re_search("Base\\s*:\\s*(All 9/10.+?)(?:\\n|$)", alltext))
    base_v2 <- squash(re_search("Base\\s*:\\s*(Those undecided.+?)(?:\\n|$)", alltext))
    mkq <- function(ref, stage, wording, base, o) list(poll_id = poll_id, question_ref = ref, stage = stage,
                                                       wording = wording, base_text = base, order_in_questionnaire = o)
    questions <- list(mkq("V1AB", "vi_first", q("V1AB"), NULL, 1L), mkq("V2", "vi_squeeze", q("V2"), base_v2, 2L),
                      mkq("V1AB/V2", "vi_headline_derived", q("V1AB/V2"), base_ltv, 3L))
    # full crosstabs from positioned words; keep the simple headline as a cross-check
    x <- crosstabs(lay, poll_id)
    status <- "headline_only"; note <- "Total column only; crosstabs could not be parsed."
    if (length(x$results)) {
      xt <- x$results %>%
        keep(~ .x$question_ref == "V1AB/V2_LIKELY" && .x$break_label == "Total (W'td)" && !is.null(.x$party_code) &&
               !.x$party_code %in% c("DK", "WNV", "REFUSED") && !is.null(.x$pct)) %>%
        reduce(function(acc, r) { acc[[r$party_code]] <- (acc[[r$party_code]] %||% 0) + r$pct; acc }, .init = list())
      # parties where the quick headline and the crosstab one differ by more than 0.05pt
      diff <- imap(head_, function(h, k) {
        other <- xt[[k]] %||% 0
        if (abs(h - other) > 0.05) c(round_to(h, 2), round_to(other, 2))
      }) %>%
        compact()
      questions <- x$questions; options <- x$options; results <- x$results
      status <- "auto"
      if (length(xt)) head_ <- map(xt, round_to, 4)   # Ipsos's own definition: party count over 'Total voting (sub-base)'
      note <- str_c("Crosstabs read from positioned text fragments of the rotated PDF (weighted counts); percentages ",
                    "recomputed: parties over 'Total voting (sub-base)', other answers over weighted total. Counts are ",
                    "printed as whole numbers, so small cells can differ from Ipsos's printed % by 1pt. ",
                    "First column is the unweighted total. Group names assigned from column labels. ",
                    if (length(x$problems)) sprintf("Rows skipped: %s. ", quote_list(x$problems)) else "",
                    if (length(diff)) sprintf("Headline uses the sub-base; the quick Total-column sum differs by up to %.2fpt (%s).",
                                              max(map_dbl(diff, ~ abs(.x[1] - .x[2]))), pairs_text(diff))
                    else "Headline cross-check OK.")
    }
    hd <- last(questions)$base_text
    poll <- new_poll(
      PID, poll_id = poll_id, fieldwork_start = iso(d$start), fieldwork_end = iso(d$end), fieldwork_text = fw,
      published_date = meta$published_at, mode = "online_probability_panel", panel_provider = "Ipsos KnowledgePanel",
      sample_size_total = if (!is.null(nbase)) as.integer(str_remove_all(nbase[2], ",")) else NULL,
      sample_size_vi_weighted = denom, headline_table_ref = "V1AB/V2",
      headline_definition_text = hd, headline_method = "squeeze_then_exclude", turnout_text = hd,
      source_page_url = meta$page_url, tables_url = meta$url, raw_file = meta$path,
      raw_sha256 = meta$sha256, scraper = SCRAPER, extraction_status = status, notes = note)
    list(poll = poll, questions = questions, options = options, results = results,
         headline = headline_records(poll_id, head_))
  }
  environment()
})
