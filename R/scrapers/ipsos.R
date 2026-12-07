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

  month_end <- function(ym) {
    first <- as.Date(paste0(ym, "-01"))
    iso(seq(first, by = "month", length.out = 2)[2] - 1)
  }

  PAGES_FILE <- file.path(REPO, "registry", "pages_seen.txt")
  USE_PAGES_SEEN <- FALSE   # update.R turns this on so release pages aren't re-opened
  pages_seen <- NULL
  seen_pages <- function() {
    if (is.null(pages_seen))
      pages_seen <<- if (file.exists(PAGES_FILE)) { x <- scan(PAGES_FILE, what = "", quiet = TRUE); x[nzchar(x)] } else character(0)
    pages_seen
  }
  save_pages_seen <- function() {
    if (!is.null(pages_seen)) write_text(paste0(paste(sort(unique(pages_seen), method = "radix"), collapse = "\n"), "\n"), PAGES_FILE)
  }

  discover_search <- function(since, pages) {
    out <- list(); seen <- character(0)
    for (page in seq_len(pages) - 1) {
      h <- resp_body_string(http_get(sprintf(SEARCH, page)))
      for (path in unique(regex_all('href="(/en-uk/[a-z0-9-]{20,})"', h))) {
        if (path %in% seen || grepl(SKIP, path, perl = TRUE)) next
        seen <- c(seen, path)
        url <- paste0("https://www.ipsos.com", path)
        if (USE_PAGES_SEEN && url %in% seen_pages()) next
        art <- resp_body_string(http_get(url))
        pages_seen <<- unique(c(seen_pages(), url))
        pdf <- regex_all('href="([^"]*Political[^"]*Monitor[^"]*Tables[^"]*\\.pdf)"', art)
        pdf <- pdf[!grepl(NOT_GB, pdf, perl = TRUE)]
        if (!length(pdf)) next
        pub <- re_search('"datePublished"\\s*:\\s*"(\\d{4}-\\d{2}-\\d{2})', art)
        if (is.null(pub)) pub <- re_search("(\\d{4}-\\d{2}-\\d{2})T\\d{2}:\\d{2}", art)
        pub <- if (is.null(pub)) NULL else pub[2]
        if (!is.null(pub) && pub < since) next
        out[[length(out) + 1]] <- list(url = html_unescape(pdf[1]), page_url = url, published_at = pub)
      }
    }
    out
  }

  discover <- function(since, pages = 15) {
    out <- discover_search(since, pages)
    found <- vapply(out, `[[`, "", "url")
    w <- resp_body_string(http_get(WIKI))
    us <- unique(vapply(regmatches(w, gregexpr('https://www\\.ipsos\\.com/sites/default/files/ct/news/documents/[^"\\s<>]+\\.pdf', w, perl = TRUE))[[1]],
                        html_unescape, "", USE.NAMES = FALSE))
    for (u in us) {
      if (u %in% found || grepl(NOT_GB, u, perl = TRUE)) next
      ym <- re_search("/documents/(\\d{4}-\\d{2})/", u)[2]
      if (month_end(ym) < since) next
      out[[length(out) + 1]] <- list(url = u, page_url = paste0(WIKI, " (citation)"), published_at = month_end(ym))
    }
    out
  }

  # ---------------------------------------------------------------- crosstabs (positional)

  GROUP_WORDS <- c("Ethnicity", "Social grade", "Age", "Gender", "Qualifications", "Past vote",
                   "(2024 General Election)", "ONS Regions", "Tenure", "Work sector", "Government",
                   "Working status", "Voting", "(Weighted)", "Total", "UnW", "Tot.", "UnWgt", "Likelihood",
                   "to vote", "(General Election)", "Total (W'td)")
  GROUP_RULES <- list(   # (regex on joined column label, group): a label matching none keeps the group before it
    c("Ethnic|White", "Ethnicity"), c("^(AB|C1|C2|DE|ABC1|C2DE)$", "Social grade"),
    c("^\\d+(-\\d+|\\+)$", "Age"), c("^(Men|Women)$", "Gender"),
    c("Would NOT vote|to 10\\)|certain|likelihood|depends", "Likelihood to vote"),
    c("Degree|qual'", "Qualifications"), c("Did not vote", "Past vote (2024 General Election)"),
    c("^(Wales|Scotland|England|Greater London|South|Midlands|North)", "ONS Regions"),
    c("owner|Owned|Mortgage|renter", "Tenure"), c("^(Private|Public)$", "Work sector"),
    c("satisfied", "Government satisfaction"), c("Not working|Full-time|full-time", "Working status"),
    c("^Green Party$", "Voting intention"))
  TOKEN <- "^(\\d+|-|\\*)$"

  join_ <- function(parts) {
    s <- ""
    for (p in parts) {
      if (endsWith(s, "-") && !endsWith(s, " -")) s <- paste0(substr(s, 1, nchar(s) - 1), p)
      else if (startsWith(p, "-") && nzchar(s)) s <- paste0(s, substring(p, 2))
      else s <- py_strip(paste(s, p))
    }
    s <- gsub("work ing", "working", gsub("Mort gage", "Mortgage", gsub("Absol utely", "Absolutely", s, fixed = TRUE), fixed = TRUE), fixed = TRUE)
    s <- sub("^Not full-?time/ ?Not working$", "Not full-time/ Not working", s, perl = TRUE)
    if (s == "Scot") "Scotland" else if (s == "Liberal Democrats (Lib Dem)") "Liberal Democrats" else s
  }

  GW_SPLIT <- strsplit(GROUP_WORDS, " ", fixed = TRUE)
  GW_SPLIT <- GW_SPLIT[order(-lengths(GW_SPLIT))]
  # drop group headings (whole GROUP_WORDS phrases of consecutive words on a line)
  drop_heads <- function(k) {
    k <- k[order(k$x), ]; keep <- rep(TRUE, nrow(k)); i <- 1
    while (i <= nrow(k)) {
      hit <- 0
      for (g in GW_SPLIT) {
        n <- length(g)
        if (i + n - 1 <= nrow(k) && all(k$text[i:(i + n - 1)] == g)) { hit <- n; break }
      }
      if (hit) { keep[i:(i + hit - 1)] <- FALSE; i <- i + hit } else i <- i + 1
    }
    k[keep, ]
  }

  # one crosstab page -> list(title, base, columns (Python order: right to left), rows) or NULL
  page_table <- function(pg) {
    L <- pg$lines; W <- pg$words
    if (!nrow(L)) return(NULL)
    ti <- which(grepl("^(V\\d|V1AB)", L$text, perl = TRUE))[1]
    bi <- which(startsWith(L$text, "Base"))[1]
    ui <- which(startsWith(L$text, "Unweighted Total"))[1]
    if (is.na(ti) || is.na(ui) || ti > ui) return(NULL)
    title_end <- if (!is.na(bi) && bi > ti && bi < ui) bi - 1 else ti
    title <- paste(L$text[ti:title_end], collapse = " ")
    base <- if (!is.na(bi) && bi < ui) L$text[bi] else NULL
    vw <- W[W$line == L$id[ui] & grepl(TOKEN, W$text, perl = TRUE), ]
    vw <- vw[order(vw$x), ]
    if (nrow(vw) < 2) return(NULL)
    cx <- vw$x + vw$width / 2
    first_hdr <- if (!is.na(bi) && bi < ui) bi + 1 else title_end + 1
    hl <- if (first_hdr <= ui - 1) L$id[first_hdr:(ui - 1)] else integer(0)
    hw <- W[W$line %in% hl, ]
    has_unw <- any(hw$text %in% c("UnW", "UnWgt", "Tot."))
    if (nrow(hw)) hw <- do.call(rbind, lapply(split(hw, hw$line), drop_heads))
    hw <- hw[hw$x + hw$width > vw$x[1] - 2, ]           # leave out the row-label area on the left
    n <- length(cx)
    mid <- if (has_unw) 2:(n - 1) else 2:n
    # Words are grouped into runs (gap under ~0.6 of the font height). A run is kept together
    # and placed by its centre, unless its words clearly sit over different columns (nearest
    # column under half the distance to the next nearest), when it is split between them.
    near <- function(c) { d <- abs(cx[mid] - c); o <- order(d); list(col = mid[o[1]], sure = length(o) < 2 || d[o[1]] < 0.5 * d[o[2]]) }
    hw$col <- rep(NA_integer_, nrow(hw))
    for (id in unique(hw$line)) {
      k <- which(hw$line == id); k <- k[order(hw$x[k])]
      gap <- hw$x[k][-1] - (hw$x + hw$width)[k][-length(k)]
      run <- cumsum(c(TRUE, gap > 0.6 * pmax(hw$height[k][-1], 1)))
      for (r in unique(run)) {
        kk <- k[run == r]
        nw <- lapply(hw$x[kk] + hw$width[kk] / 2, near)
        sc <- vapply(nw, function(z) if (z$sure) z$col else NA_integer_, 1L)
        if (length(unique(na.omit(sc))) > 1) {           # split: unsure words follow the sure word before them
          for (q in seq_along(sc)) if (is.na(sc[q]) && q > 1) sc[q] <- sc[q - 1]
          for (q in rev(seq_along(sc))) if (is.na(sc[q]) && q < length(sc)) sc[q] <- sc[q + 1]
          hw$col[kk] <- sc
        } else hw$col[kk] <- near((min(hw$x[kk]) + max(hw$x[kk] + hw$width[kk])) / 2)$col
      }
    }
    names_ <- character(n)
    for (j in mid) { k <- hw[hw$col == j, ]; k <- k[order(k$line, k$x), ]; names_[j] <- join_(k$text) }
    names_[1] <- "Total (W'td)"
    if (has_unw) names_[n] <- "Total (unweighted)"
    ord <- rev(seq_len(n))                     # Python's column order (rotated page): right to left
    groups <- character(n); cur <- NULL
    for (j in ord) {
      nm <- names_[j]
      if (startsWith(nm, "Total (")) { groups[j] <- "Total"; next }
      for (r in GROUP_RULES) if (grepl(r[1], nm, perl = TRUE)) { cur <- r[2]; break }
      groups[j] <- if (is.null(cur)) "Crossbreak" else cur
    }
    # rows: a label, then one count per column ('-' and '*' read as 0); percentage lines skipped
    stop_i <- which(seq_len(nrow(L)) > ui & grepl("^(Fieldwork dates|Respondent Type|Source :)", L$text, perl = TRUE))[1]
    last <- if (is.na(stop_i)) nrow(L) else stop_i - 1
    data <- list()
    for (i in ui:last) {
      k <- W[W$line == L$id[i], ]; k <- k[order(k$x), ]
      if (any(grepl("%", k$text, fixed = TRUE))) next
      tok <- grepl(TOKEN, k$text, perl = TRUE)
      if (!any(tok)) next
      f <- which(tok)[1]
      if (f == 1 || !all(tok[f:nrow(k)])) next
      lab <- paste(k$text[seq_len(f - 1)], collapse = " ")
      v <- k$text[f:nrow(k)]
      data[[length(data) + 1]] <- list(label = lab, vals = ifelse(v %in% c("-", "*"), 0, suppressWarnings(as.numeric(v)))[rev(seq_along(v))])
    }
    list(title = title, base = base, columns = lapply(ord, function(j) c(groups[j], names_[j])), rows = data)
  }

  crosstabs <- function(lay, poll_id) {
    questions <- list(); options <- list(); results <- list(); problems <- character(0)
    seen <- list(); done <- new.env(hash = TRUE)
    for (pg in lay) {
      t <- page_table(pg)
      if (is.null(t) || !grepl("(?i)VOTING INTENTION|General Election|vote", t$title, perl = TRUE)) next
      m <- re_search("^(\\S+)\\.\\s+(.*)", t$title)
      if (!is.null(m)) { code <- m[2]; wording <- m[3] } else { code <- substr(t$title, 1, 20); wording <- t$title }
      variant <- if (grepl("LIKELY TO VOTE", wording, fixed = TRUE)) "LIKELY" else if (grepl(" - ALL - ", wording, fixed = TRUE)) "ALL" else ""
      ref <- paste0(code, if (nzchar(variant)) paste0("_", variant) else "")
      if (is.null(seen[[ref]])) {
        seen[[ref]] <- length(questions) + 1
        stage <- if (ref == "V1AB/V2_LIKELY") "vi_headline_derived" else if (code == "V1AB") "vi_first" else
          if (code == "V2") "vi_squeeze" else if (ref == "V1AB/V2_ALL") "vi_combined_all" else "other"
        bt <- py_strip(sub("^Base\\s*:\\s*", "", if (is.null(t$base)) "" else t$base, perl = TRUE))
        questions[[length(questions) + 1]] <- pyset(list(poll_id = poll_id, question_ref = ref, stage = stage, wording = wording),
                                                    "base_text", if (nzchar(bt)) bt else NULL)
        questions[[length(questions)]]$order_in_questionnaire <- length(questions)
      }
      stage <- questions[[seen[[ref]]]]$stage
      cols <- t$columns
      labs <- vapply(t$rows, `[[`, "", "label")
      isb <- grepl("Total", labs, fixed = TRUE)
      bases <- t$rows[isb]; names(bases) <- labs[isb]
      bases <- bases[!duplicated(names(bases))]
      if (any(vapply(bases, function(b) length(b$vals) != length(cols), TRUE))) {
        problems <- c(problems, sprintf("%s: base rows %s v %d columns", ref,
                                        paste0("[", paste(vapply(bases, function(b) length(b$vals), 1L), collapse = ", "), "]"), length(cols)))
        next
      }
      unw <- bases[["Unweighted Total"]]$vals; wtd <- bases[["Weighted Total"]]$vals
      sk <- which(startsWith(names(bases), "Total voting"))[1]
      sub_ <- if (is.na(sk)) NULL else bases[[sk]]$vals
      for (r in t$rows) {
        lab <- r$label; vals <- r$vals
        if (grepl("Total", lab, fixed = TRUE)) next
        if (length(vals) != length(cols)) { problems <- c(problems, sprintf("%s %s: %d values v %d columns", ref, lab, length(vals), length(cols))); next }
        code_p <- party_code1(sub("(Lib", "(Lib Dem)", lab, fixed = TRUE))
        denom <- if (!is.null(sub_) && !is.na(code_p) && !(code_p %in% c("DK", "WNV", "REFUSED"))) sub_ else wtd
        if (!any(vapply(options, function(o) o$question_ref == ref && o$label == lab, TRUE)))
          options[[length(options) + 1]] <- pyset(list(poll_id = poll_id, question_ref = ref,
            position = sum(vapply(options, function(o) o$question_ref == ref, TRUE)) + 1L, label = lab), "party_code", or_null(code_p))
        for (k in seq_along(cols)) {
          key <- paste(ref, lab, cols[[k]][1], cols[[k]][2], sep = "\r")
          if (!is.null(done[[key]])) next           # Total columns repeat on every banner page
          done[[key]] <- TRUE
          d <- if (length(denom)) denom[k] else NA
          rec <- list(poll_id = poll_id, question_ref = ref, table_base = stage, break_var = cols[[k]][1], break_label = cols[[k]][2],
                      break_std = break_std(cols[[k]][1], cols[[k]][2]), option_label = lab)
          rec <- pyset(rec, "party_code", or_null(code_p))
          rec <- pyset(rec, "pct", if (!is.na(d) && d != 0) pyround(vals[k] / d * 100, 4) else NULL)
          rec$n_weighted <- vals[k]
          rec <- pyset(rec, "n_unweighted_col", if (length(unw)) unw[k] else NULL)
          rec <- pyset(rec, "n_weighted_col", if (!is.na(d)) d else NULL)
          results[[length(results) + 1]] <- rec
        }
      }
    }
    list(questions = questions, options = options, results = results, problems = problems)
  }

  py_tuple_dict <- function(d) paste0("{", paste(sprintf("'%s': (%s, %s)", names(d), vapply(d, function(x) pyfloat(x[1]), ""),
                                                         vapply(d, function(x) pyfloat(x[2]), "")), collapse = ", "), "}")

  parse <- function(path, meta) {
    lay <- pdf_layout(path)
    pages <- vapply(lay, function(p) paste(p$lines$text, collapse = "\n"), "")
    pg <- which(grepl("COMBINED VOTING INTENTION\\s*-\\s*LIKELY TO VOTE", pages, perl = TRUE))[1]
    if (is.na(pg)) return(NULL)
    first3 <- paste(pages[seq_len(min(3, length(pages)))], collapse = "\n")
    fwl <- re_search("Fieldwork dates\\s*-\\s*(.+?)\\s*(?:\\(Base|\\.\\s*\\n|\\n)", first3)
    fw <- if (is.null(fwl)) NULL else paste(strsplit(py_strip(fwl[2]), "\\s+", perl = TRUE)[[1]], collapse = " ")
    d <- parse_fieldwork(gsub("\\(am\\)|\\(pm\\)", "", if (is.null(fw)) "" else fw, perl = TRUE),
                         default_year = as.integer(substr(if (is.null(meta$published_at)) "2026" else meta$published_at, 1, 4)))
    nbase <- re_search("Base total\\s*=\\s*([\\d,]+)", first3)
    poll_id <- sprintf("%s-%s", PID, iso(d$end))

    # quick headline: the Total (W'td) column of the likely-to-vote table (first page)
    t <- page_table(lay[[pg]])
    rows <- list(); seen <- character(0)
    if (!is.null(t)) for (r in t$rows) {
      lab0 <- r$label
      if (lab0 %in% seen || endsWith(lab0, "Total") || !grepl("^[A-Z][A-Za-z ()'-]+$", lab0, perl = TRUE)) next
      v <- r$vals[length(r$vals)]                       # Python order: the W'td column is last
      if (v == 0) next                                  # a '-' cell: not read
      lab <- py_strip(sub("(Lib", "(Lib Dem)", lab0, fixed = TRUE))
      if (!is.na(party_code1(lab))) { seen <- c(seen, lab0); rows[[length(rows) + 1]] <- list(label = lab, v = v) }
    }
    codes <- vapply(rows, function(r) party_code1(r$label), "")
    denom <- 0; for (k in seq_along(rows)) if (!(codes[k] %in% c("DK", "WNV", "REFUSED"))) denom <- denom + rows[[k]]$v
    if (!length(rows) || !denom) stop("no Total (W'td) party values found on the likely-to-vote page")
    head_ <- list(); options <- list(); results <- list()
    for (pos in seq_along(rows)) {
      lab <- rows[[pos]]$label; v <- rows[[pos]]$v; code <- codes[pos]
      options[[pos]] <- list(poll_id = poll_id, question_ref = "V1AB/V2", position = pos, label = lab, party_code = code)
      results[[pos]] <- list(poll_id = poll_id, question_ref = "V1AB/V2", table_base = "vi_headline_derived",
                             break_var = "Total", break_label = "Total (W'td)", break_std = "total",
                             option_label = lab, party_code = code, pct = pyround(v / denom * 100, 4),
                             n_weighted = v, n_unweighted_col = NULL, n_weighted_col = denom)
      if (!(code %in% c("DK", "WNV", "REFUSED")))
        head_[[code]] <- pyround((if (is.null(head_[[code]])) 0 else head_[[code]]) + v / denom * 100, 4)
    }
    alltext <- paste(pages, collapse = "\n")
    q <- function(code) {
      m <- re_search(sprintf("(?<![\\w/])%s\\.\\s+(.+?)(?:\\n|$)", gsub("([/.])", "\\\\\\1", code, perl = TRUE)), alltext)
      if (is.null(m)) NULL else py_strip(m[2])
    }
    squash <- function(m) if (is.null(m)) NULL else paste(strsplit(py_strip(m[2]), "\\s+", perl = TRUE)[[1]], collapse = " ")
    base_ltv <- squash(re_search("Base\\s*:\\s*(All 9/10.+?)(?:\\n|$)", alltext))
    base_v2 <- squash(re_search("Base\\s*:\\s*(Those undecided.+?)(?:\\n|$)", alltext))
    mkq <- function(ref, stage, wording, base, o) {
      x <- pyset(list(poll_id = poll_id, question_ref = ref, stage = stage), "wording", wording)
      x <- pyset(x, "base_text", base); x$order_in_questionnaire <- o; x
    }
    questions <- list(mkq("V1AB", "vi_first", q("V1AB"), NULL, 1L), mkq("V2", "vi_squeeze", q("V2"), base_v2, 2L),
                      mkq("V1AB/V2", "vi_headline_derived", q("V1AB/V2"), base_ltv, 3L))
    # full crosstabs from positioned words; keep the simple headline as a cross-check
    x <- crosstabs(lay, poll_id)
    status <- "headline_only"; note <- "Total column only; crosstabs could not be parsed."
    if (length(x$results)) {
      xt <- list()
      for (r in x$results)
        if (r$question_ref == "V1AB/V2_LIKELY" && r$break_label == "Total (W'td)" && !is.null(r$party_code) &&
            !(r$party_code %in% c("DK", "WNV", "REFUSED")) && !is.null(r$pct))
          xt[[r$party_code]] <- (if (is.null(xt[[r$party_code]])) 0 else xt[[r$party_code]]) + r$pct
      diff <- list()
      for (k in names(head_)) {
        o <- if (is.null(xt[[k]])) 0 else xt[[k]]
        if (abs(head_[[k]] - o) > 0.05) diff[[k]] <- c(pyround(head_[[k]], 2), pyround(o, 2))
      }
      questions <- x$questions; options <- x$options; results <- x$results
      status <- "auto"
      if (length(xt)) head_ <- lapply(xt, pyround, 4)   # Ipsos's own definition: party count over 'Total voting (sub-base)'
      note <- paste0("Crosstabs read from positioned text fragments of the rotated PDF (weighted counts); percentages ",
                     "recomputed: parties over 'Total voting (sub-base)', other answers over weighted total. Counts are ",
                     "printed as whole numbers, so small cells can differ from Ipsos's printed % by 1pt. ",
                     "First column is the unweighted total. Group names assigned from column labels. ",
                     if (length(x$problems)) sprintf("Rows skipped: %s. ", py_repr_list(x$problems)) else "",
                     if (length(diff)) sprintf("Headline uses the sub-base; the quick Total-column sum differs by up to %.2fpt (%s).",
                                               max(vapply(diff, function(z) abs(z[1] - z[2]), 0)), py_tuple_dict(diff))
                     else "Headline cross-check OK.")
    }
    hd <- questions[[length(questions)]]$base_text
    poll <- new_poll(
      PID, poll_id = poll_id, fieldwork_start = iso(d$start), fieldwork_end = iso(d$end), fieldwork_text = fw,
      published_date = meta$published_at, mode = "online_probability_panel", panel_provider = "Ipsos KnowledgePanel",
      sample_size_total = if (!is.null(nbase)) as.integer(gsub(",", "", nbase[2], fixed = TRUE)) else NULL,
      sample_size_vi_weighted = denom, headline_table_ref = "V1AB/V2",
      headline_definition_text = hd, headline_method = "squeeze_then_exclude", turnout_text = hd,
      source_page_url = meta$page_url, tables_url = meta$url, raw_file = meta$path,
      raw_sha256 = meta$sha256, scraper = SCRAPER, extraction_status = status, notes = note)
    list(poll = poll, questions = questions, options = options, results = results,
         headline = lapply(names(head_), function(k) list(poll_id = poll_id, party_code = k, pct_from_tables = head_[[k]])))
  }
  environment()
})
