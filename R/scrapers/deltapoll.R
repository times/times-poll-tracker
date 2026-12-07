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

  P <- "£"
  v <- function(g, l) c(g, l)
  VOCAB <- list(   # Deltapoll crossbreak labels (squashed form -> (group, label))
    "Male" = v("Gender", "Male"), "Female" = v("Gender", "Female"),
    "18to24" = v("Age", "18 to 24"), "25to34" = v("Age", "25 to 34"), "35to54" = v("Age", "35 to 54"),
    "55to64" = v("Age", "55 to 64"), "65+" = v("Age", "65+"),
    "GenerationZ" = v("Generation", "Generation Z"), "GenZ" = v("Generation", "Generation Z"),
    "Millennials" = v("Generation", "Millennials"), "Mille-nnials" = v("Generation", "Millennials"),
    "GenerationX" = v("Generation", "Generation X"), "GenX" = v("Generation", "Generation X"),
    "BabyBoomers" = v("Generation", "Baby Boomers"),
    "London" = v("Region", "London"), "RestofSouth" = v("Region", "Rest of South"),
    "Midlands" = v("Region", "Midlands"), "North" = v("Region", "North"), "Wales" = v("Region", "Wales"),
    "Scotland" = v("Region", "Scotland"),
    "England(LocalElectionArea)" = v("Region", "England (Local Election Area)"),
    "England(Other)" = v("Region", "England (Other)"),
    "NotUniversity" = v("Education", "Not University"), "University" = v("Education", "University"),
    "Remain" = v("EU Ref Vote", "Remain"), "Leave" = v("EU Ref Vote", "Leave"),
    "Con" = v("GE 2024 Vote", "Con"), "Lab" = v("GE 2024 Vote", "Lab"), "LibDem" = v("GE 2024 Vote", "Lib Dem"),
    "Reform" = v("GE 2024 Vote", "Reform"), "ABC1" = v("Social Grade", "ABC1"), "C2DE" = v("Social Grade", "C2DE"),
    "Green" = v("GE 2024 Vote", "Green"), "Other" = v("GE 2024 Vote", "Other"),
    "Conservative" = v("GE 2024 Vote", "Con"), "Labour" = v("GE 2024 Vote", "Lab"), "ReformUK" = v("GE 2024 Vote", "Reform"),
    "White" = v("Ethnicity", "White"), "Non-White" = v("Ethnicity", "Non-White"))
  VOCAB[[paste0("Under", P, "14k")]] <- v("Income", paste0("Under ", P, "14k"))
  VOCAB[[paste0(P, "14kto", P, "21k")]] <- v("Income", paste0(P, "14k to ", P, "21k"))
  VOCAB[[paste0(P, "21kto", P, "34k")]] <- v("Income", paste0(P, "21k to ", P, "34k"))
  VOCAB[[paste0(P, "34kto", P, "48k")]] <- v("Income", paste0(P, "34k to ", P, "48k"))
  VOCAB[[paste0("Morethan", P, "48k")]] <- v("Income", paste0("More than ", P, "48k"))
  # group headings can be printed among the labels; skipped when matching
  SKIP <- c("Generation", "EURefVote", "GE2024Vote", "Region", "SocialGrade", "VotingIntention", "Education", "Gender", "Age")
  # group headings printed above the column labels
  GROUP_HEADS <- c("Gender", "Age", "Generation", "EU Ref Vote", "GE 2024 Vote", "Region", "Social Grade",
                   "Voting Intention", "Education")
  PARTY_LABELS <- c("Con", "Lab", "Lib Dem", "Reform", "Green", "Other")
  by_len <- function(k) k[order(-nchar(k), method = "radix")]
  KEYS_VOCAB <- by_len(names(VOCAB))
  KEYS_ALL <- by_len(c(names(VOCAB), SKIP))

  ROW <- "^([A-Za-z][A-Za-z ’'()]*?)\\s*((?:\\d+%?\\s*)+)$"   # % absent in 2024 PDFs
  NUMS <- "^(?:\\d+\\s+)*\\d+$"
  SAMPLE_W <- "^(Weighted Sample|All GB Adults|All Adults in Great Britain[^\\d]*?|Vote(?: \\(Weighted N\\))?)\\s*(\\d[\\d ]*)$"
  SAMPLE_U <- "^(Unweighted[^\\d]*?Sample)\\s*(\\d[\\d ]*)$"
  CNT_ROW <- "^[^\\d%]*?\\s*(\\d+(?:\\s+\\d+){2,})$"
  is_sample <- function(l) grepl(SAMPLE_W, l, perl = TRUE) | grepl(SAMPLE_U, l, perl = TRUE)
  ints <- function(s) as.numeric(strsplit(py_strip(s), "\\s+", perl = TRUE)[[1]])

  discover <- function(since) {
    page <- 1; seen <- character(0); out <- list(); page_date <- NULL
    sdate <- function(link) {
      m <- re_search("(\\d{6})", basename_url(sub("/+$", "", link)))
      if (is.null(m)) NA_character_ else sprintf("20%s-%s-%s", substr(m[2], 1, 2), substr(m[2], 3, 4), substr(m[2], 5, 6))
    }
    flat <- function(h) html_unescape(gsub("\\s+", " ", gsub("<[^>]+>", " ", h, perl = TRUE), perl = TRUE))
    repeat {
      url <- if (page == 1) LIB else sprintf("%s/page/%d", LIB, page)
      h <- tryCatch(resp_body_string(http_get(url)), error = function(e) NULL)
      if (is.null(h)) return(out)
      links <- unique(regex_all('href="(https://deltapoll\\.co\\.uk/polls/[^"]+)"', h))
      if (!length(links)) return(out)
      dates <- na.omit(vapply(links, sdate, "", USE.NAMES = FALSE))
      if (length(dates) && max(dates) < since) return(out)   # a whole page older than the start date: done
      for (link in links) {
        slug <- basename_url(sub("/+$", "", link))
        sd <- sdate(link)
        if (!is.na(sd) && sd < since) next
        if (link %in% seen) next
        seen <- c(seen, link)
        ph <- tryCatch(resp_body_string(http_get(link)), error = function(e) { cat(sprintf("  deltapoll: could not open %s: %s\n", link, conditionMessage(e))); NULL })
        if (is.null(ph)) next
        txt <- flat(ph)
        tags <- re_search("Tags\\s+(.+?)\\s+Client", txt)
        tags <- if (is.null(tags)) NULL else tags[2]
        if (!(grepl("(?i)^(voteint|vi-)", slug, perl = TRUE) ||
              grepl("(?i)voting intention|politics|labour|burnham|election", if (is.null(tags)) "" else tags, perl = TRUE))) next
        pdf <- regex_all('href="([^"]+\\.pdf)"', ph)
        if (!length(pdf)) { cat(sprintf("  deltapoll: no PDF on %s\n", link)); next }
        pub <- re_search("Date Published\\s+(\\d{2})/(\\d{2})/(\\d{4})", txt)
        pub <- if (is.null(pub)) NULL else sprintf("%s-%s-%s", pub[4], pub[3], pub[2])
        client <- re_search("Client\\s+(.+?)\\s+Methodology", txt)
        meth <- re_search("Methodology\\s+(.+?)\\s+Download PDF", txt)
        up <- re_search("/uploads/(\\d{4})/(\\d{2})/", pdf[1])
        if (!is.null(up)) {   # 'Date Published' on the page can precede fieldwork; the upload month can't
          first <- as.Date(sprintf("%s-%s-01", up[2], up[3]))
          bound <- iso(seq(first, by = "month", length.out = 2)[2] - 1)
          page_date <- pub; pub <- bound
        }
        if (!is.null(pub) && pub < since) next
        m <- list(url = pdf[1], page_url = link, published_at = pub, page_date = page_date, tags = tags,
                  client = if (is.null(client)) NULL else py_strip(client[2]),
                  method = if (is.null(meth)) NULL else py_strip(meth[2]))
        out[[length(out) + 1]] <- m
      }
      page <- page + 1   # the library isn't in date order, so walk every page
    }
  }

  # greedy match of a squashed header string against keys; unknown text -> NULL (strict) or skipped
  greedy <- function(sq, keys, strict) {
    out <- character(0); i <- 1; n <- nchar(sq)
    while (i <= n) {
      rest <- substring(sq, i)
      k <- keys[startsWith(rest, keys)][1]
      if (is.na(k)) { if (strict) return(NULL); i <- i + 1; next }
      out <- c(out, k); i <- i + nchar(k)
    }
    out
  }

  # Column labels of a crossbreak table, from the words above each column of the first sample row.
  # Returns a list of c(group, label) for the break columns (Total excluded), or list() if any column
  # can't be read. With assign_heads, party-name columns take their group ('GE 2024 Vote' or
  # 'Voting Intention') from the group headings, in the order those are printed.
  header_cols <- function(pg, strict, assign_heads) {
    L <- pg$lines; W <- pg$words
    fw <- which(grepl("Fieldwork:", L$text, fixed = TRUE))[1]
    if (is.na(fw)) return(list())
    after <- seq_len(nrow(L)) > fw
    sl <- which(after & (is_sample(L$text) | startsWith(L$text, "General Election")))[1]
    if (is.na(sl) || !is_sample(L$text[sl])) return(list())
    nw <- W[W$line == L$id[sl] & W$num, ]
    if (nrow(nw) < 2) return(list())
    cx <- nw$x + nw$width / 2
    hw <- W[W$line %in% L$id[after & seq_len(nrow(L)) < sl], ]
    hw <- hw[hw$x + hw$width >= cx[1] - (cx[2] - cx[1]) / 2, ]     # drop the row-label area on the left
    if (!("Total" %in% hw$text)) return(list())
    ty <- hw$y[hw$text == "Total"][1]
    # spreadsheet column letters (a run of 3+ words like L, M, ... AA, AB on one line)
    letter <- grepl("^[A-Z]{1,2}$", hw$text, perl = TRUE) & hw$text != "UK"
    drop <- rep(FALSE, nrow(hw))
    for (ln in unique(hw$line)) {
      k <- which(hw$line == ln); r <- rle(letter[k]); e <- cumsum(r$lengths); s <- e - r$lengths + 1
      for (q in which(r$values & r$lengths >= 3)) drop[k[s[q]:e[q]]] <- TRUE
    }
    hw <- hw[!drop, ]
    # group headings: the top header line, when it sits above 'Total' (labels can start above it too)
    is_head <- hw$line == min(hw$line) & hw$y < ty - 2
    head_w <- hw[is_head, ]
    lab_w <- hw[!is_head & hw$text != "Total", ]
    # group headings: phrases of closely spaced words on the heading lines
    heads <- character(0)
    for (ln in unique(head_w$line)) {
      k <- head_w[head_w$line == ln, ]; k <- k[order(k$x), ]
      gap <- c(Inf, k$x[-1] - (k$x + k$width)[-nrow(k)])
      ph <- split(k$text, cumsum(gap > 8))
      heads <- c(heads, vapply(ph, paste, "", collapse = " "))
    }
    heads <- heads[heads %in% GROUP_HEADS]
    if (!nrow(lab_w)) return(list())
    col <- vapply(lab_w$x + lab_w$width / 2, function(c) which.min(abs(cx[-1] - c)), 1L)
    out <- list()
    for (j in seq_len(length(cx) - 1)) {
      k <- lab_w[col == j, ]
      if (!nrow(k)) return(list())
      k <- k[order(k$y, k$x), ]
      sq <- gsub("\\s+", "", paste(k$text, collapse = ""), perl = TRUE)
      m <- greedy(sq, if (strict) KEYS_ALL else KEYS_VOCAB, strict)
      m <- m[m %in% names(VOCAB)]
      if (length(m) != 1) return(list())
      out[[j]] <- VOCAB[[m]]
    }
    if (assign_heads) {
      party_groups <- heads[heads %in% c("GE 2024 Vote", "Voting Intention")]
      run <- 0; prev_party <- FALSE
      for (j in seq_along(out)) {
        is_party <- out[[j]][2] %in% PARTY_LABELS
        if (is_party && !prev_party) run <- run + 1
        if (is_party && length(party_groups)) out[[j]][1] <- party_groups[min(run, length(party_groups))]
        prev_party <- is_party
      }
    }
    out
  }

  # VI blocks on a page: list(q, rows, excl) in order. A block starts after an '[Excluding ...]' line
  # (or a 'Voting Intention' / '... vote for?' line); its question text is the text since the previous
  # block, leaving out the column header and sample rows.
  blocks_ <- function(lines, skip = integer(0)) {
    blocks <- list(); i <- 1; prev_end <- 1
    starts <- function(k) {
      l <- lines[k]; nxt <- if (k < length(lines)) lines[k + 1] else ""
      grepl(ROW, nxt, perl = TRUE) && (startsWith(l, "[Excluding") || grepl("Voting Intention", l, fixed = TRUE) ||
                                         endsWith(py_strip(l), "vote for?"))
    }
    while (i <= length(lines)) {
      if (starts(i)) {
        idx <- setdiff(seq_len(i - 1)[seq_len(i - 1) >= prev_end], skip)
        ql <- lines[idx]
        # a sample row's label can name the population ('All Adults ... Who Intend to Vote if ...'): keep that text
        pop <- grepl(SAMPLE_W, ql, perl = TRUE) & startsWith(ql, "All ")
        ql[pop] <- py_strip(sub("[\\d ]+$", "", ql[pop], perl = TRUE))
        ql <- ql[pop | !(is_sample(ql) | grepl(NUMS, ql, perl = TRUE) | grepl("^[% ]+$", ql, perl = TRUE) |
                   grepl("^(Deltapoll Survey|Sample|New Sample|Fieldwork|New Fieldwork|Prepared)", ql, perl = TRUE))]
        rows <- list(); j <- i + 1
        while (j <= length(lines) && grepl(ROW, lines[j], perl = TRUE) && !is_sample(lines[j])) {
          m <- re_search(ROW, lines[j])
          rows[[length(rows) + 1]] <- list(label = py_strip(m[2]), vals = as.numeric(regex_all("(\\d+)", m[3])),
                                            pct = grepl("%", m[3], fixed = TRUE))
          j <- j + 1
        }
        blocks[[length(blocks) + 1]] <- list(q = py_strip(paste(ql, collapse = " ")), rows = rows,
                                             excl = if (startsWith(lines[i], "[")) lines[i] else NULL)
        prev_end <- j; i <- j
      } else i <- i + 1
    }
    blocks
  }

  header_lines <- function(lines) {   # lines between 'Fieldwork:' and the first sample row
    fw <- which(grepl("Fieldwork:", lines, fixed = TRUE))[1]
    if (is.na(fw)) return(integer(0))
    sl <- which(seq_along(lines) > fw & (is_sample(lines) | startsWith(lines, "General Election")))[1]
    if (is.na(sl)) integer(0) else seq_len(sl - 1)[seq_len(sl - 1) > fw]
  }

  res <- function(poll_id, col, lab, v, a, w, ref = "GEVI", stage = "vi_headline_derived") {
    r <- list(poll_id = poll_id, question_ref = ref, table_base = stage, break_var = col[1], break_label = col[2],
              break_std = break_std(col[1], col[2]), option_label = lab)
    r <- pyset(r, "party_code", or_null(party_code1(lab)))
    r$pct <- v
    r <- pyset(r, "n_weighted", NULL)
    r <- pyset(r, "n_unweighted_col", or_null(a))
    pyset(r, "n_weighted_col", or_null(w))
  }

  parse <- function(path, meta) {
    lay <- pdf_layout(path)
    lines_of <- function(p) lay[[p]]$lines$text
    if (!length(lay) || !grepl("Voting Intention", paste(lines_of(1), collapse = "\n"), fixed = TRUE)) return(NULL)
    lines0 <- lines_of(1); p0 <- paste(lines0, collapse = "\n")
    fw <- py_strip(re_search("Fieldwork:\\s*(.+)", p0)[2])
    d <- parse_fieldwork(fw, default_year = as.integer(substr(if (is.null(meta$published_at)) "2026" else meta$published_at, 1, 4)))
    n <- re_search("Sample [Ss]ize:\\s*([\\d,]+)\\s+[Aa]dults in (?:the )?(.+)", p0)
    client <- re_search("Prepared by Deltapoll for (?:the )?(.+)", p0)
    poll_id <- sprintf("%s-%s", PID, iso(d$end))

    blocks <- blocks_(lines0, skip = header_lines(lines0))
    # keep only Westminster VI tables (a US-election or leader question can sit under a
    # 'Voting Intention' crossbreak heading)
    blocks <- Filter(function(bk) length(intersect(party_code(vapply(bk$rows, `[[`, "", "label")),
                                                   c("CON", "LAB", "LD", "REF", "GRN"))) >= 3, blocks)
    if (!length(blocks) || !length(blocks[[1]]$rows)) return(NULL)
    cols_hdr <- header_cols(lay[[1]], strict = FALSE, assign_heads = FALSE)
    sw <- lapply(regmatches(lines0, regexec(SAMPLE_W, lines0, perl = TRUE)), function(m) if (length(m)) ints(m[3]))
    sw <- Filter(Negate(is.null), sw)
    su <- lapply(regmatches(lines0, regexec(SAMPLE_U, lines0, perl = TRUE)), function(m) if (length(m)) ints(m[3]))
    su <- Filter(Negate(is.null), su)
    results <- list(); options <- list(); questions <- list(); head_ <- list(); notes <- character(0)
    for (bi in seq_along(blocks)) {
      bk <- blocks[[bi]]
      ref <- if (bi == 1) "GEVI" else sprintf("GEVI_ALT%d", bi - 1)
      stage <- if (bi == 1) "vi_headline_derived" else "vi_hypothetical"
      nvals <- length(bk$rows[[1]]$vals)
      cols <- if (length(cols_hdr) == nvals - 1) c(list(c("Total", "Total")), cols_hdr) else NULL
      if (is.null(cols)) {
        cols <- list(c("Total", "Total"))
        notes <- c(notes, sprintf("%s: %d crossbreak columns not matched to labels (%d found); Total only", ref, nvals - 1, length(cols_hdr)))
      }
      a <- if (bi <= length(su)) su[[bi]] else rep(NA_real_, nvals)
      w <- if (bi <= length(sw)) sw[[bi]] else rep(NA_real_, nvals)
      qtext <- bk$q
      k <- regexpr("If there were", qtext, fixed = TRUE)
      if (k > 0) { qbase <- substr(qtext, 1, k - 1); qword <- py_strip(substring(qtext, k)) }
      else { qbase <- qtext; qword <- qtext }
      excl <- bk$excl
      q <- list(poll_id = poll_id, question_ref = ref, stage = stage)
      q <- pyset(q, "wording", if (bi == 1 || !nzchar(qword)) NULL else qword)
      q <- pyset(q, "population_text", if (nzchar(py_strip(qbase))) py_strip(qbase) else NULL)
      q$base_text <- if (!is.null(excl)) gsub("^[][]+|[][]+$", "", excl, perl = TRUE) else "All adults in GB who intend to vote (no exclusion note printed)"
      q$order_in_questionnaire <- as.integer(bi)
      questions[[bi]] <- q
      for (pos in seq_along(bk$rows)) {
        lab <- bk$rows[[pos]]$label; vals <- bk$rows[[pos]]$vals
        code <- party_code1(lab)
        options[[length(options) + 1]] <- pyset(list(poll_id = poll_id, question_ref = ref, position = pos, label = lab),
                                                "party_code", or_null(code))
        for (j in seq_len(min(length(cols), length(vals), length(a), length(w))))
          results[[length(results) + 1]] <- res(poll_id, cols[[j]], lab, vals[j], a[j], w[j], ref, stage)
        if (bi == 1 && !(code %in% c("DK", "WNV", "REFUSED"))) {
          key <- if (is.na(code)) "\001" else code
          head_[[key]] <- (if (is.null(head_[[key]])) 0 else head_[[key]]) + vals[1]
        }
      }
    }
    order <- vapply(blocks[[1]]$rows, `[[`, "", "label")
    # later pages: a Total column plus break columns, the options in the same order as page 1
    for (pg in seq_along(lay)[-1]) {
      lines <- lines_of(pg)
      if (!grepl("General Election Voting Intention", paste(lines, collapse = "\n"), fixed = TRUE)) next
      bl <- blocks_(lines, skip = header_lines(lines))
      # one VI table with page 1's options and a Total plus 2+ break columns (percentages)
      if (length(bl) != 1 || !identical(vapply(bl[[1]]$rows, `[[`, "", "label"), order)) next
      pct <- lapply(bl[[1]]$rows, function(r) r$vals[-1])   # drop the Total column
      if (length(pct[[1]]) < 2 || !all(vapply(bl[[1]]$rows, `[[`, TRUE, "pct"))) next
      cnt <- lapply(Filter(function(m) length(m) > 0, regmatches(lines, regexec(CNT_ROW, lines, perl = TRUE))),
                    function(m) ints(m[2])[-1])
      cols <- header_cols(lay[[pg]], strict = TRUE, assign_heads = TRUE)
      if (!length(cols) || length(pct) != length(order) || any(lengths(pct) != length(cols))) {
        notes <- c(notes, sprintf("page %d: %d crossbreak columns, %d labels read; columns skipped", pg, length(pct[[1]]), length(cols)))
        next
      }
      if (length(cnt) >= 2) { a <- cnt[[2]]; w <- cnt[[1]] } else { a <- w <- rep(NA_real_, length(cols)) }
      for (r in seq_along(order))
        for (j in seq_len(min(length(cols), length(pct[[r]]), length(a), length(w))))
          results[[length(results) + 1]] <- res(poll_id, cols[[j]], order[r], pct[[r]][j], a[j], w[j])
    }
    w_n <- if (length(sw)) sw[[1]][1] else NULL
    u_n <- if (length(su)) su[[1]][1] else NULL
    mc <- if (is.null(meta$client)) "Internal" else meta$client
    cl <- if (!is.null(client)) py_strip(client[2]) else if (mc == "Internal") NULL else meta$client
    poll <- new_poll(
      PID, poll_id = poll_id, client = cl, commissioner_type = if (py_truthy(cl)) "media" else "self",
      fieldwork_start = iso(d$start), fieldwork_end = iso(d$end), fieldwork_text = fw,
      published_date = meta$published_at, pooled_waves = TRUE,
      geography_sampled = if (!is.null(n) && grepl("United Kingdom", n[3], fixed = TRUE)) "UK" else "GB", geography_vi_base = "GB",
      sample_size_total = if (!is.null(n)) as.integer(gsub(",", "", n[2], fixed = TRUE)) else NULL,
      sample_size_vi_unweighted = u_n, sample_size_vi_weighted = w_n,
      weighting_text = meta$method, headline_table_ref = "GEVI",
      headline_definition_text = "Excluding 'Don't know' and 'Would not vote'", headline_method = "pooled_waves_exclude_dk",
      methodology_text = meta$method, source_page_url = meta$page_url, tables_url = meta$url,
      raw_file = meta$path, raw_sha256 = meta$sha256, scraper = SCRAPER,
      notes = py_strip(paste0(
        "Headline-only tables (whole numbers); raw question wording and option list not published; ",
        "Restore Britain not shown separately (in Other). ",
        if (py_truthy(w_n) && py_truthy(u_n) && w_n > u_n * 1.05)
          sprintf("Weighted base %.0f vs unweighted %.0f: Deltapoll blends earlier waves into each poll. ", w_n, u_n) else "",
        if (length(blocks) > 1) sprintf("%d hypothetical VI table(s) stored separately. ", length(blocks) - 1) else "",
        paste(notes, collapse = "; "))))
    list(poll = poll, questions = questions, options = options, results = results,
         headline = lapply(names(head_), function(k) list(poll_id = poll_id, party_code = if (k == "\001") NULL else k,
                                                          pct_from_tables = head_[[k]])))
  }
  environment()
})
