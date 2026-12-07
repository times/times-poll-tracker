# Survation national voting intention (UK-wide incl. Northern Ireland).
#
# Discovery: WordPress media API, files Survation_VI_YYYY-MM-DD_Tables*.xlsx. Tables are stacked in one
# 'Tables' sheet with Table_ codes; the Contents sheet lists them. The published headline is UK-wide; a GB
# figure is recomputed from the nation columns (Total minus Northern Ireland, on weighted counts) and
# stored as pct_gb.

survation <- local({
  PID <- "survation"
  SCRAPER <- "survation@0.1"
  MEDIA <- "https://www.survation.com/wp-json/wp/v2/media?per_page=100&page=%d&after=%sT00:00:00&_fields=id,date,source_url"
  # file names are inconsistent, so all xlsx are considered except clearly non-national ones; parse()
  # keeps only UK/GB samples with a Westminster VI table
  EXCLUDE <- paste0("(?i)members|mrp|workbook|scot|holyrood|senedd|wales|welsh|london|mayor|diffley|",
                    "constituenc|seat|council|_NI_|northern.?ireland")

  discover <- function(since) {
    page <- 1; out <- list()
    repeat {
      r <- http_get(sprintf(MEDIA, page, since))
      items <- tryCatch(resp_body_json(r), error = function(e) NULL)
      if (!is.list(items) || !length(items) || !is.null(names(items))) return(out)
      for (it in items) {
        u <- it$source_url; name <- basename_url(u)
        if (endsWith(tolower(name), ".xlsx") && !grepl(EXCLUDE, name, perl = TRUE))
          out[[length(out) + 1]] <- list(url = u, page_url = "https://www.survation.com/archive/", published_at = substr(it$date, 1, 10))
      }
      tp <- suppressWarnings(as.integer(resp_header(r, "X-WP-TotalPages"))); if (is.na(tp)) tp <- 1
      if (page >= tp) return(out)
      page <- page + 1
    }
  }

  # the first cell among the 11 after the cell reading `key` that satisfies pred
  after <- function(cl, key, pred) {
    i <- which(vapply(cl, function(c) is.character(c) && tolower(py_strip(c)) == key, TRUE))
    if (!length(i)) return(NULL)
    for (c in cl[seq(i[1] + 1, length.out = 11)][seq_len(max(0, min(11, length(cl) - i[1])))]) if (pred(c)) return(c)
    NULL
  }

  parse <- function(path, meta) {
    wb <- xl_open(path); on.exit(xl_close(wb))
    if (!("Tables" %in% wb$sheets)) return(NULL)
    cl <- sheet_cells(xl_sheet(wb, wb$sheets[1]))
    texts <- vapply(Filter(is.character, cl), py_strip, "")
    fw <- after(cl, "fieldwork dates", function(c) is.character(c) && grepl("\\d", c, perl = TRUE) && grepl("[A-Za-z]{3}", c))
    if (is.null(fw)) stop("no fieldwork dates")
    d <- parse_fieldwork(fw, default_year = as.integer(substr(meta$published_at, 1, 4)))
    if (is.null(d)) stop(sprintf("no dates in %s", fw))
    n <- after(cl, "sample size", function(c) is.numeric(c) || is.logical(c))
    pop <- after(cl, "population sampled", function(c) is.character(c) && grepl("(?i)aged|adults|residents|18\\+", c, perl = TRUE))
    if (!py_truthy(pop) || !grepl("\\b(UK|GB|Great Britain|United Kingdom)\\b", pop, perl = TRUE) ||
        grepl("(?i)Scotland|Wales|London|constituenc|members", pop, perl = TRUE)) return(NULL)   # not a national adult sample
    poll_id <- sprintf("%s-%s", PID, iso(d$end))
    name <- basename_url(meta$url)
    own <- grepl("(?i)^Survat?ion_", name, perl = TRUE)
    client <- if (own) NULL else strsplit(name, "[_-]", perl = TRUE)[[1]][1]

    S <- xl_sheet(wb, "Tables")
    tables <- parse_stacked(S, function(S, i) S$type[i, 1] == "s" && startsWith(S$str[i, 1], "Table_"))
    titles <- vapply(tables, function(t) t$title, "")
    vi_i <- which(grepl("(?i)for which party", titles, perl = TRUE))
    to_i <- which(grepl("(?i)how likely would you be to vote", titles, perl = TRUE) & !grepl("(?i)for which party", titles, perl = TRUE))
    if (!length(vi_i)) return(NULL)
    rem <- vi_i[vapply(vi_i, function(k) any(grepl("removed", tables[[k]]$texts, fixed = TRUE)), TRUE)]
    hl_i <- if (length(rem)) rem[1] else vi_i[length(vi_i)]
    plan <- c(lapply(head(to_i, 1), function(k) list(k, "turnout")), lapply(head(vi_i, 1), function(k) list(k, "vi_first")),
              lapply(setdiff(vi_i[-1], hl_i), function(k) list(k, "vi_turnout_filtered")), list(list(hl_i, "vi_headline_derived")))
    questions <- list(); options <- list(); results <- list()
    for (order in seq_along(plan)) {
      t <- tables[[plan[[order]][[1]]]]; stage <- plan[[order]][[2]]
      m <- regmatches(t$title, regexec("(?s)^(Table_\\w+)\\.\\s*(.*)", t$title, perl = TRUE))[[1]]
      if (length(m)) { ref <- m[2]; wording <- py_strip(m[3]) } else { ref <- substr(t$title, 1, 40); wording <- t$title }
      b <- t$texts[startsWith(tolower(t$texts), "base")]
      questions[[order]] <- list(poll_id = poll_id, question_ref = ref, stage = stage,
                                 wording = if (stage == "vi_headline_derived") NULL else wording,
                                 base_text = if (length(b)) b[1] else NULL, order_in_questionnaire = order)
      rec <- stacked_to_records(poll_id, ref, stage, t)
      options <- c(options, rec$options); results <- c(results, rec$results)
    }
    # headline as published (UK) and re-based to GB
    hl <- tables[[hl_i]]
    labels <- vapply(hl$columns, function(c) c$break_label, "")
    ni <- match("Northern Ireland", labels)
    nw <- hl$n_weighted
    head_ <- list()
    for (o in hl$options) {
      code <- party_code1(o$label)
      if (is.na(code) || code %in% c("DK", "WNV", "REFUSED")) next
      if (is.null(o$pct)) stop("headline option without percentages")
      uk <- o$pct[1]
      gb <- NULL
      if (!is.na(ni) && length(o$count) && length(nw)) {
        z <- function(x) if (is.na(x)) 0 else x
        gb <- pyround((o$count[1] - z(o$count[ni])) / (nw[1] - z(nw[ni])) * 100, 4)
      }
      head_[[length(head_) + 1]] <- list(poll_id = poll_id, party_code = code, pct_from_tables = or_null(uk), pct_gb = gb)
    }
    nn <- if (is.null(n)) NA else as.numeric(n)
    big <- !is.na(nn) && nn != 0 && nn >= 5000      # e.g. the 38 Degrees MRP: raw tables of an MRP fieldwork
    campaign <- !is.null(client) && nzchar(client) && grepl("(?i)38D|38Degrees|campaign|union|party", client, perl = TRUE)
    lastq <- questions[[length(questions)]]
    poll <- new_poll(
      PID, poll_id = poll_id, client = client,
      commissioner_type = if (own) "self" else if (campaign) "campaign" else "other",
      poll_type = if (big) "mrp" else "standard_vi",
      fieldwork_start = iso(d$start), fieldwork_end = iso(d$end),
      fieldwork_text = fw, published_date = meta$published_at,
      geography_sampled = if (grepl("UK", pop, fixed = TRUE)) "UK" else "GB", geography_vi_base = "UK",
      sample_size_total = if (!is.na(nn) && nn != 0) as.integer(trunc(nn)) else NULL,
      sample_size_vi_unweighted = if (length(hl$n_unweighted)) as.integer(trunc(hl$n_unweighted[1])) else NULL,
      sample_size_vi_weighted = if (length(hl$n_weighted)) or_null(hl$n_weighted[1]) else NULL,
      weighting_text = find_text(texts, "^Data were weighted by"),
      turnout_text = find_text(texts, "likelihood to vote was then used"),
      dk_text = find_text(texts, "undecided.*removed"),
      headline_table_ref = lastq$question_ref, headline_definition_text = lastq$base_text,
      headline_method = "ltv_weighted_exclude_dk", methodology_text = paste(texts, collapse = "\n"),
      bpc_statement = find_text(texts, "British Polling Council"),
      source_page_url = meta$page_url, tables_url = meta$url, raw_file = meta$path,
      raw_sha256 = meta$sha256, scraper = SCRAPER,
      notes = paste0(if (big) "Large sample (n>=5000), treated as MRP fieldwork; these are the raw tables, not the MRP headline. " else "",
                     if (!is.na(ni)) paste("Published headline is UK-wide incl. Northern Ireland; pct_gb recomputed from weighted counts",
                                           "excluding the Northern Ireland column.")
                     else "Published headline is UK-wide; no Northern Ireland column found to re-base to GB."))
    list(poll = poll, questions = questions, options = options, results = results, headline = head_)
  }
  environment()
})
