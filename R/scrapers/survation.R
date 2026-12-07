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
  EXCLUDE <- str_c("(?i)members|mrp|workbook|scot|holyrood|senedd|wales|welsh|london|mayor|diffley|",
                   "constituenc|seat|council|_NI_|northern.?ireland")

  discover <- function(since) {
    wp_items(~ sprintf(MEDIA, .x, since)) %>%
      keep(~ str_ends(str_to_lower(basename_url(.x$source_url)), ".xlsx") && !str_detect(basename_url(.x$source_url), EXCLUDE)) %>%
      map(~ list(url = .x$source_url, page_url = "https://www.survation.com/archive/", published_at = str_sub(.x$date, 1, 10)))
  }

  # the first cell among the 11 after the cell reading `key` that satisfies pred
  after <- function(cl, key, pred) {
    i <- detect_index(cl, ~ is.character(.x) && str_to_lower(trim(.x)) == key)
    if (!i) return(NULL)
    cl[i + seq_len(min(11, length(cl) - i))] %>% detect(pred)
  }

  # headline shares as published (UK-wide) and re-based to GB: Total minus the Northern Ireland column,
  # on weighted counts
  headline_uk_gb <- function(hl, poll_id) {
    ni <- match("Northern Ireland", map_chr(hl$columns, "break_label"))
    nw <- hl$n_weighted
    hl$options %>%
      keep(~ !party_code1(.x$label) %in% c(NA, "DK", "WNV", "REFUSED")) %>%
      map(function(o) {
        if (is.null(o$pct)) stop("headline option without percentages")
        gb <- if (!is.na(ni) && length(o$count) && length(nw)) {
          round_to((o$count[1] - coalesce(o$count[ni], 0)) / (nw[1] - coalesce(nw[ni], 0)) * 100, 4)
        }
        list(poll_id = poll_id, party_code = party_code1(o$label), pct_from_tables = or_null(o$pct[1]), pct_gb = gb)
      })
  }

  parse <- function(path, meta) {
    wb <- xl_open(path); on.exit(xl_close(wb))
    if (!"Tables" %in% wb$sheets) return(NULL)
    cl <- sheet_cells(xl_sheet(wb, wb$sheets[1]))
    texts <- cl %>% keep(is.character) %>% map_chr(trim)
    fw <- after(cl, "fieldwork dates", ~ is.character(.x) && str_detect(.x, "\\d") && str_detect(.x, "[A-Za-z]{3}"))
    if (is.null(fw)) stop("no fieldwork dates")
    d <- parse_fieldwork(fw, default_year = as.integer(str_sub(meta$published_at, 1, 4)))
    if (is.null(d)) stop(sprintf("no dates in %s", fw))
    n <- after(cl, "sample size", ~ is.numeric(.x) || is.logical(.x))
    pop <- after(cl, "population sampled", ~ is.character(.x) && str_detect(.x, "(?i)aged|adults|residents|18\\+"))
    if (!has_value(pop) || !str_detect(pop, "\\b(UK|GB|Great Britain|United Kingdom)\\b") ||
        str_detect(pop, "(?i)Scotland|Wales|London|constituenc|members")) return(NULL)   # not a national adult sample
    poll_id <- sprintf("%s-%s", PID, iso(d$end))
    name <- basename_url(meta$url)
    own <- str_detect(name, "(?i)^Survat?ion_")
    client <- if (own) NULL else str_split_i(name, "[_-]", 1)

    tables <- parse_stacked(xl_sheet(wb, "Tables"), function(S, i) S$type[i, 1] == "s" && str_starts(S$str[i, 1], "Table_"))
    titles <- map_chr(tables, "title")
    vi_i <- which(str_detect(titles, "(?i)for which party"))
    to_i <- which(str_detect(titles, "(?i)how likely would you be to vote") & !str_detect(titles, "(?i)for which party"))
    if (!length(vi_i)) return(NULL)
    # headline: the VI table with undecideds removed, else the last VI table
    removed <- keep(vi_i, ~ any(str_detect(tables[[.x]]$texts, "removed")))
    hl_i <- if (length(removed)) removed[1] else last(vi_i)
    plan <- bind_rows(tibble(k = head(to_i, 1), stage = "turnout"),
                      tibble(k = head(vi_i, 1), stage = "vi_first"),
                      tibble(k = setdiff(vi_i[-1], hl_i), stage = "vi_turnout_filtered"),
                      tibble(k = hl_i, stage = "vi_headline_derived")) %>%
      mutate(order = row_number())
    built <- pmap(plan, function(k, stage, order) {
      t <- tables[[k]]
      m <- str_match(t$title, "(?s)^(Table_\\w+)\\.\\s*(.*)")
      ref <- if (!is.na(m[1])) m[2] else str_sub(t$title, 1, 40)
      wording <- if (!is.na(m[1])) trim(m[3]) else t$title
      b <- t$texts[str_starts(str_to_lower(t$texts), "base")]
      rec <- stacked_to_records(poll_id, ref, stage, t)
      list(question = list(poll_id = poll_id, question_ref = ref, stage = stage,
                           wording = if (stage == "vi_headline_derived") NULL else wording,
                           base_text = if (length(b)) b[1] else NULL, order_in_questionnaire = order),
           options = rec$options, results = rec$results)
    })
    questions <- map(built, "question")
    hl <- tables[[hl_i]]
    has_ni <- "Northern Ireland" %in% map_chr(hl$columns, "break_label")
    nn <- if (is.null(n)) NA else as.numeric(n)
    big <- !is.na(nn) && nn != 0 && nn >= 5000      # e.g. the 38 Degrees MRP: raw tables of an MRP fieldwork
    campaign <- !is.null(client) && client != "" && str_detect(client, "(?i)38D|38Degrees|campaign|union|party")
    lastq <- last(questions)
    poll <- new_poll(
      PID, poll_id = poll_id, client = client,
      commissioner_type = if (own) "self" else if (campaign) "campaign" else "other",
      poll_type = if (big) "mrp" else "standard_vi",
      fieldwork_start = iso(d$start), fieldwork_end = iso(d$end),
      fieldwork_text = fw, published_date = meta$published_at,
      geography_sampled = if (str_detect(pop, "UK")) "UK" else "GB", geography_vi_base = "UK",
      sample_size_total = if (!is.na(nn) && nn != 0) as.integer(trunc(nn)) else NULL,
      sample_size_vi_unweighted = if (length(hl$n_unweighted)) as.integer(trunc(hl$n_unweighted[1])) else NULL,
      sample_size_vi_weighted = if (length(hl$n_weighted)) or_null(hl$n_weighted[1]) else NULL,
      weighting_text = find_text(texts, "^Data were weighted by"),
      turnout_text = find_text(texts, "likelihood to vote was then used"),
      dk_text = find_text(texts, "undecided.*removed"),
      headline_table_ref = lastq$question_ref, headline_definition_text = lastq$base_text,
      headline_method = "ltv_weighted_exclude_dk", methodology_text = str_c(texts, collapse = "\n"),
      bpc_statement = find_text(texts, "British Polling Council"),
      source_page_url = meta$page_url, tables_url = meta$url, raw_file = meta$path,
      raw_sha256 = meta$sha256, scraper = SCRAPER,
      notes = str_c(if (big) "Large sample (n>=5000), treated as MRP fieldwork; these are the raw tables, not the MRP headline. " else "",
                    if (has_ni) str_c("Published headline is UK-wide incl. Northern Ireland; pct_gb recomputed from weighted counts ",
                                      "excluding the Northern Ireland column.")
                    else "Published headline is UK-wide; no Northern Ireland column found to re-base to GB."))
    list(poll = poll, questions = questions, options = concat(map(built, "options")),
         results = concat(map(built, "results")), headline = headline_uk_gb(hl, poll_id))
  }
  environment()
})
