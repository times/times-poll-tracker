# Test sets: GB Westminster polls before the 2015, 2017, 2019 and 2024 elections, from Wikipedia.
#
#     Rscript R/testdata.R                      # fetch today's pages, write testdata/wiki_ge{year}_polls.csv
#     Rscript R/testdata.R --asof 2026-11-14    # rebuild from the pages archived on that day
#
# Used only to test averaging methods (how fast each registers the June 2024 narrowing). Not
# tracker data: no tables, no question wording. Source: Wikipedia, 'Opinion polling for the YEAR
# United Kingdom general election' pages (CC BY-SA 4.0), fetched page archived in data/raw.
# Wikipedia gives fieldwork dates only, so publication is assumed to be fieldwork end + 1 day.
# The table reading follows pandas.read_html (how the files were first built), so they rebuild identically.

source("R/common.R")
source("R/scrape.R")

ELECTIONS <- list(
  "2024" = list(start = "2023-07-01", right = c(Ref = "REF")),
  "2019" = list(start = "2019-01-01", right = c(Brx = "REF", UKIP = "OTH")),
  "2017" = list(start = "2016-09-01", right = c(UKIP = "REF")),
  "2015" = list(start = "2014-09-01", right = c(UKIP = "REF")))
BASE <- c(Con = "CON", Lab = "LAB", LD = "LD", SNP = "SNP", Grn = "GRN", PC = "PC", Others = "OTH", Chg = "OTH")
OUTDIR <- file.path(REPO, "testdata")
SHARES <- c("CON", "LAB", "LD", "SNP", "GRN", "REF", "PC", "OTH")

wiki_url <- function(year) sprintf("https://en.wikipedia.org/wiki/Opinion_polling_for_the_%s_United_Kingdom_general_election", year)

# ---------------------------------------------------------------- reading the HTML tables

# cell text: trimmed, then runs of newlines or 2+ spaces -> one space
cell_text <- function(node) str_replace_all(trim(xml_text(node)), "[\\r\\n]+|\\s{2,}", " ")
NA_STRINGS <- c("", "#N/A", "#N/A N/A", "#NA", "-1.#IND", "-1.#QNAN", "-NaN", "-nan", "1.#IND", "1.#QNAN",
                "<NA>", "N/A", "NA", "NULL", "NaN", "None", "n/a", "nan", "null")
NUM_RX <- "^[\\-\\+]?([0-9]+,|[0-9])*(\\.[0-9]*)?([0-9]?(E|e)\\-?[0-9]+)?$"
FLOAT_RX <- "^[-+]?([0-9]+\\.?[0-9]*|\\.[0-9]+)([eE][-+]?[0-9]+)?$"

# rows of a section -> text rows, rowspan/colspan copied as pandas does
expand_rows <- function(trs) {
  out <- list(); rem <- list()                       # remainder: list of (index, text, rows left)
  for (tr in trs) {
    texts <- character(0); nxt <- list(); index <- 0
    for (td in xml_find_all(tr, "./td|./th")) {
      while (length(rem) && rem[[1]]$i <= index) {
        p <- rem[[1]]; rem <- rem[-1]
        texts <- c(texts, p$text)
        if (p$n > 1) nxt[[length(nxt) + 1]] <- list(i = p$i, text = p$text, n = p$n - 1)
        index <- index + 1
      }
      text <- cell_text(td)
      rs <- suppressWarnings(as.integer(xml_attr(td, "rowspan"))); if (is.na(rs)) rs <- 1
      cs <- suppressWarnings(as.integer(xml_attr(td, "colspan"))); if (is.na(cs)) cs <- 1
      for (k in seq_len(cs)) {
        texts <- c(texts, text)
        if (rs > 1) nxt[[length(nxt) + 1]] <- list(i = index, text = text, n = rs - 1)
        index <- index + 1
      }
    }
    for (p in rem) {
      texts <- c(texts, p$text)
      if (p$n > 1) nxt[[length(nxt) + 1]] <- list(i = p$i, text = p$text, n = p$n - 1)
    }
    out[[length(out) + 1]] <- texts; rem <- nxt
  }
  while (length(rem)) {
    texts <- character(0); nxt <- list()
    for (p in rem) {
      texts <- c(texts, p$text)
      if (p$n > 1) nxt[[length(nxt) + 1]] <- list(i = p$i, text = p$text, n = p$n - 1)
    }
    out[[length(out) + 1]] <- texts; rem <- nxt
  }
  out
}

# a column as text: all-number columns print as numbers ("2003", or "2003.0" if any are decimal or
# missing), missing values as "nan"
column_text <- function(v) {
  na <- v %in% NA_STRINGS
  if (!any(!na) || !all(str_detect(v[!na], FLOAT_RX))) return(replace(v, na, "nan"))
  x <- suppressWarnings(as.numeric(v))
  if (!any(na) && !any(str_detect(v, "[.eE]"))) format(x, scientific = FALSE, trim = TRUE) else num_str(x)
}

# a table -> list(cols = first header row's names, data = character matrix of cell text), or NULL
# without a header
read_table <- function(tab) {
  body <- c(xml_find_all(tab, ".//tbody//tr"), xml_find_all(tab, "./tr"))
  all_th <- function(tr) all(xml_name(xml_find_all(tr, "./td|./th")) == "th")
  nh <- detect_index(body, negate(all_th)) - 1      # header rows: the leading rows of <th> only
  if (nh < 0) nh <- length(body)
  if (nh == 0) return(NULL)
  head <- expand_rows(body[seq_len(nh)])
  rows <- expand_rows(body[-seq_len(nh)]) %>%
    keep(~ length(.x) > 1 || (length(.x) == 1 && trim(.x) != ""))
  width <- max(lengths(c(head, rows)))
  pad <- function(r) c(r, rep("", width - length(r)))
  cols <- head %>%
    detect(~ any(.x != "")) %>%
    pad()
  if (!length(rows)) return(list(cols = cols, data = matrix("", 0, width)))
  m <- exec(rbind, !!!map(rows, pad))
  # thousands separators come out of anything that looks like a number
  hit <- str_detect(m, fixed(",")) & str_detect(trim(m), NUM_RX)
  m[hit] <- str_remove_all(m[hit], fixed(","))
  list(cols = cols, data = exec(cbind, !!!map(seq_len(width), ~ column_text(m[, .x]))))
}

# the visible tables of a page, <br> read as a line break
read_html_tables <- function(path) {
  doc <- read_file(path) %>%
    str_replace_all(regex("(<br\\b[^>]*>)", ignore_case = TRUE), "\\1\n") %>%
    charToRaw() %>%
    read_html(encoding = "UTF-8")
  hidden <- function(nodes) str_detect(str_remove_all(xml_attr(nodes, "style", default = ""), " "), fixed("display:none"))
  tabs <- xml_find_all(doc, "//table")
  tabs <- tabs[!hidden(tabs)]
  walk(tabs, function(t) {
    xml_remove(xml_find_all(t, ".//style"))
    styled <- xml_find_all(t, ".//*[@style]")
    xml_remove(styled[hidden(styled)])
  })
  map(tabs, read_table)
}

# ---------------------------------------------------------------- build

pct_of <- function(v) as.numeric(str_match(v, "^\\s*(\\d+(?:\\.\\d+)?)\\s*%")[, 2])

dates_of <- function(s, year) {
  s <- s %>%
    str_remove_all("\\[.*?\\]") %>%
    str_replace_all("[\u2013\u2014]", "-")
  tryCatch(parse_fieldwork(s, default_year = year), error = function(e) NULL)
}

# the polls in one Wikipedia table (tables run newest year first, so the i-th is year - i + 1)
table_polls <- function(t, tyear, mapping) {
  col <- function(name, default = "") {
    j <- match(name, t$cols)
    if (is.na(j)) rep(default, nrow(t$data)) else t$data[, j]
  }
  pcol <- t$cols[str_detect(t$cols, "ollster|organisation")][1]
  # each party's share: the sum of its columns, in the order mapping lists them
  shares <- map(set_names(SHARES), function(code) {
    present <- names(mapping)[mapping == code & names(mapping) %in% t$cols]
    if (!length(present)) return(rep(0, nrow(t$data)))
    reduce(present, function(acc, c) acc + coalesce(pct_of(col(c)), 0), .init = 0)
  })
  tibble(dates = t$data[, 1], area = col("Area", NA), client_col = col("Client", NA), n = col("Sample size"),
         raw = trim(str_remove_all(col(pcol), "\\[.*?\\]|\\s*Archived .*$"))) %>%
    bind_cols(as_tibble(shares)) %>%
    filter(raw != "", raw != "nan", !str_detect(str_to_lower(raw), "election"), !str_detect(raw, "MRP"),
           !"Area" %in% t$cols | area %in% c("GB", "UK"),
           LAB != 0, CON != 0) %>%
    mutate(has_client = "Client" %in% t$cols,
           pollster = if_else(has_client, raw, str_remove(raw, "/.*$")),
           client = case_when(has_client ~ client_col, str_detect(raw, "/") ~ str_remove(raw, "^[^/]*/"), .default = ""),
           dd = map(dates, dates_of, year = tyear)) %>%
    filter(!map_lgl(dd, is.null)) %>%
    mutate(start = map_vec(dd, "start"), end = map_vec(dd, "end"))
}

build <- function(year, asof) {
  cfg <- ELECTIONS[[as.character(year)]]
  url <- wiki_url(year)
  row <- archive("wikipedia_testset", str_c(url, "#asof=", asof),
                 filename = sprintf("wiki_ge%s_%s.html", year, asof), fetch_url = url)
  mapping <- c(BASE[setdiff(names(BASE), names(cfg$right))], cfg$right)
  mapping <- mapping[unique(c(names(BASE), names(cfg$right)))]      # BASE's columns first, then the new ones
  polls <- read_html_tables(file.path(REPO, row$path)) %>%
    compact() %>%
    keep(~ all(c("Lab", "Con") %in% .x$cols) && any(str_detect(.x$cols, "ollster|organisation")) && nrow(.x$data) > 100) %>%
    head(3) %>%
    imap(~ table_polls(.x, as.integer(year) - (.y - 1), mapping)) %>%
    bind_rows() %>%
    filter(end >= as.Date(cfg$start), year(end) <= as.integer(year)) %>%
    mutate(n = str_remove_all(n, "\\D"),
           pollster_id = str_remove_all(str_to_lower(pollster), "[^a-z0-9]+"),
           poll_id = str_c(pollster_id, "-", iso(end)),
           pollster = trim(pollster), client = trim(client),
           sample_size = if_else(n != "", str_sub(n, 1, 6), NA_character_),
           fieldwork_start = iso(start), fieldwork_end = iso(end), published_assumed = iso(end + 1)) %>%
    select(poll_id, pollster_id, pollster, client, sample_size, fieldwork_start, fieldwork_end, published_assumed,
           all_of(SHARES)) %>%
    arrange(fieldwork_end, pollster_id) %>%
    distinct(pollster_id, fieldwork_end, LAB, CON, .keep_all = TRUE) %>%
    mutate(repeat_no = row_number() - 1, .by = poll_id) %>%                  # repeat ids get -b
    mutate(poll_id = str_c(poll_id, strrep("-b", repeat_no))) %>%
    select(-repeat_no)
  dir.create(OUTDIR, showWarnings = FALSE)
  path <- file.path(OUTDIR, sprintf("wiki_ge%s_polls.csv", year))
  save_csv(polls, path)
  cat(sprintf("GE%s: %d polls, %d pollsters, %s to %s\n", year, nrow(polls), n_distinct(polls$pollster_id),
              first(polls$fieldwork_end), last(polls$fieldwork_end)))
  path
}

main <- function() {
  args <- commandArgs(TRUE)
  asof <- if ("--asof" %in% args) args[match("--asof", args) + 1] else iso(Sys.Date())
  walk(names(ELECTIONS), build, asof = asof)
  write_text(str_c(
    "# Test data\n\nGB/UK Westminster polls before the 2015, 2017, 2019 and 2024 general elections, from ",
    "Wikipedia's 'Opinion polling for the YEAR United Kingdom general election' pages (CC BY-SA 4.0). ",
    "Used only to test averaging methods (how fast each registers late-campaign shifts). MRPs and ",
    "sub-national polls are excluded. Publication date is assumed to be fieldwork end + 1 day. The ",
    "populist-right column is UKIP (2015, 2017), the Brexit Party (2019) and Reform UK (2024), stored ",
    "as REF; in 2019 UKIP goes to OTH. Built by `Rscript R/testdata.R`.\n"), file.path(OUTDIR, "README.md"))
}

if (sys.nframe() == 0) main()
