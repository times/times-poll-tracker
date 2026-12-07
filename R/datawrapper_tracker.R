# Datawrapper poll-tracker chart: average lines plus every poll as dots. Creates or updates a DRAFT (never
# publishes).
#
#   DW_KEY=... Rscript R/datawrapper_tracker.R             # create, or update the chart in
#                                                          # outputs/datawrapper_chart_ids.json
#   DW_KEY=... Rscript R/datawrapper_tracker.R --data-only # later refreshes: data only, so hand edits made in
#                                                          # Datawrapper stay
#
# Chart type d3-lines. Data: one row per day with the five average lines (smoothed history, ending at the live
# estimate); every poll adds a row on its fieldwork-end date carrying that poll's party shares in five 'poll'
# columns, drawn as dots with the line hidden. The API key is read from the environment and never written anywhere.

source("R/common.R")
suppressPackageStartupMessages(library(httr2))

IDS <- outp("datawrapper_chart_ids.json")
API <- "https://api.datawrapper.de/v3"
P <- tibble(code = c("LAB", "CON", "REF", "LD", "GRN"),
            name = c("Labour", "Conservative", "Reform UK", "Lib Dem", "Green"),
            col = c("#E4003B", "#0087DC", "#12B6CF", "#FAA61A", "#02A95B"))
FROM <- "2024-07-05"

call_dw <- function(method, path, body = NULL, ctype = "application/json", raw = FALSE) {
  req <- request(str_c(API, path)) %>%
    req_method(method) %>%
    req_timeout(120) %>%
    req_headers(Authorization = str_c("Bearer ", Sys.getenv("DW_KEY")))
  if (is.character(body)) req <- req_body_raw(req, body, type = ctype)
  else if (!is.null(body)) req <- req_body_raw(req, toJSON(body, auto_unbox = TRUE, null = "null"), type = "application/json")
  resp <- req_perform(req)
  if (raw) return(resp_body_raw(resp))
  if (str_detect(resp_content_type(resp) %||% "", "^application/json") && length(resp_body_raw(resp))) resp_body_json(resp)
}

# one row per day of the average (the five lines), plus one row per poll on its fieldwork-end date with that
# poll's shares in the 'poll' columns
build_csv <- function() {
  avg <- read_chr(outp("average_daily.csv")) %>%
    filter(date >= FROM)
  lines <- avg %>%
    filter(party %in% P$code) %>%
    transmute(Date = date, series = P$name[match(party, P$code)], share = sprintf("%.1f", num(share))) %>%
    pivot_wider(names_from = series, values_from = share)
  polls <- read_chr(outp("average_inputs.csv")) %>%
    filter(included == "True", fieldwork_end >= FROM)
  dots <- polls %>%
    transmute(Date = fieldwork_end, across(all_of(P$code), ~ sprintf("%.0f", num(.x)))) %>%
    rename_with(~ str_c(P$name[match(.x, P$code)], " poll"), all_of(P$code))
  rows <- tibble(Date = sort(unique(avg$date), method = "radix")) %>%
    left_join(lines, by = "Date") %>%
    left_join(dots, by = "Date", relationship = "one-to-many")
  rows[setdiff(c(P$name, str_c(P$name, " poll")), names(rows))] <- NA_character_    # a series with no data yet
  rows <- rows %>%
    select(Date, all_of(c(P$name, str_c(P$name, " poll")))) %>%
    mutate(across(everything(), ~ replace_na(.x, "")))
  text <- c(str_c(names(rows), collapse = ","), exec(str_c, !!!rows, sep = ",")) %>%
    str_c(collapse = "\n")
  list(text = str_c(text, "\n"), n_polls = nrow(polls), last = last(rows$Date))
}

metadata <- function(n_polls, last) {
  series <- as.vector(rbind(P$name, str_c(P$name, " poll")))           # Labour, Labour poll, Conservative, ...
  lines <- map(set_names(series), function(s) {
    if (str_ends(s, " poll")) {
      list(width = "invisible", opacity = 0.35, directLabel = FALSE,
           symbols = list(on = "every", size = 3, style = "fill", enabled = TRUE, opacity = 0.35))
    } else {
      list(width = "style1", symbols = list(enabled = FALSE), directLabel = TRUE)
    }
  })
  colors <- as.list(set_names(c(P$col, P$col), c(P$name, str_c(P$name, " poll"))))
  list(
    describe = list(
      intro = "Westminster voting intention, % (the Times poll average and every poll since the 2024 general election)",
      `source-name` = str_c("YouGov, More in Common, Find Out Now, Opinium, Survation, BMG, Freshwater Strategy, ",
                            "Trajectory, Ipsos, Deltapoll; Times analysis"),
      byline = ""),
    annotate = list(notes = str_c(
      "Dots are individual polls (", n_polls, " since 5 July 2024), read from each pollster's own data tables. ",
      "Lines are the Times average: a Kalman filter that allows for each pollster's house effect, with the history ",
      "smoothed using later polls. Latest: ", last, ". Great Britain.")),
    visualize = list(`custom-colors` = colors, lines = lines, `y-grid-format` = "0", `custom-range-y` = list(0, 40),
                     `y-grid` = "on", `x-grid` = "off", interpolation = "linear", `label-colors` = TRUE,
                     `show-tooltips` = TRUE, legend = list(enabled = FALSE), plotHeightMode = "fixed", plotHeightFixed = 420),
    publish = list(blocks = list(logo = list(enabled = FALSE))))
}

main <- function() {
  args <- commandArgs(trailingOnly = TRUE)
  data_only <- "--data-only" %in% args
  if ("--print-csv" %in% args) { cat(build_csv()$text); return(invisible()) }   # check the data without the API
  if (Sys.getenv("DW_KEY") == "") stop("set DW_KEY first")
  b <- build_csv()
  ids <- if (file.exists(IDS)) read_json_file(IDS) else list()
  cid <- ids$poll_tracker
  if (is.null(cid)) {
    cid <- call_dw("POST", "/charts", list(title = "The Times poll tracker", type = "d3-lines"))$id
    ids$poll_tracker <- cid
    write_text(str_c(json_text(ids, indent = 1), "\n"), IDS)
    data_only <- FALSE
  }
  call_dw("PUT", str_c("/charts/", cid, "/data"), b$text, ctype = "text/csv")
  if (!data_only) call_dw("PATCH", str_c("/charts/", cid), list(language = "en-GB", metadata = metadata(b$n_polls, b$last)))
  cat(sprintf("chart %s: %d rows, %d polls, latest %s (%s); draft, not published\n", cid,
              str_count(b$text, "\n") - 1, b$n_polls, b$last,
              if (data_only) "data only" else "data + settings"))
  cat(sprintf("edit: https://app.datawrapper.de/chart/%s/visualize\n", cid))
  tryCatch({
    png <- call_dw("GET", str_c("/charts/", cid, "/export/png?width=900&zoom=2&plain=false"), raw = TRUE)
    writeBin(png, outp("datawrapper_tracker_preview.png"))
    cat("preview: outputs/datawrapper_tracker_preview.png\n")
  }, error = function(e) cat(sprintf("no preview export (%s)\n", conditionMessage(e))))
}

if (sys.nframe() == 0) main()
