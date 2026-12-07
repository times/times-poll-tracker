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
P <- data.frame(code = c("LAB", "CON", "REF", "LD", "GRN"),
                name = c("Labour", "Conservative", "Reform UK", "Lib Dem", "Green"),
                col = c("#E4003B", "#0087DC", "#12B6CF", "#FAA61A", "#02A95B"), stringsAsFactors = FALSE)
FROM <- "2024-07-05"

call_dw <- function(method, path, body = NULL, ctype = "application/json", raw = FALSE) {
  req <- request(paste0(API, path)) |> req_method(method) |> req_timeout(120) |>
    req_headers(Authorization = paste("Bearer", Sys.getenv("DW_KEY")))
  if (!is.null(body)) {
    req <- if (is.character(body)) req_body_raw(req, body, type = ctype) else
      req_body_raw(req, toJSON(body, auto_unbox = TRUE, null = "null"), type = "application/json")
  }
  resp <- req_perform(req)
  if (raw) return(resp_body_raw(resp))
  if (grepl("^application/json", resp_content_type(resp) %||% "") && length(resp_body_raw(resp))) resp_body_json(resp) else NULL
}

build_csv <- function() {
  a <- read_chr(outp("average_daily.csv"))
  a <- a[a$date >= FROM, ]
  days <- sort(unique(a$date), method = "radix")
  polls <- read_chr(outp("average_inputs.csv"))
  polls <- polls[polls$included == "True" & polls$fieldwork_end >= FROM, ]
  header <- c("Date", P$name, paste(P$name, "poll"))
  rows <- character(0)
  for (d in days) {
    ad <- a[a$date == d, ]
    line <- vapply(P$code, function(k) if (k %in% ad$party) sprintf("%.1f", num(ad$share[ad$party == k])) else "", "")
    dp <- polls[polls$fieldwork_end == d, ]
    if (!nrow(dp)) rows <- c(rows, paste(c(d, line, rep("", nrow(P))), collapse = ","))
    for (j in seq_len(nrow(dp))) {
      rows <- c(rows, paste(c(d, line, vapply(P$code, function(k) sprintf("%.0f", num(dp[[k]][j])), "")), collapse = ","))
    }
  }
  list(text = paste0(paste(c(paste(header, collapse = ","), rows), collapse = "\n"), "\n"),
       n_polls = nrow(polls), last = days[length(days)])
}

metadata <- function(n_polls, last) {
  lines <- list(); colors <- list()
  for (i in seq_len(nrow(P))) {
    nm <- P$name[i]
    lines[[nm]] <- list(width = "style1", symbols = list(enabled = FALSE), directLabel = TRUE)
    lines[[paste(nm, "poll")]] <- list(width = "invisible", opacity = 0.35, directLabel = FALSE,
                                       symbols = list(on = "every", size = 3, style = "fill", enabled = TRUE, opacity = 0.35))
  }
  for (i in seq_len(nrow(P))) colors[[P$name[i]]] <- P$col[i]
  for (i in seq_len(nrow(P))) colors[[paste(P$name[i], "poll")]] <- P$col[i]
  list(
    describe = list(
      intro = "Westminster voting intention, % (the Times poll average and every poll since the 2024 general election)",
      `source-name` = paste("YouGov, More in Common, Find Out Now, Opinium, Survation, BMG, Freshwater Strategy,",
                            "Trajectory, Ipsos, Deltapoll; Times analysis"),
      byline = ""),
    annotate = list(notes = paste0(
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
    write_text(paste0(to_pyjson(ids, indent = 1), "\n"), IDS)
    data_only <- FALSE
  }
  call_dw("PUT", paste0("/charts/", cid, "/data"), b$text, ctype = "text/csv")
  if (!data_only) call_dw("PATCH", paste0("/charts/", cid), list(language = "en-GB", metadata = metadata(b$n_polls, b$last)))
  cat(sprintf("chart %s: %d rows, %d polls, latest %s (%s); draft, not published\n", cid,
              lengths(regmatches(b$text, gregexpr("\n", b$text))) - 1, b$n_polls, b$last,
              if (data_only) "data only" else "data + settings"))
  cat(sprintf("edit: https://app.datawrapper.de/chart/%s/visualize\n", cid))
  tryCatch({
    png <- call_dw("GET", paste0("/charts/", cid, "/export/png?width=900&zoom=2&plain=false"), raw = TRUE)
    writeBin(png, outp("datawrapper_tracker_preview.png"))
    cat("preview: outputs/datawrapper_tracker_preview.png\n")
  }, error = function(e) cat(sprintf("no preview export (%s)\n", conditionMessage(e))))
}

if (sys.nframe() == 0) main()
