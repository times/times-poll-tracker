# Flatten registry/pollsters.json into registry/pollsters.csv (one row per pollster).
#
# The JSON is the source of truth and is edited by hand. Run this after editing it:
#   Rscript R/build_register.R

source("R/common.R")

SRC <- file.path(REPO, "registry", "pollsters.json")
OUT <- file.path(REPO, "registry", "pollsters.csv")
COLUMNS <- c(
  "pollster_id", "name", "proposed_status", "status_reason", "polls_1aug_13nov_2026",
  "cadence", "regular_client", "bpc_member", "mode", "geography_sampled",
  "geography_vi_base", "typical_n", "turnout_method", "turnout_threshold",
  "vi_question", "vi_options_table_order", "second_screen_question", "squeeze_question",
  "dk_treatment", "restore_britain_prompt", "your_party_prompt", "pooled_waves",
  "tables_format", "scrape_difficulty", "tables_index_url", "latest_tables_url",
  "latest_fieldwork", "reuse_terms", "audit_level")
VALID_STATUS <- c("include", "include_provisional", "include_when_active", "list_only", "inactive")
VALID_PROMPT <- c("first_screen", "second_screen", "not_named", "unknown")

# one value as text, as Python's str() writes it; lists joined with ' ; '
flat <- function(v) {
  one <- function(x) if (is.null(x)) "" else if (is.logical(x)) (if (x) "True" else "False") else
    if (is.double(x)) pyfloat(x) else as.character(x)
  if (is.list(v)) return(paste(vapply(v, one, ""), collapse = " ; "))
  one(v)
}

main <- function() {
  reg <- read_json_file(SRC)
  ids <- character(0)
  rows <- lapply(reg$pollsters, function(p) {
    pid <- p$pollster_id
    if (pid %in% ids) stop("duplicate pollster_id ", pid)
    ids <<- c(ids, pid)
    if (!isTRUE(p$proposed_status %in% VALID_STATUS)) stop(pid, ": bad proposed_status")
    for (k in c("restore_britain_prompt", "your_party_prompt")) {
      if (!is.null(p[[k]]) && !(p[[k]] %in% VALID_PROMPT)) stop(pid, ": bad ", k)
    }
    setNames(lapply(COLUMNS, function(c) flat(p[[c]])), COLUMNS)
  })
  write_pycsv(rbindlist(rows), OUT)
  cat(sprintf("wrote %d pollsters to registry/pollsters.csv\n", length(rows)))
}

if (sys.nframe() == 0) main()
