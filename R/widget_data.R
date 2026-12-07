# Build outputs/widget.json: everything the homepage widget needs, in one small file.
#
#   Rscript R/widget_data.R
#
# Contents: the latest average per party (with its change over 7 and 30 days), a weekly series for the chart
# (smoothed history ending at the live estimate), the latest polls, momentum flags, and metadata.

source("R/common.R")

METHOD <- paste("The average adjusts each poll for its pollster's usual lean and updates as new polls arrive,",
                "moving steadily when the polls are stable and quickly when several show the same shift.")
N_POLLS <- 25

main <- function() {
  avg <- read_chr(outp("average_daily.csv")) %>%
    mutate(share = num(share), sd = num(sd))
  days <- sort(unique(avg$date), method = "radix")
  last_day <- last(days)
  # the day `delta` days before the latest (or the nearest day we have)
  day_before <- function(delta) days[which.min(abs(as.numeric(as.Date(days) - (as.Date(last_day) - delta))))]
  on_day <- function(day) avg %>% filter(date == day) %>% select(code = party, share, sd)

  parties <- WIDGET_PARTIES %>%
    left_join(on_day(last_day), by = "code") %>%
    left_join(on_day(day_before(7)) %>% select(code, share_7d = share), by = "code") %>%
    left_join(on_day(day_before(30)) %>% select(code, share_30d = share), by = "code") %>%
    mutate(change_7d = round_to(share - share_7d, 1), change_30d = round_to(share - share_30d, 1),
           share = round_to(share, 1), margin = round_to(1.96 * sd, 1)) %>%
    select(code, name, colour, text_colour, share, margin, change_7d, change_30d)

  # weekly series: every 7th day back from the latest, so the last point is today's estimate
  pick <- weekly(days)
  series <- c(list(dates = as.list(pick)),
              map(set_names(WIDGET_PARTIES$code), function(code) {
                v <- avg %>% filter(party == code)
                as.list(round_to(v$share[match(pick, v$date)], 1))
              }))

  # the latest polls in the average, newest first (by fieldwork end, then publication date; ties keep file order)
  included <- read_chr(outp("average_inputs.csv")) %>%
    filter(!duplicated(poll_id, fromLast = TRUE), included == "True") %>%
    pull(poll_id)
  meta <- read_chr(outp("polls.csv")) %>%
    filter(!duplicated(poll_id, fromLast = TRUE)) %>%
    select(poll_id, n_total = sample_size_total, n_vi = sample_size_vi_unweighted, source_page_url, tables_url)
  latest <- read_chr(outp("headlines_wide.csv")) %>%
    filter(poll_id %in% included) %>%
    arrange(desc(byte_rank(fieldwork_end)), desc(byte_rank(published_date))) %>%
    slice_head(n = N_POLLS) %>%
    left_join(meta, by = "poll_id") %>%
    mutate(n = if_else(n_total != "", n_total, n_vi)) %>%
    pmap(function(...) {
      r <- list(...)
      list(pollster = firm_name(r$pollster_id), pollster_id = r$pollster_id,
           fieldwork_start = if (r$fieldwork_start != "") r$fieldwork_start else r$fieldwork_end,
           fieldwork_end = r$fieldwork_end, client = if (r$client != "") r$client,
           sample = if (r$n != "") as.integer(trunc(num(r$n))),
           area = if (r$geography_vi_base != "") r$geography_vi_base else "GB",
           shares = map(set_names(WIDGET_PARTIES$code), ~ if (r[[.x]] != "") as.integer(round_to(num(r[[.x]])))),
           source_url = if (r$source_page_url != "") r$source_page_url else r$tables_url)
    })

  moving <- read_json_file(outp("momentum_latest.json"))$parties %>%
    keep(~ isTRUE(.x$flag_on) && !is.null(.x$sentence)) %>%
    imap(~ list(code = .y, sentence = .x$sentence)) %>%
    unname()

  list(updated = now_utc(), latest_date = last_day, parties = transpose(as.list(parties)), series = series,
       polls = latest, moving = moving, method = METHOD, n_polls_in_average = length(included),
       pollsters = as.list(sort(unname(NAMES), method = "radix"))) %>%
    save_json(outp("widget.json"))
  cat(sprintf("widget.json: latest %s, %s; %d weekly points; %d polls; %d moving\n", last_day,
              str_c(parties$code, " ", num_str(parties$share), collapse = ", "), length(pick), length(latest), length(moving)))
}

if (sys.nframe() == 0) main()
