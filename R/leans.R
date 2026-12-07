# outputs/leans.json for the pollster-leans widget: how far each pollster's figures sit from the other
# pollsters', by party, as estimated by the average (outputs/average_house_effects.csv).
#
#   Rscript R/leans.R
#
# A lean is a pollster's house effect relative to the mean of all pollsters (positive = it tends to show the
# party higher), with a margin of error from the filter; 'clear' means the lean is bigger than its margin.

source("R/common.R")

main <- function() {
  he <- read_chr(outp("average_house_effects.csv")) %>%
    mutate(lean = num(lean), margin = 1.96 * num(lean_sd))
  as_of <- last(he$as_of)
  polls <- read_chr(outp("average_inputs.csv")) %>%
    filter(included == "True") %>%
    group_by(pollster_id) %>%
    summarise(polls_12m = sum(as.numeric(as.Date(as_of) - as.Date(fieldwork_end)) <= 365),
              last_poll = max(fieldwork_end))

  firms <- he %>%
    distinct(pollster_id) %>%
    mutate(name = firm_name(pollster_id)) %>%
    arrange(name) %>%
    left_join(polls, by = "pollster_id") %>%
    pmap(function(pollster_id, name, polls_12m, last_poll) {
      mine <- he %>% filter(pollster_id == !!pollster_id)
      list(id = pollster_id, name = name, polls_12m = coalesce(polls_12m, 0L), last_poll = last_poll,
           leans = pmap(list(mine$lean, mine$margin), function(lean, margin)
             list(lean = round_to(lean, 1), margin = round_to(margin, 1), clear = abs(lean) > margin)) %>%
             set_names(mine$party))
    })
  list(updated = now_utc(), as_of = as_of, parties = widget_parties_json(), firms = firms) %>%
    save_json(outp("leans.json"))

  biggest <- he %>%
    filter(abs(lean) > margin) %>%
    mutate(name = firm_name(pollster_id), lean = round_to(lean, 1)) %>%
    left_join(tibble(name = map_chr(firms, "name"), order = seq_along(firms)), by = "name") %>%
    arrange(desc(abs(lean)), order) %>%
    slice_head(n = 1)
  cat(sprintf("leans.json: %d pollsters as of %s; biggest clear lean: %s\n", length(firms), as_of,
              if (!nrow(biggest)) "None" else sprintf("('%s', '%s', %s)", biggest$name, biggest$party, num_str(biggest$lean))))
}

if (sys.nframe() == 0) main()
