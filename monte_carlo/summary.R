library(tidyverse)

states <- read_csv("reference/constants.csv", show_col_types = FALSE)
dates <- read_csv("reference/state_avgs.csv", col_select = date, show_col_types = FALSE)$date
who <- c("harris", "trump", "other")

pct <- function(x) round(mean(x) * 100, 1)
beats <- function(a, b, c) a > b & a > c

summarize_day <- function(day) {
  sim <- data.table::fread(str_glue("monte_carlo/simulation_raw/simulation_{day - 1}.csv"), data.table = FALSE)
  natl <- map(set_names(who), \(w) sim[[str_glue("natl_{w}_share")]])
  share <- map(set_names(who), \(w) as.matrix(sim[paste0(states$state_code, "_", w, "_share")]))
  won <- imap(share, \(s, w) {
    rest <- share[setdiff(who, w)]
    beats(s, rest[[1]], rest[[2]])
  })
  ev <- map(won, \(w) drop(w %*% states$votes))
  short <- ev$harris < 270 & ev$trump < 270 & ev$other < 270
  leads <- imap(ev, \(e, w) {
    rest <- ev[setdiff(who, w)]
    beats(e, rest[[1]], rest[[2]])
  })
  even <- !(leads$harris | leads$trump | leads$other)

  top <- c(
    imap_dbl(natl, \(s, w) pct(beats(s, natl[[setdiff(who, w)[1]]], natl[[setdiff(who, w)[2]]]))) |>
      set_names(paste0(who, "_popular_win_percent")),
    map_dbl(leads, pct) |> set_names(paste0(who, "_electoral_win_percent")),
    tie_percent = pct(even & !short),
    no_majority_percent = pct(even & short),
    map_dbl(natl, \(s) round(mean(s), 1)) |> set_names(paste0(who, "_pop_avg"))
  )

  called <- Reduce(`+`, map(won, colSums))
  by_state <- rbind(
    do.call(rbind, map(share, \(s) round(colMeans(s), 3))),
    do.call(rbind, map(won, \(w) ifelse(called > 0, round(colSums(w) / called * 100, 1), 0)))
  )
  by_state <- set_names(c(by_state), paste0(rep(states$state_code, each = 6), "_", c(paste0(who, "_avg"), paste0(who, "_win_percent"))))

  as_tibble_row(c(top, by_state)) |> mutate(date = dates[day], .before = 1)
}

map(seq_along(dates), summarize_day) |>
  list_rbind() |>
  write_csv("monte_carlo/summary.csv")
