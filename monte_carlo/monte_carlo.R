library(tidyverse)

sims <- 1000
out <- "monte_carlo/simulation_raw"
dir.create(out, showWarnings = FALSE)

states <- read_csv("reference/constants.csv", show_col_types = FALSE)
polls <- read_csv("reference/state_avgs.csv", na = c("", "NaN"), show_col_types = FALSE)
natl <- read_csv("fundamentals/2024-results.csv", show_col_types = FALSE)$`expected margin`

states <- states[match(setdiff(names(polls), c("date", "tp_share")), states$state_code), ]
regions <- unique(states$region)
n <- nrow(states)

by_state <- function(x) matrix(x, sims, n, byrow = TRUE)
elasticity <- by_state(states$elasticity)
pvi <- by_state(states$pvi)
third_party <- by_state(states$third_party)

for (day in seq_len(nrow(polls))) {
  region_miss <- matrix(rnorm(sims * length(regions), 0, 3), sims)[, match(states$region, regions)]

  margin <- rnorm(sims, natl[day], 4)
  other <- pmax(rnorm(sims, polls$tp_share[day], 2), 3.28 - runif(sims))

  lean <- matrix(rnorm(sims * n, natl[day] * elasticity + pvi + region_miss, 1.5 * elasticity), sims)
  polled <- by_state(unlist(polls[day, states$state_code]))

  # historical bug: intended to be (polls * 3 + lean) / 4 and caught in bringing to github. kept for historical preservation
  st_margin <- ((polled + (margin - natl[day]) * elasticity) * 3 + lean) * 2 / 5
  st_margin <- ifelse(is.na(polled), lean, st_margin)
  st_other <- other * third_party * matrix(runif(sims * n, 0.5, 1.5), sims)

  st <- array(c(st_margin,
                (100 - st_other + st_margin) / 2,
                (100 - st_other - st_margin) / 2,
                st_other), c(sims, n, 4))
  st <- matrix(aperm(st, c(1, 3, 2)), sims)
  colnames(st) <- paste0(rep(states$state_code, each = 4), "_", c("margin", "harris_share", "trump_share", "other_share"))

  tibble(simulation_num = seq_len(sims),
         natl_margin = margin,
         natl_harris_share = (100 - other + margin) / 2,
         natl_trump_share = (100 - other - margin) / 2,
         natl_other_share = other) |>
    bind_cols(as_tibble(st)) |>
    write_csv(str_glue("{out}/simulation_{day - 1}.csv"))
}
