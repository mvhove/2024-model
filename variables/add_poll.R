# Rscript variables/add_poll.R [harris|biden]
library(tidyverse)

dem <- commandArgs(trailingOnly = TRUE)[1]
if (is.na(dem)) dem <- "harris"
stopifnot(dem %in% c("harris", "biden"))

ratings <- read_csv("reference/pollster-ratings.csv", show_col_types = FALSE)
countdown <- read_csv("reference/countdown.csv", show_col_types = FALSE)

keys <- file("stdin", "r")
ask <- function(q) {
  cat(q, "")
  a <- if (interactive()) readline() else readLines(keys, 1)
  if (!length(a)) quit(save = "no")
  str_trim(a)
}

ask_int <- function(q, ok = \(x) TRUE) {
  repeat {
    x <- suppressWarnings(as.integer(ask(q)))
    if (!is.na(x) && ok(x)) return(x)
    cat("nope\n")
  }
}

ask_date <- function() {
  repeat {
    d <- ask("poll date (mm/dd):")
    if (str_detect(d, "^\\d{2}/\\d{2}$")) {
      d <- paste0(d, if (str_starts(d, "12")) "/23" else "/24")
      if (d %in% countdown$date) return(d)
    }
    cat("nope\n")
  }
}

ask_state <- function() {
  repeat {
    s <- str_to_lower(ask("state (ma, dc, ne01, me02) or nl for national:"))
    if (str_detect(s, "^([a-z]{2}|ne0[1-3]|me0[12]|akfr|mefr|me0[12]fr)$")) return(s)
    cat("nope\n")
  }
}

repeat {
  search <- ask("pollster (0 to quit):")
  if (search == "0") break

  found <- ratings |> filter(str_detect(pollster, fixed(search, ignore_case = TRUE)))
  if (!nrow(found)) {
    cat("no matches\n")
    next
  }
  cat(str_glue("{seq_len(nrow(found))}. {found$pollster}"), sep = "\n")
  pick <- ask_int("which one (0 to cancel):", \(x) x >= 0 && x <= nrow(found))
  if (pick == 0) next
  found <- found[pick, ]

  date <- ask_date()
  sample <- ask_int("sample size:", \(x) x > 0)
  trump <- ask_int("trump:")
  dem_pct <- ask_int(paste0(dem, ":"))
  ways <- ask_int("number of candidates (2, 3, 5):", \(x) x %in% c(2, 3, 5))
  others <- c("kennedy", "stein", "west")[seq_len(ways - 2)]
  others <- map(set_names(others), \(x) ask_int(paste0(x, ":")))
  state <- ask_state()

  row <- tibble(
    pollster = found$pollster, date, sample, trump, "{dem}" := dem_pct, !!!others,
    days_left = countdown$days_left[countdown$date == date],
    grade_weight = found$grade_weight, house_effect = found$house_effect,
    sample_weight = sqrt(sample),
    trump_corrected = trump + house_effect / 2,
    "{dem}_corrected" := dem_pct - house_effect / 2
  )

  file <- paste0("variables/", if (state != "nl") paste0(state, "_"), if (dem == "biden") "biden", ways, "way.csv")
  if (file.exists(file)) row <- bind_rows(row, read_csv(file, show_col_types = FALSE))
  write_csv(row, file, na = "")
  cat("added to", file, "\n")
}
