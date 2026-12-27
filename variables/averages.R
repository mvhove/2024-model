# Rscript variables/averages.R [state, blank for national]
library(tidyverse)

third <- c("kennedy", "stein", "west")
last_day <- mdy("11/05/24")

decayed <- function(file, dem, start) {
  polls <- read_csv(file, show_col_types = FALSE) |>
    mutate(date = mdy(date), base = grade_weight * sample_weight) |>
    select(date, base, trump = trump_corrected, dem = all_of(paste0(dem, "_corrected")), any_of(third))

  map(seq(mdy(start), last_day, by = "day"), \(day) {
    polls |>
      filter(date <= day, date >= day - 90) |>
      mutate(w = base * exp(-as.numeric(day - date) / 7)) |>
      summarise(across(-c(date, base, w), \(x) weighted.mean(x, w))) |>
      mutate(date = day, .before = 1)
  }) |>
    list_rbind()
}

averages <- function(harris_file, biden_file) {
  harris <- decayed(harris_file, "harris", "07/22/24") |> rename(harris = dem)
  biden <- decayed(biden_file, "biden", "02/29/24") |>
    rename(biden = dem) |>
    mutate(biden = if_else(date > mdy("07/21/24"), NA, biden))

  full_join(harris, biden, by = "date", suffix = c("", "_biden")) |>
    arrange(date) |>
    mutate(across(any_of(c("trump", third)), \(x) {
      old <- paste0(cur_column(), "_biden")
      if (old %in% names(pick(everything()))) coalesce(x, pick(everything())[[old]]) else x
    })) |>
    select(date, any_of(c("trump", "biden", "harris", third))) |>
    mutate(margin = coalesce(biden, 0) + coalesce(harris, 0) - trump) |>
    rename_with(\(x) paste0("weighted_", x), -c(date, margin))
}

save_avg <- function(avg, file) {
  avg |> mutate(date = format(date, "%m/%d/%y")) |> write_csv(file, na = "")
}

state <- commandArgs(trailingOnly = TRUE)

if (length(state)) {
  averages(str_glue("variables/{state[1]}.csv"), str_glue("variables/{state[1]}_biden.csv")) |>
    save_avg("variables/2_weighted_averages.csv")
} else {
  national <- averages("variables/2way.csv", "variables/biden2way.csv")
  save_avg(national, "variables/national_averages.csv")
  averages("variables/5way.csv", "variables/biden5way.csv") |>
    save_avg("variables/5_weighted_averages.csv")

  chart <- national |>
    pivot_longer(c(weighted_trump, weighted_biden, weighted_harris), names_prefix = "weighted_") |>
    ggplot(aes(date, value, color = name, linetype = name)) +
    geom_line(na.rm = TRUE) +
    scale_color_manual(values = c(trump = "red", biden = "blue", harris = "blue")) +
    scale_linetype_manual(values = c(trump = "solid", biden = "dashed", harris = "solid")) +
    coord_cartesian(ylim = c(40, 50)) +
    labs(title = "maeve's weighted polling avg - national", x = NULL, y = "weighted avg", color = NULL, linetype = NULL)
  ggsave("variables/national_averages.png", chart, width = 12, height = 6)
}
