library(tidyverse)

fuse <- function(state, dem = "", drop = character()) {
  files <- str_glue("variables/{state}_{dem}{c('2way', '5way')}.csv")
  files <- files[file.exists(files)]
  if (!length(files)) return()

  out <- if (dem == "") str_glue("variables/{state}.csv") else str_glue("variables/{state}_{dem}.csv")
  map(files, \(f) read_csv(f, show_col_types = FALSE)) |>
    list_rbind() |>
    select(-any_of(drop)) |>
    write_csv(out, na = "")
}

for (state in read_csv("reference/constants.csv", show_col_types = FALSE)$state_code) {
  fuse(state)
  fuse(state, "biden", c("kennedy", "stein", "west"))
}
