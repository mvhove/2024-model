library(tidyverse)
library(glmnet)

past <- read_csv("fundamentals/input.csv", show_col_types = FALSE)
now <- read_csv("fundamentals/2024.csv", show_col_types = FALSE)

vars <- setdiff(names(past), c("year", "inc_margin"))
y <- past$inc_margin
x <- as.matrix(past[vars])
mid <- colMeans(x)
spread <- apply(x, 2, \(v) sqrt(mean((v - mean(v))^2)))
spread[spread == 0] <- 1
x <- scale(x, mid, spread)
x_now <- scale(as.matrix(now[vars]), mid, spread)

# glmnet rescales y before penalizing, so convert to the penalty scikit used
fit <- function(x, y, penalty) {
  s <- sqrt(mean((y - mean(y))^2))
  m <- glmnet(x, y / s, alpha = 1 / (1 + s), lambda = penalty / 2 * (1 + 1 / s),
              standardize = FALSE, control = list(thresh = 1e-14, maxit = 1e7))
  list(beta = as.matrix(m$beta) * s, a0 = m$a0 * s)
}
guess <- function(m, x) sweep(x %*% m$beta, 2, m$a0, "+")

penalties <- 10^seq(4, -4, length.out = 100)
misses <- map(seq_along(y), \(i) (y[i] - guess(fit(x[-i, ], y[-i], penalties), x[i, , drop = FALSE]))^2)
best <- penalties[which.min(colMeans(do.call(rbind, misses)))]

model <- fit(x, y, best)
coefs <- tibble(variable = vars, coefficient = model$beta[, 1])
print(coefs)
write_csv(coefs, "fundamentals/elastic_net_coefficients.csv")

results <- past |>
  transmute(year, `actual margin` = y, `predicted margin` = guess(model, x)[, 1],
            difference = `actual margin` - `predicted margin`)
write_csv(results, "fundamentals/election_results_comparison.csv")

now |>
  mutate(`expected margin` = guess(model, x_now)[, 1]) |>
  write_csv("fundamentals/2024-results.csv")

chart <- ggplot(results, aes(`actual margin`, `predicted margin`)) +
  geom_abline(color = "red", linetype = "dashed") +
  geom_point(color = "blue") +
  geom_text(aes(label = year), size = 3, hjust = -0.2, alpha = 0.7) +
  labs(title = "elastic net predicted vs true margin of victory")
ggsave("fundamentals/predicted_vs_actual.png", chart, width = 10, height = 6)
