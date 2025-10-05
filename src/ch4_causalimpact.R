library("Ecdat")
library("tidyverse")
library("broom")
library("CausalImpact")

skip_state <- c(3, 9, 10, 22, 21, 23, 31, 33, 48)

cigar <- Cigar %>%
  filter(!state %in% skip_state, year >= 70) %>%
  mutate(area = if_else(state == 5, "CA", "Rest of US"))

y <- cigar %>%
  filter(state == 5) %>%
  pull(sales)

x_sales <- cigar %>%
  filter(state != 5) %>%
  select(state, sales, year) %>%
  spread(state, sales)

pre_period <- c(seq_len(nrow(x_sales)))[x_sales$year < 88]
post_period <- c(seq_len(nrow(x_sales)))[x_sales$year >= 88]
ci_data <- cbind(y, x_sales) %>%
  select(-year)

impact <- CausalImpact::CausalImpact(
  ci_data,
  pre.period = c(min(pre_period), max(pre_period)),
  post.period = c(min(post_period), max(post_period))
)
impact
plot(impact)
