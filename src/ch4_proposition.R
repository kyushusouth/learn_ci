library("Ecdat")
library("tidyverse")
library("broom")

skip_state <- c(3, 9, 10, 22, 21, 23, 31, 33, 48)

cigar <- Cigar %>%
  filter(!state %in% skip_state, year >= 70) %>%
  mutate(area = if_else(state == 5, "CA", "Rest of US"))

cigar %>%
  mutate(
    period = if_else(year > 87, "after", "before"),
    state = if_else(state == 5, "CA", "Rest of US")
  ) %>%
  group_by(period, state) %>%
  summarise(sales = sum(sales * pop16) / sum(pop16)) %>%
  spread(state, sales)

cigar %>%
  mutate(
    period = if_else(year > 87, "after", "before"),
    state = if_else(state == 5, "CA", "Rest of US")
  ) %>%
  group_by(period, state) %>%
  summarise(sales = sum(sales * pop16) / sum(pop16)) %>%
  ggplot(
    aes(y = sales, x = period, shape = state, linetype = state)
  ) +
  geom_point(size = 2) +
  geom_line(aes(group = state)) +
  ylim(0, NA) +
  theme_bw() +
  theme(
    plot.title = element_text(hjust = 0.5),
    plot.margin = margin(1, 1, 1, 1, "cm")
  ) +
  scale_x_discrete(name = "Period", limits = c("before", "after"))

cigar %>%
  mutate(state = if_else(state == 5, "CA", "Rest of US")) %>%
  group_by(year, state) %>%
  summarise(sales = sum(sales * pop16) / sum(pop16)) %>%
  ggplot(
    aes(
      y = sales,
      x = year,
      shape = state,
      linetype = state
    )
  ) +
  geom_line() +
  geom_point(size = 2) +
  geom_vline(xintercept = 88, linetype = 4) +
  theme_bw() +
  theme(
    plot.title = element_text(hjust = 0.5),
    plot.margin = margin(1, 1, 1, 1, "cm")
  )

cigar_did_sum <- cigar %>%
  mutate(
    post = if_else(year > 87, 1, 0),
    ca = if_else(state == 5, 1, 0),
    state = factor(state),
    year_dummy = paste("D", year, sep = "_")
  ) %>%
  group_by(post, year, year_dummy, ca) %>%
  summarise(sales = sum(sales * pop16) / sum(pop16))

cigar_did_data <- cigar %>%
  mutate(
    post = if_else(year > 87, 1, 0),
    ca = if_else(state == 5, 1, 0),
    state = factor(state),
    year_dummy = paste("D", year, sep = "_")
  ) %>%
  group_by(post, ca, year, year_dummy, state) %>%
  summarise(sales = sum(sales * pop16) / sum(pop16))

cigar_did_sum_reg <- cigar_did_sum %>%
  lm(formula = sales ~ ca + post + ca:post + year_dummy) %>%
  tidy() %>%
  filter(!str_detect(term, "state"), !str_detect(term, "year"))
cigar_did_sum_reg

cigar_did_sum_logreg <- cigar_did_sum %>%
  lm(formula = log(sales) ~ ca + post + ca:post + year_dummy) %>%
  tidy() %>%
  filter(!str_detect(term, "state"), !str_detect(term, "year"))
cigar_did_sum_logreg
