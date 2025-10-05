library(tidyverse)

email_data <- read_csv("~/dev/learn_ci/data/email_data.csv")

male_df <- email_data %>%
  filter(segment != "Womens E-Mail") %>%
  mutate(treatment = ifelse(segment == "Mens E-Mail", 1, 0))

summary_by_segment <- male_df %>%
  group_by(treatment) %>%
  summarise(
    conversion_rate = mean(conversion),
    spend_mean = mean(spend),
    count = n()
  )

mens_mail <- male_df %>%
  filter(treatment == 1) %>%
  pull(spend)

no_mail <- male_df %>%
  filter(treatment == 0) %>%
  pull(spend)

rct_ttest <- t.test(
  mens_mail,
  no_mail,
  alternative = "two.sided",
  var.equal = TRUE
)

set.seed(1)

obs_rate_c <- 0.5
obs_rate_t <- 0.5

# 購買意欲が高そうなカスタマー層に優先的にメールを送った設定
biased_data <- male_df %>%
  mutate(
    obs_rate_c = ifelse(
      (history > 300) | (recency < 6) | (channel == "Multichannel"),
      obs_rate_c,
      1
    ), # 購買意欲が高そうなカスタマー層を半分に減らすための値
    obs_rate_t = ifelse(
      (history > 300) | (recency < 6) | (channel == "Multichannel"),
      1,
      obs_rate_t
    ), # 購買意欲が高そうでないカスタマー層を半分に減らすための値
    random_number = runif(n = nrow(male_df))
  ) %>%
  filter(
    (treatment == 0 & random_number < obs_rate_c) |
      (treatment == 1 & random_number < obs_rate_t)
  )

summary_by_segment_biased <- biased_data %>%
  group_by(treatment) %>%
  summarise(
    conversion_rate = mean(conversion),
    spend_mean = mean(spend),
    count = n()
  )

mens_mail_biased <- biased_data %>%
  filter(treatment == 1) %>%
  pull(spend)

no_mail_biased <- biased_data %>%
  filter(treatment == 0) %>%
  pull(spend)

rct_ttest_biased <- t.test(
  mens_mail_biased,
  no_mail_biased,
  alternative = "two.sided",
  var.equal = TRUE
)

rct_ttest
rct_ttest_biased
