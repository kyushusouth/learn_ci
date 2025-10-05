library("tidyverse")
library("broom")

email_data <- read_csv("~/dev/learn_ci/data/email_data.csv")

male_df <- email_data %>%
  filter(segment != "Womens E-Mail") %>%
  mutate(treatment = ifelse(segment == "Mens E-Mail", 1, 0))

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

biased_reg <- lm(data = biased_data, formula = spend ~ treatment + history)
biased_reg_coef <- tidy(biased_reg)
biased_reg_coef

rct_reg <- lm(data = male_df, formula = spend ~ treatment)
rct_reg_coef <- tidy(rct_reg)
rct_reg_coef

nonrct_reg <- lm(data = biased_data, formula = spend ~ treatment)
nonrct_reg_coef <- tidy(nonrct_reg)
nonrct_reg_coef

nonrct_mreg <- lm(
  data = biased_data,
  formula = spend ~ treatment + recency + channel + history
)
nonrct_mreg_coef <- tidy(nonrct_mreg)
nonrct_mreg_coef

short_coef <- biased_data %>%
  lm(formula = spend ~ treatment + recency + channel) %>%
  tidy()
alpha_1 <- short_coef %>%
  filter(term == "treatment") %>%
  pull(estimate)

long_coef <- biased_data %>%
  lm(formula = spend ~ treatment + recency + channel + history) %>%
  tidy()
beta_1 <- long_coef %>%
  filter(term == "treatment") %>%
  pull(estimate)
beta_2 <- long_coef %>%
  filter(term == "history") %>%
  pull(estimate)

omitted_coef <- biased_data %>%
  lm(formula = history ~ treatment + recency + channel) %>%
  tidy()
gamma_1 <- omitted_coef %>%
  filter(term == "treatment") %>%
  pull(estimate)

beta_2 * gamma_1
alpha_1 - beta_1

# broomを利用した場合
formula_vecs <- c(
  spend ~ treatment + recency + channel,
  spend ~ treatment + recency + channel + history,
  history ~ treatment + recency + channel
)
names(formula_vecs) <- paste("reg", LETTERS[1:3], sep = "_")

models <- formula_vecs %>%
  enframe(name = "model_index", value = "formula")

df_models <- models %>%
  mutate(model = map(.x = formula, .f = lm, data = biased_data)) %>%
  mutate(lm_result = map(.x = model, .f = tidy))

df_results <- df_models %>%
  mutate(formula = as.character(formula)) %>%
  select(formula, model_index, lm_result) %>%
  unnest(lm_result)

treatment_coef <- df_results %>%
  filter(term == "treatment") %>%
  pull(estimate)

history_coef <- df_results %>%
  filter(model_index == "reg_B", term == "history") %>%
  pull(estimate)

ovb <- history_coef * treatment_coef[3]
coef_gap <- treatment_coef[1] - treatment_coef[2]
ovb
coef_gap
