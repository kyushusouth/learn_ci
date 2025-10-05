library("experimentdatar")
library("broom")
library("tidyverse")

data(vouchers)

formula_x_base <- "VOUCH0"
formula_x_covariate <- "SVY + HSVISIT + AGE + STRATA1 + STRATA2 + STRATA3 + STRATA4 + STRATA5 + STRATA6 + STRATAMS + D1993 + D1995 + D1997 + DMONTH1 + DMONTH2 + DMONTH3 + DMONTH4 + DMONTH5 + DMONTH6 + DMONTH7 + DMONTH8 + DMONTH9 + DMONTH10 + DMONTH11 + DMONTH12 + SEX2"
formula_y <- c("TOTSCYRS", "INSCHL", "PRSCH_C", "USNGSCH", "PRSCHA_1", "FINISH6", "FINISH7", "FINISH8", "REPT6", "REPT", "NREPT", "MARRIED", "HASCHILD", "HOURSUM", "WORKING3")

# 共変量なしの単回帰
base_reg_formula <- paste(formula_y, "~", formula_x_base)
names(base_reg_formula) <- paste(formula_y, "base", sep = "_")

# 共変量ありの重回帰
covariate_reg_formula <- paste(formula_y, "~", formula_x_base, "+", formula_x_covariate)
names(covariate_reg_formula) <- paste(formula_y, "covariate", sep = "_")

table3_formula <- c(base_reg_formula, covariate_reg_formula)
models <- table3_formula %>%
  enframe(name = "model_index", value = "formula")

regression_data <- vouchers %>%
  filter(TAB3SMPL == 1, BOG95SMP == 1)

df_models <- models %>%
  mutate(model = map(.x = formula, .f = lm, data = regression_data)) %>%
  mutate(lm_result = map(.x = model, .f = tidy))

df_results <- df_models %>%
  mutate(formula = as.character(formula)) %>%
  select(formula, model_index, lm_result) %>%
  unnest(lm_result)

using_voucher_results <- df_results %>%
  filter(term == "VOUCH0", str_detect(model_index, "PRSCHA_1|USNGSCH")) %>%
  select(model_index, term, estimate, std.error, p.value) %>%
  arrange(model_index)

using_voucher_results %>%
  ggplot(aes(y = estimate, x = model_index)) +
  geom_point() +
  geom_errorbar(aes(
    ymax = estimate + std.error * 1.96,
    ymin = estimate - std.error * 1.96,
    width = 0.1
  )) +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    plot.title = element_text(hjust = 0.5),
    legend.position = "bottom",
    plot.margin = margin(0.5, 1, 0.5, 1, "cm")
  )

going_private_results <- df_results %>%
  filter(
    term == "VOUCH0",
    str_detect(model_index, "PRSCH_C|INSCHL|FINISH|REPT")
  ) %>%
  select(model_index, term, estimate, std.error, p.value) %>%
  arrange(model_index)

going_private_results %>%
  filter(str_detect(model_index, "covariate")) %>%
  ggplot(aes(y = estimate, x = model_index)) +
  geom_point() +
  geom_errorbar(aes(
    ymax = estimate + std.error * 1.96,
    ymin = estimate - std.error * 1.96,
    width = 0.1
  )) +
  geom_hline(yintercept = 0, linetype = 2) +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    plot.title = element_text(hjust = 0.5),
    legend.position = "bottom",
    plot.margin = margin(0.5, 1, 0.5, 1, "cm")
  )
