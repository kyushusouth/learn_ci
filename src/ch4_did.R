library("tidyverse")
library("broom")

sv1849 <- c(283, 157, 192, 249, 259, 226, 352, 97, 111, 8, 235, 92)
lsv1849 <- c(256, 267, 312, 257, 318, 446, 143, 193, 243, 215, 544, 187, 153, 81, 113, 176)

sv1854 <- c(371, 161, 148, 362, 244, 237, 282, 59, 171, 9, 240, 174)
lsv1854 <- c(113, 174, 270, 93, 210, 388, 92, 58, 117, 49, 193, 303, 142, 48, 165, 132)

sv_death <- c(sv1849, sv1854)
lsv_death <- c(lsv1849, lsv1854)

sv_area <- paste0("sv_", c(1:length(sv1849), 1:length(sv1854)))
lsv_area <- paste0("lsv_", c(1:length(lsv1849), 1:length(lsv1854)))

sv_year <- c(rep("1849", length(sv1849)), rep("1854", length(sv1854)))
lsv_year <- c(rep("1849", length(lsv1849)), rep("1854", length(lsv1854)))

sv <- data.frame(
  area = sv_area,
  year = sv_year,
  death = sv_death,
  company = "Southwark and Vauxhall"
)
lsv <- data.frame(
  area = lsv_area,
  year = lsv_year,
  death = lsv_death,
  company = "Lambeth & Southwark and Vauxhall"
)

js_df <- rbind(sv, lsv) %>%
  mutate(LSV = if_else(company == "Lambeth & Southwark and Vauxhall", 1, 0))

js_sum <- js_df %>%
  group_by(company, LSV, year) %>%
  summarise(death = sum(death))

js_grp_summary <- js_sum %>%
  mutate(year = paste("year", year, sep = "_")) %>%
  spread(year, death) %>%
  mutate(gap = year_1854 - year_1849, gap_rate = year_1854 / year_1849 - 1)
js_grp_summary

js_did <- js_sum %>%
  mutate(D1854 = if_else(year == 1854, 1, 0)) %>%
  lm(formula = death ~ LSV * D1854) %>%
  tidy()
js_did

js_did_area <- js_df %>%
  mutate(D1854 = if_else(year == 1854 ,1, 0)) %>%
  lm(formula = death ~ LSV + area + D1854 + LSV:D1854) %>%
  tidy() %>%
  filter(!str_detect(term, "area"))
js_did_area