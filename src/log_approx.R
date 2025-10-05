# \log(X_1) - \log(X_2) \sim \frac{X_1 - X_2}{X_2}がどれくらい成り立ちそうかの確認
# |X_1 - X_2|が大きくなるほど誤差は大きくなるので、目安程度に使うのが重要そう。|X_1 - X_2| <= 0.2くらいなら良さげ。
library("tidyverse")


x2_val <- 100
data <- tibble(x1 = seq(50, 150, by = 0.1)) %>%
  mutate(
    x2 = x2_val,
    approx_change = (x1 - x2) / x2,
    true_change = log(x1) - log(x2)
  )

ggplot(
  data = data,
  mapping = aes(x = approx_change, y = true_change)
) +
geom_point(color = "blue", alpha = 0.7) +
geom_abline(intercept = 0, slope = 1, color = "red", linetype = "dashed", size = 1) +
labs(
  title = "log approximation check",
  x = "approximate value",
  y = "true value"
)