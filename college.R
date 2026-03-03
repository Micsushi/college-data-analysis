library(ggplot2)
library(dplyr)

setwd(dirname(rstudioapi::getSourceEditorContext()$path))
recent_grads <- read.csv("recent-grads.csv", stringsAsFactors = FALSE)

business <- recent_grads %>%
  filter(Major_category == "Business") %>%
  mutate(Major = tools::toTitleCase(tolower(Major)))

clean_theme <- theme_minimal(base_size = 13) +
  theme(
    plot.title = element_text(face = "bold"),
    panel.grid = element_blank(),
    axis.line = element_line(color = "black", linewidth = 0.4)
  )

ggplot(business, aes(x = reorder(Major, Total), y = Total)) +
  geom_col(fill = "steelblue") +
  coord_flip() +
  scale_y_continuous(labels = scales::comma) +
  labs(title = "Number of Graduates by Business Major", x = NULL, y = "Total Graduates") +
  clean_theme

ggplot(business, aes(x = reorder(Major, Median), y = Median)) +
  geom_col(fill = "steelblue") +
  coord_flip() +
  scale_y_continuous(labels = scales::dollar) +
  labs(title = "Median Earnings by Business Major", x = NULL, y = "Annual Earnings (Full-Time, Year-Round)") +
  clean_theme

ggplot(business, aes(x = Total, y = Median, color = Major)) +
  geom_point(size = 3) +
  geom_smooth(method = "lm", se = FALSE, color = "red", linewidth = 0.5) +
  scale_x_continuous(labels = scales::comma) +
  scale_y_continuous(labels = scales::dollar) +
  labs(title = "Number of Graduates vs. Median Earnings", x = "Total Graduates", y = "Median Annual Earnings", color = "Major") +
  clean_theme +
  theme(legend.position = "right")

library(tidyr)

gender_data <- business %>%
  select(Major, Men, Women) %>%
  pivot_longer(cols = c(Men, Women), names_to = "Gender", values_to = "Count")

ggplot(gender_data, aes(x = reorder(Major, Count, sum), y = Count, fill = Gender)) +
  geom_col(position = "dodge") +
  coord_flip() +
  scale_y_continuous(labels = scales::comma) +
  scale_fill_manual(values = c("Men" = "steelblue", "Women" = "coral")) +
  labs(title = "Male vs. Female Graduates by Business Major", x = NULL, y = "Number of Graduates", fill = NULL) +
  clean_theme

ggplot(business, aes(x = ShareWomen, y = Median, color = Major)) +
  geom_point(size = 3) +
  geom_smooth(method = "lm", se = FALSE, color = "red", linewidth = 0.5) +
  scale_x_continuous(labels = scales::percent) +
  scale_y_continuous(labels = scales::dollar) +
  labs(title = "Share of Women vs. Median Earnings", x = "Share of Women", y = "Median Annual Earnings", color = "Major") +
  clean_theme +
  theme(legend.position = "right")

ggplot(business, aes(x = ShareWomen, y = Total, color = Major)) +
  geom_point(size = 3) +
  geom_smooth(method = "lm", formula = y ~ poly(x, 2), se = FALSE, color = "red", linewidth = 0.5) +
  geom_vline(xintercept = 0.5, linetype = "dashed", color = "gray40") +
  scale_x_continuous(labels = scales::percent, limits = c(0, 1)) +
  scale_y_continuous(labels = scales::comma) +
  labs(title = "Share of Women vs. Total Graduates", x = "Share of Women", y = "Total Graduates", color = "Major") +
  clean_theme +
  theme(legend.position = "right")
