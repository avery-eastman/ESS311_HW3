library(tidyverse)

data <- read_csv("tree_dataESS311.csv")

data_clean <- data |>
  select(year, Tree_Number, year_planted, basal_area)


slopes <- data_clean |>
  filter(year %in% c(2012, 2015)) |>
  group_by(Tree_Number, year_planted) |>
  summarise(
    slope = (last(basal_area) - first(basal_area))/3,
    .groups = "drop"
  )

summary_stats <- slopes %>%
  group_by(year_planted) %>%
  summarise(
    mean_slope = mean(slope),
    sd_slope = sd(slope),
    n = n()
  )

first<- ggplot(slopes, aes(x = factor(year_planted), y = slope)) +
  geom_boxplot(alpha = 0.3) +
  geom_jitter(width = 0.1, size = 3) +
  labs(
    x = "Year Planted",
    y = "Growth rate (cm² basal area per year)"
  ) +
  theme_minimal()

ggplot(slopes, aes(x = factor(year_planted), y = slope)) +
  geom_boxplot(alpha = 0.3, outlier.shape = NA) +  # hide outliers so points don't overlap
  geom_jitter(
    aes(color = Tree_Number),
    width = 0.1,
    size = 3
  ) +
  labs(
    x = "Year Planted",
    y = "Growth rate (cm² basal area per year)",
    color = "Tree ID"
  ) +
  scale_y_continuous(expand = expansion(mult = c(0.05, 0.2))) +
  theme_minimal()


