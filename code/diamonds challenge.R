library(ggplot2)
library(tidyverse)

# Create new dataframe for statistics
DiamondStats <- diamonds %>%
  # rename dimensions so it is clearer
  rename(
    Length = x,
    Width = y,
    Depth = z
  ) %>%
  # # remove cases that have a measurement of 0 (or negative)
  # filter(
  #   Length > 0,
  #   Width > 0,
  #   Depth > 0
  # ) %>%
  ############ Not implemented, don't think I'm supposed to remove diamonds with measurements of 0
  #
  # change the dimensions into rows so the cases are combinations of a cut and dimension
  pivot_longer(
    cols = c(Length,Width,Depth),
    names_to = "measurement",
    values_to = "value"
  ) %>%
  summarize(
    # calculating all statistics for each dimension
    count = n(),
    min = min(value, na.rm = TRUE),
    Q1 = quantile(value, probs = 0.25, na.rm = TRUE),
    median = median(value, na.rm = TRUE),
    Q3 = quantile(value, probs = 0.75, na.rm = TRUE),
    max = max(value, na.rm = TRUE),
    mad = mad(value, na.rm = TRUE),
    mean = mean(value, na.rm = TRUE),
    stddev = sd(value, na.rm = TRUE),
    # calculates statistics by groups of a certain cut and dimension
    .by = c(cut,measurement)
  )