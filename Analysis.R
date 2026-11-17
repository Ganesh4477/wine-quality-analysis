# Analysis.R
# 7COM1079 Final Report, Group 14
# Research question: is the proportion of wines rated 7 or higher different
# between red and white Vinho Verde wines?
# Runs with R 4.6 and tidyverse plus base R only.

suppressPackageStartupMessages(library(tidyverse))

# The figure is written to this folder, so create it if it is missing.
dir.create("figures", showWarnings = FALSE)

# ---------------------------------------------------------------------------
# 1. Load both files and stack them
# ---------------------------------------------------------------------------

red <- read.csv("winequality-red.csv", sep = ";") %>%
  mutate(type = "Red")

white <- read.csv("winequality-white.csv", sep = ";") %>%
  mutate(type = "White")

wine <- bind_rows(red, white) %>%
  mutate(type = factor(type, levels = c("Red", "White")),
         good = quality >= 7)

# ---------------------------------------------------------------------------
# 2. Build the binary outcome
# The cut at 7 is fixed in advance and reported in Section 1.4.
# ---------------------------------------------------------------------------

count(wine, type, good)

# ---------------------------------------------------------------------------
# 3. Contingency table and row percentages
# ---------------------------------------------------------------------------

tab <- table(wine$type, wine$good)
addmargins(tab)
round(prop.table(tab, 1), 4)

