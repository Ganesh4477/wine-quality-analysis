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

# ---------------------------------------------------------------------------
# 4. Figure 1: share rated 7 or higher, with 95% Wilson intervals
# ---------------------------------------------------------------------------

summary_tab <- wine %>%
  group_by(type) %>%
  summarise(n = n(), k = sum(good), p = k / n, .groups = "drop") %>%
  mutate(z = qnorm(0.975),
         denom = 1 + z^2 / n,
         centre = (p + z^2 / (2 * n)) / denom,
         half = z * sqrt(p * (1 - p) / n + z^2 / (4 * n^2)) / denom,
         lower = centre - half,
         upper = centre + half)

print(summary_tab)

p1 <- ggplot(summary_tab, aes(x = type, y = p, fill = type)) +
  geom_col(width = 0.45, alpha = 0.85) +
  geom_errorbar(aes(ymin = lower, ymax = upper), width = 0.11, linewidth = 0.8) +
  geom_text(aes(y = upper, label = sprintf("%.1f%%", 100 * p)),
            vjust = -0.7, size = 4) +
  scale_fill_manual(values = c("#8C3B3B", "#D4BC5E"), name = "Wine type") +
  scale_y_continuous(labels = scales::percent, limits = c(0, 0.27)) +
  labs(title = "Share of wines rated 7 or higher, by wine type",
       x = "Wine type",
       y = "Proportion of wines rated 7 or higher") +
  theme_minimal(base_size = 12) +
  theme(legend.position = "bottom")

ggsave("figures/figure1_proportions.png", p1, width = 6.2, height = 4.2, dpi = 300)

# ---------------------------------------------------------------------------
# 5. Two sample test for a difference in proportions
# ---------------------------------------------------------------------------

test <- prop.test(x = c(217, 1060), n = c(1599, 4898))
print(test)

# ---------------------------------------------------------------------------
# 6. Effect sizes
# ---------------------------------------------------------------------------

p_red <- 217 / 1599
p_white <- 1060 / 4898

risk_ratio <- p_white / p_red
odds_ratio <- (p_white / (1 - p_white)) / (p_red / (1 - p_red))
cohens_h <- 2 * asin(sqrt(p_white)) - 2 * asin(sqrt(p_red))

cat("Risk ratio =", round(risk_ratio, 3), "\n")
cat("Odds ratio =", round(odds_ratio, 3), "\n")
cat("Cohen's h =", round(cohens_h, 3), "\n")

# ---------------------------------------------------------------------------
# 7. Sensitivity check: repeat the test without duplicate rows
# ---------------------------------------------------------------------------

clean <- wine[!duplicated(wine[, 1:12]), ]
cat("Rows after removing duplicates =", nrow(clean), "\n")

clean_tab <- table(clean$type, clean$good)
clean_tab
prop.test(x = clean_tab[, "TRUE"], n = rowSums(clean_tab), correct = FALSE)
