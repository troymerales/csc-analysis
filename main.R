# =========================================================
# CSC FINANCIAL RATIO ANALYSIS
# =========================================================

# ================================
# Libraries
# ================================

library(readr)
library(ggplot2)
library(dplyr)
library(tidyr)
library(Hmisc)
library(corrplot)

# ================================
# Data Import
# ================================

csc <- read.csv("csc.csv")

# ================================
# Data Cleaning
# ================================

# Convert all variables except Year to numeric
csc <- csc %>%
  mutate(
    across(-Year, as.numeric)
  )

# ================================
# Variable Labels
# ================================

ratio_labels <- c(
  "Net.Asset.Growth"             = "Net Asset Growth",
  "Quick.Ratio"                  = "Quick Ratio",
  "Donor.Dependency"             = "Donor Dependency",
  "Revenue.Composition"          = "Revenue Composition",
  "Program.Efficiency.Ratio"     = "Program Efficiency",
  "Administrative.Expense.Ratio" = "Administrative Expense",
  "Fundraising.Efficiency"       = "Fundraising Efficiency",
  "Debt.Ratio"                   = "Debt Ratio"
)

# =========================================================
# DESCRIPTIVE STATISTICS
# =========================================================

summary_table <- csc %>%
  select(-Year) %>%
  summarise(
    across(
      everything(),
      list(
        Mean   = ~ mean(., na.rm = TRUE),
        SD     = ~ sd(., na.rm = TRUE),
        Min    = ~ min(., na.rm = TRUE),
        Median = ~ median(., na.rm = TRUE),
        Max    = ~ max(., na.rm = TRUE)
      )
    )
  ) %>%
  pivot_longer(
    cols = everything(),
    names_to = c("Variable", ".value"),
    names_sep = "_(?=[^_]+$)"
  ) %>%
  mutate(
    Variable = recode(Variable, !!!ratio_labels)
  ) %>%
  mutate(
    across(where(is.numeric), round, 3)
  )

cat("\n========================================================\n")
cat("DESCRIPTIVE STATISTICS\n")
cat("========================================================\n")

print(summary_table)

# =========================================================
# TREND ANALYSIS
# =========================================================

# Standardize Variables
csc_z <- csc %>%
  mutate(
    across(-Year, scale)
  )

# Convert to Long Format
csc_long <- csc_z %>%
  pivot_longer(
    cols = -Year,
    names_to = "Ratio",
    values_to = "Value"
  ) %>%
  mutate(
    Variable = recode(Ratio, !!!ratio_labels)
  )

# Trend Plot
ggplot(csc_long,
       aes(x = Year,
           y = Value,
           color = Variable)) +
  geom_line(linewidth = 1) +
  labs(
    title = "CSC Financial Ratio Trends",
    x = "Year",
    y = "Standardized Value",
    color = "Financial Ratios"
  ) +
  theme_minimal()

# =========================================================
# GROWTH RATE TABLE (2013–2018)
# =========================================================

growth_summary_1 <- growth_rates_df %>%
  
  rename_with(
    ~ gsub("^gr_", "", .x),
    -Year
  ) %>%
  
  pivot_longer(
    cols = -Year,
    names_to = "Variable",
    values_to = "GrowthRate"
  ) %>%
  
  mutate(
    Variable = recode(Variable, !!!ratio_labels)
  ) %>%
  
  pivot_wider(
    names_from = Year,
    values_from = GrowthRate
  ) %>%
  
  select(
    Variable,
    `2013`, `2014`, `2015`,
    `2016`, `2017`, `2018`
  ) %>%
  
  mutate(
    across(where(is.numeric), ~ round(., 2))
  )

cat("\n========================================================\n")
cat("GROWTH RATES OF FINANCIAL RATIOS (%) : 2013–2018\n")
cat("========================================================\n")

print(growth_summary_1)



# =========================================================
# GROWTH RATE TABLE (2019–2024)
# =========================================================

growth_summary_2 <- growth_rates_df %>%
  
  rename_with(
    ~ gsub("^gr_", "", .x),
    -Year
  ) %>%
  
  pivot_longer(
    cols = -Year,
    names_to = "Variable",
    values_to = "GrowthRate"
  ) %>%
  
  mutate(
    Variable = recode(Variable, !!!ratio_labels)
  ) %>%
  
  pivot_wider(
    names_from = Year,
    values_from = GrowthRate
  ) %>%
  
  select(
    Variable,
    `2019`, `2020`, `2021`,
    `2022`, `2023`, `2024`
  ) %>%
  
  mutate(
    across(where(is.numeric), ~ round(., 2))
  )

cat("\n========================================================\n")
cat("GROWTH RATES OF FINANCIAL RATIOS (%) : 2019–2024\n")
cat("========================================================\n")

print(growth_summary_2)
# Convert to Long Format
growth_long <- growth_rates_df %>%
  pivot_longer(
    cols = starts_with("gr_"),
    names_to = "Ratio",
    values_to = "GrowthRate"
  ) %>%
  mutate(
    Ratio = gsub("^gr_", "", Ratio),
    Variable = recode(Ratio, !!!ratio_labels)
  )

# Growth Rate Plot
ggplot(growth_long,
       aes(x = Year,
           y = GrowthRate,
           color = Variable)) +
  geom_line(linewidth = 1) +
  labs(
    title = "Growth Rates of CSC Financial Ratios",
    x = "Year",
    y = "Growth Rate (%)",
    color = "Financial Ratios"
  ) +
  theme_minimal()


# =========================================================
# CORRELATION ANALYSIS
# =========================================================

# Short Variable Names
short_labels <- c(
  "Net.Asset.Growth"             = "NAG",
  "Quick.Ratio"                  = "QR",
  "Donor.Dependency"             = "DD",
  "Revenue.Composition"          = "RC",
  "Program.Efficiency.Ratio"     = "PER",
  "Administrative.Expense.Ratio" = "AER",
  "Fundraising.Efficiency"       = "FE",
  "Debt.Ratio"                   = "DR"
)

# Select Variables
csc_selected <- csc %>%
  select(all_of(names(short_labels)))

# Pearson Correlation Test
cor_test <- rcorr(
  as.matrix(csc_selected),
  type = "pearson"
)

# =========================================================
# CORRELATION MATRIX
# =========================================================

correlation_matrix <- round(cor_test$r, 2)

# Apply Short Labels
rownames(correlation_matrix) <- short_labels[rownames(correlation_matrix)]
colnames(correlation_matrix) <- short_labels[colnames(correlation_matrix)]

cat("\n========================================================\n")
cat("PEARSON CORRELATION MATRIX\n")
cat("========================================================\n")

print(correlation_matrix)

# =========================================================
# P-VALUE MATRIX
# =========================================================

pvalue_matrix <- round(cor_test$P, 3)

# Apply Short Labels
rownames(pvalue_matrix) <- short_labels[rownames(pvalue_matrix)]
colnames(pvalue_matrix) <- short_labels[colnames(pvalue_matrix)]

cat("\n========================================================\n")
cat("P-VALUE MATRIX\n")
cat("========================================================\n")

print(pvalue_matrix)

# =========================================================
# SHORT LABEL REFERENCE
# =========================================================

label_reference <- data.frame(
  Abbreviation = unname(short_labels),
  Variable = unname(ratio_labels)
)

cat("\n========================================================\n")
cat("VARIABLE ABBREVIATIONS\n")
cat("========================================================\n")

print(label_reference)

# =========================================================
# CORRELOGRAM
# =========================================================

# Create Copy of Correlation Matrix
corr_matrix <- cor_test$r
p_matrix <- cor_test$P

# Apply Short Labels
rownames(corr_matrix) <- short_labels[rownames(corr_matrix)]
colnames(corr_matrix) <- short_labels[colnames(corr_matrix)]

rownames(p_matrix) <- short_labels[rownames(p_matrix)]
colnames(p_matrix) <- short_labels[colnames(p_matrix)]

# Correlogram
corrplot(
  corr_matrix,
  method = "color",
  type = "upper",
  p.mat = p_matrix,
  sig.level = 0.05,
  insig = "blank",
  addCoef.col = "black",
  tl.col = "black",
  tl.srt = 0,
  title = "Correlogram of CSC Financial Ratios",
  mar = c(0, 0, 3, 0)
)
