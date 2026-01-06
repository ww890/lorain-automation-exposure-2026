# ==============================================================================
# Automation Exposure and Wage Risk in Lorain County, Ohio
# A Descriptive Snapshot
# ==============================================================================

library(tidyverse)
library(readxl)
library(readr)
library(janitor)
library(stringr)
library(ggplot2)
library(tidyr)

# ==============================================================================
# Data Loading and Preparation
# ==============================================================================

# Load O*NET occupation data
onet_occ <- read_excel(
  "data/raw/onet/Occupation Data.xlsx",
) %>%
  clean_names() %>%
  rename(soc_10 = o_net_soc_code)

# Load automation exposure data
auto_exp <- read_excel(
  "data/raw/onet/LMII-Automation-Exposure-Index-2019-OES.xlsx", 
  sheet = "automation data"
) %>%
  clean_names() %>%
  rename(
    soc_10 = oes_2019,
    exposure = automation_risk_category_1_low_10_high
  )

# Merge O*NET and automation data
onet_lmi_merged <- onet_occ %>%
  left_join(auto_exp, by = "soc_10") %>%
  mutate(soc_7 = str_sub(soc_10, 1, 7))

# Aggregate exposure to 7-digit SOC level
onet_lmi_merged_7 <- onet_lmi_merged %>%
  group_by(soc_7) %>%
  summarize(exposure = mean(exposure, na.rm = TRUE))

# Load Ohio labor market data
ohio_lmi <- read_excel("data/raw/IOWage.xlsx") %>%
  clean_names()

ohio_lmi_clean <- ohio_lmi %>%
  filter(wage_type == "Hourly wage") %>%
  rename(soc_7 = occupation_code)

# Filter to Lorain County (Workforce Area 4)
ohio_jobs_wa4 <- ohio_lmi_clean %>%
  filter(str_detect(area, "Workforce Area 4"))

# Merge local employment with automation exposure
lorain_with_expo <- ohio_jobs_wa4 %>%
  left_join(onet_lmi_merged_7, by = "soc_7")

# Create analysis dataset
analysis_df <- lorain_with_expo %>%
  filter(!is.na(exposure)) %>%
  mutate(
    employment_count = as.numeric(total_employment),
    hourly_wage_median = as.numeric(median_wage),
    exposure_cat = case_when(
      exposure >= 7 ~ "High",
      exposure >= 4 ~ "Medium",
      TRUE ~ "Low"
    )
  )

# Save processed data
write_excel_csv(onet_occ, "data/processed/onet-occupations-clean.csv")
write_excel_csv(auto_exp, "data/processed/automation-exposure-clean.csv")
write_csv(onet_lmi_merged, "data/processed/onet-exposure-merged.csv")


# ==============================================================================
# 1. What does work look like in Lorain County today?
# ==============================================================================

# Total employment
total_jobs <- analysis_df %>%
  summarize(
    total_employment = sum(employment_count, na.rm = TRUE)
  )

# Overall wage distribution
wage_summary <- analysis_df %>%
  summarize(
    median_wage = median(hourly_wage_median, na.rm = TRUE),
    mean_wage = mean(hourly_wage_median, na.rm = TRUE),
    q25 = quantile(hourly_wage_median, 0.25, na.rm = TRUE),
    q75 = quantile(hourly_wage_median, 0.75, na.rm = TRUE),
    min_wage = min(hourly_wage_median, na.rm = TRUE),
    max_wage = max(hourly_wage_median, na.rm = TRUE)
  )

# Wage distribution by brackets
wage_distribution <- analysis_df %>%
  mutate(
    wage_bracket = case_when(
      hourly_wage_median < 15 ~ "< $15/hr",
      hourly_wage_median < 20 ~ "$15-20/hr",
      hourly_wage_median < 25 ~ "$20-25/hr",
      hourly_wage_median < 30 ~ "$25-30/hr",
      TRUE ~ "$30+/hr"
    )
  ) %>%
  group_by(wage_bracket) %>%
  summarize(
    total_employment = sum(employment_count, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    share_of_jobs = total_employment / sum(total_employment)
  ) %>%
  arrange(wage_bracket)

# Top 10 largest occupations by employment
top10_by_employment <- analysis_df %>%
  arrange(desc(employment_count)) %>%
  select(occupation, soc_7, employment_count, hourly_wage_median) %>%
  slice_head(n = 10) %>%
  mutate(
    share_of_total = employment_count / sum(analysis_df$employment_count, na.rm = TRUE)
  )


# ==============================================================================
# 2. Automation Exposure Across the Local Workforce
# ==============================================================================

# Overall exposure distribution
exposure_summary <- analysis_df %>%
  summarize(
    mean_exposure = mean(exposure, na.rm = TRUE),
    median_exposure = median(exposure, na.rm = TRUE),
    weighted_exposure = weighted.mean(
      exposure, 
      employment_count, 
      na.rm = TRUE
    )
  )

# Employment by exposure category
exposure_distribution <- analysis_df %>%
  group_by(exposure_cat) %>%
  summarize(
    total_employment = sum(employment_count, na.rm = TRUE),
    median_wage = median(hourly_wage_median, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    employment_share = total_employment / sum(total_employment)
  )

# Top 10 most vulnerable jobs (highest exposure)
top10_most_vulnerable <- analysis_df %>%
  filter(employment_count >= 50) %>%
  arrange(desc(exposure), desc(employment_count)) %>%
  select(occupation, soc_7, employment_count, hourly_wage_median, exposure) %>%
  slice_head(n = 10) %>%
  mutate(
    share_of_total = employment_count / sum(analysis_df$employment_count, na.rm = TRUE),
    wage_category = case_when(
      hourly_wage_median < 15 ~ "Low wage",
      hourly_wage_median < 25 ~ "Mid wage",
      TRUE ~ "High wage"
    )
  )


# ==============================================================================
# 3. Who faces the highest risk of economic disruption?
# ==============================================================================

# Create wage and exposure categories
wage_expo_df <- analysis_df %>%
  select(
    soc_7,
    occupation,
    exposure,
    hourly_wage_median,
    employment_count
  ) %>%
  filter(
    !is.na(exposure),
    !is.na(hourly_wage_median),
    hourly_wage_median > 0,
    employment_count > 0
  ) %>%
  mutate(
    wage_level = case_when(
      hourly_wage_median < 15 ~ "Low Wage",
      hourly_wage_median < 25 ~ "Mid Wage",
      TRUE ~ "High Wage"
    ),
    exposure_level = case_when(
      exposure >= 7 ~ "High Exposure",
      exposure >= 4 ~ "Medium Exposure",
      TRUE ~ "Low Exposure"
    )
  )

# Convert to ordered factors
wage_expo_df <- wage_expo_df %>%
  mutate(
    exposure_level = factor(
      exposure_level,
      levels = c("Low Exposure", "Medium Exposure", "High Exposure"),
      ordered = TRUE
    ),
    wage_level = factor(
      wage_level,
      levels = c("Low Wage", "Mid Wage", "High Wage"),
      ordered = TRUE
    )
  )

# Cross-tabulation of wage and exposure
wage_expo_table <- wage_expo_df %>%
  group_by(wage_level, exposure_level) %>%
  summarize(
    total_employment = sum(employment_count, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  group_by(wage_level) %>%
  mutate(
    share = total_employment / sum(total_employment)
  ) %>%
  ungroup()

# Pivot to wide format for publication
wage_expo_wide <- wage_expo_table %>%
  select(wage_level, exposure_level, share) %>%
  pivot_wider(
    names_from = exposure_level,
    values_from = share
  )

# ==============================================================================
# Top 10 Jobs by Wage-Exposure Category Combinations
# ==============================================================================

# Create function to get top 10 jobs for each combination
get_top10_by_category <- function(wage_cat, expo_cat) {
  wage_expo_df %>%
    filter(
      wage_level == wage_cat,
      exposure_level == expo_cat,
      employment_count >= 50  # meaningful employment threshold
    ) %>%
    arrange(desc(employment_count)) %>%
    select(occupation, soc_7, employment_count, hourly_wage_median, exposure) %>%
    slice_head(n = 10) %>%
    mutate(
      share_of_total = employment_count / sum(analysis_df$employment_count, na.rm = TRUE),
      category = paste(wage_cat, "-", expo_cat)
    )
}

# Generate tables for all 9 combinations
low_wage_low_expo <- get_top10_by_category("Low Wage", "Low Exposure")
low_wage_med_expo <- get_top10_by_category("Low Wage", "Medium Exposure")
low_wage_high_expo <- get_top10_by_category("Low Wage", "High Exposure")

mid_wage_low_expo <- get_top10_by_category("Mid Wage", "Low Exposure")
mid_wage_med_expo <- get_top10_by_category("Mid Wage", "Medium Exposure")
mid_wage_high_expo <- get_top10_by_category("Mid Wage", "High Exposure")

high_wage_low_expo <- get_top10_by_category("High Wage", "Low Exposure")
high_wage_med_expo <- get_top10_by_category("High Wage", "Medium Exposure")
high_wage_high_expo <- get_top10_by_category("High Wage", "High Exposure")

# Combine all into one master table
all_categories_top10 <- bind_rows(
  low_wage_low_expo,
  low_wage_med_expo,
  low_wage_high_expo,
  mid_wage_low_expo,
  mid_wage_med_expo,
  mid_wage_high_expo,
  high_wage_low_expo,
  high_wage_med_expo,
  high_wage_high_expo
)


# ==============================================================================
# Additional Analysis (Formal Correlations)
# ==============================================================================

# Filter for meaningful employment (50+ workers)
q2_df <- analysis_df %>%
  select(
    occupation,
    soc_7,
    exposure,
    hourly_wage_median,
    employment_count
  ) %>%
  filter(
    employment_count >= 50,
    !is.na(exposure),
    !is.na(hourly_wage_median),
    hourly_wage_median > 0
  )

# Scatter plot: Automation exposure vs wage
ggplot(q2_df, aes(x = exposure, y = hourly_wage_median)) +
  geom_point(alpha = 0.6) +
  geom_smooth(method = "lm", se = FALSE, color = "blue") +
  labs(
    title = "Automation Exposure vs Hourly Wage\nLorain County Occupations",
    x = "Automation Exposure Score (1 = Low, 10 = High)",
    y = "Median Hourly Wage ($)"
  ) +
  theme_minimal()

ggsave(
  filename = "outputs/wage_exposure_scatter.png",
  width = 7,
  height = 5,
  dpi = 300
)

# Spearman correlation
cor_spearman <- cor(
  q2_df$exposure,
  q2_df$hourly_wage_median,
  use = "complete.obs",
  method = "spearman"
)

# Weighted scatter plot
ggplot(q2_df, aes(
  x = exposure,
  y = hourly_wage_median
)) +
  geom_point(aes(size = employment_count), alpha = 0.6) +
  geom_smooth(
    aes(weight = employment_count),
    method = "lm",
    se = FALSE,
    color = "blue"
  ) +
  scale_size_continuous(name = "Employment") +
  labs(
    title = "Automation Exposure vs Hourly Wage\nWeighted by Employment",
    x = "Automation Exposure Score",
    y = "Median Hourly Wage ($)"
  ) +
  theme_minimal()

ggsave(
  filename = "outputs/weighted_wage_exposure_scatter.png",
  width = 7,
  height = 5,
  dpi = 300
)


# ==============================================================================
# Additional Analysis (High Exposure Occupations)
# ==============================================================================

# Top 10 high exposure jobs by employment
top10_high_expo <- analysis_df %>%
  filter(exposure_cat == "High") %>%
  arrange(desc(employment_count)) %>%
  select(
    occupation,
    soc_7,
    employment_count,
    hourly_wage_median,
    exposure
  ) %>%
  slice_head(n = 10)