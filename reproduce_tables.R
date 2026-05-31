# =============================================================================
# reproduce_tables.R
# Reproduce all summary tables from the systematic review manuscript.
# Source: EEG-AD-MCI-Systematic-Review-2005-2025
#
# Usage:
#   Rscript reproduce_tables.R
#
# Output: CSV tables saved to ./output/tables/
# =============================================================================

library(dplyr)
library(stringr)
library(tidyr)

# --- Paths -------------------------------------------------------------------
DATASET_PERF  <- "CLASSIFICATION_TASKS_PERFORMANCE.csv"
DATASET_STUDY <- "118-REVIEW-ARTICLES-2005-2025.csv"
OUTPUT_DIR    <- "output/tables"

dir.create(OUTPUT_DIR, recursive = TRUE, showWarnings = FALSE)

# --- Load data ---------------------------------------------------------------
df_perf <- read.csv(DATASET_PERF,  stringsAsFactors = FALSE)
df_rob  <- read.csv(DATASET_STUDY, stringsAsFactors = FALSE)

# =============================================================================
# Table 1: Accuracy summary by model category
# =============================================================================
main_tasks <- c("HCvsMCI", "MCIvsAD", "HCvsMCIvsAD")

model_stats <- df_perf %>%
  filter(!is.na(acc), !is.na(clf_group)) %>%
  group_by(clf_group) %>%
  summarise(
    N          = n(),
    Mean       = round(mean(acc), 2),
    SD         = round(sd(acc), 2),
    Median     = round(median(acc), 2),
    IQR        = round(IQR(acc), 2),
    Min        = round(min(acc), 2),
    Max        = round(max(acc), 2),
    .groups    = "drop"
  ) %>%
  rename(`Model Category` = clf_group)

write.csv(model_stats, file.path(OUTPUT_DIR, "tab_accuracy_by_model.csv"), row.names = FALSE)
cat("Saved: tab_accuracy_by_model.csv\n")

# =============================================================================
# Table 2: Accuracy summary by classification task
# =============================================================================
task_stats <- df_perf %>%
  filter(tasks %in% main_tasks, !is.na(acc)) %>%
  group_by(tasks) %>%
  summarise(
    N          = n(),
    Mean       = round(mean(acc), 2),
    SD         = round(sd(acc), 2),
    Median     = round(median(acc), 2),
    IQR        = round(IQR(acc), 2),
    Min        = round(min(acc), 2),
    Max        = round(max(acc), 2),
    .groups    = "drop"
  ) %>%
  rename(Task = tasks)

write.csv(task_stats, file.path(OUTPUT_DIR, "tab_accuracy_by_task.csv"), row.names = FALSE)
cat("Saved: tab_accuracy_by_task.csv\n")

# =============================================================================
# Table 3: Metric coverage across task-level rows
# =============================================================================
metric_coverage <- data.frame(
  Metric = c("Accuracy", "Validation type", "Sensitivity", "Specificity",
             "F1-score", "AUC", "Precision", "Recall"),
  Column = c("acc", "valid", "sen", "spe", "f1s", "AUC", "pre", "rec")
) %>%
  rowwise() %>%
  mutate(
    Available = sum(!is.na(df_perf[[Column]]) & df_perf[[Column]] != ""),
    Percent   = round(100 * Available / nrow(df_perf), 1)
  ) %>%
  ungroup() %>%
  select(Metric, Available, Percent)

write.csv(metric_coverage, file.path(OUTPUT_DIR, "tab_metric_coverage.csv"), row.names = FALSE)
cat("Saved: tab_metric_coverage.csv\n")

# =============================================================================
# Table 4: Validation and reporting profile
# =============================================================================
validation_profile <- data.frame(
  Indicator = c(
    "External validation reported",
    "Internal validation only",
    "No/unclear predictive validation",
    "Class imbalance reported",
    "Sensitivity or specificity reported",
    "High data-leakage risk",
    "High overall risk of bias"
  ),
  Count = c(
    sum(df_rob$ExternalValidation, na.rm = TRUE),
    sum(df_rob$InternalOnly, na.rm = TRUE),
    nrow(df_rob) - sum(df_rob$ExternalValidation, na.rm = TRUE) - sum(df_rob$InternalOnly, na.rm = TRUE),
    sum(df_rob$ClassImBalance == "Yes (imbalanced)", na.rm = TRUE),
    sum(df_rob$SensSpecReported, na.rm = TRUE),
    sum(df_rob$Risk_DataLeakage == "High", na.rm = TRUE),
    sum(df_rob$Risk_Overall == "High", na.rm = TRUE)
  )
) %>%
  mutate(Percent = round(100 * Count / nrow(df_rob), 1))

write.csv(validation_profile, file.path(OUTPUT_DIR, "tab_validation_profile.csv"), row.names = FALSE)
cat("Saved: tab_validation_profile.csv\n")

# =============================================================================
# Table 5: Risk of bias summary by domain
# =============================================================================
risk_domains <- c(
  "Risk_SampleSize", "Risk_Validation", "Risk_Imbalance",
  "Risk_DataLeakage", "Risk_ReferenceStandard", "Risk_Overall"
)

domain_labels <- c(
  Risk_SampleSize       = "Sample size adequacy",
  Risk_Validation       = "Validation strategy",
  Risk_Imbalance        = "Class imbalance handling",
  Risk_DataLeakage      = "Data leakage",
  Risk_ReferenceStandard = "Reference standard clarity",
  Risk_Overall          = "Overall risk"
)

rob_summary <- data.frame(Domain = character(), Low = character(),
                          High = character(), Unclear = character(),
                          stringsAsFactors = FALSE)

for (dom in risk_domains) {
  counts <- df_rob %>%
    pull(!!dom) %>%
    factor(levels = c("Low", "High", "Unclear")) %>%
    table()

  n_low     <- ifelse("Low" %in% names(counts), counts["Low"], 0)
  n_high    <- ifelse("High" %in% names(counts), counts["High"], 0)
  n_unclear <- ifelse("Unclear" %in% names(counts), counts["Unclear"], 0)
  total     <- n_low + n_high + n_unclear

  rob_summary <- rbind(rob_summary, data.frame(
    Domain  = domain_labels[dom],
    Low     = paste0(n_low,     " (", round(100 * n_low / total, 1), "%)"),
    High    = paste0(n_high,    "(", round(100 * n_high / total, 1), "%)"),
    Unclear = paste0(n_unclear, " (", round(100 * n_unclear / total, 1), "%)"),
    stringsAsFactors = FALSE
  ))
}

write.csv(rob_summary, file.path(OUTPUT_DIR, "tab_risk_of_bias_summary.csv"), row.names = FALSE)
cat("Saved: tab_risk_of_bias_summary.csv\n")

# =============================================================================
# Table 6: Accuracy vs sample size regression stats
# =============================================================================
df_ss <- df_perf %>%
  filter(!is.na(acc), !is.na(n_participants), n_participants > 0, !is.na(clf_group)) %>%
  mutate(logN = log10(n_participants))

ss_stats <- df_ss %>%
  group_by(clf_group) %>%
  summarise(
    N    = n(),
    beta = round(coef(lm(acc ~ logN))[["logN"]], 3),
    p    = signif(summary(lm(acc ~ logN))$coefficients["logN", "Pr(>|t|)"], 3),
    R2   = round(summary(lm(acc ~ logN))$r.squared, 3),
    .groups = "drop"
  ) %>%
  rename(`Model Category` = clf_group)

write.csv(ss_stats, file.path(OUTPUT_DIR, "tab_accuracy_vs_sample_size.csv"), row.names = FALSE)
cat("Saved: tab_accuracy_vs_sample_size.csv\n")

# =============================================================================
# Table 7: HC vs MCI accuracy trend regression
# =============================================================================
df_hc_mci <- df_perf %>% filter(tasks == "HCvsMCI", !is.na(acc), !is.na(Year))

trend_model <- lm(acc ~ Year, data = df_hc_mci)
trend_stats <- data.frame(
  Task      = "HCvsMCI",
  beta_Year = round(coef(summary(trend_model))["Year", "Estimate"], 3),
  p_value   = signif(coef(summary(trend_model))["Year", "Pr(>|t|)"], 3),
  R2        = round(summary(trend_model)$r.squared, 3)
)

write.csv(trend_stats, file.path(OUTPUT_DIR, "tab_hc_mci_trend.csv"), row.names = FALSE)
cat("Saved: tab_hc_mci_trend.csv\n")

# =============================================================================
# Table 8: Supplementary - performance dataset from studies
# =============================================================================
table_perf <- df_perf %>%
  filter(tasks %in% c("HCvsMCI", "MCIvsAD", "HCvsMCIvsAD")) %>%
  select(Study = bib_id, Year, Model = clf_group,
         SampleSize = n_participants, Task = tasks,
         Accuracy = acc) %>%
  arrange(Year)

write.csv(table_perf, file.path(OUTPUT_DIR, "tab_study_performance_data.csv"), row.names = FALSE)
cat("Saved: tab_study_performance_data.csv\n")

# =============================================================================
# Done
# =============================================================================
cat("\nAll tables saved to", OUTPUT_DIR, "\n")