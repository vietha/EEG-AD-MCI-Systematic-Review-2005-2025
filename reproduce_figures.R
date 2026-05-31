# =============================================================================
# reproduce_figures.R
# Reproduce all figures from the systematic review manuscript.
# Source: EEG-AD-MCI-Systematic-Review-2005-2025
#
# Usage:
#   Rscript reproduce_figures.R
#
# Output: figures saved to ./output/figures/
# =============================================================================

library(ggplot2)
library(dplyr)
library(stringr)
library(tidyr)
library(scales)
library(patchwork)

# --- Paths -------------------------------------------------------------------
DATASET_PERF  <- "CLASSIFICATION_TASKS_PERFORMANCE.csv"
DATASET_STUDY <- "118-REVIEW-ARTICLES-2005-2025.csv"
OUTPUT_DIR    <- "output/figures"

dir.create(OUTPUT_DIR, recursive = TRUE, showWarnings = FALSE)

# --- Load data ---------------------------------------------------------------
df_perf <- read.csv(DATASET_PERF,  stringsAsFactors = FALSE)
df_rob  <- read.csv(DATASET_STUDY, stringsAsFactors = FALSE)

# --- Shared theme ------------------------------------------------------------
FIGURE_BASE_SIZE <- 11

paper_theme <- function(base_size = FIGURE_BASE_SIZE, legend_position = "bottom") {
  theme_minimal(base_size = base_size) +
    theme(
      plot.title       = element_text(size = base_size + 1, face = "bold"),
      plot.caption     = element_text(size = base_size - 2, colour = "gray30"),
      axis.title       = element_text(size = base_size),
      axis.text        = element_text(size = base_size - 1),
      legend.title     = element_text(size = base_size - 1),
      legend.text      = element_text(size = base_size - 2),
      legend.position  = legend_position,
      strip.text       = element_text(size = base_size - 1, face = "bold"),
      panel.grid.minor = element_blank()
    )
}

paper_theme_void <- function(base_size = FIGURE_BASE_SIZE, legend_position = "right") {
  theme_void(base_size = base_size) +
    theme(
      plot.title      = element_text(size = base_size + 1, face = "bold"),
      plot.caption    = element_text(size = base_size - 2, colour = "gray30"),
      legend.title     = element_text(size = base_size - 1),
      legend.text      = element_text(size = base_size - 2),
      legend.position  = legend_position
    )
}

# =============================================================================
# Figure 1: Sample size distribution
# =============================================================================
df_n <- df_rob %>% filter(!is.na(SampleSize))
df_small <- df_n %>% filter(SampleSize < 2000)

p_hist <- ggplot(df_small, aes(x = SampleSize)) +
  geom_histogram(binwidth = 20, fill = "steelblue", alpha = 0.7, color = "black") +
  labs(x = "", y = "Count of studies") +
  paper_theme()

p_box <- ggplot(df_small, aes(x = SampleSize)) +
  geom_boxplot(fill = "tomato", alpha = 0.7) +
  labs(x = "Sample size", y = "") +
  paper_theme()

combined_plot <- p_hist / p_box + plot_layout(heights = c(6, 1))

ggsave(file.path(OUTPUT_DIR, "fig_sample_size_distribution.png"),
       combined_plot, width = 10, height = 4.5, dpi = 300)
cat("Saved: fig_sample_size_distribution.png\n")

# =============================================================================
# Figure 2: Signal types donut chart
# =============================================================================
df_sig_long <- df_rob %>%
  mutate(signal_split = str_split(signal_names, ";")) %>%
  unnest(signal_split) %>%
  mutate(
    s = str_trim(str_to_lower(signal_split)),
    signal_clean = case_when(
      str_detect(s, "eeg|electroencephalograph|electroencephalogram") ~ "EEG",
      str_detect(s, "emg|electromyography")                          ~ "EMG",
      str_detect(s, "eog|electro-oculography|electrooculograph|electrooculogram") ~ "EOG",
      str_detect(s, "hrv|heart rate|ecg|electrocardiogram|electrocardiograph") ~ "ECG / HRV",
      str_detect(s, "sleep")                                         ~ "Sleep",
      TRUE ~ NA_character_
    )
  )

non_eeg_counts <- df_sig_long %>%
  filter(signal_clean != "EEG") %>%
  distinct(DOI, signal_clean) %>%
  count(signal_clean, name = "n") %>%
  transmute(category = signal_clean, n)

eeg_counts <- df_rob %>%
  filter(str_detect(str_to_lower(signal_names), "eeg")) %>%
  mutate(
    l = str_to_lower(signal_names),
    eeg_category = if_else(
      str_detect(l, "erp|task|working memory|stimulus|oddball|p300|n200|mmn|event"),
      "EEG: Tasks/ERP", "EEG: Resting"
    )
  ) %>%
  distinct(DOI, eeg_category) %>%
  count(eeg_category, name = "n") %>%
  transmute(category = eeg_category, n)

donut_df <- bind_rows(non_eeg_counts, eeg_counts) %>%
  mutate(
    p = n / sum(n),
    label = paste0(category, " (", percent(p, accuracy = 0.1), ")")
  ) %>%
  arrange(desc(n))

p_donut <- ggplot(donut_df, aes(x = 2, y = n, fill = label)) +
  geom_col(width = 1, color = "white", linewidth = 0.2) +
  coord_polar(theta = "y") +
  xlim(0.5, 2.5) +
  paper_theme_void() +
  labs(fill = NULL)

ggsave(file.path(OUTPUT_DIR, "fig_signal_types_donut.png"),
       p_donut, width = 6, height = 4, dpi = 300)
cat("Saved: fig_signal_types_donut.png\n")

# =============================================================================
# Figure 3: Model trend over time (area chart)
# =============================================================================
desired_order <- c("deep_learning", "traditional_ml", "statistical")

yearly_primary_trends <- df_rob %>%
  mutate(PrimaryModel = factor(PrimaryModel, levels = desired_order)) %>%
  group_by(Year, PrimaryModel) %>%
  summarise(count = n(), .groups = "drop")

p_trend <- ggplot(yearly_primary_trends, aes(x = Year, y = count, fill = PrimaryModel)) +
  geom_area(alpha = 0.8) +
  labs(x = "Year", y = "Number of publications", fill = "Primary Model") +
  scale_fill_discrete(labels = c(
    statistical = "Statistical Models",
    traditional_ml = "Traditional ML",
    deep_learning = "Deep Learning",
    other = "Other Models"
  )) +
  paper_theme()

ggsave(file.path(OUTPUT_DIR, "fig_model_trend_over_time.png"),
       p_trend, width = 8, height = 4, dpi = 300)
cat("Saved: fig_model_trend_over_time.png\n")

# =============================================================================
# Figure 4: HC vs MCI accuracy trend over time
# =============================================================================
df_hc_mci <- df_perf %>% filter(tasks == "HCvsMCI", !is.na(acc), !is.na(Year))

p_hc_mci <- ggplot(df_hc_mci, aes(Year, acc, color = clf_group)) +
  geom_smooth(method = "lm", se = TRUE, fill = "grey70", alpha = 0.25, color = NA) +
  geom_smooth(method = "lm", se = FALSE, color = "black", linetype = "dashed") +
  geom_point(alpha = 0.75, size = 3) +
  labs(x = "Publication year", y = "Accuracy (%)", color = "") +
  paper_theme()

ggsave(file.path(OUTPUT_DIR, "fig_hc_vs_mci_accuracy_trend.png"),
       p_hc_mci, width = 8, height = 3.5, dpi = 300)
cat("Saved: fig_hc_vs_mci_accuracy_trend.png\n")

# =============================================================================
# Figure 5: Mean accuracy + difference from HC-MCI by task
# =============================================================================
main_tasks <- c("HCvsMCI", "MCIvsAD", "HCvsMCIvsAD")

df_task_summary <- df_perf %>%
  filter(tasks %in% main_tasks, !is.na(acc)) %>%
  group_by(tasks) %>%
  summarise(
    n        = n(),
    mean_acc = mean(acc),
    se       = sd(acc) / sqrt(n),
    lower    = mean_acc - 1.96 * se,
    upper    = mean_acc + 1.96 * se,
    .groups  = "drop"
  ) %>%
  mutate(tasks = factor(tasks, levels = main_tasks))

baseline_mean <- df_task_summary %>% filter(tasks == "HCvsMCI") %>% pull(mean_acc)

df_task_summary <- df_task_summary %>%
  mutate(diff_from_HCvsMCI = mean_acc - baseline_mean)

p_ci <- ggplot(df_task_summary, aes(x = tasks, y = mean_acc)) +
  geom_errorbar(aes(ymin = lower, ymax = upper), width = 0.15) +
  geom_point(size = 3) +
  labs(x = NULL, y = "Mean Accuracy (%)") +
  paper_theme(legend_position = "none")

p_diff <- ggplot(df_task_summary, aes(x = tasks, y = diff_from_HCvsMCI)) +
  geom_col() +
  geom_hline(yintercept = 0, linetype = "dashed") +
  labs(x = NULL, y = "Difference from HC-MCI Mean (%)") +
  paper_theme(legend_position = "none")

p_combined <- p_ci + p_diff + plot_layout(ncol = 2)

ggsave(file.path(OUTPUT_DIR, "fig_accuracy_by_task.png"),
       p_combined, width = 8, height = 2.6, dpi = 300)
cat("Saved: fig_accuracy_by_task.png\n")

# =============================================================================
# Figure 6: Accuracy vs sample size by model category
# =============================================================================
p_acc_ss <- ggplot(df_perf, aes(x = n_participants, y = acc, color = clf_group)) +
  geom_point(alpha = 0.6) +
  geom_smooth(method = "lm", se = TRUE, fill = "grey70", alpha = 0.25, color = NA) +
  geom_smooth(method = "lm", se = FALSE, color = "black", linetype = "dashed") +
  scale_x_log10() +
  facet_wrap(~ clf_group) +
  labs(x = "Sample size (log scale)", y = "Accuracy (%)", color = "") +
  paper_theme(legend_position = "none")

ggsave(file.path(OUTPUT_DIR, "fig_accuracy_vs_sample_size.png"),
       p_acc_ss, width = 10, height = 3, dpi = 300)
cat("Saved: fig_accuracy_vs_sample_size.png\n")

# =============================================================================
# Figure 7: Risk of bias summary plot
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

plot_data <- df_rob %>%
  select(all_of(risk_domains)) %>%
  pivot_longer(everything(), names_to = "Domain", values_to = "Risk") %>%
  mutate(
    Domain = factor(domain_labels[Domain], levels = domain_labels),
    Risk = factor(Risk, levels = c("Low", "Unclear", "High"))
  ) %>%
  count(Domain, Risk) %>%
  group_by(Domain) %>%
  mutate(prop = n / sum(n))

p_rob <- ggplot(plot_data, aes(x = Domain, y = prop, fill = Risk)) +
  geom_col(position = "fill", width = 0.7) +
  scale_y_continuous(labels = scales::percent, expand = c(0, 0)) +
  labs(x = NULL, y = "Proportion of studies", fill = "Risk level") +
  paper_theme() +
  theme(axis.text.x = element_text(size = FIGURE_BASE_SIZE - 1, angle = 40, hjust = 1))

ggsave(file.path(OUTPUT_DIR, "fig_risk_of_bias_summary.png"),
       p_rob, width = 7, height = 3.5, dpi = 300)
cat("Saved: fig_risk_of_bias_summary.png\n")

# =============================================================================
# Done
# =============================================================================
cat("\nAll figures saved to", OUTPUT_DIR, "\n")