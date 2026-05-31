# EEG-AD-MCI-Systematic-Review-2005-2025

Datasets and analysis scripts accompanying the systematic review: **"EEG-Based Biomedical Signal Processing and Computational Modelling for Mild Cognitive Impairment and Early Alzheimer's Disease: A Systematic Review."**

## Datasets

| File | Description |
|------|-------------|
| `118-REVIEW-ARTICLES-2005-2025.csv` | Final 118 included studies with extracted variables (sample size, signal modalities, model type, risk-of-bias ratings, etc.) |
| `169-Articles-Keywords-Checked.csv` | 169 records assessed for eligibility, including independent reviewer screening decisions (`Reviewer1_included`, `Reviewer2_included`) |
| `CLASSIFICATION_TASKS_PERFORMANCE.csv` | Task-level performance data (accuracy, sensitivity, AUC, etc.) across classification tasks (HC vs MCI, MCI vs AD, HC vs MCI vs AD) |

## Reproducing Figures and Tables

Two R scripts reproduce all quantitative figures and summary tables from the manuscript.

### Requirements

- R (>= 4.0)
- Packages: `ggplot2`, `dplyr`, `stringr`, `tidyr`, `scales`, `patchwork`

Install missing packages:

```r
install.packages(c("ggplot2", "dplyr", "stringr", "tidyr", "scales", "patchwork"))
```

### Run

From this directory:

```bash
# Generate all figures (saved to output/figures/)
Rscript reproduce_figures.R

# Generate all tables (saved to output/tables/)
Rscript reproduce_tables.R
```

### Output

**Figures** (`output/figures/`):

| File | Manuscript Figure |
|------|-------------------|
| `fig_sample_size_distribution.png` | Sample size distribution |
| `fig_signal_types_donut.png` | Signal type proportions |
| `fig_model_trend_over_time.png` | Model approach evolution |
| `fig_hc_vs_mci_accuracy_trend.png` | HC vs MCI accuracy over time |
| `fig_accuracy_by_task.png` | Mean accuracy by classification task |
| `fig_accuracy_vs_sample_size.png` | Accuracy vs sample size by model |
| `fig_risk_of_bias_summary.png` | Risk-of-bias judgements |

**Tables** (`output/tables/`):

| File | Manuscript Table |
|------|------------------|
| `tab_accuracy_by_model.csv` | Accuracy summary by model category |
| `tab_accuracy_by_task.csv` | Accuracy summary by classification task |
| `tab_metric_coverage.csv` | Metric availability across studies |
| `tab_validation_profile.csv` | Validation and reporting profile |
| `tab_risk_of_bias_summary.csv` | Risk-of-bias summary by domain |
| `tab_accuracy_vs_sample_size.csv` | Accuracy vs sample size regression stats |
| `tab_hc_mci_trend.csv` | HC vs MCI temporal trend regression |
| `tab_study_performance_data.csv` | Study-level performance dataset |

## Inter-Rater Reliability

Two reviewers independently screened the 169 records for eligibility. Inter-rater agreement was substantial (Cohen's kappa = 0.69, 95% CI: 0.58-0.81). The 24 initial disagreements were resolved through consensus discussion, yielding 118 included and 51 excluded studies. Reviewer decisions are in the `Reviewer1_included` and `Reviewer2_included` columns of `169-Articles-Keywords-Checked.csv` (1 = include, 0 = exclude).

## License

This dataset is made available for academic research and reproducibility. If you use this data, please cite the associated publication.