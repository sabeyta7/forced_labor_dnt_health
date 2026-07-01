# PEMS India Baseline Analysis

## Overview
This is a repository for the analysis for the paper "Forced Labour amongst Denotified Tribes in India: Prevalence, structural drivers, and health consequences in a population-based survey" looking at the relationship between personal demogrpahics, institutional access, experiences of forced labor, and self-described health.

## Data
### Source
Information on the data collection can be found in the protocols paper: https://doi.org/10.1371/journal.pone.0317733

### Access
Access to the data must come through correspondence with the project PI at: mld236@nyu.edu

## Repository Structure
```
.
├── code/
│   ├── analysis.R          # Main analysis script
│   └── functions.R         # Helper functions
├── data/                   # Data directory (not tracked)
├── output/                 # Output directory (not tracked)
└── README.md
```

## Requirements
### Software
- Analysis was run on a MacBook pro M3 with 32GB of RAM using R version 4.4.1 and takes just under a minute to run.

### R Packages
The analyses are conducted using lme4 and glmmTMB. Are there a bunch of unecessary packages loaded? Probably, but whatever.

## Functions (`functions.R`)
#### `analyze_missing_exploitation()`- Analyzing the missingness of the exploitation variables

#### `get_overall_predictions()`- A function for the cluster-adjusted prevelance rates

#### `run_multivariate()` - Running the multi-level logistic models for exploitation outcomes

#### `health_models()`- Running the multi-level linear models for the health outcomes

#### `plot_forest_plot()`- Plotting the logistic regression results

## Outputs
| File | Description |
|------|-------------|
| `india_descriptive_table.csv` | Table1: Descriptives|
| `hamlet_descriptives.csv` | Supplementary Table S1: Hamlet Descriptives |
| `predicted_probabilities_table_by_site.csv` | Makes up the first row of the supplementary exploitation model table |
| `health_outcomes_table.csv` | Mean value of health that is the first row of the health outcome heatmap |
| `india_baseline_regression_results.csv` | Exploitation model results: Supplementary Table S3 |
| `fig_1_by_site_binary_outcomes_plot.pdf` | Figure 1: Exploitation Prevelance Plot |
| `fig_2_overall_exploitation_forest_plot.pdf` | Figure 2: Forest plot for overall exploitation |
| `fig_3a_recruitment_exploitation_forest_plot.pdf` | Figure 3a: Forest plot for recruitment and deceptions |
| `fig_3b_wages_exploitation_forest_plot.pdf` | Figure 3b: Forest plot for wage issues |
| `fig_3c_violence_exploitation_forest_plot.pdf` | Figure 3c: Forest plot for violence |
| `health_outcomes_heatmap.pdf` | Figure 4: Heatmap of health model results|
| `health_regression_results.csv | Supplementary Table S4: Full Health model results-Multiple tables that were just formatted manually|
