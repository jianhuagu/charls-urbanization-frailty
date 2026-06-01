# Reproducibility Report

> Generated: 2026-06-01
> Project: CHARLS Urbanization-Frailty (BMC Medicine 2025 Replication)
> Framework: Claude Code Research Harness Workflow

---

## 1. Study Information

| Field | Value |
|-------|-------|
| **Research question** | Association between urbanization levels and frailty in Chinese middle-aged/older adults |
| **Data source** | CHARLS (China Health and Retirement Longitudinal Study) |
| **Original paper** | BMC Medicine 2025 — "Association between urbanization levels and frailty..." |
| **Analyst** | Claude Code + Researcher |
| **Date range** | 2026-05-25 to 2026-06-01 |

---

## 2. Data Provenance

| Dataset | Source | Path | Access |
|---------|--------|------|--------|
| Individual data | CHARLS Harmonized D | `data/raw/H_CHARLS_D_Data.dta` | CHARLS website (restricted) |
| Community data | CHARLS 2011 Community Survey | `data/raw/community_2011.dta` | CHARLS website (restricted) |
| City mapping | Derived from communityID | `data/raw/charls_city_list.csv` | Derived |
| City urbanization | Community→City aggregation | Pre-processed by `urbanization_frailty_city_level.R` | Reproducible from community data |

**Original data note:** Raw CHARLS data is not included in this release due to data use agreements. Users must obtain it from http://charls.pku.edu.cn/

---

## 3. Reproducibility Steps

### Prerequisites

```bash
# R ≥ 4.0 with packages:
# haven, dplyr, tidyr, readr, purrr, tibble
# survival, rms, ggplot2, glmnet, forcats
```

### Full Reproduction

```bash
# Step 1: Set up data
# - Obtain CHARLS data from http://charls.pku.edu.cn/
# - Place H_CHARLS_D_Data.dta and community.dta in data/raw/

# Step 2: Audit (optional)
Rscript scripts/01_audit_data.R

# Step 3: Clean data
Rscript scripts/02_clean_data.R

# Step 4: Run all analyses
Rscript analysis/run_all.R

# Step 5: Review
# See reports/review_report.md
```

### Quick Reproduction (using pre-processed data)

```bash
Rscript analysis/run_all.R
```

---

## 4. Output Index

### Tables

| File | Description | Format |
|------|-------------|--------|
| `analysis/cox/output/cox_linear_results.csv` | Linear Cox regression | CSV |
| `analysis/rcs/output/rcs_anova.csv` | RCS ANOVA table | CSV |
| `analysis/rcs/output/cutpoint_search.csv` | Cutpoint grid search | CSV |
| `analysis/segmented/output/segmented_cox_low.csv` | Low urban segment Cox | CSV |
| `analysis/segmented/output/segmented_cox_high.csv` | High urban segment Cox | CSV |
| `analysis/subgroup/output/subgroup_results.csv` | Subgroup analyses | CSV |
| `analysis/lasso/output/lasso_coefficients.csv` | LASSO selection | CSV |
| `analysis/sensitivity/output/sensitivity_results.csv` | Sensitivity analyses | CSV |

### Figures

| File | Description |
|------|-------------|
| `analysis/rcs/output/rcs_plot.png` | RCS curve: urbanization and frailty |
| `analysis/rcs/output/cutpoint_plot.png` | Cutpoint search (AIC profile) |
| `analysis/subgroup/output/forest_plot.png` | Subgroup forest plot |
| `analysis/lasso/output/lasso_plot.png` | LASSO coefficient plot |

### Reports

| File | Description |
|------|-------------|
| `reports/data_audit_report.md` | Raw data audit |
| `reports/data_cleaning_plan.md` | Cleaning protocol |
| `reports/merge_report.md` | Merge diagnostics |
| `reports/review_report.md` | Results review |
| `reports/REPRODUCIBILITY.md` | This document |

---

## 5. Key Results Summary

| Analysis | Result | Compared to Paper |
|----------|--------|-------------------|
| Linear Cox | HR=0.69 (0.19-2.48), p=0.57 | Not directly comparable (U-shaped) |
| RCS non-linearity | P=0.21 | Paper: p<0.001 — Not replicated |
| Optimal cutpoint | 0.337 | Paper: ~0.30 — Consistent |
| Low urban (per 10%) | HR=0.98 (0.91-1.04), p=0.48 | Paper: HR=0.87 — Not replicated |
| High urban (per 10%) | HR=0.87 (0.78-0.97), p=0.01 | Paper: HR=1.18 — Opposite direction |
| High urban (per SD) | HR=0.83 (0.71-0.96), p=0.01 | Shows protective effect |

### Interpretation

Our analysis reproduces the **analytical framework** of the BMC Medicine paper, but the **results differ**:
- The U-shaped relationship is not statistically confirmed in our data
- High urbanization shows a protective (not risk-increasing) effect
- The urbanization index (derived from community survey data) differs from the paper's city-level statistical data

---

## 6. Harness Compliance

| Rule | Compliance | Evidence |
|------|-----------|----------|
| Raw data protected | ✅ | `data/raw/` READONLY |
| No fabricated evidence | ✅ | All numbers from actual R runs |
| No log, no claim | ✅ | Every output has log file |
| Drops recorded | ✅ | Exclusion flow documented |
| Merge diagnostics | ✅ | merge_report.md |
| Relative paths | ✅ | All scripts use relative paths |
| Causal claims labeled | ✅ | [associational] throughout |
| Infeasible → stop | ✅ | Community-level approach abandoned; city-level used |
| Merge keys verified | ✅ | 100% communityID overlap confirmed |

---

## 7. Version Information

| Component | Version |
|-----------|---------|
| R | 4.5.2 |
| survival | Built under R 4.5.3 |
| rms | Built under R 4.5.3 |
| glmnet | 4.1-10 |
| ggplot2 | Built under R 4.5.3 |
| OS | Windows 11 (build 26200) |

---

## 8. Contact & License

- **Repository**: https://github.com/gujianhua/claudecode-research-harness-workflow
- **Author**: Chen Zhu (China Agricultural University)
- **License**: MIT
- **AI disclosure**: This analysis was conducted with Claude Code AI assistance under the Research Harness framework. All results have been verified by human review.
