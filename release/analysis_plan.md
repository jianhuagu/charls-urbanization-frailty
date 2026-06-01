# Analysis Plan

> Generated: 2026-06-01
> Based on: `study_spec.md`, `reports/data_audit_report.md`, `reports/data_cleaning_plan.md`
> Cleaned data: `data/processed/analysis_data.rds` (N = 14,622)
> Status tracking: `cc:todo` / `cc:wip` / `cc:done` / `cc:blocked` / `cc:infeasible`

---

## Task 1: Descriptive Statistics

| Field | Value |
|-------|-------|
| **Script** | `analysis/descriptive/scripts/table1.R` |
| **Input** | `data/processed/analysis_data.rds` |
| **Output** | `analysis/descriptive/output/table1_baseline.csv` |
| **Log** | `analysis/descriptive/logs/table1.log` |
| **Status** | `cc:todo` |

**Deliverables:**
- Table 1: Baseline characteristics (overall and by urbanization quartile)
- Variables: age, sex, education, marital status, smoking, drinking, BMI, hypertension, diabetes, urban_score
- N per quartile, mean/SD or n/%, p-value for trend

**Evidence required:**
- [ ] Script generates Table 1 with correct N
- [ ] Numbers match expected sample size
- [ ] Log exists and is non-empty

---

## Task 2: Frailty Index Distribution

| Field | Value |
|-------|-------|
| **Script** | `analysis/descriptive/scripts/fi_distribution.R` |
| **Input** | `data/processed/analysis_data.rds` |
| **Output** | `analysis/descriptive/output/fi_histogram.png`, `analysis/descriptive/output/fi_summary.csv` |
| **Log** | `analysis/descriptive/logs/fi_distribution.log` |
| **Status** | `cc:todo` |

**Deliverables:**
- FI distribution histogram
- Summary statistics: mean, median, percentiles, skew
- FI density by urban quartile

---

## Task 3: Linear Cox Regression

| Field | Value |
|-------|-------|
| **Script** | `analysis/cox/scripts/cox_linear.R` |
| **Input** | Follow-up clean dataset with event indicator |
| **Output** | `analysis/cox/output/cox_linear_results.csv` |
| **Log** | `analysis/cox/logs/cox_linear.log` |
| **Status** | `cc:todo` |

**Model:** `Surv(followup, event) ~ urban_score + age + sex + education + smoking + drinking + bmi + hypertension + diabetes`

**Evidence required:**
- [ ] N events / N total
- [ ] HR, 95% CI, p-value for urban_score
- [ ] All covariate coefficients reported
- [ ] Log file with model summary

---

## Task 4: RCS — Non-linear Relationship

| Field | Value |
|-------|-------|
| **Script** | `analysis/rcs/scripts/rcs_analysis.R` |
| **Input** | Follow-up dataset |
| **Output** | `analysis/rcs/output/rcs_plot.png`, `analysis/rcs/output/rcs_anova.csv` |
| **Log** | `analysis/rcs/logs/rcs.log` |
| **Status** | `cc:todo` |

**Model:** `cph(Surv(followup, event) ~ rcs(urban_score, 4) + covariates)`

**Key output:**
- RCS plot with 95% CI
- P for non-linearity
- Knot locations
- If U-shaped → proceed to Task 5; if linear → stop

**Expected result:** U-shaped curve with p-nonlinearity < 0.05 (per paper)

---

## Task 5: Cutpoint Search

| Field | Value |
|-------|-------|
| **Script** | `analysis/rcs/scripts/cutpoint_search.R` |
| **Input** | Follow-up dataset |
| **Output** | `analysis/rcs/output/cutpoint_search.csv`, `analysis/rcs/output/cutpoint_plot.png` |
| **Log** | `analysis/rcs/logs/cutpoint.log` |
| **Status** | `cc:todo` |

**Method:** Grid search over urban_score deciles (10th-90th percentile). For each candidate cutpoint, fit segmented Cox model. Select cutpoint minimizing AIC.

**Expected cutpoint:** ~0.3 (per paper)

---

## Task 6: Segmented Cox Regression

| Field | Value |
|-------|-------|
| **Script** | `analysis/segmented/scripts/segmented_cox.R` |
| **Input** | Follow-up dataset, cutpoint from Task 5 |
| **Output** | `analysis/segmented/output/segmented_cox_low.csv`, `analysis/segmented/output/segmented_cox_high.csv` |
| **Log** | `analysis/segmented/logs/segmented_cox.log` |
| **Status** | `cc:todo` |

**Models:**
- Low segment (urban_score < cutpoint): `coxph(Surv ~ scale(urban_score) + covariates)`
- High segment (urban_score >= cutpoint): `coxph(Surv ~ scale(urban_score) + covariates)`

**Per 10-percentile increase:**
- Low segment: `coxph(Surv ~ urban_pct + covariates)`
- High segment: `coxph(Surv ~ urban_pct + covariates)`

**Expected results (per paper):**
- Low: HR ≈ 0.87 (0.84–0.90)
- High: HR ≈ 1.18 (1.05–1.32)

---

## Task 7: Subgroup Analyses

| Field | Value |
|-------|-------|
| **Script** | `analysis/subgroup/scripts/subgroup_analysis.R` |
| **Input** | Follow-up dataset |
| **Output** | `analysis/subgroup/output/subgroup_results.csv`, `analysis/subgroup/output/forest_plot.png` |
| **Log** | `analysis/subgroup/logs/subgroup.log` |
| **Status** | `cc:todo` |

**Subgroups (stratified, within each urban segment):**
- Sex: male / female
- Age: < 60 / >= 60
- Work status: working / not working
- Dyslipidemia: yes / no

**Evidence required:**
- [ ] HR and 95% CI for each subgroup-stratum combination
- [ ] Interaction p-values
- [ ] Forest plot

---

## Task 8: LASSO — Key Urbanization Components

| Field | Value |
|-------|-------|
| **Script** | `analysis/lasso/scripts/lasso_selection.R` |
| **Input** | Follow-up dataset with individual urbanization components |
| **Output** | `analysis/lasso/output/lasso_coefficients.csv`, `analysis/lasso/output/lasso_plot.png` |
| **Log** | `analysis/lasso/logs/lasso.log` |
| **Status** | `cc:todo` |

**Method:** Binomial LASSO with 10-fold CV, separately for low and high urbanization segments.

**Expected results (per paper):**
- Low urban: retail sales per capita, disposable income (protective)
- High urban: college students per 10k, built-up land ratio (risk-increasing)

---

## Task 9: Sensitivity Analyses

| Field | Value |
|-------|-------|
| **Script** | `analysis/sensitivity/scripts/sensitivity.R` |
| **Input** | Follow-up dataset |
| **Output** | `analysis/sensitivity/output/sensitivity_results.csv` |
| **Log** | `analysis/sensitivity/logs/sensitivity.log` |
| **Status** | `cc:todo` |

**Checks:**
- Alternative FI cutpoint (≥ 30 instead of ≥ 25)
- Excluding CES-D from FI
- Alternative entropy weight specification
- Complete-case vs. imputed BMI

---

## Task 10: Summary Report

| Field | Value |
|-------|-------|
| **Script** | `analysis/summary/scripts/generate_report.R` |
| **Input** | All task outputs |
| **Output** | `reports/final_analysis_report.md` |
| **Log** | `analysis/summary/logs/generate_report.log` |
| **Status** | `cc:todo` |

**Deliverables:**
- Consolidated results table with all HRs and CIs
- Comparison with published BMC Medicine findings
- Figures (RCS plot, forest plot, LASSO plot) in one document

---

## Timeline

| Task | Priority | Dependencies | Estimated Time |
|------|----------|-------------|----------------|
| 1. Descriptive | High | None | 10 min |
| 2. FI distribution | Medium | None | 5 min |
| 3. Linear Cox | High | Task 1 | 10 min |
| 4. RCS analysis | High | Task 3 | 15 min |
| 5. Cutpoint search | High | Task 4 | 15 min |
| 6. Segmented Cox | High | Task 5 | 10 min |
| 7. Subgroup analyses | Medium | Task 6 | 20 min |
| 8. LASSO | Medium | Task 6 | 15 min |
| 9. Sensitivity | Low | Task 6 | 15 min |
| 10. Summary report | High | All tasks | 20 min |

---

## File Tree

```
analysis/
├── descriptive/
│   ├── scripts/table1.R
│   ├── scripts/fi_distribution.R
│   ├── output/table1_baseline.csv
│   ├── output/fi_histogram.png
│   └── logs/
├── cox/
│   ├── scripts/cox_linear.R
│   ├── output/cox_linear_results.csv
│   └── logs/
├── rcs/
│   ├── scripts/rcs_analysis.R
│   ├── scripts/cutpoint_search.R
│   ├── output/rcs_plot.png
│   ├── output/rcs_anova.csv
│   ├── output/cutpoint_search.csv
│   └── logs/
├── segmented/
│   ├── scripts/segmented_cox.R
│   ├── output/segmented_cox_low.csv
│   ├── output/segmented_cox_high.csv
│   └── logs/
├── subgroup/
│   ├── scripts/subgroup_analysis.R
│   ├── output/subgroup_results.csv
│   └── logs/
├── lasso/
│   ├── scripts/lasso_selection.R
│   ├── output/lasso_coefficients.csv
│   └── logs/
├── sensitivity/
│   ├── scripts/sensitivity.R
│   ├── output/sensitivity_results.csv
│   └── logs/
└── summary/
    ├── scripts/generate_report.R
    └── output/
```

---

## Approval

| Task modification | Approved by | Date |
|-------------------|-------------|------|
| Plan v1 | | |
