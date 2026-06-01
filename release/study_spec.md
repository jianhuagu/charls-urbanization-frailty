# Study Specification

> This file is the research contract. It defines what is being studied, with what data, and how.
> Changes to any field below require human approval before any analysis script is run.

---

## 1. Research Question

**Primary research question:**
Association between urbanization levels and frailty among middle-aged and older adults in China: evidence from the CHARLS

**Secondary questions (if any):**
1. Is the urbanization-frailty association linear or non-linear (U-shaped)?
2. What is the optimal cutpoint of urbanization that separates protective from harmful effects?
3. Which specific urbanization components drive the association at different urbanization levels?
4. Does the association vary by sex, age group, work status, or dyslipidemia?

---

## 2. Identification Strategy

**Design type:**
panel, longitudinal cohort

**Identification assumption:**
Conditional on observed covariates, urbanization level at baseline is uncorrelated with potential confounders that also affect frailty incidence. Key assumption: no unmeasured confounding of the urbanization-frailty relationship after adjusting for age, sex, education, smoking, drinking, BMI, hypertension, diabetes, and dyslipidemia.

**Identification strength:**
[associational]

**Threats to identification:**
1. Residential selection: individuals with better health may sort into higher-urbanization areas (or vice versa) — partially addressed by adjusting for baseline health and SES
2. Measurement error in urbanization index: entropy-weighted composite may obscure domain-specific effects — partially addressed by LASSO decomposition
3. Loss to follow-up: differential attrition by urbanization level — unresolved in current design
4. Time-varying confounding: baseline urbanization may correlate with time-varying covariates (e.g., income change) not modeled

---

## 3. Data

**Primary dataset:**
- Path: `data/raw/`
- File name(s): 
  - `H_CHARLS_D_Data.dta` (Harmonized CHARLS, individual-level, 2011–2018)
  - `community.dta` (2011 community-level survey)
- Data dictionary path: Harmonized CHARLS codebook (see Harmonized CHARLS/ directory)
- Unit of observation: individual respondent (ID), nested in communities (communityID)
- Geographic coverage: 28 provinces, ~150 counties/districts in China
- Time coverage: 2011–2018 (4 waves: 2011, 2013, 2015, 2018)
- Source: China Health and Retirement Longitudinal Study (CHARLS), Peking University

**Secondary datasets (if any):**
- `charls_city_list.csv` — city-level mapping of CHARLS communities to prefecture-level cities
- `city_gdp_2011_matched.csv` — city-level GDP data (2011)
- `city_pm25_2015_matched.csv` — city-level PM2.5 data (2015)

---

## 4. Variables

**Outcome variable(s):**
| Variable name | Description | Source file | Units |
|---|---|---|---|
| frailty | Incident frailty (FI >= 25) | H_CHARLS_D_Data.dta | binary (0/1) |
| fi_100 | Frailty Index (0-100) | constructed | continuous |
| fi_raw | Frailty Index (0-1) | constructed | continuous |

**Treatment / exposure variable(s):**
| Variable name | Description | Source file | Units | Variation used |
|---|---|---|---|---|
| urban_score | Comprehensive urbanization index (entropy-weighted) | constructed from community.dta | continuous (0-1) | continuous, RCS, segmented |

Urbanization components (from community.dta):
| Variable | Description |
|---|---|
| jc001 | Total population |
| jc002 | Non-agricultural population |
| jc006 | Migrant population |
| jd001 | Non-agricultural work households |
| jd002 | Individual businesses (getihu) |
| jd003 | Number of enterprises |
| jd009 | Average monthly wage |
| jb003 | Public bus routes |
| jf001s1 | Medical institution type |
| jf002_1_ | Presence of medical institution |
| jf002_1_1_ | Number of medical institutions |
| ja003_1 | Area (km²) |
| ja011 | Agricultural land (mu) |
| ja014 | Built-up land area |
| jb001 | Main road type |

**Control variables / covariates:**
| Variable name | Description | Rationale |
|---|---|---|
| age | Age at baseline (years) | Strong predictor of frailty |
| sex | Male/Female | Gender differences in frailty |
| education | Education level | SES confounder |
| smoking | Smoking status | Health behavior confounder |
| drinking | Alcohol consumption | Health behavior confounder |
| bmi | Body mass index | Health status confounder |
| hypertension | Hypertension diagnosis | Comorbidity confounder |
| diabetes | Diabetes diagnosis | Comorbidity confounder |
| dyslipidemia | Dyslipidemia | Comorbidity confounder |
| current_work | Current work status | SES/activity confounder |
| married | Marital status | Social support confounder |

**Frailty Index (FI) deficit items:**
| Domain | Items |
|---|---|
| ADL | dressing, bathing, eating, getting in/out of bed, toileting |
| IADL | shopping, cooking, taking medications, managing money |
| Chronic conditions | hypertension, diabetes, heart disease, stroke, lung disease, arthritis |
| Mental health | CES-D depression score (10 items) |
| Self-rated health | Self-reported health status |
| Sensory | vision problems, hearing problems |

---

## 5. Sample Restrictions

| Restriction | Rationale |
|---|---|
| Age >= 45 at baseline | Focus on middle-aged and older adults |
| Non-frail at baseline (FI < 25) | Incident frailty analysis |
| Complete urbanization score | Exposure measurement required |
| Complete baseline covariates | Adjusted analysis requires full controls |
| Follow-up time >= 0 | Valid survival time |

**Expected sample size (after restrictions):** ~10,000 (targeting ~10,758 per BMC Medicine paper)

---

## 6. Expected Outputs

| Output | Type | Script | Status |
|---|---|---|---|
| Table 1: Baseline characteristics by urbanization quartile | Table | `analysis/descriptive/scripts/table1.R` | `cc:todo` |
| Table 2: Linear Cox regression results | Table | `analysis/cox/scripts/cox_linear.R` | `cc:todo` |
| Figure 1: RCS of urbanization and frailty | Figure | `analysis/rcs/scripts/rcs_plot.R` | `cc:todo` |
| Table 3: Segmented Cox regression (low vs high urbanization) | Table | `analysis/segmented/scripts/segmented_cox.R` | `cc:todo` |
| Figure 2: LASSO-selected urbanization components by segment | Figure | `analysis/lasso/scripts/lasso_components.R` | `cc:todo` |
| Table 4: Subgroup analyses (sex, age, work, dyslipidemia) | Table | `analysis/subgroup/scripts/subgroup.R` | `cc:todo` |
| Supplementary: Sensitivity analyses | Table | `analysis/sensitivity/scripts/sensitivity.R` | `cc:todo` |
| Supplementary: Cutpoint search results | Table | `analysis/rcs/scripts/cutpoint_search.R` | `cc:todo` |

---

## 7. Open Questions and Unresolved Issues

| Question | Status | Date resolved |
|---|---|---|
| Community data: 2011 only, no longitudinal community data | open | |
| H_CHARLS_D data: harmonized cross-wave or separate waves? | open | |
| City-level vs community-level urbanization: which is more appropriate? | open | |
| Missing FI items: some deficit items may be unavailable in all waves | open | |
| Loss to follow-up pattern by urbanization level | open | |

---

## 8. Approvals

| Decision | Approved by | Date |
|---|---|---|
| Study specification v1 | | |
| Sample restriction changes | | |
| Estimator or outcome changes | | |
