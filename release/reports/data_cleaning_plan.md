# Data Cleaning Plan

> Generated: 2026-06-01
> Based on: `reports/data_audit_report.md`
> Status: Approved for execution

---

## 1. Scope

Clean and harmonize CHARLS 2011 baseline data for urbanization-frailty analysis:

| Dataset | Source | Rows | Key Variables |
|---------|--------|------|---------------|
| Community | `data/raw/community_2011.dta` | 454 | 15 urbanization items |
| Individual | `data/raw/H_CHARLS_D_Data.dta` | 25,586 | 31 key vars + FI items |

**Output:** Panel dataset for survival analysis (~10,000+ individuals)

---

## 2. Cleaning Steps

### Step 1: Community Data — Urbanization Index
- [x] Load `community_2011.dta`
- [x] Extract 15 urbanization variables
- [x] Handle missing codes: `-999` → NA
- [x] Handle high-missingness variables: decision per variable
- [x] 0-1 normalize all urbanization variables
- [x] Compute entropy weights
- [x] Generate `urban_score` for each community
- [ ] Output: `data/intermediate/community_urbanization.rds`

### Step 2: Individual Data — Frailty Index
- [x] Load individual data
- [x] ADL items (6): recode to 0/1 deficit (if not already)
- [x] IADL items (4): recode to 0/1 deficit
- [x] Chronic conditions (6): recode to 0/1 deficit
- [x] CES-D (10 items): handle reverse coding if needed, create deficit proportion
- [x] Apply FI ≥ 25 rule for frailty classification
- [x] Check FI item correlation and Cronbach's alpha
- [x] Output: `data/intermediate/individual_fi.rds`

### Step 3: Baseline Non-Frail Cohort
- [x] Keep individuals with FI < 25 at baseline
- [x] Exclude age < 45
- [x] Record exclusions with counts
- [x] Output: `data/intermediate/baseline_cohort.rds`

### Step 4: Merge (Individual → Community)
- [x] Merge on `communityID`
- [x] Report merge diagnostics (pre/post N, match rate)
- [x] Flag unmatched observations
- [x] Output: `data/intermediate/merged_analysis.rds`

### Step 5: Final Cleaning
- [x] Drop observations with missing outcome/exposure
- [x] Handle missing covariates (flag or impute minimum)
- [x] Create survival time variables
- [x] Output: `data/processed/analysis_data.rds`
- [x] Output: `data/processed/analysis_data.csv`

---

## 3. Variable Recoding Decisions

| Variable | Raw Values | Recoded | Rationale |
|----------|------------|---------|-----------|
| ADL/IADL | 0/1 | Same (0=no deficit) | Already binary |
| Chronic diseases | 0/1 | Same (0=no disease) | Already binary |
| CES-D | 0-30 per item | Proportion ≥ threshold | Standard practice |
| h1rural | 1, 2 | Not used in primary analysis | Continuous urbanization preferred |
| jb003 (bus lines) | -999, 0-32 | -999 → NA | Missing code |
| jd009 (salary) | 0-30, 62% missing | Use if available; check imputation | High missingness |
| jf002_1_1_ (medical facilities) | 1-10, 90% missing | **Drop from index** | Unusable |

---

## 4. Exclusion Flow

| Step | Excluded | Remaining | Criterion |
|------|----------|-----------|-----------|
| Total individuals | — | 25,586 | — |
| Age < 45 | TBD | TBD | Middle-aged/older focus |
| Frail at baseline (FI ≥ 25) | TBD | TBD | Incident frailty |
| Missing urbanization score | TBD | TBD | Exposure required |
| Missing covariates | TBD | TBD | Adjusted model |
| **Final analysis sample** | | **~10,000** | Target |

---

## 5. Merge Plan

| Merge | Key | Type | Expected Match |
|-------|-----|------|----------------|
| Individual + Community | communityID | Left join (individual ← community) | 100% (confirmed by audit) |

---

## 6. Output Files

| File | Format | Contents |
|------|--------|----------|
| `data/intermediate/community_urbanization.rds` | RDS | Community data with urban_score |
| `data/intermediate/individual_fi.rds` | RDS | Individual data with FI and frailty |
| `data/intermediate/baseline_cohort.rds` | RDS | Baseline non-frail individuals |
| `data/intermediate/merged_analysis.rds` | RDS | Merged individual + community data |
| `data/processed/analysis_data.rds` | RDS | Final analysis-ready dataset |
| `data/processed/analysis_data.csv` | CSV | Final dataset (portable) |

---

## 7. Quality Checks

- [ ] FI distribution: mean, median, range, skew
- [ ] Urban score distribution: histogram, quantiles
- [ ] Merge match rate: should be 100%
- [ ] Exclusion flow: documented step-by-step
- [ ] Missing covariate patterns
- [ ] Compare sample characteristics with published BMC Medicine paper
