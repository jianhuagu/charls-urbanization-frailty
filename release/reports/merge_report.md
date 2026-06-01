# Merge Report

> Generated: 2026-06-01
> Script: `scripts/02_clean_data.R`

---

## Merge: Individual → City-Level Urbanization

| Property | Value |
|----------|-------|
| **Merge strategy** | Two-stage: (1) Community → City via communityID prefix; (2) Individual ← City via city_code |
| **Urbanization level** | City-level (prefecture), matching BMC Medicine 2025 methodology |
| **Source** | `urbanization_frailty_city_level.R` → `results_city/analysis_data.csv` |

### Stage 1: Community → City

| Step | Detail |
|------|--------|
| City extraction | First 4 digits of `communityID` as `city_code` (e.g., `0101041` → `0101`) |
| Aggregation | 454 communities → variables averaged within city |
| Cities covered | 126 prefecture-level cities |
| Urbanization index | Entropy-weighted composite of 13 community variables (jd009, jf002_1_1_ excluded for high missingness) |

### Stage 2: Individual ← City

| Property | Value |
|----------|-------|
| **Merge key** | `city_code` (derived from individual `communityID` first 4 digits) |
| **Merge type** | Left join (individual ← city) |
| **Pre-merge individuals** | 14,918 (baseline non-frail) |
| **Matched** | 14,624 (98.0%) |
| **Unmatched** | 294 (2.0%) |
| **After complete-case filtering** | 14,622 |

### Variable Conflicts
- No overlapping variable names between individual and city data
- City data prefixed with `jc/jd/ja/jb/jf`; individual data with `r1`

### Quality Checks
- [x] Merge key derived correctly (first 4 digits of communityID)
- [x] 98% match rate acceptable
- [x] Urbanization score distribution: mean=0.281, sd=0.065, range=[0.048, 0.451]
- [ ] Unmatched individuals documented (likely r1iwstat != 1 exclusion)

---

## Exclusion Flow

| Step | N Excluded | N Remaining |
|------|-----------|-------------|
| Raw individuals | — | 25,586 |
| Age < 45 or missing age | 8,655 | 16,931 |
| Frail at baseline (FI ≥ 25) | 2,013 | 14,918 |
| No city urbanization data | 294 | 14,624 |
| Missing covariates | 2 | 14,622 |
| **Final** | | **14,622** |

### Sample Comparison with Published Paper

| Metric | This Study | BMC Medicine Paper |
|--------|-----------|-------------------|
| Baseline individuals | 14,622 | ~17,000 |
| Target Cox sample | ~10,500 | 10,758 |
| Mean age | 58.1 | ~58 |
| Female % | 49.6% | ~50% |

> Note: Further exclusions for incident frailty analysis (follow-up FI at Wave 4) will reduce sample size further to match the paper's ~10,758.
