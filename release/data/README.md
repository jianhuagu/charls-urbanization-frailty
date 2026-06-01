# Data Directory

> Release package data files.

## Contents

| File | Description | Format |
|------|-------------|--------|
| data/processed/analysis_data.csv | Baseline characteristics + urban_score (14,622 × 13) | CSV |
| data/processed/survival_analysis.rds | Complete case survival data (13,859 × 12) | RDS |

## Data Provenance

All data derived from CHARLS (China Health and Retirement Longitudinal Study):
- Individual data: H_CHARLS_D_Data.dta (Peking University)
- Community data: community_2011.dta (CHARLS 2011 community survey)
- Urbanization index: entropy-weighted composite of 13 community-level variables aggregated to prefecture city level

## Note

Raw data files are NOT included in this release due to data use agreements.
Users must obtain CHARLS data directly from http://charls.pku.edu.cn/
