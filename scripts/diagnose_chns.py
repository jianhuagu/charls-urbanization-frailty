import pyreadstat
import pandas as pd
import numpy as np

BASE = 'D:/project/project0/01/20260525/data/raw/chns_raw'

# 1. Load surveys 2011
surveys, _ = pyreadstat.read_sas7bdat(BASE + '/surveys_pub_12.sas7bdat')
bl = surveys[surveys['wave'] == 2011].copy()
print('2011 respondents:', len(bl))
print('Age >=45:', (bl['age'] >= 45).sum())

# 2. Load urban_11 2011
urban, _ = pyreadstat.read_sas7bdat(BASE + '/urban_11.sas7bdat')
urban_2011 = urban[urban['wave'] == 2011]
print('urban_2011 communities:', len(urban_2011))
print('urban_2011 index range:', urban_2011['index'].min(), '-', urban_2011['index'].max())

# 3. Load pexam and check BP variables
pexam, meta = pyreadstat.read_sas7bdat(BASE + '/pexam_00.sas7bdat')
print('\npexam columns:', list(pexam.columns[:30]))
print('WAVE in pexam:', sorted(pexam['WAVE'].dropna().unique()))

# Check BP variables sample
bp_cols = [c for c in ['IDind','SYSTOL1','DIASTOL1','SYSTOL2','DIASTOL2','SYSTOL3','DIASTOL3','U22','U24','HEIGHT','WEIGHT','WAVE'] if c in pexam.columns]
bp_sample = pexam[bp_cols].head(20)

print('\nBP data sample (first 20):')
print(bp_sample.to_string())

# Check U22/U24 coding
if 'U22' in pexam.columns:
    print('\nU22 value counts:', pexam['U22'].value_counts(dropna=False).to_dict())
if 'U24' in pexam.columns:
    print('U24 value counts:', pexam['U24'].value_counts(dropna=False).to_dict())

# Check actual BP values
print('\nSBP stats:', pexam['SYSTOL1'].describe().to_dict())
print('DBP stats:', pexam['DIASTOL1'].describe().to_dict())

# 4. Merge test
bl = bl.merge(urban_2011[['COMMID','index']], left_on='commid', right_on='COMMID', how='left')
print('\nAfter urban merge:', len(bl), 'with index:', bl['index'].notna().sum())

# 5. Load pexam WAVE <= 2011
pexam_early = pexam[pexam['WAVE'] <= 2011].copy()
print('pexam rows with WAVE <= 2011:', len(pexam_early))

pexam_early['SBP'] = pexam_early[['SYSTOL1','SYSTOL2','SYSTOL3']].mean(axis=1, skipna=True)
pexam_early['DBP'] = pexam_early[['DIASTOL1','DIASTOL2','DIASTOL3']].mean(axis=1, skipna=True)
pexam_early['BMI'] = pexam_early['WEIGHT'] / ((pexam_early['HEIGHT']/100) ** 2)

# Take most recent per person
pexam_recent = pexam_early.sort_values('WAVE', ascending=False).groupby('IDind').first().reset_index()

bl2 = bl.merge(pexam_recent[['IDind','SBP','DBP','U22','U24','BMI']], left_on='Idind', right_on='IDind', how='left')
print('\nAfter pexam merge:', len(bl2), 'with SBP:', bl2['SBP'].notna().sum())

# Define hypertension
bl2['bp_htn'] = ((bl2['SBP'] >= 140) | (bl2['DBP'] >= 90)).astype(int)
bl2['u22_htn'] = (bl2['U22'] == 1).astype(int)
bl2['u24_htn'] = (bl2['U24'] == 1).astype(int)
bl2['baseline_htn'] = ((bl2['bp_htn'] == 1) | (bl2['u22_htn'] == 1) | (bl2['u24_htn'] == 1)).astype(int)

print('\nHTN classification:')
print('bp_htn:', bl2['bp_htn'].value_counts(dropna=False).to_dict())
print('U22 (diagnosed):', bl2['u22_htn'].value_counts(dropna=False).to_dict())
print('U24 (meds):', bl2['u24_htn'].value_counts(dropna=False).to_dict())
print('baseline_htn:', bl2['baseline_htn'].value_counts(dropna=False).to_dict())
