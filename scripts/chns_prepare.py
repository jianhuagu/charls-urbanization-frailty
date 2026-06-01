import pyreadstat
import pandas as pd
import numpy as np

BASE = 'D:/project/project0/01/20260525/data/raw/chns_raw'
OUT = 'D:/project/project0/01/20260525/analysis/chns/output'
import os; os.makedirs(OUT, exist_ok=True)

# 使用 2009 基线 → 2011 随访（pexam覆盖这两波）
print('=== Loading surveys_pub_12 ===')
surveys, _ = pyreadstat.read_sas7bdat(BASE + '/surveys_pub_12.sas7bdat')

# 2009 baseline
bl = surveys[surveys['wave'] == 2009].copy()
print('2009 respondents:', len(bl))
bl = bl[bl['age'] >= 45].copy()
print('Age >=45:', len(bl))

# Urban index (use closest year)
urban, _ = pyreadstat.read_sas7bdat(BASE + '/urban_11.sas7bdat')
urban_09 = urban[urban['wave'] == 2009][['COMMID', 'index']].copy()
if len(urban_09) == 0:
    urban_09 = urban[urban['wave'] == 2011][['COMMID', 'index']].copy()
    print('Using 2011 urban index (no 2009)')
urban_09.columns = ['commid', 'urban_raw']
bl = bl.merge(urban_09, on='commid', how='left')
bl = bl[bl['urban_raw'].notna()]
bl['urban_score'] = bl['urban_raw'] / 100
print('With urban index:', len(bl), 'range:', round(bl['urban_score'].min(),3), '-', round(bl['urban_score'].max(),3))

# Physical exam data (include smoking/drinking)
pexam, _ = pyreadstat.read_sas7bdat(BASE + '/pexam_00.sas7bdat')
pexam_cols = ['IDind','SYSTOL1','DIASTOL1','SYSTOL2','DIASTOL2','SYSTOL3','DIASTOL3',
              'U22','U24','U25','U27','U28','U40','HEIGHT','WEIGHT','WAVE']
pexam = pexam[[c for c in pexam_cols if c in pexam.columns]]

# Baseline (2009) BP + smoking + drinking
pexam_bl = pexam[pexam['WAVE'] == 2009].copy()
pexam_bl['SBP'] = pexam_bl[['SYSTOL1','SYSTOL2','SYSTOL3']].mean(axis=1, skipna=True)
pexam_bl['DBP'] = pexam_bl[['DIASTOL1','DIASTOL2','DIASTOL3']].mean(axis=1, skipna=True)
pexam_bl['BMI'] = pexam_bl['WEIGHT'] / ((pexam_bl['HEIGHT'] / 100) ** 2)
pexam_bl['smoking'] = ((pexam_bl['U25'] == 1) | (pexam_bl['U27'] == 1)).astype(int)
pexam_bl['drinking'] = (pexam_bl['U40'] == 1).astype(int)
pexam_bl = pexam_bl[['IDind','SBP','DBP','U22','U24','BMI','smoking','drinking']].drop_duplicates(subset='IDind')

bl['IDnum'] = bl['Idind'].astype(float)
pexam_bl['IDnum'] = pexam_bl['IDind'].astype(float)
bl = bl.merge(pexam_bl, on='IDnum', how='inner')
print('With 2009 BP:', len(bl))

# Baseline HTN excl
bl['U22'] = bl['U22'].fillna(0)
bl['U24'] = bl['U24'].fillna(0)
bl['bp_htn'] = ((bl['SBP'] >= 140) | (bl['DBP'] >= 90)).astype(int)
bl['baseline_htn'] = ((bl['bp_htn'] == 1) | (bl['U22'] == 1) | (bl['U24'] == 1)).astype(int)
bl = bl[bl['baseline_htn'] == 0]
print('Non-hypertensive at 2009:', len(bl))

# Gender
mast, _ = pyreadstat.read_sas7bdat(BASE + '/mast_pub_12.sas7bdat')
mast['IDnum'] = mast['Idind'].astype(float)
bl = bl.merge(mast[['IDnum','GENDER']].drop_duplicates(subset='IDnum'), on='IDnum', how='left')
bl['male'] = (bl['GENDER'] == 1).astype(int)

# Education
educ, _ = pyreadstat.read_sas7bdat(BASE + '/educ_12.sas7bdat')
educ_09 = educ[educ['WAVE'] == 2009][['IDind','A11']].copy()
if len(educ_09) == 0:
    educ_09 = educ[educ['WAVE'] == 2011][['IDind','A11']].copy()
    print('Using 2011 education')
educ_09['IDnum'] = educ_09['IDind'].astype(float)
bl = bl.merge(educ_09[['IDnum','A11']], on='IDnum', how='left')
bl['education'] = bl['A11'].clip(0, 25)  # clip to reasonable years

# Follow-up 2011
fu = surveys[surveys['wave'] == 2011][['Idind']].copy()
fu['IDnum'] = fu['Idind'].astype(float)
bl = bl.merge(fu, on='IDnum', how='inner')
print('Followed up in 2011:', len(bl))

# 2011 BP
pexam_fu = pexam[pexam['WAVE'] == 2011].copy()
pexam_fu['SBP_fu'] = pexam_fu[['SYSTOL1','SYSTOL2','SYSTOL3']].mean(axis=1, skipna=True)
pexam_fu['DBP_fu'] = pexam_fu[['DIASTOL1','DIASTOL2','DIASTOL3']].mean(axis=1, skipna=True)
pexam_fu['IDnum'] = pexam_fu['IDind'].astype(float)
pexam_fu = pexam_fu[['IDnum','SBP_fu','DBP_fu','U22','U24']].drop_duplicates(subset='IDnum')

bl = bl.merge(pexam_fu, on='IDnum', how='inner', suffixes=('_bl', '_fu'))
bl['U22_fu'] = bl['U22_fu'].fillna(0); bl['U24_fu'] = bl['U24_fu'].fillna(0)
bl['fu_htn'] = (((bl['SBP_fu'] >= 140) | (bl['DBP_fu'] >= 90)) | (bl['U22_fu'] == 1) | (bl['U24_fu'] == 1)).astype(int)
print('With 2011 BP:', len(bl))
print('New HTN:', bl['fu_htn'].sum(), '({:.1f}%)'.format(bl['fu_htn'].mean() * 100))

# Final dataset with all covariates
bl['stratum_cat'] = bl['stratum'].fillna(4)
bl['urban_binary'] = (bl['urban'] == 1).astype(int)

final = bl[['IDnum','urban_score','age','male','education','BMI','smoking','drinking','stratum_cat','urban_binary','fu_htn']].dropna()
final.columns = ['id','urban_score','age','male','edu','bmi','smoking','drinking','stratum','urban_bin','event']
final['followup'] = 2

print('\n=== FINAL ===')
print('N:', len(final))
print('Events:', final['event'].sum(), '({:.1f}%)'.format(final['event'].mean() * 100))
print('Urban:', round(final['urban_score'].min(),3), '-', round(final['urban_score'].max(),3))
print('Age:', round(final['age'].mean(),1))
print('Male:', round(final['male'].mean()*100,1), '%')
final.to_csv(OUT + '/analysis_data.csv', index=False)
print('\nSaved!')
