import pyreadstat, os

BASE = 'D:/project/project0/01/20260525/data/raw/chns_raw'

# Check what waves each major file covers
key_files = ['surveys_pub_12', 'pexam_00', 'hlth_12', 'biomarker_09']

for fname in key_files:
    path = BASE + '/' + fname + '.sas7bdat'
    if os.path.exists(path):
        df, meta = pyreadstat.read_sas7bdat(path)
        if 'wave' in [c.lower() for c in df.columns]:
            wave_col = [c for c in df.columns if c.lower() == 'wave'][0]
            waves = sorted(df[wave_col].dropna().unique())
            print('{}: waves {}'.format(fname, waves))
        else:
            # Try WAVE
            if 'WAVE' in df.columns:
                waves = sorted(df['WAVE'].dropna().unique())
                print('{}: waves {}'.format(fname, waves))
            else:
                cols = list(df.columns)
                print('{}: {} cols (no wave col)'.format(fname, len(cols)))

# Check if biomarker_09 has BP
if os.path.exists(BASE + '/biomarker_09.sas7bdat'):
    df, meta = pyreadstat.read_sas7bdat(BASE + '/biomarker_09.sas7bdat')
    print('\nbiomarker_09 columns:', list(df.columns))
    print('biomarker_09 WAVE:', sorted(df['WAVE'].dropna().unique()))
