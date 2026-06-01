import sys
sys.path.insert(0, r'C:\Users\18911\.claude\skills\excalidraw-consort\scripts')
from generate_consort import ConsortFlowchart
import json

builder = ConsortFlowchart(title='CHARLS 2011-2018 Urbanization and Frailty')

builder.add_box('Total CHARLS Participants (2011-2018)', 25586)
builder.add_exclusion('Excluded', 8272, detail=['Age < 45 years', 'Missing age/FI data'])
builder.add_box('Age >= 45 Years', 17314)
builder.add_exclusion('Excluded', 2280, detail=['Frail at baseline (FI >= 25)', '(13.2% of age >=45)'])
builder.add_box('Non-Frail at Baseline (FI < 25)', 15034)
builder.add_exclusion('Excluded', 0, detail=['All communities matched', 'to city-level urbanization'])
builder.add_box('With Complete Urbanization Data', 15034)
builder.add_exclusion('Excluded', 5307, detail=['Missing covariates:', 'BMI, smoking, drinking,', 'work status, etc.'])
builder.add_box('Complete Covariates', 9727)
builder.set_final('Final Analysis Sample', 9727, 'Women: 49.6% | Mean age: 58.1 | Urban score: 0.24')
builder.set_outcome('7-Year Follow-up (2011-2018)', event=1379, nonevent=8348)

data = builder.build()

output_path = r'D:\project\project0\01\20260525\analysis\comprehensive\output\CONSORT_Flowchart.excalidraw'
with open(output_path, 'w', encoding='utf-8') as f:
    json.dump(data, f, indent=2, ensure_ascii=False)
print(f'CONSORT flowchart saved to: {output_path}')
print('Open at https://excalidraw.com/ to view/edit')
