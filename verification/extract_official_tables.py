"""Extract benchmarks from pdftools text; optionally compare after reconcile.R.

Run once before reconcile.R, and again afterwards. Only Python standard library is needed.
PDF page pointers and complete numerical rows are retained for independent checking.
"""
import csv
import pathlib
import re

P = pathlib.Path(__file__).resolve().parents[1] / 'results' / 'reconciliation'
STATES = ['FCT-Abuja','Benue','Kogi','Kwara','Nasarawa','Niger','Plateau','Adamawa','Bauchi','Borno','Gombe','Taraba','Yobe','Jigawa','Kaduna','Kano','Katsina','Kebbi','Sokoto','Zamfara','Abia','Anambra','Ebonyi','Enugu','Imo','Akwa Ibom','Bayelsa','Cross River','Delta','Edo','Rivers','Ekiti','Lagos','Ogun','Ondo','Osun','Oyo']

def write(name, rows):
    with (P / name).open('w', newline='') as f:
        w = csv.DictWriter(f, fieldnames=rows[0]); w.writeheader(); w.writerows(rows)

adult = []
for year, doc, chapter in [(2018,'FR359',17),(2024,'FR395',14)]:
    pages = re.split(r'\n--- PDF PAGE (\d+) ---\n', (P/'sources'/f'{doc}.txt').read_text())
    for i in range(1,len(pages),2):
        page, text = int(pages[i]), pages[i+1]
        if not re.search(rf'Table {chapter}\.2\.[12].*(?:Disability|Continued)',text):
            continue
        sex = 2 if re.search(rf'Table {chapter}\.2\.1',text) else 1
        for line in text.splitlines():
            z = line.strip()
            label = next((x for x in STATES+['Total'] if re.match(re.escape(x)+r'\s+\d',z)), None)
            if label is None: continue
            vals = [float(x.replace(',','')) for x in re.findall(r'\d[\d,]*(?:\.\d+)?',z[len(label):])]
            # The 2024 list of tables shares a page with Table 14.1; its Total has 8 values.
            if len(vals)==8 and label=='Total': continue
            assert len(vals)==13, (year,page,label,vals)
            state = 'national' if label=='Total' else 'fct' if label=='FCT-Abuja' else re.sub('[^a-z]','',label.lower())
            adult.append(dict(year=year,sex=sex,state=state,official_severe_pct=vals[10],official_some_pct=vals[7],official_cannot_pct=vals[9],official_weighted_n=vals[12],pdf_page=page,table=f'{chapter}.2.{1 if sex==2 else 2}'))
assert len(adult)==152
assert len({(x['year'],x['sex'],x['state']) for x in adult})==152
write('official_adult_benchmarks.csv',adult)

keys = [(x,'Total') for x in ['hdis2','hdis4','hdis5','hdis6','hdis7','hdis8']]+[('hdis9',x) for x in ['5-9','10-14','15-19','20-29','30-39','40-49','50-59','60+','Age 15 and over','Total']]
national = []
for year,doc,page in [(2018,'FR359',500),(2024,'FR395',487)]:
    text = (P/'sources'/f'{doc}.txt').read_text().split(f'--- PDF PAGE {page} ---')[1].split('--- PDF PAGE')[0]
    vals = []
    for line in text.splitlines():
        m = re.search(r'((?:\d+\.\d+\s+){7}\d[\d,]*)\s*$',line)
        if m: vals.append([float(x.replace(',','')) for x in m[1].split()])
    assert len(vals)==16,(year,len(vals))
    for (variable,group),values in zip(keys,vals):
        national.append(dict(year=year,variable=variable,group=group,pdf_page=page,**dict(zip(['no_pct','some_pct','alot_pct','cannot_pct','unknown_pct','total_pct','severe_pct','weighted_n'],values))))
write('official_national_benchmarks.csv',national)

if (P/'official_national_reproduction.csv').exists():
    actual = list(csv.DictReader((P/'official_national_reproduction.csv').open()))
    comparisons = []
    for b in national:
        # Empirically verified denominator conventions; keep both candidate conventions in reproduction CSV.
        rule = 'known_age' if b['year']==2018 and b['group']=='Age 15 and over' else 'including_code98'
        a = next(x for x in actual if int(x['year'])==b['year'] and x['variable']==b['variable'] and x['group']==b['group'] and x['age_rule']==rule)
        for metric in ['no_pct','some_pct','alot_pct','cannot_pct','unknown_pct','severe_pct','weighted_n']:
            diff = float(a[metric])-b[metric]; tolerance = .5 if metric=='weighted_n' else .05
            comparisons.append(dict(year=b['year'],variable=b['variable'],group=b['group'],age_rule=rule,metric=metric,official=b[metric],reproduced=float(a[metric]),difference=diff,matches_rounding=abs(diff)<=tolerance+1e-8))
    write('official_national_reconciliation.csv',comparisons)
    assert all(x['matches_rounding'] for x in comparisons)
    print(f'National cells: {len(comparisons)}; all match published rounding.')
print('Adult benchmark rows:',len(adult))
