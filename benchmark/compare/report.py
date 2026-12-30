"""Recompute the median tables from archived samples or a new out/ run."""
import csv
import json
from pathlib import Path
from statistics import median
import sys

root = Path(sys.argv[1]) if len(sys.argv)>1 else Path(__file__).parent
rows = list(csv.DictReader((root/'samples.csv').open()))
builds = json.loads((root/('build.json' if (root/'build.json').exists() else 'builds.json')).read_text())
names = list(dict.fromkeys(row['name'] for row in rows))
def table(labels,fields):
    print('| Variant | '+' | '.join(labels)+' |')
    print('|---|'+'---:|'*len(fields))
    for name in names:
        values=[]
        for field in fields:
            if field == 'build':
                v=builds.get(name)
                values.append(f'{median(v):.2f}' if v else '—')
            else:
                value=median(float(r[field]) for r in rows if r['name']==name)
                values.append(f'{value:.0f}' if field in ('bytes','gzip','bufferKiB','rssKiB') else f'{value:.4f}')
        print('| '+name+' | '+' | '.join(values)+' |')
    print()
table(['Loop','Fold','Callbacks','Single calls'],['run','fold','report','boundary'])
table(['Bytes','Gzip','Buffer KiB','Peak RSS KiB','Build ms','Compile ms','Instantiate ms','First result ms'],
      ['bytes','gzip','bufferKiB','rssKiB','build','compile','instantiate','startup'])
