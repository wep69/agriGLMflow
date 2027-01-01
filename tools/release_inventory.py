#!/usr/bin/env python3
"""Rebuild static inventory; this does not certify R execution."""
import csv, re, collections, pathlib
root = pathlib.Path(__file__).resolve().parents[1]
meta = root / 'inst' / 'metadata'
exports = re.findall(r'^export\(([^)]+)\)', (root/'NAMESPACE').read_text(), re.M)
defs = collections.defaultdict(list)
aliases = collections.defaultdict(list)
for f in sorted((root/'R').glob('*.R')):
    for name in re.findall(r'(?m)^([A-Za-z.][A-Za-z0-9._]*)\s*<-\s*function\s*\(',f.read_text(encoding='utf-8')):
        defs[name].append(f.name)
for f in sorted((root/'man').glob('*.Rd')):
    for name in re.findall(r'\\alias\{([^}]+)\}', f.read_text(encoding='utf-8')):
        aliases[name].append(f.name)
with (meta/'release_api_11A.csv').open('w',encoding='utf-8',newline='') as f:
    w=csv.writer(f); w.writerow(['export','definition_files','rd_files','static_status','runtime_status'])
    for name in sorted(exports):
        w.writerow([name,';'.join(defs[name]),';'.join(aliases[name]),'present' if len(defs[name])==1 and len(aliases[name])==1 else 'review','pending_local'])
rows=[]
for path in sorted(meta.glob('*gates*.csv')):
    with path.open(encoding='utf-8-sig',newline='') as f:
        for i,r in enumerate(csv.DictReader(f),1):
            rows.append([f'{path.stem}:{i}',path.name,r.get('gate') or r.get('phase'),r.get('criterion') or r.get('requirement') or r.get('contract'),r.get('validation') or r.get('local_acceptance_target') or '',r.get('status') or r.get('evidence_status'),'pending_local',''])
with (meta/'release_gate_inventory_11A.csv').open('w',encoding='utf-8',newline='') as f:
    w=csv.writer(f); w.writerow(['key','source','gate','criterion','validation','previous_status','release_status','evidence']);w.writerows(rows)
print(f'Export rows: {len(exports)}; duplicate definitions: {sum(len(defs[n])!=1 for n in exports)}; missing or duplicate Rd: {sum(len(aliases[n])!=1 for n in exports)}')
print(f'Gate rows: {len(rows)}; source registries: {len(set(r[1] for r in rows))}; all pending local')
