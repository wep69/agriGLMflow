#!/usr/bin/env python3
"""Fail-closed local release preparation. Human scientific decisions are required."""
import argparse
import csv
import hashlib
import json
import re
import shutil
import sys
import tarfile
from pathlib import Path
sys.dont_write_bytecode = True
import source_integrity as integrity

CANDIDATE = '0.99.0.9005'
RELEASE = '1.0.0'
CORE = {'parse', 'build', 'check', 'check_summary', 'install', 'tests', 'source_integrity'}
ALL = CORE | {'battery', 'scientific', 'variance', 'bootstrap', 'multiresponse',
              'contrast_calibration', 'cluster_calibration', 'examples', 'documentation', 'pkgdown'}
EXTRA = {
    'R11E-rules': 'Verify the four design, response support, unit structure and audit rules on all active routes.',
    'R11E-science': 'Review all original and supplementary simulation scenarios, including missing executors, failure rates, MC uncertainty and calibration. No unresolved active scope.',
    'R11E-engines': 'Verify native numerical references, all eight distributional families, DHARMa and intentional blocks, including row identity.',
    'R11E-anodev': 'Verify hierarchical design and few-block Anodev calibration and limits.',
    'R11E-bootstrap': 'Verify coverage, BCa scope, PSOCK and failure bounds; confirm unsupported methods blocked.',
    'R11E-api': 'Verify backwards compatibility and deprecation or documentation of all changed defaults.',
    'R11E-notes': 'Review every R CMD check NOTE; no unresolved issue.',
    'R11E-skips': 'Review every skipped test; no mandatory or active scope untested.',
    'R11E-visual': 'Approve snapshots, Greek letters, layouts, four plot and four table formats and agriExpFlow conventions.',
    'R11E-docs': 'Verify vignettes, examples, tutorials, references, pkgdown and roxygen/Rd consistency.',
    'R11E-env': 'Review dependency versions, origins and reproducibility; no unresolved installation problems.',
    'R11E-limits': 'Approve documented restrictions, including protocols without complete executors; no unverified active feature.'
}
FINAL = {'FINAL-notes': EXTRA['R11E-notes'], 'FINAL-skips': EXTRA['R11E-skips'],
         'FINAL-artifact': 'Review exact 1.0.0 build, check, installed tests and compiled vignettes; confirm version-only source change and candidate scientific review.'}
FIELDS = ['key','criterion','status','evidence_file','evidence_sha256','reviewer','decision_reason']


def require(ok, message):
    if not ok:
        raise ValueError(message)


def digest(p, kind='sha256'):
    h = hashlib.new(kind)
    with p.open('rb') as f:
        for chunk in iter(lambda: f.read(1024*1024), b''):
            h.update(chunk)
    return h.hexdigest()


def readcsv(p):
    with p.open(encoding='utf-8-sig', newline='') as f:
        return list(csv.DictReader(f))


def version(src):
    m = re.search(r'^Version: ([^\r\n]+)$', (src/'DESCRIPTION').read_text(encoding='utf-8'), re.M)
    require(m is not None, 'DESCRIPTION version missing')
    return m.group(1)


def outside(p, root):
    require(p != root and root not in p.parents, f'Path must be outside {root}: {p}')


def fresh(p):
    require(not p.exists(), f'Path already exists: {p}')
    require(p.parent.is_dir(), f'Parent directory missing: {p.parent}')


def evidence_file(root, name):
    rel = Path(name)
    require(name and not rel.is_absolute() and '..' not in rel.parts and not rel.drive and '\\' not in name,
            f'Invalid relative evidence path: {name}')
    p = root / rel
    require(p.is_file() and root in p.resolve().parents and not any(x.is_symlink() for x in [p,*p.parents] if x != root and root in x.parents), f'Missing or unsafe evidence: {name}')
    require(p.stat().st_size > 0, f'Empty evidence: {name}')
    return p


def review_spec(src, final=False):
    if final:
        return FINAL.copy()
    rows = readcsv(src/'inst/metadata/release_gate_review_11D.csv')
    require(len(rows)==212 and len({r['key'] for r in rows})==212, 'Original gate inventory must have 212 unique keys')
    spec = {r['key']: r['original_record_json'] for r in rows}
    require(not set(spec)&set(EXTRA), 'Gate ID collision')
    return {**spec, **EXTRA}


def template(src, dest, final=False):
    fresh(dest); outside(dest, src)
    with dest.open('x',encoding='utf-8',newline='') as f:
        w=csv.DictWriter(f,fieldnames=FIELDS); w.writeheader()
        for k,v in review_spec(src,final).items():
            w.writerow(dict(key=k,criterion=v,status='pending_local'))


def verify_reviews(src, ev, review, final=False):
    outside(review,src)
    spec=review_spec(src,final); rows=readcsv(review)
    require(len(rows)==len(spec) and len({r['key'] for r in rows})==len(spec) and {r['key'] for r in rows}==set(spec), 'Incomplete, duplicate or unknown gate IDs')
    refs={}
    for r in rows:
        k=r['key']; require(r['criterion']==spec[k], f'Criterion changed: {k}')
        require(r['status']=='pass' and r['reviewer'].strip() and r['decision_reason'].strip(), f'Gate not approved with reviewer and rationale: {k}')
        p=evidence_file(ev,r['evidence_file']); require(p.resolve()!=review.resolve(), f'Review is not evidence: {k}')
        h=digest(p); require(h==r['evidence_sha256'].lower(), f'Evidence hash mismatch: {k}')
        refs[r['evidence_file']]=h
    return refs


def verify_execution(src, ev, full_all):
    integrity.verify(src); outside(ev,src)
    v=version(src); required=ALL if full_all else CORE
    names=['execution_manifest.csv','source_sha256.csv','source_sha256_manifest.txt','source_md5.csv','source_md5_after.csv',
           'archive_md5.csv','check_status.txt','agriGLMflow.Rcheck/00check.log','test_results.csv','dependencies.csv','session.txt','environment_contract.txt','parse.csv']
    if full_all:
        names += ['documentation_api.csv','documentation_chunks.csv','documentation_compiled.csv','examples.csv','contrast_calibration_summary.csv','cluster_calibration_summary.csv']
    files={n:evidence_file(ev,n) for n in names}
    for k in sorted(required-{'check_summary','source_integrity'}):
        n=k+'.log'; p=ev/n
        require(p.is_file() and not p.is_symlink(), f'Missing task log: {n}')
        files[n]=p
    manifest=src/integrity.MANIFEST
    require(digest(files['source_sha256.csv'])==digest(manifest) and files['source_sha256_manifest.txt'].read_text(encoding='ascii').strip().lower()==digest(manifest), 'Evidence not bound to exact source SHA-256 manifest')
    expected={r['file']:digest(src/r['file'],'md5') for r in readcsv(manifest)}
    expected[integrity.MANIFEST]=digest(manifest,'md5')
    for name in ['source_md5.csv','source_md5_after.csv']:
        rows=readcsv(files[name]); require(len(rows)==len(expected) and {r['file']:r['md5'].lower() for r in rows}==expected, f'Source snapshot mismatch: {name}')
    rows=readcsv(files['execution_manifest.csv']); tasks={r['task']:r for r in rows}
    require(len(tasks)==len(rows) and required<=tasks.keys(), 'Missing or duplicate execution tasks')
    require(all(r['mode']=='full' and r['version']==v for r in rows), 'Only full validation of exact version accepted')
    require(all(r['status']=='executed_review_required' for k,r in tasks.items() if k!='release') and tasks.get('release',{}).get('status')=='pending_review', 'Execution contains failed, blocked or unexpected states')
    require(all(tasks[k]['exit']=='0' for k in required-{'check_summary','source_integrity'}), 'Nonzero execution exit')
    status=files['check_status.txt'].read_text(encoding='utf-8-sig').strip()
    actual=[x.strip() for x in files['agriGLMflow.Rcheck/00check.log'].read_text(encoding='utf-8',errors='replace').splitlines() if x.startswith('Status:')]
    require(actual==[status] and re.fullmatch(r'Status: (OK|[1-9][0-9]* NOTEs?)',status), 'R CMD check requires zero ERROR and WARNING')
    tests=readcsv(files['test_results.csv']); require(tests and all(int(r['failed'])==0 and r['error'].upper()=='FALSE' and int(r['warning'])==0 for r in tests), 'Test failures, errors or warnings')
    parsed=readcsv(files['parse.csv']); require(parsed and all(not r['error'].strip() for r in parsed), 'R parse failure or empty report')
    if full_all:
        for name, count, field in [('documentation_api.csv',94,'match'),('documentation_compiled.csv',25,'present')]:
            rr=readcsv(files[name]); require(len(rr)==count and all(r[field].upper()=='TRUE' for r in rr), f'Documentation gate failed: {name}')
        for name in ('documentation_chunks.csv','examples.csv'):
            rr=readcsv(files[name]); require(rr and all(not r['error'].strip() for r in rr), f'Documentation errors: {name}')
    deps=readcsv(files['dependencies.csv']); require(deps and all(r['installed'].upper()=='TRUE' and r['version'] not in ('','NA') for r in deps), 'Missing validation dependencies')
    arc=f'agriGLMflow_{v}.tar.gz'; p=evidence_file(ev,arc)
    require(readcsv(files['archive_md5.csv'])==[{'file':arc,'md5':digest(p,'md5')}], 'Build archive MD5 mismatch')
    with tarfile.open(p,'r:gz') as t:
        f=t.extractfile('agriGLMflow/DESCRIPTION'); require(f is not None and re.search(rb'^Version: '+re.escape(v.encode())+rb'\r?$',f.read(),re.M), 'Archive version mismatch')
    files[arc]=p
    return {n:digest(p) for n,p in files.items()}


def compare_stage(src, staged):
    a=integrity.inventory(src); b=integrity.inventory(staged)
    require(a.keys()==b.keys() and {k for k in a if a[k]!=b[k]}=={'DESCRIPTION'}, 'Release source must differ only in DESCRIPTION')
    original=(src/'DESCRIPTION').read_bytes(); changed=(staged/'DESCRIPTION').read_bytes()
    require(changed==original.replace(b'Version: '+CANDIDATE.encode()+b'\n',b'Version: '+RELEASE.encode()+b'\n',1), 'Only version field may change')


def prepare(src, ev, review, workspace):
    require(version(src)==CANDIDATE, 'Unexpected candidate version')
    outside(workspace,src); outside(workspace,ev); fresh(workspace)
    evidence=verify_execution(src,ev,True); refs=verify_reviews(src,ev,review)
    workspace.mkdir(); staged=workspace/'agriGLMflow'
    shutil.copytree(src,staged,ignore=shutil.ignore_patterns('.git'))
    p=staged/'DESCRIPTION'; p.write_bytes(p.read_bytes().replace(b'Version: '+CANDIDATE.encode()+b'\n',b'Version: '+RELEASE.encode()+b'\n',1))
    integrity.write(staged); integrity.verify(staged); compare_stage(src,staged)
    receipt=dict(candidate_manifest=digest(src/integrity.MANIFEST), staged_manifest=digest(staged/integrity.MANIFEST), candidate_evidence=evidence, review_evidence=refs, review_sha256=digest(review), status='staged_not_released')
    (workspace/'preparation.json').write_text(json.dumps(receipt,indent=2),encoding='utf-8')
    print('STAGED ONLY. Run full core on staged source, review final gates, then finalize.')


def finalize(src, ev, review, workspace, final_ev, final_review, dest):
    staged=workspace/'agriGLMflow'; require(version(src)==CANDIDATE and version(staged)==RELEASE,'Version mismatch')
    for root in (src,workspace,ev,final_ev): outside(dest,root)
    fresh(dest); integrity.verify(staged); compare_stage(src,staged)
    receipt=json.loads((workspace/'preparation.json').read_text(encoding='utf-8'))
    require(receipt==dict(candidate_manifest=digest(src/integrity.MANIFEST),staged_manifest=digest(staged/integrity.MANIFEST),candidate_evidence=verify_execution(src,ev,True),review_evidence=verify_reviews(src,ev,review),review_sha256=digest(review),status='staged_not_released'),'Candidate preparation evidence changed')
    final_hashes=verify_execution(staged,final_ev,False); final_refs=verify_reviews(staged,final_ev,final_review,True)
    def deps(root): return {r['package']:r['version'] for r in readcsv(root/'dependencies.csv')}
    require(deps(ev)==deps(final_ev),'Dependency versions changed; repeat scientific validation on candidate')
    require((ev/'session.txt').read_text(encoding='utf-8').splitlines()[:2]==(final_ev/'session.txt').read_text(encoding='utf-8').splitlines()[:2], 'R version/platform changed')
    dest.mkdir(); arc=f'agriGLMflow_{RELEASE}.tar.gz'; shutil.copy2(final_ev/arc,dest/arc)
    require(digest(dest/arc)==final_hashes[arc],'Copied archive hash mismatch')
    shutil.copy2(review,dest/'candidate_review.csv'); shutil.copy2(final_review,dest/'final_review.csv')
    (dest/'release_receipt.json').write_text(json.dumps(dict(status='locally_approved_by_recorded_reviewers',publication='not_performed',candidate=receipt,final_evidence=final_hashes,final_review_evidence=final_refs,final_review_sha256=digest(final_review),archive_sha256=digest(dest/arc)),indent=2),encoding='utf-8')
    print('Local release archive copied. No CRAN or GitHub publication performed.')


def main():
    p=argparse.ArgumentParser(description=__doc__); sub=p.add_subparsers(dest='cmd',required=True)
    for cmd in ('template','prepare','finalize'):
        q=sub.add_parser(cmd); q.add_argument('--source',type=Path,required=True)
        if cmd=='template': q.add_argument('--output',type=Path,required=True); q.add_argument('--final',action='store_true')
        else:
            for n in ('evidence','review','workspace'): q.add_argument('--'+n,type=Path,required=True)
            if cmd=='finalize':
                for n in ('final-evidence','final-review','output'): q.add_argument('--'+n,type=Path,required=True)
    a=p.parse_args(); d={k:v.resolve() if isinstance(v,Path) else v for k,v in vars(a).items()}
    if a.cmd=='template': integrity.verify(d['source']); template(d['source'],d['output'],a.final)
    elif a.cmd=='prepare': prepare(d['source'],d['evidence'],d['review'],d['workspace'])
    else: finalize(d['source'],d['evidence'],d['review'],d['workspace'],d['final_evidence'],d['final_review'],d['output'])

if __name__=='__main__':
    try: main()
    except (ValueError,OSError,KeyError,TypeError,tarfile.TarError) as e:
        print('BLOCKED: '+str(e),file=sys.stderr); sys.exit(1)
