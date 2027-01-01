#!/usr/bin/env python3
"""Mechanical tests on synthetic fixtures only; never approve real scientific gates."""
import csv
import io
import pathlib
import tempfile
import tarfile
import sys
sys.dont_write_bytecode = True
import release_promote as m


def writecsv(p, rows):
    with p.open('w',encoding='utf-8',newline='') as f:
        w=csv.DictWriter(f,fieldnames=list(rows[0])); w.writeheader(); w.writerows(rows)


def fixture(src, ev, all_tasks):
    ev.mkdir(); (ev/'agriGLMflow.Rcheck').mkdir()
    manifest=src/m.integrity.MANIFEST
    (ev/'source_sha256.csv').write_bytes(manifest.read_bytes())
    (ev/'source_sha256_manifest.txt').write_text(m.digest(manifest))
    snap=[dict(file=r['file'],md5=m.digest(src/r['file'],'md5')) for r in m.readcsv(manifest)]
    snap.append(dict(file=m.integrity.MANIFEST,md5=m.digest(manifest,'md5')))
    for n in ('source_md5.csv','source_md5_after.csv'): writecsv(ev/n,snap)
    v=m.version(src); tasks=m.ALL if all_tasks else m.CORE
    writecsv(ev/'execution_manifest.csv',[dict(task=k,mode='full',version=v,status='executed_review_required',exit='0') for k in sorted(tasks)]+[dict(task='release',mode='full',version=v,status='pending_review',exit='NA')])
    for k in tasks-{'check_summary','source_integrity'}: (ev/(k+'.log')).write_text('synthetic fixture only')
    for n in ('check_status.txt','agriGLMflow.Rcheck/00check.log'): (ev/n).write_text('Status: OK\n')
    writecsv(ev/'test_results.csv',[dict(failed=0,error='FALSE',warning=0,skipped='FALSE')])
    writecsv(ev/'dependencies.csv',[dict(package='test-fixture',installed='TRUE',version='1')])
    writecsv(ev/'parse.csv',[dict(file='fixture',error='')])
    for n in ('session.txt','environment_contract.txt','review.txt'): (ev/n).write_text('Synthetic fixture, not real evidence\n')
    if all_tasks:
        for n,count,col in [('documentation_api.csv',94,'match'),('documentation_compiled.csv',25,'present')]: writecsv(ev/n,[{col:'TRUE'}]*count)
        for n in ('documentation_chunks.csv','examples.csv'): writecsv(ev/n,[dict(file='fixture',error='')])
        for n in ('contrast_calibration_summary.csv','cluster_calibration_summary.csv'): (ev/n).write_text('synthetic')
    arc=f'agriGLMflow_{v}.tar.gz'
    with tarfile.open(ev/arc,'w:gz') as t:
        data=(src/'DESCRIPTION').read_bytes(); info=tarfile.TarInfo('agriGLMflow/DESCRIPTION'); info.size=len(data); t.addfile(info,io.BytesIO(data))
    writecsv(ev/'archive_md5.csv',[dict(file=arc,md5=m.digest(ev/arc,'md5'))])


def approve(src, ev, path, final=False):
    m.template(src,path,final); rows=m.readcsv(path)
    for r in rows: r.update(status='pass',evidence_file='review.txt',evidence_sha256=m.digest(ev/'review.txt'),reviewer='synthetic reviewer',decision_reason='mechanical test only')
    writecsv(path,rows)


def blocked(fn, reason):
    try: fn()
    except ValueError as e: assert reason in str(e), str(e)
    else: raise AssertionError('Expected rejection: '+reason)

with tempfile.TemporaryDirectory() as d:
    root=pathlib.Path(d); src=root/'source'; (src/'tools').mkdir(parents=True); (src/'inst/metadata').mkdir(parents=True)
    (src/'DESCRIPTION').write_bytes(b'Package: agriGLMflow\nVersion: 0.99.0.9005\n')
    writecsv(src/'inst/metadata/release_gate_review_11D.csv',[dict(key=f'G{i}',original_record_json='fixture') for i in range(212)])
    m.integrity.write(src); ev=root/'evidence'; fixture(src,ev,True)
    review=root/'review.csv'; m.template(src,review)
    w=root/'stage'; blocked(lambda:m.prepare(src,ev,review,w),'Gate not approved')
    review.unlink(); approve(src,ev,review)
    man=ev/'execution_manifest.csv'; old=man.read_bytes(); man.write_bytes(old.replace(b'full',b'smoke'))
    blocked(lambda:m.prepare(src,ev,review,w),'Only full'); man.write_bytes(old)
    st=ev/'check_status.txt'; old=st.read_bytes(); st.write_text('Status: 1 WARNING'); blocked(lambda:m.prepare(src,ev,review,w),'zero ERROR'); st.write_bytes(old)
    r=ev/'review.txt'; old=r.read_bytes(); r.write_text('changed'); blocked(lambda:m.prepare(src,ev,review,w),'Evidence hash mismatch'); r.write_bytes(old)
    m.prepare(src,ev,review,w); assert m.version(w/'agriGLMflow')=='1.0.0'; assert m.version(src)==m.CANDIDATE
    staged=w/'agriGLMflow'; fe=root/'final_evidence'; fixture(staged,fe,False); fr=root/'final_review.csv'; approve(staged,fe,fr,True)
    dest=root/'release'; (staged/'unexpected').write_text('bad'); blocked(lambda:m.finalize(src,ev,review,w,fe,fr,dest),'unexpected'); (staged/'unexpected').unlink()
    dep=fe/'dependencies.csv'; old=dep.read_bytes(); writecsv(dep,[dict(package='test-fixture',installed='TRUE',version='2')]); blocked(lambda:m.finalize(src,ev,review,w,fe,fr,dest),'Dependency versions changed'); dep.write_bytes(old)
    m.finalize(src,ev,review,w,fe,fr,dest); assert (dest/'agriGLMflow_1.0.0.tar.gz').is_file()
    blocked(lambda:m.finalize(src,ev,review,w,fe,fr,dest),'Path already exists')
print('Promotion mechanical tests PASS: pending, smoke, check, altered evidence, altered source, dependency drift, staging, finalization, overwrite.')
