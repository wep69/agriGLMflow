#!/usr/bin/env python3
"""Deterministic SHA-256 source manifest. Integrity is not runtime validation."""
import argparse
import csv
import hashlib
from pathlib import Path
import sys

MANIFEST = 'tools/source_sha256.csv'


def inventory(root):
    root = Path(root).resolve()
    result = {}
    folded = set()
    for p in sorted(root.rglob('*')):
        rel = p.relative_to(root).as_posix()
        if '.git' in p.relative_to(root).parts or rel == MANIFEST:
            continue
        if p.is_symlink():
            raise ValueError('Symbolic link not permitted: ' + rel)
        if not p.is_file():
            if not p.is_dir():
                raise ValueError('Unexpected source entry: ' + rel)
            continue
        if rel.casefold() in folded:
            raise ValueError('Case-insensitive path collision: ' + rel)
        folded.add(rel.casefold())
        with p.open('rb') as f:
            h = hashlib.sha256()
            size = 0
            for block in iter(lambda: f.read(1024 * 1024), b''):
                h.update(block)
                size += len(block)
        result[rel] = (size, h.hexdigest())
    return result


def write(root):
    rows = inventory(root)
    with (root / MANIFEST).open('w', encoding='utf-8', newline='') as f:
        w = csv.writer(f, lineterminator='\n')
        w.writerow(['file', 'bytes', 'sha256'])
        w.writerows((p, n, h) for p, (n, h) in sorted(rows.items()))
    return len(rows)


def verify(root):
    actual = inventory(root)
    expected = {}
    with (root / MANIFEST).open(encoding='utf-8', newline='') as f:
        reader = csv.DictReader(f)
        if reader.fieldnames != ['file', 'bytes', 'sha256']:
            raise ValueError('Invalid manifest header')
        for r in reader:
            if r['file'] in expected:
                raise ValueError('Duplicate manifest path: ' + r['file'])
            expected[r['file']] = (int(r['bytes']), r['sha256'])
    if not expected:
        raise ValueError('Empty source manifest')
    errors = [f'missing: {p}' for p in sorted(expected.keys()-actual.keys())]
    errors += [f'unexpected: {p}' for p in sorted(actual.keys()-expected.keys())]
    errors += [f'changed: {p}' for p in sorted(actual.keys() & expected.keys()) if actual[p] != expected[p]]
    if errors:
        raise ValueError('\n'.join(errors))
    return len(actual)


if __name__ == '__main__':
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('mode', choices=['write', 'verify'])
    parser.add_argument('--root', type=Path, default=Path(__file__).resolve().parents[1])
    args = parser.parse_args()
    try:
        n = (write if args.mode == 'write' else verify)(args.root)
        print(f'SHA-256 {args.mode}: {n} source files')
    except (ValueError, OSError, KeyError) as e:
        print(str(e), file=sys.stderr)
        sys.exit(1)
