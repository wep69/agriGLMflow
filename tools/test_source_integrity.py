#!/usr/bin/env python3
"""Run independent integrity tests without touching the package source."""
import pathlib
import subprocess
import sys
import tempfile

script = pathlib.Path(__file__).with_name('source_integrity.py')
with tempfile.TemporaryDirectory() as d:
    r = pathlib.Path(d)
    (r / 'tools').mkdir()
    (r / 'a.txt').write_text('original')
    (r / 'b.txt').write_text('second')

    def run(mode):
        return subprocess.run([sys.executable, str(script), mode, '--root', d], capture_output=True, text=True)

    assert run('write').returncode == 0
    assert run('verify').returncode == 0
    (r / 'a.txt').write_text('changed!')
    x = run('verify')
    assert x.returncode != 0 and 'changed: a.txt' in x.stderr
    (r / 'a.txt').write_text('original')
    (r / 'b.txt').unlink()
    x = run('verify')
    assert x.returncode != 0 and 'missing: b.txt' in x.stderr
    (r / 'b.txt').write_text('second')
    (r / 'extra').write_text('x')
    x = run('verify')
    assert x.returncode != 0 and 'unexpected: extra' in x.stderr
    (r / 'extra').unlink()
    assert run('verify').returncode == 0
print('SHA-256 verifier tests: PASS (intact, changed, missing, unexpected, restored)')
