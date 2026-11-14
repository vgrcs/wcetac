#!/usr/bin/env python3
"""Check explicit memory-profile routing against the standalone verified consumer."""
import argparse
import os
from pathlib import Path
import subprocess
import tempfile
ROOT = Path(__file__).resolve().parent
p = argparse.ArgumentParser(description=__doc__)
p.add_argument('proofs', type=Path)
p.add_argument('wcetac', type=Path)
p.add_argument('kernel', type=Path)
a = p.parse_args()
with tempfile.TemporaryDirectory(prefix='wcetac-memory-cli-') as directory:
    work = Path(directory)
    subprocess.run(['python3', str(ROOT / 'test_memory_values.py'), str(a.proofs.resolve())],
                   env={**os.environ, 'WCETAC_MEMORY_FIXTURE_DIR': directory}, check=True)
    env = {**os.environ, 'WCETAC_MEMORY_KERNEL': str(a.kernel.resolve()), 'PATH': ''}
    base = [str(a.wcetac.resolve()), '--profile', 'cfg-memory', '--model-file', str(work / 'model.tokens')]
    source = str(work / 'program.tokens')
    def check(extra, valid, phrase):
        r = subprocess.run(base + extra + [source], env=env, capture_output=True, text=True, timeout=120)
        output = r.stdout + r.stderr
        assert (r.returncode == 0) == valid and phrase in output, (r.returncode, output)
        assert ('CERTIFICATE VALIDATION: OK' in output) == valid, output
    verify = ['--verify', str(work / 'certificate.tokens')]
    check(['--flow-budget', '1'] + verify, True, 'verified cfg-memory-local-v3; bound 15/1')
    check(['--verify', str(work / 'wrong-model.tokens')], False, 'INVALID EVIDENCE')
    check(['--verify', str(work / 'unbound.tokens')], False, 'UNKNOWN')
    check([], False, 'currently requires --verify')
    check(['--tdm'] + verify, False, 'reference profile')
    print('Memory CLI routing, independent verification and incompatible-option checks passed.')
