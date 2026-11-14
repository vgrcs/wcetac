#!/usr/bin/env python3
"""Exercise the standalone symbolic-product profile without proof tools."""
from pathlib import Path
import subprocess

HERE = Path(__file__).resolve().parent
EXE = HERE.parents[1] / 'wcetac-assembly-product-bound'
CASES = [
    ([1, 3, 1, 5], 'SymbolicProductBound', 15),
    ([3, 3, 5, 5], 'SymbolicProductBound', 15),
    ([1, 10**6, 1, 10**6], 'SymbolicProductBound', 10**12),
    ([1, 2147483647, 1, 2147483647], 'SymbolicProductBound', 2147483647**2),
    ([1, 3, 1, 5, 99], 'SymbolicProductBound', 99),
    ([1, 3, 1, 5, 14], 'InvalidEvidence', None),
    ([0, 3, 1, 5], 'InvalidEvidence', None),
    ([1, 3, 0, 5], 'InvalidEvidence', None),
]

for args, verdict, bound in CASES:
    run = subprocess.run([str(EXE), str(HERE / 'nested-input.s'), *map(str, args)],
                         text=True, capture_output=True, timeout=30)
    fields = dict(line.split('=', 1) for line in run.stdout.splitlines() if '=' in line)
    assert run.returncode == (0 if bound is not None else 2), (args, run.stderr)
    assert fields.get('RESULT') == verdict, (args, fields)
    if bound is not None:
        assert int(fields['BOUND']) == bound, (args, fields)
        assert fields['TERMINATION'] == 'proved'
    print('PASS:', args, verdict)
print(f'{len(CASES)}/{len(CASES)} symbolic product examples passed')
