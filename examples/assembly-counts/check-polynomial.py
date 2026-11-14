#!/usr/bin/env python3
"""Automatic value and polynomial inference from assembly files, no supplied rows."""
import argparse
from pathlib import Path
import subprocess
import tempfile
ROOT = Path(__file__).resolve().parents[2]
p = argparse.ArgumentParser(description=__doc__)
p.add_argument('--executable', type=Path, default=ROOT/'wcetac-assembly-polynomial-counts')
p.add_argument('--solver', type=Path, default=ROOT/'formal/runtime/polynomial_template_solver.py')
a = p.parse_args()
checks = 0


def check(name, source, sites, options=(), bound=None, total=True, unknown=False, product=None):
    global checks
    with tempfile.TemporaryDirectory() as directory:
        path = Path(directory)/'input.s'
        path.write_text(source)
        r = subprocess.run([str(a.executable), str(path), sites, '--solver', str(a.solver),
                            *(['--termination'] if total else []), *options],
                           text=True, capture_output=True, timeout=30)
    fields = dict(line.split('=', 1) for line in r.stdout.splitlines() if '=' in line)
    verdict = 'Unknown' if unknown else ('TerminatingCountBound' if total else 'PrefixCountBound')
    assert r.returncode == (2 if unknown else 0) and fields.get('RESULT') == verdict, (name, r.stdout, r.stderr)
    if bound is not None:
        assert fields.get('BOUND') == str(bound), (name, r.stdout)
    if product is not None:
        assert fields.get('ENTRY_POTENTIAL') == product, (name, r.stdout)
    checks += 1
    print('PASS:', name)
    return fields


nested = (ROOT/'examples/assembly-counts/nested-input.s').read_text()
initial = ['--initial', '0', '1', '3', '--initial', '2', '1', '5']
f = check('automatic nested values and product', nested, '4', initial, 15, product='r0*r2')
assert f['INITIAL_ALTERNATIVES'] == '2'
renamed = nested.replace('r0', 'r7').replace('r1', 'r8').replace('r2', 'r9')
check('renamed nested program', renamed, '4', ['--initial','7','1','3','--initial','9','1','5'], 15, product='r7*r9')
check('countdown', 'loop:;sub r3,r3,#1;cmp r3,#0;bne loop', '0', ['--initial','3','1','1000000'], 1000000)
check('unconstrained straight line', 'add r0,r0,#0;add r1,r1,#0', '0,4', bound=2)
check('prefix independent of progress', 'loop:;cmp r0,#0;bge loop;add r1,r1,#0', '8', bound=1, total=False)
check('uncounted cycle cannot prove termination', 'loop:;cmp r0,#0;bge loop;add r1,r1,#0', '8', unknown=True)
check('template budget exhausted', nested, '4', [*initial,'--variable-budget','0'], unknown=True)
check('invalid interval', nested, '4', ['--initial','0','3','1'], unknown=True)
check('invalid site', nested, '2', initial, unknown=True)
check('unsupported memory', 'ldr r0,[r1]', '0', unknown=True)
check('missing solver', nested, '4', [*initial,'--solver','/nonexistent/wcetac-solver.py'], unknown=True)
check('nonwrap required', 'loop:;add r0,r0,#1;cmp r0,#5;blt loop', '0', ['--initial','0','2147483647','2147483647'], unknown=True)
print(f'{checks}/{checks} polynomial CLI examples passed')
