#!/usr/bin/env python3
"""Run standalone assembly count/termination examples; no proof tools required."""
import argparse
import json
from pathlib import Path
import subprocess
import sys

HERE = Path(__file__).resolve().parent

def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--executable', type=Path,
                        default=HERE.parents[1] / 'wcetac-assembly-order-counts')
    parser.add_argument('--verbose', action='store_true')
    args = parser.parse_args()
    executable = args.executable.resolve()
    failures = 0
    cases = json.loads((HERE / 'cases.json').read_text())
    for case in cases:
        try:
            result = subprocess.run([str(executable), str(HERE / case['source']), *case['args']],
                                    capture_output=True, text=True, timeout=60)
            fields = dict(line.split('=', 1) for line in result.stdout.splitlines() if '=' in line)
            expected_exit = 2 if case['result'] == 'Unknown' else 0
            assert result.returncode == expected_exit, f'exit {result.returncode}, expected {expected_exit}'
            assert fields.get('RESULT') == case['result'], f'unexpected result: {fields}'
            if 'reason_contains' in case:
                assert case['reason_contains'] in fields.get('REASON', ''), f'unexpected reason: {fields}'
            if 'bound' in case:
                assert int(fields['BOUND']) == case['bound'], f'unexpected bound: {fields["BOUND"]}'
            if 'minimum_bound' in case:
                assert int(fields['BOUND']) >= case['minimum_bound'], 'understated bound'
            if 'alternatives' in case:
                assert int(fields['INITIAL_ALTERNATIVES']) == case['alternatives'], 'missing initial alternative'
            if case['result'] == 'Unknown':
                assert not any(line in ('RESULT=TerminatingCountBound', 'RESULT=PrefixCountBound')
                               for line in result.stdout.splitlines()), 'premature success output'
            print('PASS:', case['name'])
            if args.verbose:
                print(result.stdout, end='')
        except (OSError, subprocess.TimeoutExpired, AssertionError, KeyError, ValueError) as error:
            failures += 1
            print(f'FAIL: {case["name"]}: {error}', file=sys.stderr)
    print(f'{len(cases)-failures}/{len(cases)} examples passed')
    return 1 if failures else 0

if __name__ == '__main__':
    sys.exit(main())
