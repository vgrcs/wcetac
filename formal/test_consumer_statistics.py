#!/usr/bin/env python3
"""Exercise optional CLI work reports on all typed/source local/LR profiles."""
import argparse
import os
from pathlib import Path
import subprocess
import tempfile

ROOT = Path(__file__).resolve().parent


def fields(output):
    return dict(line.split('=', 1) for line in output.splitlines() if '=' in line)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('producer', type=Path)
    parser.add_argument('lr_checker', type=Path)
    args = parser.parse_args()
    producer, lr_checker = args.producer.resolve(), args.lr_checker.resolve()
    with tempfile.TemporaryDirectory(prefix='wcetac-statistics-') as directory:
        out = Path(directory)
        for profile, name, model in [('cfg', 'straight', 'zero'), ('memory', 'store-load', 'cold')]:
            for source in (False, True):
                program = ROOT / 'examples' / profile / (name + ('.s' if source else '.program'))
                for lr in (False, True):
                    model_file = ROOT / 'examples' / profile / (model + ('.lr.model' if lr else '.model'))
                    certificate = out / 'fresh.cert'
                    produce = [str(producer / ('wcetac-' + profile + '-producer'))]
                    produce += ['--assembly'] if source else []
                    produce += ['--lr'] if lr else []
                    subprocess.run(produce + [str(program), str(model_file), '0,4', str(certificate),
                                             str(producer / 'cfg_glpk.py')], check=True, capture_output=True, text=True)
                    if source:
                        checker = [str(producer / ('wcetac-' + profile + '-source-verify'))]
                        checker += ['--lr'] if lr else []
                    elif lr:
                        checker = [str(lr_checker), profile]
                    else:
                        checker = [str(producer / ('wcetac-' + profile + '-verify'))]
                    files = [str(program), str(model_file), str(certificate)]
                    env = dict(os.environ, PATH='/nonexistent')
                    plain = subprocess.run(checker + files, env=env, capture_output=True, text=True, check=True)
                    measured = subprocess.run(checker + ['--statistics'] + files, env=env,
                                              capture_output=True, text=True, check=True)
                    old, new = fields(plain.stdout), fields(measured.stdout)
                    assert not any(key.startswith('WORK_') for key in old)
                    for key in ('PROFILE', 'CHECK_RESULT', 'ACCEPTED_BOUND'):
                        assert old[key] == new[key], (key, old, new)
                    assert new['WORK_SCOPE'] == 'structural-invocations-v1'
                    assert 'arithmetic-bit-costs' in new['WORK_EXCLUDES']
                    numeric = {key: int(value) for key, value in new.items()
                               if key.startswith('WORK_') and key not in ('WORK_SCOPE', 'WORK_EXCLUDES')}
                    assert numeric['WORK_TOTAL'] == sum(v for k, v in numeric.items() if k != 'WORK_TOTAL')
                    assert all(numeric['WORK_' + key] > 0 for key in
                               ('DOCUMENTS', 'DECODING', 'BUDGET', 'BINDING', 'PIPELINE', 'LP'))
                    bad = out / 'malformed.cert'
                    bad.write_text('invalid')
                    invalid = subprocess.run(checker + ['--statistics'] + files[:2] + [str(bad)],
                                             env=env, capture_output=True, text=True)
                    invalid_fields = fields(invalid.stdout)
                    assert invalid.returncode == 1 and invalid_fields['CHECK_RESULT'] == 'InvalidEvidence'
                    assert int(invalid_fields['WORK_DECODING']) > 0
                    assert all(invalid_fields['WORK_' + key] == '0' for key in ('BUDGET', 'BINDING', 'LP'))
        print('CLI statistics: all eight profiles, exact totals, unchanged verdicts and failure counters passed.')


if __name__ == '__main__':
    main()
