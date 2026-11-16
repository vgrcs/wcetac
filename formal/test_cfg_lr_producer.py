#!/usr/bin/env python3
"""Generate LR CFG evidence with GLPK; validate independently without a solver."""
import argparse
import json
import os
from pathlib import Path
import tempfile
from test_cfg_producer import run, ROOT


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('producer_build', type=Path)
    parser.add_argument('lr_checker', type=Path)
    args = parser.parse_args()
    out = args.producer_build.resolve()
    checker = args.lr_checker.resolve()
    env = dict(os.environ, PATH='/nonexistent')
    results = []
    with tempfile.TemporaryDirectory(prefix='wcetac-cfg-lr-') as tmp:
        tmp = Path(tmp)
        for name, region, sites in [('countdown', 'three', '0'),
                                    ('increasing', 'zero', '0'),
                                    ('straight', 'zero', '0,4')]:
            source = ROOT / 'examples/cfg' / (name + '.program')
            local = list(map(int, (ROOT / 'examples/cfg' / (region + '.model')).read_text().split()))
            for theta, rho in [((0, 1), (1, 1)), ((1, 2), (2, 1)), ((1, 2), (1, 1)), ((2, 1), (1, 2))]:
                model = tmp / 'lr.model'
                model.write_text(' '.join(map(str, [57435081, 1, local[2], *theta, *rho, *local[5:]])))
                cert = tmp / 'lr.cert'
                produced = run([out / 'wcetac-cfg-producer', '--lr', source, model, sites, cert, out / 'cfg_glpk.py'])
                checked = run([checker, 'cfg', source, model, cert], env=env)
                assert 'CHECK_RESULT=Accepted' in checked
                tokens = cert.read_text().split()
                assert tokens[:4] == ['57434343', '3', '4', '-2']
                tokens[-2] = str(int(tokens[-2]) - int(tokens[-1]))
                bad = tmp / 'bad.cert'
                bad.write_text(' '.join(tokens))
                assert 'InvalidEvidence' in run([checker, 'cfg', source, model, bad], 1, env)
                # Cross-model binding cannot be overridden by the certificate.
                changed = tmp / 'changed.model'
                model_tokens = model.read_text().split()
                model_tokens[3] = str(int(model_tokens[3]) + 1)
                changed.write_text(' '.join(model_tokens))
                assert 'InvalidEvidence' in run([checker, 'cfg', source, changed, cert], 1, env)
                results.append(dict(program=name, theta=theta, rho=rho,
                                    producer=produced.strip(), checker=checked.strip()))
        loop = tmp / 'loop.program'
        loop.write_text('57435060 1 4 1 0 3 6 8 0\n')
        absent = tmp / 'absent.cert'
        run([out / 'wcetac-cfg-producer', '--lr', loop, model, '0', absent, out / 'cfg_glpk.py'], 2)
        assert not absent.exists()
    report = dict(passed=True, separate_consumer_without_solver=True, cases=results)
    (out / 'lr-producer-report.json').write_text(json.dumps(report, indent=2) + '\n')
    print(json.dumps(report, indent=2))


if __name__ == '__main__':
    main()
