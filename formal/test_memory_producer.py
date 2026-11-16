#!/usr/bin/env python3
"""Fresh general memory production: no fixture annotations or count witnesses."""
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
    lr_checker = args.lr_checker.resolve()
    examples = ROOT / 'examples/memory'
    env = dict(os.environ, PATH='/nonexistent')
    results = []
    with tempfile.TemporaryDirectory(prefix='wcetac-memory-production-') as directory:
        tmp = Path(directory)
        for name, sites in [('store-load', '0,4'), ('countdown-store-load', '0')]:
            source = examples / (name + '.program')
            for lr in [False, True]:
                model = examples / ('cold.lr.model' if lr else 'cold.model')
                cert = tmp / 'memory.cert'
                command = [out / 'wcetac-memory-producer'] + (['--lr'] if lr else [])
                produced = run(command + [source, model, sites, cert, out / 'cfg_glpk.py'])
                check = [lr_checker, 'memory'] if lr else [out / 'wcetac-memory-verify']
                checked = run(check + [source, model, cert], env=env)
                assert 'CHECK_RESULT=Accepted' in checked
                assert ('count=3' if name.startswith('countdown') else 'count=2') in produced
                tokens = cert.read_text().split()
                assert tokens[:4] == ['57434343', '3', '5' if lr else '3', '-2']
                tokens[-2] = str(int(tokens[-2]) - int(tokens[-1]))
                bad = tmp / 'understated.cert'
                bad.write_text(' '.join(tokens))
                assert 'InvalidEvidence' in run(check + [source, model, bad], 1, env)
                bad.write_text(cert.read_text() + ' 0')
                assert 'InvalidEvidence' in run(check + [source, model, bad], 1, env)
                # The other profile cannot consume this packet, even when rebound.
                other_model = examples / ('cold.model' if lr else 'cold.lr.model')
                other_check = [out / 'wcetac-memory-verify'] if lr else [lr_checker, 'memory']
                rejected = run(other_check + [source, other_model, cert], 2, env)
                assert 'Unknown' in rejected
                results.append(dict(program=name, lr=lr, producer=produced.strip(), checker=checked.strip()))
        # An admitted store followed by an unconditional backedge cannot acquire
        # a finite paid-visit potential. No count cap controls value convergence.
        loop = tmp / 'unbounded.program'
        loop.write_text('57435070 1 8 2 0 4 2 0 0 1 4 4 0 6 8 0\n')
        absent = tmp / 'absent.cert'
        run([out / 'wcetac-memory-producer', loop, examples / 'cold.model', '0', absent, out / 'cfg_glpk.py'], 2)
        assert not absent.exists()
        # Address admission is checked before any LP evidence can be published.
        bad_source = tmp / 'unaligned.program'
        bad_source.write_text('57435070 1 4 1 0 4 1 0 2 2\n')
        run([out / 'wcetac-memory-producer', bad_source, examples / 'cold.model', '0', absent, out / 'cfg_glpk.py'], 2)
        assert not absent.exists()
    report = dict(passed=True, independent_consumer_without_solver=True, cases=results)
    (out / 'memory-producer-report.json').write_text(json.dumps(report, indent=2) + '\n')
    print(json.dumps(report, indent=2))


if __name__ == '__main__':
    main()
