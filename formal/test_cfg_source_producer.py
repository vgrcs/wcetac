#!/usr/bin/env python3
"""Assembly loading in producer and independent kernel; local and LR timing."""
import argparse
import json
import os
from pathlib import Path
import tempfile
from test_cfg_producer import run, ROOT


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('build', type=Path)
    args = parser.parse_args()
    out = args.build.resolve()
    examples = ROOT / 'examples/cfg'
    env = dict(os.environ, PATH='/nonexistent')
    results = []
    with tempfile.TemporaryDirectory(prefix='wcetac-cfg-source-') as directory:
        tmp = Path(directory)
        for name, region, sites in [('countdown', 'three', '0'), ('increasing', 'zero', '0'), ('forward', 'zero', '0'), ('straight', 'zero', '0,4')]:
            source = examples / (name + '.s')
            for lr in [False, True]:
                model = examples / (region + ('.lr.model' if lr else '.model'))
                cert = tmp / 'source.cert'
                flags = ['--lr'] if lr else []
                produced = run([out / 'wcetac-cfg-producer', '--assembly', *flags,
                                source, model, sites, cert, out / 'cfg_glpk.py'])
                checker = [out / 'wcetac-cfg-source-verify', *flags]
                checked = run([*checker, source, model, cert], env=env)
                assert 'CHECK_RESULT=Accepted' in checked
                # Binding is to the verified loaded image, so whitespace is immaterial.
                equivalent = tmp / 'equivalent.s'
                equivalent.write_text('\n' + source.read_text() + '\n')
                assert 'Accepted' in run([*checker, equivalent, model, cert], env=env)
                changed = tmp / 'changed.s'
                changed.write_text(source.read_text().replace('#1', '#2', 1))
                assert 'InvalidEvidence' in run([*checker, changed, model, cert], 1, env)
                malformed = tmp / 'malformed.s'
                malformed.write_text(source.read_text() + '\nadd r0, r0,\n')
                assert 'InvalidEvidence' in run([*checker, malformed, model, cert], 1, env)
                duplicate = tmp / 'duplicate.s'
                duplicate.write_text('same:\nsame:\n' + source.read_text())
                assert 'InvalidEvidence' in run([*checker, duplicate, model, cert], 1, env)
                unsupported = tmp / 'unsupported.s'
                unsupported.write_text('mul r0, r0, #2\n')
                assert 'Unknown' in run([*checker, unsupported, model, cert], 2, env)
                tokens = cert.read_text().split()
                tokens[-2] = str(int(tokens[-2]) - int(tokens[-1]))
                bad = tmp / 'bad.cert'
                bad.write_text(' '.join(tokens))
                assert 'InvalidEvidence' in run([*checker, source, model, bad], 1, env)
                results.append(dict(program=name, lr=lr, producer=produced.strip(), checker=checked.strip()))
        # Image base remains zero; model entry may select a later instruction.
        later_model = tmp / 'later.model'
        tokens = (examples / 'zero.model').read_text().split()
        tokens[5] = '4'
        later_model.write_text(' '.join(tokens))
        cert = tmp / 'later.cert'
        run([out / 'wcetac-cfg-producer', '--assembly', examples / 'straight.s', later_model,
             '4', cert, out / 'cfg_glpk.py'])
        assert 'Accepted' in run([out / 'wcetac-cfg-source-verify', examples / 'straight.s', later_model, cert], env=env)
    report = dict(passed=True, independent_source_loading=True, cases=results)
    (out / 'source-producer-report.json').write_text(json.dumps(report, indent=2) + '\n')
    print(json.dumps(report, indent=2))


if __name__ == '__main__':
    main()
