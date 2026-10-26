#!/usr/bin/env python3
"""Check v6 timing composition through separate supplier/consumer processes.

Pass --binary PATH. To repeat without replacing this archive, also pass
--output-dir /tmp/NEW_DIRECTORY. This is regression evidence, not a benchmark
or a proof that the simulator covers hardware execution time.
"""
import argparse
import datetime
import hashlib
import json
from pathlib import Path
import re
import shutil
import subprocess
import tempfile


def digest(path):
    return hashlib.sha256(path.read_bytes()).hexdigest()


def main():
    archive = Path(__file__).resolve().parent
    repo = archive.parents[2]
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--binary', type=Path, required=True)
    parser.add_argument('--output-dir', type=Path, default=archive)
    parser.add_argument('--old-certificate', type=Path,
                        default=archive / 'before/shared-return-tail-original.bin')
    args = parser.parse_args()
    output = args.output_dir.resolve()
    output.mkdir(parents=True, exist_ok=True)
    if (output / 'cli-results.json').exists():
        parser.error('results already exist; use a fresh --output-dir to preserve evidence')
    old = args.old_certificate.resolve()
    if digest(old) != '49a3cb6925b8a4a5756d6d3baf4e3c1096f2fed7995ad87cbd6a99f171f012b4':
        parser.error('the historical v5 packet does not match its recorded hash')
    model = re.search(r'^certificateModelId = "([^"]+)"',
                      (repo / 'src/Analyzer/Serializer.hs').read_text(), re.M).group(1)
    data = args.binary.resolve().read_bytes()
    if not model.startswith('wcetac-reference-v6:') or model.encode() not in data:
        parser.error('binary must embed the current v6 model ID; rebuild first')
    work = Path(tempfile.mkdtemp(prefix='wcetac-timing-v6-', dir='/tmp'))
    binary = work / 'wcetac'
    binary.write_bytes(data)
    binary.chmod(0o755)
    inputs = work / 'inputs'
    inputs.mkdir()
    fixtures = ['shared-return-tail', 'helper-first']
    sources = {}
    for fixture in fixtures:
        source = repo / 'tests/fixtures/timing' / (fixture + '.s')
        target = inputs / source.name
        shutil.copyfile(source, target)
        sources[fixture] = {'path': str(source.relative_to(repo)),
                            'snapshot': str(target), 'sha256': digest(target)}
    if sources['shared-return-tail']['sha256'] != '576b8839eb954eee0de8ed0a1d7057f1466da5e3148e1f534856fde08d5f4e93':
        parser.error('shared-return-tail differs from the source of the historical v5 packet')
    production = sorted(list((repo / 'src').rglob('*.hs')) + list((repo / 'app').rglob('*.hs')))
    hashes = {str(path.relative_to(repo)): digest(path) for path in production}

    def execute(command, directory, name):
        try:
            result = subprocess.run(command, cwd=directory, stdout=subprocess.PIPE,
                                    stderr=subprocess.STDOUT, timeout=30)
            code, text, timed_out = result.returncode, result.stdout, False
        except subprocess.TimeoutExpired as error:
            code, text, timed_out = 124, error.stdout or b'', True
        log = output / (name + '.log')
        log.write_bytes(text)
        return {'command': command, 'working_directory': str(directory),
                'returncode': code, 'timed_out': timed_out,
                'log': log.name, 'log_sha256': digest(log)}, text.decode(errors='replace')

    def command(fixture, arbiter='lr', mode='original', budget=2000):
        argv = [str(binary), fixture, '--datadir', str(inputs), '--flow-budget', str(budget)]
        if mode == 'original':
            argv.append('--noreduce')
        if arbiter == 'tdm':
            argv.append('--tdm')
        return argv

    rts = ['+RTS', '-M1024m', '-RTS']
    rows = []
    certificates = {}
    for fixture in fixtures:
        for arbiter in ['lr', 'tdm']:
            for mode in ['original', 'reduced']:
                name = '-'.join([fixture, arbiter, mode])
                directory = work / name
                directory.mkdir()
                certificate = directory / 'certificate.bin'
                common = command(fixture, arbiter, mode)
                supplied, text = execute(common + ['--certificate', str(certificate)] + rts,
                                          directory, name + '-supplier')
                match = re.search(r'^WCET= ([^\n]+)', text, re.M)
                generated = supplied['returncode'] == 0 and certificate.exists() and match is not None
                row = {'fixture': fixture, 'arbiter': arbiter, 'mode': mode,
                       'supplier': supplied, 'certificate_exists': certificate.exists()}
                if generated:
                    checked, text = execute(common + ['--verify', str(certificate)] + rts,
                                            directory, name + '-consumer')
                    row.update(consumer=checked, wcet=float(match.group(1)),
                               certificate=str(certificate), certificate_sha256=digest(certificate))
                    generated = checked['returncode'] == 0 and 'CERTIFICATE VALIDATION: OK (reference replay)' in text
                    certificates[(fixture, arbiter, mode)] = certificate
                row.update(status='generated_and_replayed' if generated else 'unexpected_failure',
                           passed=generated)
                rows.append(row)

    directory = work / 'old-v5'
    directory.mkdir()
    packet = directory / 'certificate-v5.bin'
    shutil.copyfile(old, packet)
    checked, text = execute(command('shared-return-tail') + ['--verify', str(packet)] + rts,
                            directory, 'old-v5-consumer')
    passed = (checked['returncode'] != 0 and
              'certificate timing model does not match this analyzer' in text and 'WCET=' not in text)
    rows.append({'test': 'old_v5_model', 'consumer': checked,
                 'historical_packet': str(old), 'packet_sha256': digest(packet),
                 'status': 'old_model_rejected' if passed else 'unexpected_failure', 'passed': passed})

    directory = work / 'budget-one'
    directory.mkdir()
    certificate = directory / 'unfinished.bin'
    limited = command('shared-return-tail', budget=1)
    supplied, text = execute(limited + ['--certificate', str(certificate)] + rts,
                             directory, 'budget-one-supplier')
    passed = (supplied['returncode'] != 0 and 'LOOP BOUND UNKNOWN' in text and
              'budget exhausted' in text and 'WCET=' not in text and not certificate.exists())
    rows.append({'test': 'budget_one_generation', 'supplier': supplied,
                 'certificate_exists': certificate.exists(),
                 'status': 'unknown_no_certificate' if passed else 'unexpected_failure', 'passed': passed})
    valid = certificates.get(('shared-return-tail', 'lr', 'original'))
    if valid:
        before = digest(valid)
        checked, text = execute(limited + ['--verify', str(valid)] + rts,
                                directory, 'budget-one-consumer')
        passed = (checked['returncode'] != 0 and 'LOOP BOUND UNKNOWN' in text and
                  'budget exhausted' in text and 'CERTIFICATE VALIDATION: FAILED' in text and
                  'WCET=' not in text and digest(valid) == before)
        rows.append({'test': 'budget_one_replay', 'consumer': checked,
                     'certificate_sha256': before, 'certificate_unchanged': digest(valid) == before,
                     'status': 'unknown_replay_failed' if passed else 'unexpected_failure', 'passed': passed})
    else:
        rows.append({'test': 'budget_one_replay', 'status': 'missing_valid_packet', 'passed': False})
    changed = [path for path, sha in hashes.items() if digest(repo / path) != sha]
    report = {'created_utc': datetime.datetime.now(datetime.timezone.utc).isoformat(),
              'scope': 'CLI regression of implemented timing composition; not performance or hardware WCET evidence',
              'model_id': model, 'binary': str(binary), 'binary_sha256': digest(binary),
              'build_path': str(args.binary.resolve()), 'sources': sources,
              'production_source_sha256': hashes, 'production_sources_changed_during_run': changed,
              'runner_sha256': digest(Path(__file__)), 'work_directory': str(work),
              'timeout_seconds_per_process': 30, 'rts_heap_limit': '1024m',
              'results': rows, 'passed': all(row['passed'] for row in rows) and not changed}
    (output / 'cli-results.json').write_text(json.dumps(report, indent=2) + '\n')
    print(json.dumps({'archive': str(output), 'binary': str(binary), 'binary_sha256': digest(binary),
                      'passed_cases': sum(row['passed'] for row in rows), 'total_cases': len(rows),
                      'production_sources_changed_during_run': changed,
                      'wcets': [{key: row[key] for key in ['fixture', 'arbiter', 'mode', 'wcet']}
                                for row in rows if 'wcet' in row]}, indent=2))
    raise SystemExit(0 if report['passed'] else 1)


if __name__ == '__main__':
    main()
