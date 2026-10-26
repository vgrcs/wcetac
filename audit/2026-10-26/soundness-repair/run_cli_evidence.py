"""Run only after the v4 binary/model are finalized: python ... --run.

Writes a NEW archive. Never modifies the previous memory-repair archive.
"""
import argparse
import concurrent.futures
import datetime
import hashlib
import json
from pathlib import Path
import re
import shutil
import subprocess
import tempfile
import time


def digest(path):
    return hashlib.sha256(path.read_bytes()).hexdigest()


def command_digest(command):
    return hashlib.sha256(json.dumps(command, ensure_ascii=False, separators=(',', ':')).encode()).hexdigest()


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--run', action='store_true', help='explicitly run the finalized v4 binary')
    parser.add_argument('--binary', default='/tmp/wcetac-build/build/x86_64-linux/ghc-9.8.4/wcetac-1.0.0/x/wcetac/build/wcetac/wcetac')
    args = parser.parse_args()
    if not args.run:
        parser.error('prepared runner only: add --run after the final v4 build is ready')

    repo = Path('/home/victorr/Workspace/WcetAI/wcetac')
    archive = repo / 'audit/2026-10-26/soundness-repair'
    model = re.search(r'^certificateModelId = "([^"]+)"', (repo/'src/Analyzer/Serializer.hs').read_text(), re.M).group(1)
    if not model.startswith('wcetac-reference-v4:'):
        raise SystemExit(f'Refusing to run a non-v4 source model: {model}')
    original_binary = Path(args.binary)
    if model.encode() not in original_binary.read_bytes():
        raise SystemExit('Compiled binary does not embed the current v4 model ID; rebuild first')

    old_rows = json.loads((repo/'audit/2026-10-25/memory-repair/cli-results.json').read_text())
    old = next(row for row in old_rows if row.get('fixture') == 'direct5' and row.get('arbiter') == 'lr'
               and row.get('mode') == 'original' and row.get('status') == 'generated_and_replayed')
    old_source = Path(old['certificate_path'])
    if not old['model_id'].startswith('wcetac-reference-v3:') or digest(old_source) != old['certificate_sha256']:
        raise SystemExit('The actual historical v3 certificate is missing or differs from its archived hash')

    archive.mkdir(parents=True, exist_ok=True)
    work = Path(tempfile.mkdtemp(prefix='wcetac-soundness-cli-evidence-', dir='/tmp'))
    inputs = work / 'inputs'
    inputs.mkdir()
    binary = work / 'wcetac'
    shutil.copy2(original_binary, binary)
    binary_hash = digest(binary)
    base = subprocess.check_output(['git', 'rev-parse', 'HEAD'], cwd=repo, text=True).strip()
    production_paths = sorted(list((repo/'src').rglob('*.hs')) + list((repo/'app').rglob('*.hs')))
    production_hashes = {str(path.relative_to(repo)): digest(path) for path in production_paths}
    fixtures = ['direct5', 'indirect5', 'branching5', 'nested3x2', 'memory5', 'mainwhile', 'constantloop']
    sources = {}
    for name in fixtures:
        source = repo / ('data/mainwhile.s' if name == 'mainwhile' else f'benchmarks/proof-audit/loop-bound/{name}.s')
        target = inputs / source.name
        shutil.copy2(source, target)
        sources[name] = {'repository_path': str(source.relative_to(repo)), 'snapshot_path': str(target), 'sha256': digest(target)}

    def execute(command, cwd, log):
        start = time.monotonic()
        try:
            result = subprocess.run(command, cwd=cwd, stdout=subprocess.PIPE, stderr=subprocess.STDOUT, text=True, timeout=30)
            code, output, timed_out = result.returncode, result.stdout, False
        except subprocess.TimeoutExpired as error:
            output = error.stdout or b''
            if isinstance(output, bytes):
                output = output.decode('utf-8', errors='replace')
            code, timed_out = 124, True
        (archive/log).write_text(output)
        return {'returncode': code, 'seconds': round(time.monotonic()-start, 4), 'timed_out': timed_out,
                'output': output, 'log_sha256': digest(archive/log)}

    def run_case(spec):
        fixture, arbiter, mode, budget, expected = spec
        name = f'{fixture}-{arbiter}-{mode}'
        cwd = work / name
        cwd.mkdir()
        cert = cwd / 'certificate.bin'
        common = [str(binary), fixture, '--datadir', str(inputs), '--flow-budget', str(budget)]
        if mode == 'original': common.append('--noreduce')
        if arbiter == 'tdm': common.append('--tdm')
        command = common + ['--certificate', str(cert), '+RTS', '-M1024m', '-RTS']
        log = name+'-supplier.log'
        supplied = execute(command, cwd, log)
        row = {'fixture': fixture, 'arbiter': arbiter, 'mode': mode, 'budget': budget,
               'base_commit': base, 'model_id': model, 'binary_sha256': binary_hash,
               'input_sha256': sources[fixture]['sha256'], 'command': command,
               'command_sha256': command_digest(command), 'working_directory': str(cwd),
               'supplier_returncode': supplied['returncode'], 'supplier_seconds': supplied['seconds'],
               'supplier_log': log, 'supplier_log_sha256': supplied['log_sha256'],
               'timed_out': supplied['timed_out'], 'certificate_exists': cert.exists(), 'expected': expected}
        if supplied['returncode'] == 0 and cert.exists():
            row['certificate_path'] = str(cert)
            row['certificate_sha256'] = digest(cert)
            match = re.search(r'^WCET= ([^\n]+)', supplied['output'], re.M)
            if match: row['wcet'] = float(match.group(1))
            consumer_command = common + ['--verify', str(cert), '+RTS', '-M1024m', '-RTS']
            consumer_log = name+'-consumer.log'
            checked = execute(consumer_command, cwd, consumer_log)
            accepted = checked['returncode'] == 0 and 'CERTIFICATE VALIDATION: OK (reference replay)' in checked['output']
            row.update(consumer_command=consumer_command, consumer_command_sha256=command_digest(consumer_command),
                       consumer_returncode=checked['returncode'], consumer_seconds=checked['seconds'],
                       consumer_log=consumer_log, consumer_log_sha256=checked['log_sha256'],
                       consumer_timed_out=checked['timed_out'],
                       status='generated_and_replayed' if accepted else 'replay_failed')
        elif supplied['returncode'] != 0 and not cert.exists() and 'LOOP BOUND UNKNOWN' in supplied['output'] and 'WCET=' not in supplied['output']:
            row['status'] = 'unknown_no_certificate'
        else:
            row['status'] = 'unexpected_failure'
        row['passed'] = row['status'] == expected
        return row

    specs = [(f,a,m,2000,'generated_and_replayed') for f in fixtures[:-1] for a in ['lr','tdm'] for m in ['original','reduced']]
    specs += [('constantloop','lr',m,30,'unknown_no_certificate') for m in ['original','reduced']]
    with concurrent.futures.ThreadPoolExecutor(max_workers=2) as pool:
        rows = list(pool.map(run_case, specs))

    cwd = work / 'old-model-v3'
    cwd.mkdir()
    old_cert = cwd / 'certificate-v3.bin'
    shutil.copy2(old_source, old_cert)
    command = [str(binary), 'direct5', '--datadir', str(inputs), '--noreduce', '--flow-budget', '2000',
               '--verify', str(old_cert), '+RTS', '-M1024m', '-RTS']
    log = 'old-model-v3-consumer.log'
    result = execute(command, cwd, log)
    rejected = result['returncode'] != 0 and 'certificate timing model does not match this analyzer' in result['output'] and 'WCET=' not in result['output']
    rows.append({'fixture': 'direct5', 'test': 'old_model_v3_rejection', 'arbiter': 'lr', 'mode': 'original',
                 'base_commit': base, 'model_id': model, 'binary_sha256': binary_hash,
                 'input_sha256': sources['direct5']['sha256'], 'consumer_command': command,
                 'consumer_command_sha256': command_digest(command), 'working_directory': str(cwd),
                 'consumer_returncode': result['returncode'], 'consumer_seconds': result['seconds'],
                 'consumer_log': log, 'consumer_log_sha256': result['log_sha256'],
                 'consumer_timed_out': result['timed_out'], 'certificate_original_path': str(old_source),
                 'certificate_path': str(old_cert), 'certificate_sha256': digest(old_cert),
                 'certificate_original_model_id': old['model_id'],
                 'status': 'old_model_rejected' if rejected else 'unexpected_old_model_result', 'passed': rejected})

    (archive/'cli-results.json').write_text(json.dumps(rows, indent=2)+'\n')
    source_changes = [path for path, before in production_hashes.items() if digest(repo/path) != before]
    provenance = {'created_utc': datetime.datetime.now(datetime.timezone.utc).isoformat(),
                  'base_commit': base, 'working_tree_contains_soundness_repair': True, 'model_id': model,
                  'binary': {'build_path': str(original_binary), 'snapshot_path': str(binary), 'sha256': binary_hash, 'bytes': binary.stat().st_size},
                  'inputs': sources, 'production_source_sha256': production_hashes,
                  'production_sources_changed_during_run': source_changes,
                  'timeout_seconds_per_process': 30, 'rts_heap_limit': '1024m', 'max_concurrent_processes': 2,
                  'work_directory': str(work), 'results': 'cli-results.json',
                  'command_hash_encoding': 'SHA256 of compact UTF-8 JSON argv array',
                  'runner_sha256': digest(Path(__file__)),
                  'note': 'CLI regression evidence for these inputs and the implemented model; no whole-analyzer or hardware WCET proof.'}
    (archive/'cli-provenance.json').write_text(json.dumps(provenance, indent=2)+'\n')
    print(json.dumps({'archive': str(archive), 'work': str(work), 'binary_sha256': binary_hash,
                     'passed': sum(r['passed'] for r in rows), 'total': len(rows), 'source_changes': source_changes,
                     'failed': [r for r in rows if not r['passed']],
                     'wcets': [{k:r[k] for k in ['fixture','arbiter','mode','wcet']} for r in rows if 'wcet' in r]}, indent=2))
    raise SystemExit(0 if all(r['passed'] for r in rows) and not source_changes else 1)

if __name__ == '__main__':
    main()
