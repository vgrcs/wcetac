#!/usr/bin/env python3
"""Exercise the standalone kernel using freshly generated untrusted test evidence."""
import argparse
import os
from pathlib import Path
import subprocess
import tempfile
ROOT = Path(__file__).resolve().parent
parser = argparse.ArgumentParser(description=__doc__)
parser.add_argument('proofs', type=Path)
parser.add_argument('executable', type=Path)
args = parser.parse_args()
with tempfile.TemporaryDirectory(prefix='wcetac-memory-packet-') as directory:
    fixture = Path(directory)
    subprocess.run(['python3', str(ROOT / 'test_memory_values.py'), str(args.proofs.resolve())],
                   env={**os.environ, 'WCETAC_MEMORY_FIXTURE_DIR': directory}, check=True)
    executable = str(args.executable.resolve())
    def check(certificate, code, expected):
        result = subprocess.run([executable, str(fixture / 'program.tokens'),
                                 str(fixture / 'model.tokens'), str(certificate)],
                                env={'PATH': ''}, capture_output=True, text=True)
        assert result.returncode == code, result
        assert expected in result.stdout + result.stderr, result
    check(fixture / 'certificate.tokens', 0, 'Accepted 15/1 profile=cfg-memory-local-v3')
    check(fixture / 'wrong-model.tokens', 1, 'InvalidEvidence')
    check(fixture / 'unbound.tokens', 2, 'Unknown')
    malformed = fixture / 'malformed.tokens'
    malformed.write_text((fixture / 'certificate.tokens').read_text() + ' 0')
    check(malformed, 1, 'InvalidEvidence')
    large = fixture / 'large.tokens'
    large.write_text(' ' * 1048577)
    check(large, 2, 'Unknown')
    print('Standalone memory kernel: fresh acceptance, identity, encoding, compatibility and document limits passed with empty PATH.')
