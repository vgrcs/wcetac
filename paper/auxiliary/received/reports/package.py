#!/usr/bin/env python3
"""Package current report sources, PDFs and evidence after validation."""
from pathlib import Path
import subprocess
import sys
from zipfile import ZipFile, ZIP_DEFLATED
ROOT=Path(__file__).resolve().parent

def main():
    for script in ('audit.py','build.py'):
        subprocess.run([sys.executable,str(ROOT/script)],check=True)
    files=[p for directory in ('reports','manuscript','shared','examples')
           for p in (ROOT/directory).rglob('*') if p.is_file()]
    files+=list(ROOT.glob('*.py'))+list(ROOT.glob('*.txt'))
    files+=list((ROOT/'build').glob('*.pdf'))+list((ROOT/'build').glob('*.json'))
    output=ROOT/'build/wcetac-multicore-reports-2026-11-19.zip'
    with ZipFile(output,'w',ZIP_DEFLATED) as archive:
        for path in sorted(files): archive.write(path,path.relative_to(ROOT))
    with ZipFile(output) as archive:
        assert archive.testzip() is None
        for path in files:
            assert archive.read(str(path.relative_to(ROOT)))==path.read_bytes()
    print(f'Verified {len(files)} files in {output}')
if __name__=='__main__': main()
