#!/usr/bin/env python3
"""Build a repository-complete ChatGPT review bundle without .git or caches."""
from pathlib import Path
import hashlib
import json
import subprocess
import sys
import tempfile
from zipfile import ZipFile, ZIP_DEFLATED
ROOT=Path(__file__).resolve().parent
REPO=ROOT.parents[1]

def sha(data): return hashlib.sha256(data).hexdigest()

def main():
    subprocess.run([sys.executable,str(ROOT/'package.py')],check=True)
    entries={}
    def add(path,relative=None):
        path=Path(path)
        if path.is_symlink(): raise RuntimeError(f'Unexpected symlink: {path}')
        if path.is_file(): entries[str(relative or path.relative_to(REPO))]=path.read_bytes()
    tracked=subprocess.check_output(['git','ls-files','-z'],cwd=REPO).decode().split('\0')
    for relative in filter(None,tracked): add(REPO/relative,relative)
    # Include complete formal sources even if a newly added source is untracked.
    for path in (REPO/'formal').rglob('*'):
        if '__pycache__' not in path.parts and path.suffix not in ('.pyc','.vo','.vos','.vok','.glob'):
            add(path)
    for directory in ('lr-resource-review', 'rr-consumer-integration'):
        for path in (REPO/'audit/2026-11-19'/directory).rglob('*'): add(path)
    for path in (REPO/'audit/2026-11-20/local-source').rglob('*'):
        if '__pycache__' not in path.parts: add(path)
    for directory in ('multicore-paper-tex-project','thesis-tex-project'):
        for path in (REPO/'paper'/directory).rglob('*'):
            if '__pycache__' not in path.parts and path.suffix not in ('.aux','.log','.fls','.fdb_latexmk','.synctex','.pyc'):
                add(path)
    for path in (REPO/'paper').glob('*.pdf'): add(path)
    for directory in ('reports','manuscript','shared','examples'):
        for path in (ROOT/directory).rglob('*'): add(path)
    for pattern in ('*.py','*.txt'):
        for path in ROOT.glob(pattern): add(path)
    for pattern in ('*.pdf','*.json'):
        for path in (ROOT/'build').glob(pattern): add(path)
    # Exact binaries and extracted OCaml of the retained reproducibility runs.
    suite=json.loads((ROOT/'examples/suite/results.json').read_text())
    mappings={}
    runtime_dirs=set()
    for original,digest in suite['executables'].items():
        path=Path(original)
        data=path.read_bytes()
        if sha(data)!=digest: raise RuntimeError(f'Executable identity changed: {path}')
        relative='review-runtime/'+path.name
        entries[relative]=data;mappings[original]=relative;runtime_dirs.add(path.parent)
    for directory in runtime_dirs:
        for pattern in ('*.ml','*.mli','*.json'):
            for path in directory.glob(pattern): add(path,'review-runtime/'+path.name)
    rr_examples=json.loads((REPO/'audit/2026-11-19/rr-consumer-integration/examples/results.json').read_text())
    for name,digest in rr_examples['executables'].items():
        if sha(entries['review-runtime/'+name])!=digest:
            raise RuntimeError('RR runtime identity mismatch: '+name)
    for case in rr_examples['cases']:
        for name,digest in case['files'].items():
            key='audit/2026-11-19/rr-consumer-integration/examples/'+name
            if sha(entries[key])!=digest:
                raise RuntimeError('RR evidence identity mismatch: '+name)
    local=json.loads((REPO/'audit/2026-11-20/local-source/validation.json').read_text())
    for relative,digest in local['source_sha256'].items():
        if sha(entries[relative])!=digest: raise RuntimeError('Local source identity mismatch: '+relative)
    for name,digest in local['runtime_hashes'].items():
        original=Path(local['runtime_directory'])/name
        data=original.read_bytes()
        if sha(data)!=digest: raise RuntimeError('Local runtime identity mismatch: '+name)
        relative='review-runtime/local-source/'+name
        entries[relative]=data; mappings[str(original)]=relative
    replay=json.loads((REPO/'audit/2026-11-20/local-source/runtime.json').read_text())
    for relative,digest in replay['inputs'].items():
        if sha(entries[relative])!=digest: raise RuntimeError('Local input identity mismatch: '+relative)
    entries['review-runtime/path-map.json']=(json.dumps(mappings,indent=2)+'\n').encode()
    for path in (ROOT/'build').glob('*.pdf'):
        entries['review-text/'+path.stem+'.txt']=subprocess.check_output(['pdftotext','-layout',str(path),'-'])
    proof=json.loads((REPO/'audit/2026-11-17/consumer-complexity/validation.json').read_text())
    for relative,digest in proof['source_sha256'].items():
        if sha(entries['formal/'+relative])!=digest: raise RuntimeError('Proof identity mismatch: '+relative)
    supplement=json.loads((REPO/'audit/2026-11-19/lr-resource-review/validation.json').read_text())
    rr=json.loads((REPO/'audit/2026-11-19/rr-consumer-integration/validation.json').read_text())
    supplement['source_sha256'].update(rr['source_sha256'])
    for relative,digest in supplement['source_sha256'].items():
        if sha(entries['formal/'+relative])!=digest: raise RuntimeError('Supplement identity mismatch: '+relative)
    entries['README-REVIEW.txt']=(ROOT/'REVIEW-GUIDE.txt').read_bytes()
    entries['REVIEW-PROMPT.txt']=(ROOT/'REVIEW-PROMPT.txt').read_bytes()
    head=subprocess.check_output(['git','rev-parse','HEAD'],cwd=REPO,text=True).strip()
    manifest=dict(scope='source and evidence bundle for manuscript review; not an offline proof toolchain',
        repository_head=head,includes_uncommitted_work=True,proof_baseline='65c4a17',proof_sources_verified=len(proof['source_sha256']),
        supplemental_proof_sources_verified=len(supplement['source_sha256']),
        local_source_validation='audit/2026-11-20/local-source/validation.json',
        local_source_artifacts_verified=len(local['source_sha256']),
        executable_path_map=mappings,
        files={name:dict(bytes=len(data),sha256=sha(data)) for name,data in sorted(entries.items())})
    entries['ARTIFACT-MANIFEST.json']=(json.dumps(manifest,indent=2)+'\n').encode()
    output=ROOT/'build/wcetac-chatgpt-complete-review-2026-11-20.zip'
    with ZipFile(output,'w',ZIP_DEFLATED,compresslevel=9) as archive:
        for name,data in sorted(entries.items()): archive.writestr('wcetac-review/'+name,data)
    with ZipFile(output) as archive:
        assert archive.testzip() is None
        for name,data in entries.items(): assert archive.read('wcetac-review/'+name)==data
        with tempfile.TemporaryDirectory(prefix='wcet-review-unpack-') as temp:
            archive.extractall(temp)
            unpacked=Path(temp)/'wcetac-review'
            subprocess.run([sys.executable,str(unpacked/'paper/rewrite/audit.py')],cwd=unpacked,check=True)
    print(f'Complete review bundle: {output}\n{len(entries)} files; {output.stat().st_size/1048576:.2f} MiB; '+sha(output.read_bytes()))

if __name__=='__main__': main()
