#!/usr/bin/env python3
"""Source ordering inference and independent exact checking; prefix counts and separately checked termination."""
from runtime_paths import runtime_source
import argparse
import hashlib
import json
import os
from pathlib import Path
import shutil
import subprocess
ROOT=Path(__file__).resolve().parent

def main():
    parser=argparse.ArgumentParser(description=__doc__)
    parser.add_argument("build_dir",type=Path)
    parser.add_argument("--report",type=Path)
    args=parser.parse_args()
    build=args.build_dir.resolve()
    work=build/"assembly-order-source-runtime"
    if work==ROOT or ROOT in work.parents:
        parser.error("build artifacts must remain outside formal sources")
    work.mkdir(parents=True,exist_ok=True)
    for f in [ROOT/"extraction/ExtractAssemblyOrderSource.v",runtime_source('assembly_order_source_driver.ml'),runtime_source('assembly_order_evidence.ml'),runtime_source('assembly_order_verify.ml'),runtime_source('assembly_order_search.ml'),runtime_source('assembly_order_search_tests.ml'),runtime_source('assembly_order_source_checker_tests.ml')]:
        shutil.copy2(f,work/f.name)
    subprocess.run([os.environ.get("WCETAC_ROCQ","rocq"),"c","-Q",str(build),"WcetProof","-R",str(build/"menhirlib"),"MenhirLib","ExtractAssemblyOrderSource.v"],cwd=work,check=True)
    kernel=(work/"assembly_order_source_checker.ml").read_text()
    for name in ["order_value_iterate","order_value_expand","order_relax","order_try","order_infer","affine_candidates","value_widen","order_progress_infer","order_progress_relax"]:
        if name in kernel: raise AssertionError(f"producer leaked into checker: {name}")
    compiler=["ocamlfind","ocamlopt","-thread","-package","zarith,rocq-runtime.kernel","-linkpkg"]
    checker=work/"ordering-source-checker-tests"
    subprocess.run([*compiler,"assembly_order_source_checker.mli","assembly_order_source_checker.ml","assembly_order_source_checker_tests.ml","-o",str(checker)],cwd=work,check=True)
    subprocess.run([str(checker)],cwd=work,check=True,timeout=30)
    executable=work/"wcetac-assembly-order-counts"
    subprocess.run([*compiler,"assembly_order_source.mli","assembly_order_source.ml","assembly_order_search.ml","assembly_order_evidence.ml","assembly_order_source_driver.ml","-o",str(executable)],cwd=work,check=True)
    verifier=work/"wcetac-assembly-order-verify"
    subprocess.run([*compiler,"assembly_order_source_checker.cmx","assembly_order_evidence.cmx","assembly_order_verify.ml","-o",str(verifier)],cwd=work,check=True)
    solver_tests=work/"ordering-search-tests"
    subprocess.run([*compiler,"assembly_order_source.cmx","assembly_order_search.cmx","assembly_order_search_tests.ml","-o",str(solver_tests)],cwd=work,check=True)
    subprocess.run([str(solver_tests)],cwd=work,check=True,timeout=30)
    records=[]
    def check(name,source,lo=0,hi=0,sites="0",bound=None,unknown=False,extra=(),budget=256,progress=None,unconstrained=False):
        path=work/(name+".s");path.write_text(source)
        result=subprocess.run([str(executable),str(path),sites,*([] if unconstrained else ["--initial","0",str(lo),str(hi),"--zero-flag","0"]),*( ["--termination"] if progress is not None else []),"--candidate-budget",str(budget),*extra],text=True,capture_output=True,timeout=60)
        fields=dict(line.split("=",1) for line in result.stdout.splitlines() if "=" in line)
        expected="Unknown" if unknown else ("TerminatingCountBound" if progress is not None else "PrefixCountBound")
        if result.returncode != (2 if unknown else 0) or fields.get("RESULT")!=expected:
            raise AssertionError((name,result.returncode,result.stdout,result.stderr))
        if bound is not None and fields.get("BOUND")!=str(bound): raise AssertionError((name,fields))
        records.append({"name":name,"result":expected,"output":result.stdout})
        return fields
    check("signed-up","loop:;add r0,r0,#1;cmp r0,#5;blt loop",bound=5)
    check("signed-down","loop:;sub r0,r0,#1;cmp r0,#2;bgt loop",lo=7,hi=7,bound=5)
    check("negative","loop:;add r0,r0,#1;cmp r0,#0;blt loop",lo=-3,hi=-3,bound=3)
    check("signed-le","loop:;add r0,r0,#1;cmp r0,#4;ble loop",bound=5)
    check("signed-ge","loop:;sub r0,r0,#1;cmp r0,#3;bge loop",lo=7,hi=7,bound=5)
    for branch in ["blo","bls"]:
        k=5 if branch=="blo" else 4
        check(branch,f"loop:;add r0,r0,#1;cmp r0,#{k};{branch} loop",bound=5)
    for branch in ["bhi","bhs"]:
        k=0 if branch=="bhi" else 1
        check(branch,f"loop:;sub r0,r0,#1;cmp r0,#{k};{branch} loop",lo=5,hi=5,bound=5)
    check("scaled","loop:;sub r0,r0,#1;cmp r0,#0;bgt loop",lo=3,hi=3,sites="0,4",bound=6)
    check("legacy-equality","loop:;sub r0,r0,#1;cmp r0,#0;bne loop",lo=3,hi=3,bound=3)
    check("candidate-budget","loop:;add r0,r0,#1;cmp r0,#5;blt loop",unknown=True,budget=0)
    check("missing-label","blt absent",unknown=True)
    check("duplicate-label","loop:;loop:;blt loop",unknown=True)
    check("register-cmp","cmp r0,r1;blt end;end:",unknown=True)
    check("literal-overflow","cmp r0,#4294967296;blt end;end:",unknown=True)
    check("unsupported-memory","ldr r0,[r1]",unknown=True)
    check("trailing-garbage","cmp r0,#5;blt end;end:;]",unknown=True)
    check("invalid-site","cmp r0,#5;blt end;end:",sites="2",unknown=True)
    check("invalid-initial","cmp r0,#5;blt end;end:",lo=8,hi=1,unknown=True)
    check("zero-trip","loop:;cmp r0,#5;bge done;add r0,r0,#1;cmp r0,#5;blt loop;done:",lo=5,hi=5,sites="8",bound=0)
    check("pretest-range","loop:;cmp r0,#5;bge done;add r0,r0,#1;cmp r0,#5;blt loop;done:",lo=0,hi=5,sites="8",bound=5)
    check("unknown-entry-flags","loop:;blt loop",sites="0",unknown=True,budget=20)
    check("wrap-not-integer-step","loop:;add r0,r0,#1;cmp r0,#5;blt loop",lo=2147483647,hi=2147483647,unknown=True,budget=20)
    check("saved-comparison-after-write","cmp r0,#5;add r0,r0,#10;blt done;sub r0,r0,#1;done:",lo=3,hi=7,sites="0,4,8,12")
    check("alias-register","loop:;add sl,r10,#1;cmp sl,#5;blt loop",extra=("--initial","10","0","0"),bound=5)
    small=check("bounded-range-small","loop:;sub r0,r0,#1;cmp r0,#0;bgt loop",lo=1,hi=3,bound=3)
    large=check("bounded-range-large","loop:;sub r0,r0,#1;cmp r0,#0;bgt loop",lo=1,hi=1000000,bound=1000000)
    if small["VALUE_ROWS"] != large["VALUE_ROWS"]:
        raise AssertionError("value evidence unexpectedly grew with the traversal bound")
    for branch,k in [("blt",5),("ble",4),("blo",5),("bls",4)]:
        check("total-"+branch,f"loop:;add r0,r0,#1;cmp r0,#{k};{branch} loop",bound=5,progress=True)
    for branch,k in [("bgt",0),("bge",1),("bhi",0),("bhs",1)]:
        check("total-"+branch,f"loop:;sub r0,r0,#1;cmp r0,#{k};{branch} loop",lo=5,hi=5,bound=5,progress=True)
    check("total-negative","loop:;add r0,r0,#1;cmp r0,#0;blt loop",lo=-3,hi=-3,bound=3,progress=True)
    check("total-million","loop:;sub r0,r0,#1;cmp r0,#0;bgt loop",lo=1,hi=1000000,bound=1000000,progress=True)
    check("total-zero-trip","loop:;cmp r0,#5;bge done;add r0,r0,#1;cmp r0,#5;blt loop;done:",lo=5,hi=5,sites="8",bound=0,progress=True)
    check("total-scaled","loop:;sub r0,r0,#1;cmp r0,#0;bgt loop",lo=3,hi=3,sites="0,4",bound=6,progress=True)
    uncounted="loop:;cmp r0,#0;bge loop;add r1,r1,#0"
    check("uncounted-prefix",uncounted,sites="8",bound=0)
    check("uncounted-total",uncounted,sites="8",unknown=True,progress=True)
    check("all-steps-counted","add r0,r0,#1;add r0,r0,#1",lo=0,hi=0,sites="0,4",bound=2,progress=True)
    check("long-straight-line",";".join(["add r0,r0,#1"]*64),sites=",".join(str(4*i) for i in range(64)),bound=64,progress=True)
    check("long-uncounted-path",";".join(["add r0,r0,#1"]*64),sites="0",bound=1,progress=True)
    default=check("default-all-values","add r0,r0,#0",progress=True,unconstrained=True)
    assert default["INITIAL_ALTERNATIVES"]=="2" and default["INITIAL_REGISTERS"]=="all-Word32-values"
    check("default-flag-cycle","loop:;beq loop;add r0,r0,#0",sites="4",unknown=True,progress=True,unconstrained=True)
    check("default-register-cycle","loop:;cmp r0,#0;beq loop;add r1,r1,#0",sites="8",unknown=True,progress=True,unconstrained=True)
    flags=check("default-flag-paths","beq done;add r0,r0,#0;done:;add r1,r1,#0",sites="4",progress=True,unconstrained=True)
    assert flags["INITIAL_ALTERNATIVES"]=="2"
    check("optional-initials","loop:;sub r1,r1,#1;cmp r1,#0;bgt loop",sites="0",bound=3,progress=True,unconstrained=True,extra=("--initial","1","3","3"))
    nested="outer:;add r1,r2,#5;inner:;sub r1,r1,#1;cmp r1,#0;bgt inner;sub r0,r0,#1;cmp r0,#0;bgt outer"
    reset=("--initial","1","0","0","--initial","2","0","0")
    check("nested-five",nested,lo=3,hi=3,sites="4",bound=15,progress=True,extra=reset)
    check("nested-range",nested,lo=1,hi=3,sites="4",bound=15,progress=True,extra=reset)
    check("nested-million",nested,lo=1,hi=1000000,sites="4",bound=5000000,progress=True,extra=reset)
    check("nested-two",nested.replace("#5","#2"),lo=3,hi=3,sites="4",bound=6,progress=True,extra=reset)
    check("nested-no-candidates",nested,lo=3,hi=3,sites="4",unknown=True,budget=0,extra=reset)
    location=("--initial","2","0","0","--location-potential")
    check("location-unknown-inner",nested,lo=3,hi=3,sites="4",bound=15,progress=True,extra=location)
    check("location-million",nested,lo=1,hi=1000000,sites="4",bound=5000000,progress=True,extra=location)
    check("location-prefix",nested,lo=3,hi=3,sites="4",bound=15,extra=location)
    check("location-wrap",nested,lo=3,hi=3,sites="4",bound=3,progress=True,
          extra=("--initial","2","2147483647","2147483647","--location-potential"))
    input_nested=nested.replace("add r1,r2,#5","add r1,r2,#0")
    check("input-nested",input_nested,lo=1,hi=3,sites="4",bound=15,progress=True,
          extra=("--initial","2","1","5","--location-potential"))
    check("input-nested-seventeen",input_nested,lo=1,hi=3,sites="4",bound=51,progress=True,
          extra=("--initial","2","1","17","--location-potential"))
    check("input-nested-large",input_nested,lo=1,hi=1000000,sites="4",bound=1000000000000,progress=True,
          extra=("--initial","2","1","1000000","--location-potential"))
    check("input-nested-one",input_nested,lo=1,hi=3,sites="4",bound=3,progress=True,
          extra=("--initial","2","1","1","--location-potential"))
    subprocess.run(["python3",str(ROOT/"test_assembly_order_evidence.py"),str(work)],check=True)
    if args.report:
        args.report.write_text(json.dumps({"passed":True,"checks":len(records),"solver_checks":6,"independent_checker_checks":23,"kernel_sha256":hashlib.sha256(kernel.encode()).hexdigest(),"executable":str(executable),"records":records,"scope":"source prefix traversal counts and independent total-correctness checking"},indent=2)+"\n")
    print(f"ordering source inference: {len(records)} producer checks and 23 independent checker checks passed")
if __name__=="__main__": main()
