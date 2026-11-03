#!/usr/bin/env python3
"""Exercise the explicit assembly profile through the Haskell process adapter.

The consumer independently parses source/model/evidence. Tests cover fresh
generation, verification without a producer, semantic binding, profile routing
and fail-closed process output. All generated artifacts stay outside the repo.
"""
import argparse
import hashlib
import json
import os
from pathlib import Path
import subprocess


def model_tokens(entry="main", base=4096, delay=(3, 2)):
    return [57435052, 1, 2, 4, *delay, *([-10, 10] * 16),
            base, len(entry), *map(ord, entry)]


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--wcetac", type=Path, required=True)
    parser.add_argument("--kernel", type=Path, required=True)
    parser.add_argument("--producer", type=Path, required=True)
    parser.add_argument("--output", type=Path, default=Path("/tmp/wcetac-assembly-cli"))
    args = parser.parse_args()
    executable, kernel, producer = (p.resolve() for p in (args.wcetac, args.kernel, args.producer))
    for path in (executable, kernel, producer):
        if not path.is_file():
            parser.error(f"executable missing: {path}")
    workspace = args.output.resolve()
    repository = Path(__file__).resolve().parent.parent
    if workspace == repository or repository in workspace.parents:
        parser.error("test output must stay outside the repository")
    workspace.mkdir(parents=True, exist_ok=True)
    source = workspace / "dependent.s"
    source.write_text(".text\n.align 2\n.global main\n.type main,%function\nmain:\n"
                      "mov r0,#7\nadd r1,r0,#3\n")
    model = workspace / "local.model"
    model.write_text(" ".join(map(str, model_tokens())) + "\n")
    certificate = workspace / "dependent.cert"
    env = dict(os.environ, WCETAC_ASSEMBLY_KERNEL=str(kernel),
               WCETAC_ASSEMBLY_PRODUCER=str(producer))
    prefix = [str(executable), "--profile", "collecting-assembly", "--model-file", str(model)]
    results = []

    def run(name, command, success=False, phrase=None, environment=None):
        process = subprocess.run(command, cwd=workspace, env=environment or env,
                                 text=True, stdout=subprocess.PIPE, stderr=subprocess.STDOUT,
                                 timeout=180)
        accepted = "CERTIFICATE VALIDATION: OK" in process.stdout
        passed = (process.returncode == 0 and accepted) if success else (process.returncode != 0 and not accepted)
        if phrase is not None:
            passed = passed and phrase in process.stdout
        (workspace / f"{name}.log").write_text(process.stdout)
        results.append(dict(name=name, passed=passed, exit_code=process.returncode, command=command))
        if not passed:
            raise AssertionError((name, process.returncode, process.stdout))
        return process

    run("generate", prefix + ["--certificate", str(certificate), "--flow-budget", "2000", str(source)],
        success=True, phrase="verified collecting-assembly-local-v1")
    verify = prefix + ["--verify", str(certificate), str(source)]
    run("verify_without_producer", prefix + ["--flow-budget", "1", "--verify", str(certificate), str(source)],
        success=True, environment=dict(env, WCETAC_ASSEMBLY_PRODUCER=str(workspace / "absent-producer")))
    original_source = source.read_text()
    source.write_text(original_source + "@ only a source comment changed\n")
    run("comment_preserves_program_binding", verify, success=True)
    source.write_text(original_source.replace("#7", "#8"))
    run("changed_instruction", verify, phrase="INVALID EVIDENCE")
    source.write_text(original_source)
    original_model = model.read_text()
    model.write_text(" ".join(map(str, model_tokens(delay=(2, 1)))) + "\n")
    run("changed_model", verify, phrase="INVALID EVIDENCE")
    model.write_text(original_model)
    original_certificate = certificate.read_text()
    fields = original_certificate.split()
    fields[2] = "1"
    certificate.write_text(" ".join(fields) + "\n")
    run("typed_certificate_profile_incompatible", verify, phrase="UNKNOWN")
    certificate.write_text(original_certificate)
    source.write_text("main:\nb main\n")
    run("unsupported_control", verify, phrase="UNKNOWN")
    source.write_text("helper:\nmov r0,#7\nmain:\nadd r1,r0,#3\n")
    run("entry_after_image_base", verify, phrase="UNKNOWN")
    source.write_text("main:\nmov r0 r1\n")
    run("missing_comma", verify, phrase="INVALID EVIDENCE")
    source.write_text(original_source + "!")
    run("trailing_invalid_byte", verify, phrase="INVALID EVIDENCE")
    source.write_text(original_source)
    run("missing_consumer", verify, phrase="UNKNOWN",
        environment=dict(env, WCETAC_ASSEMBLY_KERNEL=str(workspace / "absent-kernel")))
    fake = workspace / "wrong-profile-kernel"
    fake.write_text("#!/bin/sh\nprintf '%s\\n' 'PROFILE=collecting-numeric-local-v1' 'CHECK_RESULT=Accepted' 'ACCEPTED_BOUND=1/1'\n")
    fake.chmod(0o755)
    run("wrong_runtime_marker", verify, phrase="UNKNOWN",
        environment=dict(env, WCETAC_ASSEMBLY_KERNEL=str(fake)))
    fake.write_text("#!/bin/sh\nprintf '%s\\n' 'PROFILE=collecting-assembly-local-v1' 'PROFILE=collecting-assembly-local-v1' 'CHECK_RESULT=Accepted' 'ACCEPTED_BOUND=1/1'\n")
    run("duplicate_runtime_marker", verify, phrase="UNKNOWN",
        environment=dict(env, WCETAC_ASSEMBLY_KERNEL=str(fake)))
    for flag in ("--tdm", "--one-pass", "--formal-components", "--lr-rate=1/2"):
        run("incompatible_" + flag.split("=")[0][2:], verify + [flag], phrase="PROFILE ERROR")
    run("missing_model", [str(executable), "--profile", "collecting-assembly", "--verify", str(certificate), str(source)],
        phrase="requires an independent --model-file")
    budget_certificate = workspace / "budget.cert"
    if budget_certificate.exists():
        budget_certificate.unlink()
    run("producer_budget", prefix + ["--flow-budget", "1", "--certificate", str(budget_certificate), str(source)],
        phrase="UNKNOWN")
    if budget_certificate.exists():
        raise AssertionError("exhausted producer published evidence")
    manifest = dict(scope="Verified assembly numeric/local profile CLI integration",
                    executable_sha256=hashlib.sha256(executable.read_bytes()).hexdigest(),
                    kernel_sha256=hashlib.sha256(kernel.read_bytes()).hexdigest(),
                    producer_sha256=hashlib.sha256(producer.read_bytes()).hexdigest(), results=results)
    (workspace / "cli-results.json").write_text(json.dumps(manifest, indent=2) + "\n")
    print(f"{len(results)}/{len(results)} assembly CLI checks passed; evidence: {workspace}")


if __name__ == "__main__":
    main()
