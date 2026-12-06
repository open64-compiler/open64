"""HBT0 host-side receipt and exact-artifact gates; no compiler mutation.

Reuse the existing generated-provider manifest verifier. Byte identity does
not prove original provenance, native repeatability or GPU performance.
Design: doc/AI-COMPILER-H20-BF16-TILING-INTEGRATION-DESIGN-v0.1.md.
"""
from __future__ import annotations

import argparse
import hashlib
import json
from pathlib import Path, PurePosixPath
import re
import subprocess

from ai_matmul_cuda.remote_generated import verify_manifest

HEX = re.compile(r"[0-9a-f]{64}\Z")
DEFAULT_POLICY = Path(__file__).with_name("hbt0_policy.json")


def sha256(path):
    """Hash file bytes without retaining large compiler artifacts in memory."""
    digest = hashlib.sha256()
    with Path(path).open("rb") as stream:
        for chunk in iter(lambda: stream.read(1024 * 1024), b""):
            digest.update(chunk)
    return digest.hexdigest()


def unique_object(pairs):
    """Reject duplicate JSON keys before frozen identity can be shadowed."""
    result = {}
    for key, value in pairs:
        if key in result:
            raise ValueError("duplicate JSON key: " + key)
        result[key] = value
    return result


def reject_constant(value):
    """Refuse nonfinite constants in protected metadata."""
    raise ValueError("nonfinite JSON constant: " + value)


def read_json(path):
    """Read metadata only, rejecting duplicate keys and nonfinite constants."""
    return json.loads(Path(path).read_text(), object_pairs_hook=unique_object,
                      parse_constant=reject_constant)


def checked_file(root, relative):
    """Require canonical relative regular files without traversal or symlinks.

    Caller supplies the trusted root. Missing or unsafe input raises without
    extracting archives, following a symlink or modifying any file.
    """
    root = Path(root)
    if (not isinstance(relative, str) or not relative or
            any(c in relative for c in "\\\x00\r\n")):
        raise ValueError("invalid relative path")
    name = PurePosixPath(relative)
    if (name.is_absolute() or name.as_posix() != relative or
            any(part in (".", "..") for part in name.parts)):
        raise ValueError("noncanonical relative path: " + relative)
    cursor = root
    if root.is_symlink():
        raise ValueError("symlink root")
    for part in name.parts:
        cursor = cursor / part
        if cursor.is_symlink():
            raise ValueError("symlink component: " + relative)
    if not cursor.is_file():
        raise ValueError("missing regular file: " + relative)
    cursor.resolve().relative_to(root.resolve())
    return cursor


def load_policy(path, expected_sha256):
    """Authenticate policy against a separately retained caller pin.

    Candidate metadata cannot authorize replacement. Current comparison has
    no exclusions; any allowlist requires a separately reviewed policy change.
    """
    if not isinstance(expected_sha256, str) or not HEX.fullmatch(expected_sha256):
        raise ValueError("missing policy SHA-256 pin")
    if sha256(path) != expected_sha256:
        raise ValueError("policy SHA-256 mismatch")
    policy = read_json(path)
    if (policy.get("schema") != "open64.hbt0.policy.v1" or
            policy.get("precision") != "preserve_source" or
            policy.get("comparison", {}).get("method") != "exact_bytes" or
            policy["comparison"].get("exclusions") != []):
        raise ValueError("unsupported policy or exclusion")
    roles = policy.get("snapshot_roles")
    if not isinstance(roles, list) or not roles or len(roles) != len(set(roles)):
        raise ValueError("invalid snapshot roles")
    return policy


def audit_receipt(root, trusted_manifest_sha256):
    """Reuse manifest byte verification after stricter inventory preflight.

    Original lineage needs an independently reviewed manifest pin. Folder
    digests and self-consistent arbitrary hashes do not authenticate history.
    Even a pinned manifest needs separate job/toolchain/case-join review.
    """
    root = Path(root)
    manifest = checked_file(root, "SHA256SUMS")
    names = []
    for line in manifest.read_text().splitlines():
        if "  " not in line:
            raise ValueError("malformed SHA256SUMS")
        digest, relative = line.split("  ", 1)
        if not HEX.fullmatch(digest):
            raise ValueError("invalid manifest hash")
        checked_file(root, relative)
        names.append(relative)
    if len(names) != len(set(names)) or "receipt.json" not in names:
        raise ValueError("duplicate inventory or unsigned receipt.json")
    members = list(root.rglob("*"))
    if any(path.is_symlink() for path in members):
        raise ValueError("symlink receipt member")
    present = {str(path.relative_to(root)) for path in members
               if path.is_file() and path != manifest}
    if set(names) != present:
        raise ValueError("unlisted receipt files")
    entries = verify_manifest(root, "SHA256SUMS")
    read_json(checked_file(root, "receipt.json"))
    actual = sha256(manifest)
    if trusted_manifest_sha256 is None:
        return dict(status="bytes_verified_lineage_pending", files=len(entries),
                    manifest_sha256=actual)
    if (not isinstance(trusted_manifest_sha256, str) or
            not HEX.fullmatch(trusted_manifest_sha256) or
            actual != trusted_manifest_sha256):
        raise ValueError("trusted manifest pin mismatch")
    return dict(status="manifest_authenticated", files=len(entries),
                manifest_sha256=actual,
                historical_case_toolchain_and_job_joins="separate_review_required")


def audit_inventory(root, policy):
    """Report every original receipt gap without replacing or approving it."""
    results = []
    for item in policy["historical_receipts"]:
        result = dict(relative_path=item["relative_path"])
        try:
            checked_file(root, item["relative_path"] + "/SHA256SUMS")
            result.update(audit_receipt(Path(root) / item["relative_path"],
                                       item["trusted_manifest_sha256"]))
        except (OSError, ValueError, RuntimeError) as error:
            result.update(status="incomplete", reason=str(error))
        results.append(result)
    return dict(status="incomplete", receipts=results,
                unresolved_bindings=policy["unresolved_historical_bindings"],
                native_repeatability="not_run", gpu_execution="not_run")


def source_identity(repo, policy):
    """Verify frozen Git/PR objects read-only; this performs no checkout/build."""
    def git(*arguments):
        """Read one bounded Git identity without mutating repository state."""
        return subprocess.check_output(["git", "-C", str(repo), *arguments],
                                       text=True).strip()
    commit = git("rev-parse", policy["baseline_commit"] + "^{commit}")
    tree = git("rev-parse", commit + "^{tree}")
    if commit != policy["baseline_commit"] or tree != policy["baseline_tree"]:
        raise ValueError("baseline Git identity mismatch")
    subprocess.run(["git", "-C", str(repo), "merge-base", "--is-ancestor",
                    policy["pr"]["head"], commit], check=True)
    return dict(commit=commit, tree=tree, pr_head=policy["pr"]["head"],
                status="source_objects_verified", native_build="not_run")


def read_snapshot(root, policy, policy_sha256):
    """Verify all nonempty role bytes in a caller-reviewed case snapshot.

    This primitive does not adapt historical receipts or establish complete
    launch semantics. Descriptor capture/review is still pending in HBT0.
    """
    data = read_json(checked_file(root, "snapshot.json"))
    if (data.get("schema") != "open64.hbt0.snapshot.v1" or
            data.get("baseline_commit") != policy["baseline_commit"] or
            data.get("policy_sha256") != policy_sha256 or not data.get("case_id")):
        raise ValueError("snapshot identity mismatch")
    artifacts = data.get("artifacts", {})
    if set(artifacts) != set(policy["snapshot_roles"]):
        raise ValueError("missing or extra snapshot role")
    paths = []
    for role, item in artifacts.items():
        path = checked_file(root, item["path"])
        if not path.stat().st_size or sha256(path) != item["sha256"]:
            raise ValueError("empty or changed role: " + role)
        paths.append(item["path"])
    if len(paths) != len(set(paths)):
        raise ValueError("aliased snapshot role files")
    return data


def compare_snapshots(left, right, policy, policy_sha256):
    """Compare exact artifacts without upgrading equality to HBT0/GPU acceptance.

    The caller protects the baseline directory and policy pin independently.
    Returns changed roles, not a timing prediction or complete launch proof.
    """
    before = read_snapshot(left, policy, policy_sha256)
    after = read_snapshot(right, policy, policy_sha256)
    if before["case_id"] != after["case_id"]:
        raise ValueError("case identity mismatch")
    changed = [role for role in policy["snapshot_roles"]
               if before["artifacts"][role] != after["artifacts"][role]]
    return dict(status="hardware_requalification_required" if changed else
                "artifact_bytes_equal_not_hardware_acceptance",
                case_id=before["case_id"], changed_roles=changed,
                historical_authentication="separate_gate",
                native_repeatability="separate_gate", gpu_execution="not_run")


def main():
    """Write a new audit/comparison report; incomplete evidence exits nonzero."""
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--policy", type=Path, default=DEFAULT_POLICY)
    parser.add_argument("--policy-sha256", required=True)
    parser.add_argument("--output", type=Path, required=True)
    commands = parser.add_subparsers(dest="command", required=True)
    audit = commands.add_parser("audit")
    audit.add_argument("--receipts-root", type=Path, required=True)
    audit.add_argument("--repo", type=Path, default=Path(__file__).resolve().parents[4])
    compare = commands.add_parser("compare")
    compare.add_argument("--left", type=Path, required=True)
    compare.add_argument("--right", type=Path, required=True)
    args = parser.parse_args()
    policy = load_policy(args.policy, args.policy_sha256)
    if args.command == "audit":
        report = audit_inventory(args.receipts_root, policy)
        report["source"] = source_identity(args.repo, policy)
    else:
        report = compare_snapshots(args.left, args.right, policy, args.policy_sha256)
    report["policy_sha256"] = args.policy_sha256
    with args.output.open("x") as stream:
        json.dump(report, stream, indent=2, sort_keys=True)
        stream.write("\n")
    print(report["status"])
    return 0 if report["status"] == "artifact_bytes_equal_not_hardware_acceptance" else 2


if __name__ == "__main__":
    raise SystemExit(main())
