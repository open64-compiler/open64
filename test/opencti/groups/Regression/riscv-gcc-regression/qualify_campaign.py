#!/usr/bin/env python3
"""Qualify saved OpenCTI compile comparisons against the pinned GCC fixtures."""

import argparse
from collections import Counter
import csv
from fnmatch import fnmatchcase
import hashlib
import json
from pathlib import Path
import re
import shlex

import regression


PROFILE = "-O0"
SKIP_RULE = re.compile(
    r'dg-skip-if\s+"(?:\\.|[^"\\])*"\s*\{([^{}]+)\}'
    r'(?:\s*\{([^{}]*)\})?(?:\s*\{([^{}]*)\})?\s*$'
)
SIMPLE_TARGET = re.compile(r"\{\s*target\s+(?:\{\s*(rv32|rv64)\s*\}|(rv32|rv64))\s*\}")
EFFECTIVE_TARGET = re.compile(r"dg-require-effective-target\s+(\w+)\s*$")
OPTION_DIRECTIVE = re.compile(r'dg-(?:additional-)?options\s+"((?:\\.|[^"\\])*)"')
HAS_SELECTOR = re.compile(r"\{\s*(?:target|xfail)\b")
LAST_WINS = {
    "-march": ("-march=",),
    "-mabi": ("-mabi=",),
    "-mcmodel": ("-mcmodel=",),
    "pic": ("-fpic", "-fPIC", "-fno-pic", "-fno-PIC"),
    "scalar-alignment": ("-mstrict-align", "-mno-strict-align"),
}
DECISIONS = ("out-of-profile", "diagnostic", "needs-review",
             "replay-required-options", "compile-screen-candidate")


def skip_rule_applies(directive, options):
    """Return True or False for a simple RV64 skip rule and None if unresolved."""
    parsed = SKIP_RULE.fullmatch(directive)
    if not parsed:
        return None
    selector, include, exclude = parsed.groups()
    selector = selector.strip()
    if selector == "rv32":
        return False
    if selector not in {"*-*-*", "rv64"}:
        return None

    def matches(group):
        return all(any(fnmatchcase(option, word) for option in options)
                   for word in shlex.split(group))

    try:
        inclusions = shlex.split(include) if include else ["*"]
        exclusions = shlex.split(exclude) if exclude else []
        return any(matches(group) for group in inclusions) and not any(
            group and matches(group) for group in exclusions)
    except ValueError:
        return None


def effective_flags(flags):
    """Remove superseded settings in the option families used by this screen."""
    keys = {prefix for choices in LAST_WINS.values() for prefix in choices}
    selected = {flag for flag in flags if flag not in keys and flag.partition("=")[0] + "=" not in keys}
    for choices in LAST_WINS.values():
        flag = next((flag for flag in reversed(flags)
                     if flag in choices or flag.partition("=")[0] + "=" in choices), None)
        if flag:
            selected.add(flag)
    return selected


def qualification(case, argv):
    """Classify a recorded command while keeping independent reasons visible."""
    options = effective_flags(argv)
    excluded = list(case["screen_exclusions"])
    review = []
    diagnostics = []
    ignored = set()
    if case["optimization"] != PROFILE:
        excluded.append(f"fixture requests {case['optimization']}")
    for directive in case["directives"]:
        name = directive.split(maxsplit=1)[0]
        selector = SIMPLE_TARGET.search(directive)
        xlen = (selector[1] or selector[2]) if selector else None
        if name == "dg-skip-if":
            applies = skip_rule_applies(directive, options)
            if applies:
                excluded.append("upstream skip matches the recorded options")
            elif applies is None:
                review.append(directive)
        elif name == "dg-do" and xlen == "rv32":
            excluded.append("dg-do requires RV32")
        elif name == "dg-require-effective-target":
            target = EFFECTIVE_TARGET.fullmatch(directive)
            if target and target[1] == "rv32":
                excluded.append("effective target requires RV32")
            elif not target or target[1] != "rv64":
                review.append(directive)
        elif name in {"dg-add-options", "dg-do-if", "dg-require", "dg-lto-do",
                      "dg-lto-options", "dg-xfail-if", "dg-xfail-run-if"}:
            review.append(directive)
        elif name in {"dg-do", "dg-options", "dg-additional-options"}:
            if HAS_SELECTOR.search(directive) and (not xlen or "xfail" in directive):
                review.append(directive)
            elif xlen == "rv32":
                match = OPTION_DIRECTIVE.match(directive)
                if match:
                    ignored.add(match[1])
        elif name == "dg-error" and xlen != "rv32":
            diagnostics.append(directive)
            if HAS_SELECTOR.search(directive) and not xlen:
                review.append(directive)

    required = [*case["original_targets"], *case["frontend_options"]]
    required.extend(flag for flag in (case["code_model"], case["scalar_alignment"]) if flag)
    missing = sorted(effective_flags(required) - options)
    # The existing screen records unsupported compiler options and unresolved
    # conditional option strings. Preserve them for review before parity claims.
    review.extend(f"option not modeled by compile screen: {flag}"
                  for flag in case["omitted_options"] if flag not in ignored)
    if case["action"] in {"preprocess", "link", "run"}:
        review.append(f"{case['action']} coverage was projected to compile")

    if excluded:
        decision = DECISIONS[0]
    elif any(directive not in review for directive in diagnostics):
        decision = DECISIONS[1]
    elif review:
        decision = DECISIONS[2]
    elif missing:
        decision = DECISIONS[3]
    else:
        decision = DECISIONS[4]
    return dict(decision=decision, required_optimization=case["optimization"],
                exclusions=sorted(set(excluded)), diagnostic_directives=diagnostics,
                missing_options=missing, review_reasons=sorted(set(review)))


def audit(cases_path, output):
    """Read the immutable failure list and publish a separate qualification overlay."""
    with cases_path.open(newline="") as stream:
        rows = list(csv.DictReader(stream))
    decisions = []
    seen = set()
    for row in rows:
        relative = Path(row["case"])
        if relative.is_absolute() or ".." in relative.parts or relative in seen:
            raise ValueError(f"Invalid or repeated campaign source {relative}")
        seen.add(relative)
        source = regression.TESTSUITE / relative
        argv = shlex.split(row["Open64_argv"])
        optimization = next((flag for flag in reversed(argv)
                             if re.fullmatch(r"-O(?:[0-3gsz]|fast)?", flag)), None)
        if optimization != PROFILE:
            raise ValueError(f"Missing {PROFILE} in recorded command for {relative}")
        case = regression.describe_source(source, default_optimization=PROFILE)
        decisions.append(dict(**row, source_sha256=hashlib.sha256(source.read_bytes()).hexdigest(),
                              **qualification(case, argv)))
    if not decisions:
        raise ValueError("No campaign cases found")

    output.mkdir(parents=True)
    for name, filtered in (("qualification.csv", decisions),
                           ("p0.csv", [row for row in decisions if row["priority"] == "P0"])):
        with (output / name).open("w", newline="") as stream:
            writer = csv.DictWriter(stream, fieldnames=list(decisions[0]))
            writer.writeheader()
            writer.writerows({key: json.dumps(value) if isinstance(value, list) else value
                              for key, value in row.items()} for row in filtered)
    counts = dict(Counter(row["decision"] for row in decisions))
    p0_counts = dict(Counter(row["decision"] for row in decisions if row["priority"] == "P0"))
    result = dict(cases=len(decisions), decisions=counts, p0=p0_counts,
                  input_sha256=hashlib.sha256(cases_path.read_bytes()).hexdigest())
    (output / "summary.json").write_text(json.dumps(result, indent=2) + "\n")
    print(json.dumps(result, indent=2))


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("cases", type=Path, help="retained OpenCTI campaign triage CSV")
    parser.add_argument("output", type=Path, help="new qualification directory")
    arguments = parser.parse_args()
    audit(arguments.cases, arguments.output)
