"""Check the source-interleaved WHIRL for the compare-exchange fixtures."""

import re
import sys
from pathlib import Path


FIXTURES = {
    "gnu-scalar": {
        "compare_word": ("U4", (4, 2), True),
        "discard_doubleword": ("I8", (5, 0), False),
    },
    "gnu-indirect": {"compare_indirect": ("U4", None, True)},
    "c11": {
        "compare_weak_halfword": ("I2", (2, 0), True),
        "compare_strong_byte": ("U1", (3, 0), True),
    },
}


def check_ordered(body, object_type, orders, uses_result):
    """Check the five operands, result test, and the exclusive writeback path."""
    width = object_type[-1]
    calls = list(re.finditer(r"^ *\w+INTRINSIC_CALL <\d+,([^>]+)>", body, re.M))
    assert [call[1] for call in calls] == [f"COMPARE_AND_SWAP_I{width}"], "value CAS"
    before, after = body[:calls[0].start()], body[calls[0].end():]
    parms = list(re.finditer(r"^ *\w+PARM ", before, re.M))
    assert len(parms) == 5, "ordered CAS operand count"
    order_operands = [before[parms[i - 1].end():parms[i].start()] for i in (3, 4)]
    if orders is None:
        for operand, name in zip(order_operands, ("success", "failure")):
            assert re.search(rf"LDID .*# \.cas\.{name}\.order\b", operand), name
        first_load = re.search(r"^ *\w+ILOAD ", before, re.M)
        for name in ("object", "expected", "desired", "weak", "success_order", "failure_order"):
            providers = list(re.finditer(rf"^ *\w*CALL .*?,next_{name}>", before, re.M))
            assert len(providers) == 1 and providers[0].start() < first_load.start(), name
        assert re.search(r"^ *EVAL ", before, re.M), "weak argument evaluation"
        assert re.search(r"LDID .*# \.cas\.desired\n *\w+ILOAD ", before), "desired load"
    else:
        for operand, order in zip(order_operands, orders):
            assert re.search(rf"INTCONST {order} \(", operand), "constant order"

    assert len(re.findall(r"^ *\w+ILOAD ", before, re.M)) == (2 if orders is None else 1)
    address = re.search(r"STID (\d+) .*# \.cas\.expected\.address\b", before)
    expected = re.search(r"STID (\d+) .*# \.cas\.expected \{", before)
    observed = re.search(r"STID (\d+) .*# \.cas\.observed\b", after)
    assert address and expected and observed, "CAS temporaries"
    assert re.search(r"LDID -1 .*?\.preg_return_val>", after), "read CAS result"

    condition, branches = re.split(r"^ *THEN\s*$", after, flags=re.M)
    success, failure = re.split(r"^ *ELSE\s*$", branches, flags=re.M)
    failure, continuation = re.split(r"^ *END_IF\s*$", failure, flags=re.M)
    assert not re.search(r"\b\w*ISTORE\b", condition + success + continuation)
    assert len(re.findall(r"\b\w*ISTORE\b", failure)) == 1
    assert re.search(rf"\b{object_type}ISTORE\b", failure), "source-width writeback"
    for preg in (address[1], observed[1]):
        assert re.search(rf"LDID {preg} ", failure), "failure store input"
    for preg in (expected[1], observed[1]):
        assert re.search(rf"LDID {preg} ", condition), "equality input"
    assert re.search(r"^ *\w+EQ\s*$", condition, re.M), "source equality"
    if uses_result:
        assert re.search(r"LDID .*# \.cas\.success\b", continuation)
        assert re.search(r"^ *\w+RETURN_VAL\b", continuation, re.M)
    else:
        assert re.search(r"^ *RETURN \{", continuation, re.M)


def verify(path):
    """Check the fixture functions and require source interleaving from -src."""
    trace = path.read_text()
    assert re.search(r"^ LOC 1 \d+ .*__(?:atomic|c11_atomic|sync)_", trace, re.M), "source"
    pieces = re.split(r"^FUNC_ENTRY <[^>]*,(\w+)>[^\n]*\n", trace, flags=re.M)
    bodies = {
        name: contents.split("\n================", 1)[0]
        for name, contents in zip(pieces[1::2], pieces[2::2])
    }
    if path.stem == "legacy":
        body = bodies["legacy_compare_exchange"]
        assert re.findall(r"^ *\w+INTRINSIC_CALL <\d+,([^>]+)>", body, re.M) == [
            "COMPARE_AND_SWAP_I8"
        ]
        assert len(re.findall(r"^ *\w+PARM ", body, re.M)) == 3
        assert "ISTORE" not in body and ".cas." not in body
    else:
        for name, contract in FIXTURES[path.stem].items():
            try:
                check_ordered(bodies[name], *contract)
            except (AssertionError, ValueError) as error:
                raise SystemExit(f"{name}: {error or 'unexpected WHIRL shape'}") from error


if __name__ == "__main__":
    verify(Path(sys.argv[1]))
