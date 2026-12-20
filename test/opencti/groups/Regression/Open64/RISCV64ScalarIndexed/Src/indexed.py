"""Verify scalar arithmetic, casts, math calls and stores through shared CG and QEMU."""
import hashlib
import json
import os
from pathlib import Path
import re
import shutil
import sys

from check import assemble, compile_open64, flags, llvm_tool, run


# The caller uses the same operation IDs for both trip-count variants.
FORMAL_OPS = {
    "add": (1, "F4ADD", "fadd.s"),
    "sub": (2, "F4SUB", "fsub.s"),
    "mul": (3, "F4MPY", "fmul.s"),
    "div": (4, "F4DIV", "fdiv.s"),
}


def check_formals(asm, whirl, spec):
    """Check each named half loop, excluding the float and double siblings."""
    op = spec["operation"]
    _, opcode, mnemonic = FORMAL_OPS[op]
    carrier = "F8F8LDID" if spec["abi"] == "lp64d" else "U4U4LDID"
    names = ([f"{op}__Float16{1 << n}" for n in range(12)] if spec["fixed"]
             else [f"v{op}s__Float16"])
    functions = whirl.split("FUNC_ENTRY ")[1:]
    for name in names:
        body, = [f for f in functions if f",{name}>" in f.splitlines()[0]]
        code = asm.split(name + ":", 1)[1].split(".globl", 1)[0]
        assert re.search(rf"{carrier} 0 <2,3,[bc]>", body), name
        assert re.search(r"U[48]U2ILOAD", body) and "U2ISTORE" in body
        assert opcode in body and mnemonic in code, name
        for helper, count in (("__extendhfsf2", 2), ("__truncsfhf2", 1)):
            assert len(re.findall(r"CALL.*" + helper, body)) == count
            assert helper in code


def check_choices(asm, whirl, spec):
    """Require the original comparison and a payload selection in each half loop."""
    operation = spec["choice"]
    if operation == "lazy":
        assert whirl.count("U4CSELECT") == 3
        assert all("I4F4" + op in whirl for op in ("LT", "EQ", "NE"))
        assert "__truncsfhf2" not in asm
        return
    inclusive = spec["inclusive"]
    predicate = ("G" if operation == "max" else "L") + ("E" if inclusive else "T")
    mnemonic = "fle.s" if inclusive else "flt.s"
    if spec["fixed"]:
        names = [f"{operation}__Float16{1 << n}" for n in range(12)]
    else:
        names = [f"v{operation}__Float16", f"v{operation}s__Float16"]
    functions = whirl.split("FUNC_ENTRY ")[1:]
    for name in names:
        body, = [f for f in functions if f",{name}>" in f.splitlines()[0]]
        code = asm.split(name + ":", 1)[1].split(".globl", 1)[0]
        assert "I4F4" + predicate in body and mnemonic in code, name
        assert len(re.findall(r"CALL.*__extendhfsf2", body)) == 2, name
        assert "U4CSELECT" in body and "U2ISTORE" in body, name
        if spec["abi"] == "lp64d" and (spec["scalar"] or "s__Float16" in name):
            assert re.search(r"U4CVTL 16\s+U4CSELECT", body), name
        assert re.search(r"(?m)^\s*sh\s", code), name
        assert not re.search(r"__truncsfhf2|f(?:min|max)\.s", code), name


def check_conditional(asm, whirl, spec):
    """Require arm-local half rounding and the ordinary scalar select for each function."""
    family = spec["conditional"]
    functions = whirl.split("FUNC_ENTRY ")[1:]
    if family == "lazy":
        for name, kind in (("int", "I4"), ("float", "F4"), ("double", "F8"), ("half", "U4")):
            body, = [f for f in functions if ",choose_" + name + ">" in f.splitlines()[0]]
            assert kind + "CSELECT" in body, name
            if name == "half":
                assert "I4F4NE" in body and "F4MPY" in body and "F4SUB" in body
        both, = [f for f in functions if ",choose_arithmetic>" in f.splitlines()[0]]
        assert "F4ADD" in both and "F4DIV" in both and "U4CSELECT" in both
        assert both.count("U4COMMA") == both.count("__truncsfhf2>") == 2
        return
    variant = spec["variant"]
    paired = family == "arith" and variant in (7, 8)
    byte_array = family == "arith" and variant in (3, 8)
    prefix = "test__Float16_int8_t_" if byte_array else "test__Float16_"
    for op in (FORMAL_OPS if family == "arith" else ("add", "sub")):
        name = prefix + op
        body, = [f for f in functions if "," + name + ">" in f.splitlines()[0]]
        code = asm.split(name + ":", 1)[1].split(".globl", 1)[0]
        _, opcode, mnemonic = FORMAL_OPS[op]
        selections = 2 if paired else 1
        assert body.count("U4CSELECT") == body.count("U2ISTORE") == selections, name
        assert body.count(opcode) == selections and mnemonic in code, name
        assert body.count("U4COMMA") >= selections and "__truncsfhf2" in code, name
        assert "__extendhfsf2" in code and re.search(r"(?m)^\s*sh\s", code), name
        if family != "arith":
            assert "F4MPY" in body and "fmul.s" in code, name
            assert ("F4NEG" in body) == (family == "fms_fnms"), name


def check_minmax(folder, asm, whirl, spec):
    """Check scalar selection and stores, ruling out external math relocations."""
    variant = spec["variant"]
    names = (["choose_extreme"] if variant == 5 else
             ["test__Float16_" + suffix for suffix in ("zero", "one", "two")]
             if variant else ["test__Float16"])
    operators = ("min", "max") if variant == 5 else (spec["minmax"],)
    relocations = (folder / "open64-elf.stdout").read_text()
    assert not re.search(r"\b(?:__builtin_)?f(?:min|max)f16\b", relocations)
    for name in names:
        body, = [f for f in whirl.split("FUNC_ENTRY ")[1:] if "," + name + ">" in f.splitlines()[0]]
        code = asm.split(name + ":", 1)[1].split(".globl", 1)[0]
        for op in operators:
            assert body.count("F4" + op.upper()) == 1 and "f" + op + ".s" in code, name
        assert body.count("F4CSELECT") == int(bool(variant)), name
        assert body.count("U2ISTORE") == 1 and re.search(r"(?m)^\s*sh\s", code), name
        assert "__extendhfsf2" in code and "__truncsfhf2" in code, name


def cast_functions(spec):
    """Enumerate the pinned scalar entry points and bounds for inspection and execution."""
    form = spec["cast"]
    if form == "direct":
        yield "convert", "int64_t", 16
        return
    for width in spec["widths"]:
        for sign in ("", "u"):
            typ = f"{sign}int{width}_t"
            name = spec["prefix"] + "__Float16"
            if form in ("array", "value"):
                yield name + "_2_" + typ, typ, 16
            elif form == "variable":
                yield name + typ, typ, 16
            else:
                assert form == "fixed"
                limit = {8: 4096, 16: 2048, 32: 2048, 64: 512}[width]
                for count in (4, 16, 32, 64, 128, 256, 512, 1024, 2048, 4096):
                    if count <= limit:
                        yield f"{name}{typ}_{count}", typ, count


def check_casts(asm, whirl, spec):
    """Require the signedness, truncation mode and store width of each half loop."""
    conditional = spec["cast"] in ("array", "value")
    functions = {body.splitlines()[0].split(">")[0].split(",")[-1]: body
                 for body in whirl.split("FUNC_ENTRY ")[1:]}
    expected = {name for name, _, _ in cast_functions(spec)}
    assert expected == {name for name in functions if "Float16" in name or name == "convert"}
    for name, typ, _ in cast_functions(spec):
        body = functions[name]
        code = asm.split(name + ":", 1)[1].split(".globl", 1)[0]
        size = int(re.search(r"\d+", typ).group()) // 8
        unsigned = typ.startswith("u")
        kind = "U" if unsigned else "I"
        word = kind + str(max(size, 4))
        suffix = ("l" if size == 8 else "w") + ("u" if unsigned else "")
        store = {1: "sb", 2: "sh", 4: "sw", 8: "sd"}[size]
        assert body.count(word + "F4TRUNC") == 1 and f"{kind}{size}ISTORE" in body, name
        assert len(re.findall(r"CALL.*__extendhfsf2", body)) == 1 + conditional, name
        if size < 4:
            assert word + "CVTL " + str(size * 8) in body, name
        if conditional:
            assert "I4F4NE" in body and "CSELECT" in body, name
        assert re.search(rf"(?m)^\s*fcvt\.{suffix}\.s\s+.*,\s*rtz\b", code), name
        assert re.search(rf"(?m)^\s*{store}\s", code) and "__truncsfhf2" not in code, name


def rounding_functions(spec):
    """Describe the direct probes and pinned loops for both inspection and execution."""
    op = spec["rounding"]
    if spec.get("direct"):
        yield "direct_" + op + "f16", "_Float16", op + "f16", 1
        return
    if op in ("lrint", "llrint", "lround", "llround"):
        dest = "int64_t" if op.startswith("ll") else "long"
        symbol = op + "f16"
        if spec["fixed"]:
            for power in range(10):
                count = 1 << power
                yield f"{symbol}__Float16_{dest}_{count}", "_Float16", symbol, count
        else:
            yield f"test__Float16_{dest}___builtin_{symbol}", "_Float16", symbol, 31
        return
    if not spec["fixed"]:
        yield "test__Float16___builtin_" + op + "f16", "_Float16", op + "f16", 31
        return
    for typ, suffix, powers in (("_Float16", "f16", 12), ("float", "f", 11), ("double", "", 10)):
        symbol = op + suffix
        for power in range(powers):
            count = 1 << power
            yield f"{symbol}_{typ}{count}", typ, symbol, count


def check_rounding(folder, asm, whirl, spec):
    """Check each argument and return ABI, loop store and external call relocation."""
    half = "U4" if spec["abi"] == "lp64" else "F8"
    types = {"_Float16": (half, "U2", "sh"), "float": ("F4", "F4", "fsw"),
             "double": ("F8", "F8", "fsd")}
    functions = {body.splitlines()[0].split(">")[0].split(",")[-1]: body
                 for body in whirl.split("FUNC_ENTRY ")[1:]}
    assert functions.keys() == {row[0] for row in rounding_functions(spec)}
    elf = (folder / "open64-elf.stdout").read_text()
    for name, typ, symbol, _ in rounding_functions(spec):
        carrier, storage, store = types[typ]
        body = functions[name]
        code = asm.split(name + ":", 1)[1].split(".globl", 1)[0]
        result = carrier
        if symbol.startswith("l"):
            result, storage, store = "I8", "I8", "sd"
        assert re.search(rf"{result}CALL .*?,{symbol}>", body) and carrier + "PARM " in body, name
        if spec.get("direct"):
            assert result + "RETURN_VAL " in body, name
        else:
            assert storage + "ISTORE " in body and re.search(rf"(?m)^\s*{store}\s", code), name
        assert re.search(rf"jal x1,{symbol}\s", code), name
        assert re.search(rf"R_RISCV_(?:JAL|CALL|CALL_PLT)\s+\w+\s+{symbol}\s", elf), name
        assert "__extendhfsf2" not in code and "__truncsfhf2" not in code, name
        if spec["abi"] == "lp64" and typ != "_Float16":
            assert ("fmv.w.x" if typ == "float" else "fmv.d.x") in code, name


def math_functions(form):
    """Yield half function names, signatures, result rules and lengths from the C templates."""
    if form.startswith(("unary", "root")):
        op = "sqrt" if form.startswith("root") else "fabs"
        yield "test__Float16___builtin_" + op + "f16", "CHOOSE", op, 17
        if op == "fabs":
            yield "test__Float16_neg", "CHOOSE", "neg", 17
    elif form in ("copy", "conditional"):
        for op in ("copysign", "xorsign", "ncopysign"):
            yield op + "__Float16", "PAIR", op, 17
            yield op + "s__Float16", "SCALAR", op, 17
    elif form == "absolute":
        yield "vabs__Float16", "ARRAY", "fabs", 17
    elif form in ("sqrt", "fabs"):
        for power in range(1, 12):
            yield f"{form}__Float16{1 << power}", "FIXED", form, 1 << power
    else:
        assert form in ("product", "sign", "scalar")
        for power in range(12):
            yield (f"sgnj__Float16{1 << power}", "VALUE" if form == "scalar" else "BOTH",
                   "xorsign" if form == "product" else "copysign", 1 << power)


def check_math_calls(folder, asm, whirl, spec):
    """Check every half body, including the ordinary double fabs prototype and lazy arms."""
    form = spec["math_call"]
    functions = {body.splitlines()[0].split(">")[0].split(",")[-1]: body
                 for body in whirl.split("FUNC_ENTRY ")[1:]}
    assert {k for k in functions if "Float16" in k} == {x[0] for x in math_functions(form)}
    elf = (folder / "open64-elf.stdout").read_text()
    for name, signature, op, _ in math_functions(form):
        body = functions[name]
        code = asm.split(name + ":", 1)[1].split(".globl", 1)[0]
        assert "U2ISTORE" in body and re.search(r"(?m)^\s*sh\s", code), name
        if signature == "CHOOSE" or form == "conditional":
            assert "CSELECT" in body, name
        if op == "neg":
            assert "U4BXOR" in body and "0x8000" in body, name
            continue
        symbol = "copysignf16" if op.endswith("sign") else op + "f16"
        carrier = "U4" if spec["abi"] == "lp64" else "F8"
        if form in ("absolute", "fabs"):
            symbol, carrier = "fabs", "F8"
            assert "F8F4CVT" in body and "__truncdfhf2" in body, name
        assert re.search(rf"{carrier}CALL .*?,{symbol}>", body), name
        assert re.search(rf"jal x1,{symbol}\s", code), name
        assert re.search(rf"R_RISCV_(?:JAL|CALL|CALL_PLT)\s+\w+\s+{symbol}\s", elf), name
        if op == "xorsign":
            assert "F4MPY" in body and "fmul.s" in code, name


def check_initialized_arrays(folder, asm, bodies, source, form):
    """Check the zero-fill byte ranges and the rounding point in the original main."""
    main = bodies["main"]
    if form == "masked":
        for name in ("dest", "dest2", "src"):
            assert re.search(rf",{name}__Float16>.*\n\s*U4INTCONST 254 .*\n\s*MSTORE 2 ", main)
        assert len(re.findall(r"VCALL .*?,scalar_assert_fail>", main)) == 22
        assert "F4ADD" in bodies["f__Float16"] and "U2ISTORE" in bodies["f__Float16"]
        assert "fadd.s" in asm and "feq.s" in asm
    elif form == "product":
        text = (folder / source).read_text()
        sizes = re.findall(r"TEST_LOOP\s*\(_Float16, (\d+)\)", text)
        arrays = text.count("= {}")
        checks = text.count("__builtin_abort") * len(sizes)
        assert sizes and arrays and checks
        for size in sizes:
            assert len(re.findall(rf"U4INTCONST {2 * int(size)} .*\n\s*MSTORE 0 ", main)) == arrays
        assert len(re.findall(r"VCALL .*?,ternop__Float16>", main)) == len(sizes)
        assert len(re.findall(r"VCALL .*?,abort>", main)) == checks
        assert main.count("I4F4NE") == main.count("__truncsfhf2>") == checks
        assert "F4MPY" in bodies["ternop__Float16"] and "fmul.s" in asm and "feq.s" in asm
    else:
        assert form == "init"
        for count, offset in ((14, 0), (254, 2), (12, 6)):
            assert re.search(rf"U4INTCONST {count} .*\n\s*MSTORE {offset} ", bodies["check"])
        # Ignore the conversions in the initializer preceding the two sums.
        _, cast_sum, plain_sum = main.split("F4ADD")
        assert "__truncsfhf2>" in cast_sum and "I4F4NE" in cast_sum
        assert "__truncsfhf2>" not in plain_sum and "I4F4EQ" in plain_sum
    assert "__extendhfsf2" in asm and "__truncdfhf2" in asm
    assert re.search(r"(?m)^\s*sh\s", asm)


def check_interleaved(source, asm, bodies):
    """Verify the scalar half loops invoked by the original main.

    A masked gather reads the whole record and stores one sum. The reverse
    operation reads one value and writes the biased result to every field.
    The unmasked f/g pairs move all fields without changing their precision.
    """
    main = bodies["main"]
    if source.stem.startswith("mask_struct_"):
        width = int(source.stem.split("-")[-1]) + 1
        load = source.stem.startswith("mask_struct_load")
        assert len(bodies) == 77 and len(re.findall(r"VCALL .*?,test_", main)) == 76
        for mask in ("i8", "i16", "f32", "f64"):
            name = f"test_f16_f16_{mask}_{width}"
            assert re.search(rf"VCALL .*?,{name}>", main), name
            body = bodies[name]
            code = asm.split(name + ":", 1)[1].split(".globl", 1)[0]
            # uint16_t masks and binary16 payloads share the U2 descriptor.
            # Count the source accesses separately from the predicate load.
            inputs = width if load else 1
            assert len(re.findall(r"LDID 0 <\d+,\d+,src>", body)) == inputs, name
            assert body.count("U2ILOAD") == inputs + (mask == "i16"), name
            assert body.count("U2ISTORE") == (1 if load else width), name
            assert body.count("F4ADD") == (width - 1 if load else 1), name
            assert "fadd.s" in code and "__truncsfhf2" in code, name
            if mask in ("f32", "f64"):
                kind, insn = ("F4", "feq.s") if mask == "f32" else ("F8", "feq.d")
                assert "I4" + kind + "NE" in body and insn in code, name
    else:
        for width in range(2, 9):
            for name in (f"f{width}", f"g{width}"):
                assert re.search(rf"VCALL .*?,{name}>", main), name
                body = bodies[name]
                assert body.count("U2ILOAD") == body.count("U2ISTORE") == width, name
                code = asm.split(name + ":", 1)[1].split(".globl", 1)[0]
                assert "lhu " in code and "sh " in code, name


def check_array_main(folder, source, asm, whirl, form):
    """Check the called scalar loops and storage operations in whole programs."""
    bodies = {body.splitlines()[0].split(">")[0].split(",")[-1]: body
              for body in whirl.split("FUNC_ENTRY ")[1:]}
    assert "main" in bodies
    if form == "interleaved":
        check_interleaved(source, asm, bodies)
        return
    if form == "multiply":
        body = bodies["vmul__Float16"]
        assert re.search(r"VCALL .*?,vmul__Float16>", bodies["main"])
        assert body.count("U2ILOAD") == 2 and "F4MPY" in body and "U2ISTORE" in body
        assert "fmul.s" in asm and "__truncsfhf2" in asm
        return
    if form in ("masked", "product", "init"):
        check_initialized_arrays(folder, asm, bodies, source, form)
        return
    if form == "round":
        body = bodies["check"]
        assert "F8I4CVT" in body and "F8U4CVT" in body
        assert "I4F4TRUNC" in body and "U4F4TRUNC" in body
        assert "fcvt.d.wu" in asm and "fcvt.d.w " in asm
    else:
        assert form == "indexed" and len(bodies) == 12
        body = bodies["main"]
        assert all(name in body for name in ("dest__Float16", "dest2__Float16", "src__Float16"))
        assert len(re.findall(r"VCALL .*?,scalar_assert_fail>", body)) == 11
        assert re.search(r"VCALL .*?,f__Float16>", body)
        assert re.search(r"F4ADD\s+I4F4EQ", body)
        assert re.search(r"[IU][48]F4TRUNC", body)
        assert "U2ISTORE" in bodies["f__Float16"] and "F4ADD" in bodies["f__Float16"]
        assert "feq.s" in asm and "fadd.s" in asm
    assert len(re.findall(r"CALL .*?,__truncdfhf2>", body)) == 4
    assert "U2ISTORE" in body and "__extendhfsf2" in body
    assert "__truncdfhf2" in asm and re.search(r"(?m)^\s*sh\s", asm)


def check_local_choice(asm, whirl, spec):
    """Follow the selected half through its local slot and the caller's use."""
    functions = whirl.split("FUNC_ENTRY ")[1:]
    main, = [body for body in functions if ",main>" in body.splitlines()[0]]
    assert "feq.s" in asm and re.search(r"(?m)^\s*sh\s", asm)
    if spec["array_main"] == "local-check":
        choose, = [body for body in functions if ",choose>" in body.splitlines()[0]]
        assert re.search(r"U4CSELECT\s+U2STID 0 <[^>]+,value>", choose)
        assert main.count(",choose>") == 2 and choose.count("U4CSELECT") == 1
        # VHO must see the helper's return preg before payload extraction.
        carrier = "U4" if spec["abi"] == "lp64" else "F8"
        assert re.search(r"CALL .*?,__truncdfhf2>.*\n\s*END_BLOCK\s+"
                         + carrier * 2 + r"LDID -1 .*?\.preg_return_val>.*\n\s*"
                         + carrier + r"COMMA\b", main)
        return
    check_conditional(asm, whirl, spec)
    loops = re.findall(r"VCALL [^\n]*?,test__Float16_\w+>(.*?)VCALL [^\n]*?,abort>",
                       main, re.S)
    assert len(loops) == (4 if spec["conditional"] == "arith" else 2)
    for loop in loops:
        slot = re.search(r"U4CSELECT\s+U2STID 0 (<[^>]+,expected>)", loop)
        assert slot and re.search(r"U[48]U2LDID 0 " + re.escape(slot[1]) + r".*?I4F4NE",
                                  loop[slot.end():], re.S)


def check_operands(asm, whirl, spec):
    """Check half operands in the relevant function, away from F4/F8 siblings."""
    functions = whirl.split("FUNC_ENTRY ")[1:]
    assert "__extendhfsf2" in asm and "__truncdfhf2" in asm
    if "kernel" in spec:
        add = spec["kernel"] == "add"
        loops = [body for body in functions if ",test__Float16_" in body.splitlines()[0]]
        assert len(loops) == (6 if add else 3)
        for loop in loops:
            assert "__truncdfhf2" in loop and ("F4ADD" if add else "F4MPY") in loop
            assert "U4CSELECT" in loop and "U2ISTORE" in loop
        assert ("fadd.s" if add else "fmul.s") in asm
        if "variant" in spec:
            return
    main, = [body for body in functions if ",main>" in body.splitlines()[0]]
    assert "feq.s" in asm
    if spec["array_main"] == "operand-assert":
        assert ",scalar_assert_fail>" in main and "I4F4EQ" in main
        assert "__truncdfhf2" in main
    elif spec["array_main"] == "operand-round":
        match, = [body for body in functions if ",matches>" in body.splitlines()[0]]
        assert all(op in match for op in ("U4CSELECT", "__truncdfhf2", "__truncsfhf2", "I4F4EQ"))
        assert "F8I4CVT" in main and "I4F4NE" in main
    else:
        assert "U4CSELECT" in main and "I4F4NE" in main and ",abort>" in main
        if spec.get("absolute") or spec.get("half_to_double"):
            # A sibling call also returns in a0 or fa0. The predicate must
            # carry its own return load under COMMA, before the truth test.
            carrier = "U4" if spec["abi"] == "lp64" else "F4"
            assert re.search(r"CALL [^\n]*,__extendhfsf2>[^\n]*\s+END_BLOCK\s+"
                             + carrier * 2 + r"LDID -1 .*?\.preg_return_val>[^\n]*\s+"
                             + carrier + r"COMMA\s+(?:F4TAS [^\n]*\s+)?F4CONST [^\n]*\s+I4F4NE",
                             main)


def check_values(source, asm, whirl, spec):
    """Match the scalar operation in mapped WHIRL and allocated code.

    Require a half conversion in the kernel even if the original main only
    invokes a float sibling. Check ABI payload extraction at the local store.
    """
    name = source.stem
    if name.startswith("cond_convert_float2float-"):
        # Both fallback signatures instantiate the same six conversion pairs.
        for kind in ("U4", "F4", "F8"):
            assert whirl.count(kind + "CSELECT") == 2
        for helper in ("__extendhfsf2", "__truncsfhf2", "__truncdfhf2"):
            assert helper in whirl and helper in asm
        operations = [("I4F4NE", "feq.s"), ("I4F8NE", "feq.d"),
                      ("F8F4CVT", "fcvt.d.s"), ("F4F8CVT", "fcvt.s.d")]
    elif name.startswith("cond_widen"):
        operations = [("I4F4NE", "feq.s"), ("F8ADD", "fadd.d")]
    elif name.startswith("cond_convert_float"):
        operations = [("I4F4NE", "feq.s"), ("F4TRUNC", "fcvt.w")]
    elif name.startswith("vfncvt"):
        operations = [("F8U8CVT", "fcvt.d.lu")]
    elif name.startswith("cond_convert_int"):
        operations = [("F8I8CVT", "fcvt.d.l "), ("F8U8CVT", "fcvt.d.lu")]
        assert "U4CSELECT" in whirl
    elif name == "cvt-1":
        operations = [("F8U8CVT", "fcvt.d.lu")]
    elif name.startswith("reduc_zvfh"):
        operations = [("F4MAX", "fmax.s"), ("F4MIN", "fmin.s")]
    elif name.startswith(("reduc", "cond_reduc", "half-mixed")):
        operations = [("F4ADD", "fadd.s")]
    elif name.startswith("live"):
        operations = [("F4MPY", "fmul.s")]
    elif name.startswith(("vfwcvt", "value-bounds")):
        operations = [("F8MPY", "fmul.d")]
    elif name.startswith("vfsqrt"):
        operations = [("F4SUB", "fsub.s"), ("fabsf16>", "fabsf16"), ("sqrtf16>", "sqrtf16")]
    elif "copysign" in name or name.startswith("math-"):
        operations = [("copysignf16>", "copysignf16")]
    else:
        operations = [("F8I8CVT", "fcvt.d.l ")]
    for opcode, instruction in operations:
        assert opcode in whirl and instruction in asm, (name, opcode, instruction)
    if any(op.endswith("8CVT") for op, _ in operations) or name.startswith(("math-", "vfwcvt", "value-bounds")):
        assert "__truncdfhf2" in whirl and "__truncdfhf2" in asm
    if name.startswith(("vfsqrt", "vfwcvt")):
        assert re.search(r"CALL .*fabsf16>.*?CALL .*__extendhfsf2>.*?F8F4CVT", whirl, re.S)
    if name == "value-bounds":
        assert "F8F4CVT" in whirl and "fcvt.d.s" in asm
        assert "I4F4NE" in whirl and ".half.address" in whirl
    if name in ("reduc_run-1", "reduc_strict_run-1", "live_run-1") and spec["abi"] == "lp64d":
        assert re.search(r"F8COMMA\s+U8TAS[^\n]*\s+U4U8CVT\s+U2STID", whirl)


def libc_headers(folder, compiler=None, math=True):
    """Select the LLVM libc C headers and verify the actual include trace.

    Math programs share the same math.h across compilers. For hosted
    integer types the Open64 compatibility header must reach LLVM stdint.h.
    """
    root = Path(os.environ["OPEN64_RV64_LLVM_LIBC_INCLUDE"]).resolve(strict=True)
    if compiler is None:
        assert (root / "__llvm-libc-common.h").is_file()
        return ["-H", "-I" + str(root)]
    trace = (folder / (compiler + ".stderr")).read_text()
    headers = [Path(p).resolve() for p in re.findall(r"(?m)^\.+ (.+)$", trace)]
    names = ("stdint.h",)
    if math:
        names += ("math.h", "__llvm-libc-common.h", "math-macros.h")
    for name in names:
        if compiler == "gcc" and name == "stdint.h":
            continue  # GCC provides its own stdint-gcc.h.
        wanted = root / ("llvm-libc-macros" if name == "math-macros.h" else "") / name
        assert {p for p in headers if p.name == name} == {wanted}, (compiler, name)


def isolate_ctz_loop(folder, source, spec):
    """Retain one exact DEFCTZ32 invocation alongside its pinned upstream source."""
    text = source.read_text()
    start = text.index("#define DEFCTZ32(")
    end = text.index("#define DEFFFS64(", start)
    dest, src = spec["ctz"]
    invocation = f"DEFCTZ32 ({dest}, {src})"
    assert text.count(invocation) == 1
    kernel = folder / (f"ctz32-{dest[:-2]}-{src[:-2]}.c")
    kernel.write_text('#include "stdint-gcc.h"\n' + text[start:end] + invocation + "\n")
    return kernel


def check_ctz(folder, asm, whirl, spec):
    """Require shared CTZ lowering and real runtime relocations without Zbb."""
    form = spec["ctz"]
    words, wide = (128, 128) if form == "program" else (2 if form == "pair" else 1, 0)
    assert len(re.findall(r"I4INTRINSIC_OP .*?,CTZ>", whirl)) == words
    assert len(re.findall(r"I4INTRINSIC_OP .*?,CTZ64>", whirl)) == wide
    assert not re.search(r"(?m)^\s*ctzw?\s", asm)
    assert len(re.findall(r"(?m)^\s*jal x1,__ctzdi2\s", asm)) == words + wide
    elf = (folder / "open64-elf.stdout").read_text()
    assert len(re.findall(r"R_RISCV_JAL\s+\w+\s+__ctzdi2\s", elf)) == words + wide
    if form == "program":
        assert whirl.count("FUNC_ENTRY ") == 769 and re.search(r"FUNC_ENTRY <[^>]+,main>", whirl)
    elif form == "pair":
        assert "U4PARM " in whirl and "U8PARM " in whirl
    else:
        dest, src = form
        assert f",ctz32_{dest}{src}>" in whirl and "U4PARM " in whirl
        size = int(re.search(r"\d+", dest)[0]) // 8
        store = {1: "sb", 2: "sh", 4: "sw", 8: "sd"}[size]
        assert re.search(rf"[IU]{size}ISTORE ", whirl)
        assert re.search(rf"(?m)^\s*{store}\s", asm)


def indirect_flags(spec):
    """Select one address and operator for both compilers. Leave GCC sources intact."""
    if "address" not in spec:
        return []
    operator = {"copy": "=", "add": "+=", "sub": "-=", "mul": "*=", "div": "/="}
    return ["-D" + spec["address"], "-DUPDATE=" + operator[spec["operation"]]]


def check_indirect(asm, whirl, spec):
    """Check pointer loads, halfword accesses and arithmetic in the selected kernel."""
    name = "update" if "address" in spec else "f__Float16"
    body, = [f for f in whirl.split("FUNC_ENTRY ")[1:] if f",{name}>" in f.splitlines()[0]]
    code = asm.split("\n" + name + ":", 1)[1].split(".globl", 1)[0]
    assert "U8U8ILOAD" in body and re.search(r"U[48]U2ILOAD", body)
    assert "U2ISTORE" in body and re.search(r"(?m)^\s*ld ", code)
    assert re.search(r"(?m)^\s*lhu ", code) and re.search(r"(?m)^\s*sh ", code)
    op = spec.get("operation", "add")
    if op == "copy":
        assert "__extendhfsf2" not in code and "__truncsfhf2" not in code
    else:
        _, opcode, mnemonic = FORMAL_OPS[op]
        assert ".half.address" in body and opcode in body and mnemonic in code
        for helper, count in (("__extendhfsf2", 2), ("__truncsfhf2", 1)):
            assert code.count("jal x1," + helper) == count
    if spec.get("main"):
        assert re.search(r"FUNC_ENTRY <[^>]+,main>", whirl)
        assert re.search(r"CALL .*?,f__Float16>", whirl)


def check_lowering(folder, source, spec):
    """Check typed WHIRL and assembly in the relevant scalar program units."""
    abi = spec["abi"]
    extra = indirect_flags(spec)
    hosted_arrays = spec.get("array_main") in ("interleaved", "multiply")
    if spec.get("llvm_math") or hosted_arrays:
        extra = libc_headers(folder) + ["-std=gnu99"]
    elif (spec.get("array_main") == "values" or spec.get("ctz") == "program" or
          spec.get("indirect") == "program"):
        shutil.copyfile("array-assert.h", folder / "assert.h")
        extra = ["-I.", "-std=gnu99"]
        if spec.get("main"):
            # Clang's hosted stdint.h would include the worker's libc.
            # Restrict this header to Open64. GCC supplies its own.
            headers = folder / "target-headers"
            headers.mkdir()
            shutil.copyfile("value-stdint.h", headers / "stdint-gcc.h")
            extra.insert(0, "-Itarget-headers")
    elif spec.get("array_main") in ("indexed", "masked", "operand-assert"):
        shutil.copyfile("array-assert.h", folder / "assert.h")
        extra = ["-I."]
    elif spec.get("array_main") in ("product", "local", "operand"):
        # The upstream memory barrier uses the GNU spelling of asm.
        extra = ["-std=gnu99"]
    asm, whirl = compile_open64(folder, source, abi, extra_flags=extra,
                                hosted=spec.get("main", False))
    assert re.search(r"(?m)^ LOC 1 [1-9][0-9]* .+\S", whirl)
    if hosted_arrays:
        libc_headers(folder, "open64", math=False)
    if "indirect" in spec:
        check_indirect(asm, whirl, spec)
        return
    if "ctz" in spec:
        check_ctz(folder, asm, whirl, spec)
        return
    if spec.get("llvm_math"):
        libc_headers(folder, "open64")
        assert re.search(r"FUNC_ENTRY <[^>]+,main>", whirl)
        if spec.get("nan"):
            assert re.search(r"F8CALL .*?,nan>", whirl)
            # The narrowing helper receives the binary32 payload in an
            # integer slot on LP64 and a floating argument on LP64D.
            if abi == "lp64":
                payloads = re.findall(r"U4INTCONST (-?\d+) [^\n]+\s+U4PARM [^\n]+"
                                      r"\s+U4CALL [^\n]*,__truncsfhf2>", whirl)
                assert {0x7f800000, 0xff800000} <= {int(x) & 0xffffffff for x in payloads}
            else:
                for sign in ("_", "-"):
                    assert re.search(r"F4CONST .*?" + sign + r"inf>\s+F4PARM [^\n]+"
                                     r"\s+F8CALL [^\n]*,__truncsfhf2>", whirl)
        if spec.get("absolute"):
            assert "F8I8CVT" in whirl and "fcvt.d.l " in asm
            assert "F4SUB" in whirl and "fabsf16" in asm
    if spec.get("array_main") == "values":
        check_values(source, asm, whirl, spec)
        return
    if spec.get("array_main", "").startswith("operand"):
        check_operands(asm, whirl, spec)
        return
    if spec.get("array_main") in ("local", "local-check"):
        check_local_choice(asm, whirl, spec)
        return
    if "array_main" in spec:
        check_array_main(folder, source, asm, whirl, spec["array_main"])
        return
    if "math_call" in spec:
        check_math_calls(folder, asm, whirl, spec)
        return
    if "rounding" in spec:
        check_rounding(folder, asm, whirl, spec)
        return
    if "cast" in spec:
        check_casts(asm, whirl, spec)
        return
    if "minmax" in spec:
        check_minmax(folder, asm, whirl, spec)
        return
    if "conditional" in spec:
        check_conditional(asm, whirl, spec)
        return
    if "choice" in spec:
        check_choices(asm, whirl, spec)
        return
    if "operation" in spec:
        check_formals(asm, whirl, spec)
        return
    focused = "index_case" not in spec
    if not focused:
        assert whirl.count("FUNC_ENTRY ") == 11
        # The float sibling also contains F4ADD, so constrain the test to half.
        whirl = next(body for body in whirl.split("FUNC_ENTRY ")[1:]
                     if ",f__Float16>" in body.splitlines()[0])
        asm = asm.split("f__Float16:", 1)[1].split(".globl", 1)[0]
    assert re.search(r"U[48]U2ILOAD", whirl) and "U2ISTORE" in whirl
    for helper, count in (("__extendhfsf2", 2), ("__truncsfhf2", 1)):
        calls = re.findall(r"CALL.*" + helper, whirl)
        assert calls and helper in asm
        if not focused:
            assert len(calls) == count
    operations = [("F4ADD", "fadd.s")]
    if focused:
        operations.extend([("F4SUB", "fsub.s"), ("F4MPY", "fmul.s"), ("F4DIV", "fdiv.s")])
    for op, mnemonic in operations:
        assert op in whirl and mnemonic in asm, op


def check_execution(folder, source, spec):
    """Run a common entry point against separate Open64 and GCC objects.
    Use the same dialect for both builds. Run upstream mains where present,
    supply a caller for compile-only kernels and strengthen min/max and
    integer conversion checks where upstream mains omit an operation.
    Retain loop lists, direct signatures and test callees for the other families.
    Link scalar CTZ checks against the selected ABI's LLVM runtime objects.
    For indirect half accesses, use identical source defines and check
    destination guards, side effects and values with the same caller.
    """
    abi = spec["abi"]
    gcc = os.environ["OPEN64_RV64_GCC14"]
    model = ["-fno-pic", "-fno-pie", "-msmall-data-limit=0"]
    options = flags(abi) + model
    driver = "update-driver.c"
    defines = []
    values = spec.get("array_main") == "values"
    if "indirect" in spec:
        driver = "array-entry.c"
        if not spec.get("main"):
            shutil.copyfile(driver, folder / driver)
            driver = "indirect-driver.c"
            defines = ["-DUPSTREAM"]
            if "address" in spec:
                op = spec["operation"]
                index = 0 if op == "copy" else FORMAL_OPS[op][0]
                defines = ["-D" + spec["address"], f"-DOP={index}"]
    elif "ctz" in spec:
        driver = "ctz-driver.c"
        shutil.copyfile("array-entry.c", folder / "array-entry.c")
        form = spec["ctz"]
        if form in ("program", "pair"):
            defines = ["-DCHECK_" + form.upper()]
        else:
            dest, src = form
            defines = [f"-DDEST={dest}", f"-DSRC={src}", f"-DLOOP=ctz32_{dest}{src}"]
    elif values:
        shutil.copyfile("array-entry.c", folder / "array-entry.c")
        driver = "value-driver.c"
        defines = ["-DHALF_TO_DOUBLE", "-D" + spec.get("probe", "UPSTREAM")]
        if spec.get("main"):
            defines.append("-DCHECK_UPSTREAM")
    elif "array_main" in spec:
        driver = "array-entry.c"
        if spec.get("half_to_double"):
            defines = ["-DHALF_TO_DOUBLE"]
        if "extreme" in spec or ("kernel" in spec and "variant" in spec):
            shutil.copyfile(driver, folder / driver)
            driver = "operand-driver.c"
            if "extreme" in spec:
                name = spec["extreme"]
                defines = ["-DEXTREMA", f"-DMAXIMUM={int(name == 'max')}",
                           f"-DPAIR=v{name}__Float16", f"-DSCALAR=v{name}s__Float16"]
            else:
                defines = [f"-DVARIANT={spec['variant']}", f"-DMULTIPLY={int(spec['kernel'] == 'mul')}"]
    elif "math_call" in spec:
        driver = "math-driver.c"
        form = spec["math_call"]
        variant = int(form[-1]) if form.startswith(("unary", "root")) else 0
        defines = [f"-DVARIANT={variant}", f"-DCONDITIONAL={int(form == 'conditional')}"]
        (folder / "math-cases.h").write_text("".join(
            f"CHECK({name}, {signature}, {op.upper()}, {count})\n"
            for name, signature, op, count in math_functions(form)))
    elif "rounding" in spec:
        driver = "rounding-driver.c"
        op = spec["rounding"]
        mode = {"roundeven": 0, "trunc": 1, "floor": 2, "ceil": 3,
                "round": 4, "lround": 4, "llround": 4,
                "rint": 5, "lrint": 5, "llrint": 5, "nearbyint": 5}[op]
        defines = [f"-DOP={op}", f"-DMODE={mode}", f"-DFIXED={int(spec['fixed'])}"]
        if spec.get("direct"):
            defines.append("-DDIRECT")
        if op.startswith("l"):
            # The long long builtins feed int64_t arrays in the original loops.
            result = "long long" if op.startswith("ll") else "long"
            dest = "__INT64_TYPE__" if op.startswith("ll") and not spec.get("direct") else result
            defines.extend([f"-DRESULT={result}", f"-DDEST={dest}"])
        (folder / "rounding-cases.h").write_text("".join(
            f"CHECK({name}, {typ}, {count})\n"
            for name, typ, _, count in rounding_functions(spec)))
    elif "cast" in spec:
        driver = "cast-driver.c"
        defines = ["-DCAST_" + spec["cast"].upper()]
        (folder / "cast-cases.h").write_text("".join(
            f"CHECK({name}, {typ}, {count})\n" for name, typ, count in cast_functions(spec)))
    elif "minmax" in spec:
        driver = "minmax-driver.c"
        defines = [f"-DVARIANT={spec['variant']}", f"-DMAXIMUM={int(spec['minmax'] == 'max')}"]
        if spec.get("main"):
            shutil.copyfile("array-entry.c", folder / "array-entry.c")
            defines += ["-DCHECK_UPSTREAM", "-DHALF_TO_DOUBLE"]
    elif spec.get("conditional") == "lazy":
        driver = "conditional-lazy-driver.c"
    elif "conditional" in spec:
        driver = "conditional-driver.c"
        defines = [f"-DVARIANT={spec['variant']}", f"-DARITH={int(spec['conditional'] == 'arith')}",
                   f"-DNEGATE={int(spec['conditional'] == 'fms_fnms')}"]
    elif spec.get("choice") == "lazy":
        driver = "choice-lazy-driver.c"
    elif "choice" in spec:
        driver = "choice-driver.c"
        defines = [f"-DMAXIMUM={int(spec['choice'] == 'max')}"]
        defines += [f"-D{key.upper()}={int(spec[key])}" for key in ("fixed", "scalar", "inclusive")]
    elif "operation" in spec:
        driver = "formal-driver.c"
        defines = [f"-DOP={FORMAL_OPS[spec['operation']][0]}", f"-DFIXED={int(spec['fixed'])}"]
    elif "index_case" in spec:
        driver = "scalar-driver.c"
        defines = [f"-DINDEX_CASE={spec['index_case']}", f"-DMASKED={int(spec['masked'])}"]
    shutil.copyfile(driver, folder / driver)
    arrays = ("array_main" in spec or spec.get("ctz") == "program" or
              spec.get("indirect") == "program")
    source_flags = ["-fno-stack-protector", "-I."] if arrays else indirect_flags(spec)
    if "address" in spec:
        # GCC protects local pointer arrays by default. The test links
        # without libc, just like the array programs and caller below.
        source_flags.append("-fno-stack-protector")
    if spec.get("llvm_math"):
        source_flags = libc_headers(folder) + ["-fno-stack-protector", "-std=gnu99"]
    elif values or spec.get("array_main") in ("product", "local", "operand", "interleaved", "multiply"):
        source_flags.append("-std=gnu99")
    source_options = flags(abi, hosted=spec.get("main", False)) + model
    run(folder, "gcc", [gcc, *source_options, *source_flags, "-S", source, "-o", "gcc.s"])
    if spec.get("llvm_math"):
        libc_headers(folder, "gcc")
    # The freestanding caller has no libc stack protector runtime.
    run(folder, "caller", [gcc, *options, "-fno-stack-protector", *defines,
                           "-S", driver, "-o", "caller.s"])
    assemble(folder, "gcc", abi)
    assemble(folder, "caller", abi)
    reference = []
    extrema = "minmax" in spec or spec.get("probe") == "EXTREMA"
    math_calls = "math_call" in spec or spec.get("absolute") or (values and
        (spec.get("probe") in ("MATH_DISCARD", "MATH_LOSSY") or
         source.stem.startswith(("cond_convert_int2float_run", "copysign", "cond_copysign",
                                 "vfwcvt", "vfsqrt"))))
    if extrema or "rounding" in spec or math_calls:
        # GCC 14 emits calls even at -O0 on RV64GC. Keep the test freestanding
        # and check the answers independently with integer bit comparisons.
        helper = "minmax-reference.c"
        extra = []
        if math_calls:
            helper = "math-library.c"
            extra = ["-msmall-data-limit=0", "-fno-stack-protector", "-fno-math-errno"]
        elif "rounding" in spec:
            helper = "rounding-library.c"
            extra = [*defines, "-msmall-data-limit=0", "-fno-stack-protector"]
            elf = (folder / "gcc-elf.stdout").read_text()
            for symbol in {row[2] for row in rounding_functions(spec)}:
                assert re.search(rf"R_RISCV_(?:JAL|CALL|CALL_PLT)\s+\w+\s+{symbol}\s", elf), symbol
        shutil.copyfile(helper, folder / helper)
        run(folder, "reference", [llvm_tool("clang"), "--target=riscv64", *flags(abi),
                                  *extra, "-S", helper, "-o", "reference.s"])
        assemble(folder, "reference", abi)
        reference = ["reference.o"]
    runtime = Path(os.environ["OPEN64_RV64_LP64_COMPILER_RT" if abi == "lp64"
                              else "OPEN64_RV64_COMPILER_RT"])
    if "ctz" in spec:
        runtime_objects = [runtime / "ctzdi2.o", runtime / "ctzsi2.o"]
        if spec["ctz"] == "program":
            runtime_objects.extend([runtime / "popcountdi2.o", runtime / "ffsdi2.o"])
    else:
        runtime_objects = [runtime / "extendhfsf2.o", runtime / "truncsfhf2.o"]
    if ("array_main" in spec or "indirect" in spec or spec.get("llvm_math") or
            spec.get("math_call") in ("absolute", "fabs")):
        runtime_objects.insert(0, runtime / "truncdfhf2.o")
    if spec.get("nan"):
        shutil.copyfile("math-nan.c", folder / "math-nan.c")
        run(folder, "math-nan", [llvm_tool("clang"), "--target=riscv64", *flags(abi),
                                 *libc_headers(folder), "-msmall-data-limit=0",
                                 "-S", "math-nan.c", "-o", "math-nan.s"])
        assemble(folder, "math-nan", abi)
        runtime_objects.append("math-nan.o")
    for label in ("open64", "gcc"):
        run(folder, label + "-link", [
            llvm_tool("ld.lld"), "-m", "elf64lriscv", "--no-relax", "-static",
            "-e", "_start", "-o", label + ".elf", "caller.o", label + ".o",
            *(reference if label == "gcc" or not extrema else []),
            *runtime_objects,
        ])
        run(folder, label + "-qemu", [os.environ["OPEN64_QEMU_RISCV64"], label + ".elf"])


def main():
    """Pin the source before dispatching its ABI or scalar operation checks."""
    if not __debug__:
        raise RuntimeError("The OpenCTI scalar checks require Python assertions")
    case = Path(sys.argv[1])
    assert case.read_text().strip() == case.stem
    spec = json.loads(Path("inputs.json").read_text())[case.stem]
    folder = Path(case.name + ".artifacts").resolve()
    folder.mkdir()
    source = Path(spec["source"])
    if "sha256" in spec:
        root = Path(os.environ["OPEN64_GCC_RISCV_TESTSUITE"])
        for name, digest in spec.get("support", {}).items():
            header = Path(shutil.copyfile(root / name, folder / Path(name).name))
            assert hashlib.sha256(header.read_bytes()).hexdigest() == digest
        source = root / source
    source = Path(shutil.copyfile(source, folder / source.name))
    if "sha256" in spec:
        assert hashlib.sha256(source.read_bytes()).hexdigest() == spec["sha256"]
    if isinstance(spec.get("ctz"), list):
        source = isolate_ctz_loop(folder, source, spec)
    if "scalar_op" in spec:
        from scalar_ops import check_scalar_op
        check_scalar_op(folder, source, spec)
    elif "record" in spec:
        from records import check_records
        check_records(folder, source, spec)
    elif "rejection" in spec:
        compile_open64(folder, source, spec["abi"], rejection=spec["rejection"])
    else:
        check_lowering(folder, source, spec)
        check_execution(folder, source, spec)
    print("PASS", case.name)


if __name__ == "__main__":
    main()
