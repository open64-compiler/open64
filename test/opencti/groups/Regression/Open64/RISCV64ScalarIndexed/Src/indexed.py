"""Verify scalar indexed updates through shared CG and both QEMU executions."""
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


def check_lowering(folder, source, spec):
    """Check scalar arithmetic in the relevant program units after shared CG."""
    abi = spec["abi"]
    asm, whirl = compile_open64(folder, source, abi)
    assert re.search(r"(?m)^ LOC 1 [1-9][0-9]* .+\S", whirl)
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
    """Run one GCC caller against separately linked Open64 and GCC implementations."""
    abi = spec["abi"]
    gcc = os.environ["OPEN64_RV64_GCC14"]
    options = flags(abi) + ["-fno-pic", "-fno-pie", "-msmall-data-limit=0"]
    driver = "update-driver.c"
    defines = []
    if "operation" in spec:
        driver = "formal-driver.c"
        defines = [f"-DOP={FORMAL_OPS[spec['operation']][0]}", f"-DFIXED={int(spec['fixed'])}"]
    elif "index_case" in spec:
        driver = "scalar-driver.c"
        defines = [f"-DINDEX_CASE={spec['index_case']}", f"-DMASKED={int(spec['masked'])}"]
    shutil.copyfile(driver, folder / driver)
    run(folder, "gcc", [gcc, *options, "-S", source, "-o", "gcc.s"])
    # The freestanding caller has no libc stack protector runtime.
    run(folder, "caller", [gcc, *options, "-fno-stack-protector", *defines,
                           "-S", driver, "-o", "caller.s"])
    assemble(folder, "gcc", abi)
    assemble(folder, "caller", abi)
    runtime = Path(os.environ["OPEN64_RV64_LP64_COMPILER_RT" if abi == "lp64"
                              else "OPEN64_RV64_COMPILER_RT"])
    for label in ("open64", "gcc"):
        run(folder, label + "-link", [
            llvm_tool("ld.lld"), "-m", "elf64lriscv", "--no-relax", "-static",
            "-e", "_start", "-o", label + ".elf", "caller.o", label + ".o",
            runtime / "extendhfsf2.o", runtime / "truncsfhf2.o",
        ])
        run(folder, label + "-qemu", [os.environ["OPEN64_QEMU_RISCV64"], label + ".elf"])


def main():
    """Pin each source and included template before compiling the retained copy."""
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
    if "rejection" in spec:
        compile_open64(folder, source, spec["abi"], rejection=spec["rejection"])
    else:
        check_lowering(folder, source, spec)
        check_execution(folder, source, spec)
    print("PASS", case.name)


if __name__ == "__main__":
    main()
