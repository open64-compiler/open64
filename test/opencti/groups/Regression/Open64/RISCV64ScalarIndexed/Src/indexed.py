"""Verify scalar indexed updates through shared CG and both QEMU executions."""
import hashlib
import json
import os
from pathlib import Path
import re
import shutil
import sys

from check import assemble, compile_open64, flags, llvm_tool, run


def check_lowering(folder, source, abi, focused):
    """Inspect the half update itself, excluding arithmetic in other functions."""
    asm, whirl = compile_open64(folder, source, abi)
    assert re.search(r"(?m)^ LOC 1 [1-9][0-9]* .+\S", whirl)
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
    if "index_case" in spec:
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
    """Pin the upstream source before compilation and retain the exact inputs."""
    if not __debug__:
        raise RuntimeError("The OpenCTI scalar checks require Python assertions")
    case = Path(sys.argv[1])
    assert case.read_text().strip() == case.stem
    spec = json.loads(Path("inputs.json").read_text())[case.stem]
    folder = Path(case.name + ".artifacts").resolve()
    folder.mkdir()
    source = Path(spec["source"])
    if "sha256" in spec:
        source = Path(os.environ["OPEN64_GCC_RISCV_TESTSUITE"]) / source
    source = Path(shutil.copyfile(source, folder / source.name))
    if "sha256" in spec:
        assert hashlib.sha256(source.read_bytes()).hexdigest() == spec["sha256"]
    if "rejection" in spec:
        compile_open64(folder, source, spec["abi"], rejection=spec["rejection"])
    else:
        check_lowering(folder, source, spec["abi"], "index_case" not in spec)
        check_execution(folder, source, spec)
    print("PASS", case.name)


if __name__ == "__main__":
    main()
