"""Verify the scalar calling convention independently of upstream profile scans."""
import os
import re
import shutil

from check import assemble, compile_open64, flags, llvm_tool, run


def check_unwind(asm, whirl, abi):
    """Require an actual ABI save set and reject an external builtin call."""
    assert "UNWIND_INIT" in whirl
    code = re.sub(r"#.*", "", asm)
    assert not re.search(r"\b(?:__builtin_)?unwind_init\b", code)
    # x8 is the frame pointer. Shared entry/exit generation handles it
    # separately from the allocatable integer and floating-point save sets.
    for reg in (8, 9, *range(18, 28)):
        for prefix, bank in (("", "x"), ("f", "f")):
            if bank == "x" and reg == 8:
                continue
            stores, loads = [re.findall(rf"\b{prefix}{op} {bank}{reg},(\S+)", code)
                             for op in ("sd", "ld")]
            assert stores == loads and len(stores) == int(bank == "x" or abi == "lp64d")


def check_records(folder, source, spec):
    """Assemble both compilers' objects. Run defined entry points against
    a GCC peer. The endless loop and uninitialized zcmp input are assembly
    checks only, paired with separate returning and unwind controls.
    """
    abi = spec["abi"]
    mode = spec["record"]
    gcc = os.environ["OPEN64_RV64_GCC14"]
    extra = ["-std=gnu99", "-fno-stack-protector"]
    if "sha256" not in spec:
        extra.append("-D" + mode)
    asm, whirl = compile_open64(folder, source, abi, extra)
    run(folder, "gcc", [gcc, *flags(abi), *extra, "-S", source, "-o", "gcc.s"])
    assemble(folder, "gcc", abi)
    if mode in ("PAIR", "MIXED"):
        if abi == "lp64d":
            assert "fsw f10," in asm
            assert ("fsw f11," if mode == "PAIR" else "sw x10,") in asm
        else:
            assert "sd x10," in asm
    if mode == "COPIES":
        assert whirl.count("MPARM") == 21 and "testvaScl16" in asm
        for offset in range(0, 104, 8):
            assert re.search(rf"\bsd x\d+,{offset}\(x2\)", asm)
    if mode in ("ZCMP", "UNWIND"):
        check_unwind(asm, whirl, abi)
    if mode == "ZCMP":
        assert re.search(r"\bjal x1,f\b", asm)
        return
    if mode == "LOOP":
        assert re.search(r"\baddi x\d+,x0,44\b", asm) and "mulw " in asm
        return
    for name in ("array-entry.c", "record-probe.c"):
        if source.name != name:
            shutil.copyfile(name, folder / name)
    run(folder, "caller", [gcc, *flags(abi), "-std=gnu99", "-fno-stack-protector",
                           "-DCALLER", "-D" + mode, "-S", "record-probe.c", "-o", "caller.s"])
    assemble(folder, "caller", abi)
    for label in ("open64", "gcc"):
        run(folder, label + "-link", [llvm_tool("ld.lld"), "-m", "elf64lriscv",
                                      "--no-relax", "-static", "-e", "_start",
                                      "-o", label + ".elf", "caller.o", label + ".o"])
        run(folder, label + "-qemu", [os.environ["OPEN64_QEMU_RISCV64"], label + ".elf"])
