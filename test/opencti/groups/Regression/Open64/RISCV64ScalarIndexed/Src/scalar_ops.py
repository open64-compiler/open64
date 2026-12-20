"""Check scalar call lowering and atomic updates on both RV64GC ABIs."""
import os
from pathlib import Path
import re
import shutil

from check import assemble, compile_open64, flags, llvm_tool, run


def check_scalar_op(folder, source, spec):
    """Check the original objects and execute both compilers with the same peer.

    The uninitialized source is compile-only. The UPDATE control injects a
    failed CAS through the linker so no compiler changes are needed for testing.
    """
    abi, op = spec["abi"], spec["scalar_op"]
    gcc = os.environ["OPEN64_RV64_GCC14"]
    extra = ["-std=gnu11", "-fno-stack-protector"]
    if "sha256" not in spec:
        extra.append("-D" + op)
    asm, whirl = compile_open64(folder, source, abi, extra)
    run(folder, "gcc", [gcc, *flags(abi), *extra, "-S", source, "-o", "gcc.s"])
    assemble(folder, "gcc", abi)
    code = re.sub(r"#.*", "", asm)
    gcc_asm = (folder / "gcc.s").read_text()
    helpers = []
    link = []
    if op in ("WORD", "COUNT"):
        assert "CLZ32>" in whirl and "CTZ>" in whirl
        assert "__clzdi2" in code and "__ctzdi2" in code
        helpers = ["clzdi2", "clzsi2", "ctzdi2", "ctzsi2"]
    elif op == "SWAP":
        assert "BUILTIN_BSWAP32>" in whirl and "BUILTIN_BSWAP64>" in whirl
        assert "__bswapsi2" in code and "__bswapdi2" in code
        helpers = ["bswapsi2", "bswapdi2"]
    elif op == "EXIT":
        # Before bit-field lowering the store has a BS descriptor and a
        # concrete integer field. Strict verification must preserve the dump.
        verified = folder / "verified"
        verified.mkdir()
        trace = verified / (source.stem + ".T")
        run(folder, "verify", [os.environ["OPEN64_RV64_IR_B2A"], "-st", "-src",
                               "-verify", source.stem + ".B", trace])
        assert "BSSTID" in whirl and trace.read_text() == whirl
        assert ",exit>" in whirl and ",__builtin_exit>" not in whirl
        assert re.search(r"\bjal x1,exit\b", code) and re.search(r"\bcall\s+exit\b", gcc_asm)
    else:
        assert op in ("LOCAL", "UPDATE", "CAS")
        count = 4 if op == "UPDATE" else 1
        assert whirl.count("COMPARE_AND_SWAP_I2>") == count
        for listing in (code, gcc_asm):
            assert "lr.w" in listing and "sc.w" in listing
        if op != "CAS":
            assert whirl.count("ATOM_LOAD_N>") == whirl.count("DO_WHILE") == count
            assert code.count("lr.w.aqrl") == code.count("sc.w.rl") == count
            assert "fadd.s" in code and "__extendhfsf2" in code and "__truncsfhf2" in code
            if op == "LOCAL":
                return
            # WN construction may canonicalize subtraction of one to addition of -1.
            assert code.count("fadd.s") + code.count("fsub.s") == count
            assert code.count("fsub.s") == 2 or len(re.findall(r"F4CONST .*_-1\.0+>", whirl)) == 2
            helpers = ["extendhfsf2", "truncsfhf2", "truncdfhf2"]
            link = ["--wrap=__extendhfsf2"]

    for name in ("array-entry.c", "scalar-ops.c"):
        if source.name != name:
            shutil.copyfile(name, folder / name)
    run(folder, "caller", [gcc, *flags(abi), "-std=gnu11", "-fno-stack-protector",
                           "-DCALLER", "-D" + op, "-S", "scalar-ops.c", "-o", "caller.s"])
    assemble(folder, "caller", abi)
    runtime = Path(os.environ["OPEN64_RV64_LP64_COMPILER_RT" if abi == "lp64"
                              else "OPEN64_RV64_COMPILER_RT"])
    for label in ("open64", "gcc"):
        run(folder, label + "-link", [
            llvm_tool("ld.lld"), "-m", "elf64lriscv", "--no-relax", "-static",
            "-e", "_start", "-o", label + ".elf", "caller.o", label + ".o",
            *link, *(runtime / (name + ".o") for name in helpers),
        ])
        run(folder, label + "-qemu", [os.environ["OPEN64_QEMU_RISCV64"], label + ".elf"])
