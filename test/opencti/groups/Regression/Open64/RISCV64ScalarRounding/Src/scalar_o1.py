"""Check local scalar CG and optimized floating selection with the RV64 tools."""
import os
from pathlib import Path
import re
import shutil

from check import assemble, compile_open64, flags, llvm_tool, run


def check_scalar_o1(folder, spec):
    """Compare O0/O1 scalar calls and extrema, then exercise strict O2
    selection on both ABIs. Keep per-configuration evidence for the caller
    and both implementations. The record checks retain their O0/O1 scope.
    """
    abi = spec["abi"]
    family = spec["family"]
    record = family == "record"
    configs = [("O0", False), ("O1", False)]
    if not record:
        configs.extend([("O1", True), ("O2", False)])
    for level, relaxed in configs:
        case_dir = folder / (level + ("-relaxed" if relaxed else "-strict"))
        case_dir.mkdir()
        source_name = "o1-record.C" if record else "o1-extrema.c"
        peer_name = "o1-record-peer.C" if record else "o1-extrema-peer.c"
        source = Path(shutil.copyfile(source_name, case_dir / source_name))
        shutil.copyfile(peer_name, case_dir / peer_name)
        opt = "-" + level
        dialect = ["-std=gnu++11", "-fno-exceptions"] if record else []
        if record and abi == "lp64":
            dialect.append("-DINTEGER_RECORD")
        backend_options = ["-OPT:IEEE_a=3:IEEE_c=off"] if relaxed else []
        gcc_options = ["-ffinite-math-only", "-fno-signed-zeros"] if relaxed else []
        asm, whirl = compile_open64(case_dir, source, abi,
                                    extra_flags=dialect + backend_options,
                                    optimization=opt)
        if record:
            assert "MPARM" in whirl and "verify_record" in asm
        else:
            instructions = ("fmin.s", "fmax.s", "fmin.d", "fmax.d")
            for mnemonic in instructions:
                assert bool(re.search(r"(?m)^\s*" + re.escape(mnemonic) + r"\s", asm)) == relaxed
            if not relaxed:
                assert all(mnemonic in asm for mnemonic in ("fle.s", "fle.d"))
            if level == "O2":
                # A strict SELECT must transport the chosen bits unchanged.
                for width in ("w", "d"):
                    assert "fmv.x." + width in asm and "fmv." + width + ".x" in asm
        gcc = os.environ["OPEN64_RV64_GCC14"]
        options = flags(abi, optimization=opt) + dialect + ["-fno-pic", "-fno-pie", "-msmall-data-limit=0", "-fno-stack-protector", "-fno-inline"]
        run(case_dir, "gcc", [gcc, *options, *gcc_options, "-S", source, "-o", "gcc.s"])
        run(case_dir, "caller", [gcc, *options, *(["-DRELAXED"] if relaxed else []),
                                 "-S", peer_name, "-o", "caller.s"])
        assemble(case_dir, "gcc", abi)
        assemble(case_dir, "caller", abi)
        for label in ("open64", "gcc"):
            run(case_dir, label + "-link", [llvm_tool("ld.lld"), "-m", "elf64lriscv", "--no-relax", "-static", "-e", "_start", "-o", label + ".elf", "caller.o", label + ".o"])
            run(case_dir, label + "-qemu", [os.environ["OPEN64_QEMU_RISCV64"], label + ".elf"])
